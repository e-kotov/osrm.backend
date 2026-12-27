#!/usr/bin/env python3
"""Sync immutable binary archives from e-kotov/osrm-binaries to a ci-fixtures prerelease.

Zero external dependencies (Python 3 stdlib only). Reconciles by asset state,
byte size, and SHA-256 digest, and recovers cleanly from partial/ambiguous
GitHub upload failures (e.g. 502 leaving a zero-byte starter asset).
"""

from __future__ import annotations

import argparse
import hashlib
import http.client
import json
import os
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any

BINARY_SUFFIXES = (".tar.gz", ".tgz", ".zip", ".tar.xz", ".tar.bz2")


def api_request(
    url: str,
    *,
    method: str = "GET",
    token: str | None = None,
    data: bytes | None = None,
    content_type: str | None = None,
    max_retries: int = 3,
    backoff_seconds: float = 2.0,
) -> tuple[int, bytes]:
    headers = {
        "Accept": "application/vnd.github+json",
        "User-Agent": "osrm-backend-ci-fixture-sync",
        "X-GitHub-Api-Version": "2022-11-28",
    }
    if token:
        headers["Authorization"] = f"Bearer {token}"
    if content_type:
        headers["Content-Type"] = content_type

    for attempt in range(1, max_retries + 1):
        req = urllib.request.Request(url, data=data, headers=headers, method=method)
        try:
            with urllib.request.urlopen(req, timeout=120) as resp:
                return resp.status, resp.read()
        except urllib.error.HTTPError as exc:
            if exc.code in (404, 422):
                return exc.code, exc.read()
            retryable = exc.code in (429, 500, 502, 503, 504)
            if not retryable or attempt == max_retries:
                raise
            time.sleep(backoff_seconds * attempt)
        except (
            urllib.error.URLError,
            TimeoutError,
            ConnectionError,
            http.client.HTTPException,
        ):
            if attempt == max_retries:
                raise
            time.sleep(backoff_seconds * attempt)

    raise RuntimeError(f"Unreachable retry state for {url}")


def fetch_paginated_releases(repo: str, token: str | None) -> list[dict[str, Any]]:
    releases: list[dict[str, Any]] = []
    page = 1
    while True:
        url = f"https://api.github.com/repos/{repo}/releases?per_page=100&page={page}"
        status, body = api_request(url, token=token)
        if status != 200:
            raise RuntimeError(f"Failed to list releases for {repo}: HTTP {status}")
        batch = json.loads(body.decode("utf-8"))
        if not batch:
            break
        releases.extend(batch)
        if len(batch) < 100:
            break
        page += 1
    return releases


def fetch_paginated_release_assets(
    repo: str, release_id: int, token: str | None
) -> list[dict[str, Any]]:
    if release_id <= 0:
        return []
    assets: list[dict[str, Any]] = []
    page = 1
    while True:
        url = f"https://api.github.com/repos/{repo}/releases/{release_id}/assets?per_page=100&page={page}"
        status, body = api_request(url, token=token)
        if status != 200:
            raise RuntimeError(f"Failed to list assets for {repo} release {release_id}: HTTP {status}")
        batch = json.loads(body.decode("utf-8"))
        if not batch:
            break
        assets.extend(batch)
        if len(batch) < 100:
            break
        page += 1
    return assets


def normalize_sha256_digest(digest: Any, label: str) -> str:
    if not isinstance(digest, str) or not digest.startswith("sha256:"):
        raise ValueError(f"Missing or unsupported SHA-256 digest for {label}: {digest!r}")
    hex_part = digest.split(":", 1)[1].lower()
    if len(hex_part) != 64 or any(c not in "0123456789abcdef" for c in hex_part):
        raise ValueError(f"Malformed SHA-256 digest for {label}: {digest!r}")
    return f"sha256:{hex_part}"


def collect_source_assets(releases: list[dict[str, Any]]) -> dict[str, dict[str, Any]]:
    assets: dict[str, dict[str, Any]] = {}
    for rel in releases:
        if rel.get("draft") or rel.get("prerelease"):
            continue
        tag = str(rel["tag_name"])
        for asset in rel.get("assets", []):
            name = str(asset["name"])
            if not name.lower().endswith(BINARY_SUFFIXES):
                continue
            if name in assets:
                raise ValueError(f"Duplicate archive asset name across releases: {name}")
            digest = normalize_sha256_digest(asset.get("digest"), f"{tag}/{name}")
            size = int(asset.get("size", 0))
            if size <= 0:
                raise ValueError(f"Invalid non-positive size for {tag}/{name}: {size}")
            assets[name] = {
                "tag": tag,
                "name": name,
                "url": str(asset["browser_download_url"]),
                "size": size,
                "digest": digest,
            }
    return assets


def asset_matches_expected(existing: dict[str, Any], expected: dict[str, Any]) -> bool:
    if not isinstance(existing, dict):
        return False
    if existing.get("state") != "uploaded":
        return False
    raw_size = existing.get("size")
    if isinstance(raw_size, bool) or not isinstance(raw_size, int):
        return False
    if raw_size != int(expected["size"]):
        return False
    existing_digest = existing.get("digest")
    if not isinstance(existing_digest, str):
        return False
    return existing_digest.lower() == expected["digest"].lower()


def plan_sync_actions(
    source_assets: dict[str, dict[str, Any]],
    existing_assets: list[dict[str, Any]],
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Return (assets_to_delete, source_items_to_upload)."""
    existing_by_name: dict[str, list[dict[str, Any]]] = {}
    for asset in existing_assets:
        existing_by_name.setdefault(str(asset["name"]), []).append(asset)

    to_delete: list[dict[str, Any]] = []
    to_upload: list[dict[str, Any]] = []

    for name in sorted(source_assets):
        expected = source_assets[name]
        matches = existing_by_name.get(name, [])
        valid_match = next((a for a in matches if asset_matches_expected(a, expected)), None)
        if valid_match is not None:
            for a in matches:
                if a.get("id") != valid_match.get("id"):
                    to_delete.append(a)
        else:
            to_delete.extend(matches)
            to_upload.append(expected)

    return to_delete, to_upload


def ensure_fixture_release(
    target_repo: str,
    fixture_tag: str,
    token: str,
    dry_run: bool = False,
) -> dict[str, Any]:
    tag_url = f"https://api.github.com/repos/{target_repo}/releases/tags/{urllib.parse.quote(fixture_tag)}"
    status, body = api_request(tag_url, token=token)
    if status == 200:
        rel = json.loads(body.decode("utf-8"))
        if not rel.get("prerelease"):
            raise RuntimeError(
                f"Existing release {target_repo}@{fixture_tag} is not marked prerelease; refusing to modify."
            )
        return rel
    if status != 404:
        raise RuntimeError(f"Unexpected HTTP {status} looking up {target_repo}@{fixture_tag}")
    if dry_run:
        return {"id": 0, "prerelease": True, "upload_url": ""}

    payload = json.dumps(
        {
            "tag_name": fixture_tag,
            "name": "CI Binary Fixtures (internal mirror)",
            "body": (
                "Internal CI mirror of immutable archives from e-kotov/osrm-binaries. "
                "Used by osrm.backend GitHub Actions workflows so routine CI runs "
                "do not inflate e-kotov/osrm-binaries download counts. "
                "Live SHA-256 verification still runs against e-kotov/osrm-binaries."
            ),
            "draft": False,
            "prerelease": True,
            "make_latest": "false",
        }
    ).encode("utf-8")
    create_url = f"https://api.github.com/repos/{target_repo}/releases"
    c_status, c_body = api_request(
        create_url,
        method="POST",
        token=token,
        data=payload,
        content_type="application/json",
    )
    if c_status not in (200, 201):
        raise RuntimeError(f"Failed to create {fixture_tag} release: HTTP {c_status} {c_body!r}")
    return json.loads(c_body.decode("utf-8"))


def delete_release_asset(target_repo: str, asset_id: int, token: str) -> None:
    url = f"https://api.github.com/repos/{target_repo}/releases/assets/{asset_id}"
    status, body = api_request(url, method="DELETE", token=token)
    if status not in (200, 204, 404):
        raise RuntimeError(f"Failed to delete asset {asset_id}: HTTP {status} {body!r}")


def verify_sha256(path: Path, expected_digest: str) -> None:
    norm = normalize_sha256_digest(expected_digest, path.name)
    expected_hex = norm.split(":", 1)[1]
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(1024 * 1024), b""):
            h.update(chunk)
    actual_hex = h.hexdigest().lower()
    if actual_hex != expected_hex:
        raise ValueError(
            f"SHA-256 mismatch for {path.name}: expected {expected_hex}, got {actual_hex}"
        )


def download_to_file(url: str, dest: Path, max_retries: int = 3) -> None:
    for attempt in range(1, max_retries + 1):
        req = urllib.request.Request(
            url,
            headers={"User-Agent": "osrm-backend-ci-fixture-sync"},
        )
        try:
            with urllib.request.urlopen(req, timeout=180) as resp, dest.open("wb") as out:
                for chunk in iter(lambda: resp.read(1024 * 1024), b""):
                    out.write(chunk)
            return
        except (
            urllib.error.HTTPError,
            urllib.error.URLError,
            TimeoutError,
            ConnectionError,
            http.client.HTTPException,
        ):
            if attempt == max_retries:
                raise
            time.sleep(2.0 * attempt)


def upload_and_verify_asset(
    target_repo: str,
    release_id: int,
    upload_url_template: str,
    asset_path: Path,
    expected: dict[str, Any],
    token: str,
    max_attempts: int = 3,
) -> None:
    """Upload an asset, reconciling with the remote asset list on ambiguous errors."""
    base_upload = upload_url_template.split("{", 1)[0]
    upload_url = f"{base_upload}?name={urllib.parse.quote(asset_path.name)}"
    data = asset_path.read_bytes()

    for attempt in range(1, max_attempts + 1):
        try:
            status, body = api_request(
                upload_url,
                method="POST",
                token=token,
                data=data,
                content_type="application/gzip",
                max_retries=1,
            )
            if status in (200, 201):
                try:
                    uploaded = json.loads(body.decode("utf-8"))
                except (UnicodeDecodeError, json.JSONDecodeError):
                    uploaded = None
                if isinstance(uploaded, dict) and asset_matches_expected(uploaded, expected):
                    return
                # Unreadable or incomplete 200/201 response (e.g., digest missing in upload
                # response): reconcile against the release asset list before deleting or failing.
            elif status != 422 and status not in (429, 500, 502, 503, 504):
                raise RuntimeError(f"Upload failed for {asset_path.name}: HTTP {status} {body!r}")
        except (
            urllib.error.HTTPError,
            urllib.error.URLError,
            TimeoutError,
            ConnectionError,
            http.client.HTTPException,
        ):
            pass

        # Ambiguous upload outcome (including unreadable/incomplete 200/201, 422, or 5xx):
        # re-list release assets before deleting or retrying.
        remote_assets = fetch_paginated_release_assets(target_repo, release_id, token)
        matching = [a for a in remote_assets if str(a.get("name")) == asset_path.name]
        valid_match = next((a for a in matching if asset_matches_expected(a, expected)), None)
        if valid_match is not None:
            for a in matching:
                if a.get("id") != valid_match.get("id") and a.get("id"):
                    delete_release_asset(target_repo, int(a["id"]), token)
            return
        for a in matching:
            if a.get("id"):
                delete_release_asset(target_repo, int(a["id"]), token)
        if attempt == max_attempts:
            raise RuntimeError(
                f"Failed to upload and verify {asset_path.name} after {max_attempts} attempts"
            )
        time.sleep(2.0 * attempt)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Sync missing binary archives to ci-fixtures.")
    parser.add_argument("--source-repo", default="e-kotov/osrm-binaries")
    parser.add_argument("--target-repo", default="e-kotov/osrm.backend")
    parser.add_argument("--fixture-tag", default="ci-fixtures")
    parser.add_argument("--dry-run", action="store_true")
    args = parser.parse_args(argv)

    token = os.environ.get("GITHUB_TOKEN") or os.environ.get("GH_TOKEN") or ""
    if not token and not args.dry_run:
        raise SystemExit("GITHUB_TOKEN is required to sync ci-fixtures.")

    source_releases = fetch_paginated_releases(args.source_repo, token or None)
    source_assets = collect_source_assets(source_releases)
    fixture_rel = ensure_fixture_release(
        args.target_repo, args.fixture_tag, token, dry_run=args.dry_run
    )
    release_id = int(fixture_rel.get("id", 0))
    existing_assets = (
        fetch_paginated_release_assets(args.target_repo, release_id, token or None)
        if release_id > 0
        else []
    )
    to_delete, to_upload = plan_sync_actions(source_assets, existing_assets)

    if not to_delete and not to_upload:
        print(
            f"ci-fixtures is up to date ({len(source_assets)} verified assets present; 0 downloads needed)."
        )
        return 0

    print(
        f"Sync plan for {args.target_repo}@{args.fixture_tag}: "
        f"{len(to_delete)} invalid/stale asset(s) to remove, {len(to_upload)} archive(s) to upload."
    )
    if args.dry_run:
        for asset in to_delete:
            print(f"  [dry-run delete] {asset.get('name')} (id={asset.get('id')}, state={asset.get('state')})")
        for item in to_upload:
            print(f"  [dry-run upload] {item['tag']}/{item['name']} ({item['size']:,} bytes)")
        return 0

    for asset in to_delete:
        if asset.get("id"):
            print(f"Deleting invalid/stale asset {asset.get('name')} (id={asset.get('id')}) ...")
            delete_release_asset(args.target_repo, int(asset["id"]), token)

    with tempfile.TemporaryDirectory() as tmp:
        tmp_dir = Path(tmp)
        for idx, item in enumerate(to_upload, 1):
            local_file = tmp_dir / item["name"]
            print(f"[{idx}/{len(to_upload)}] Syncing {item['name']} ...")
            download_to_file(item["url"], local_file)
            verify_sha256(local_file, item["digest"])
            upload_and_verify_asset(
                args.target_repo,
                release_id,
                fixture_rel["upload_url"],
                local_file,
                item,
                token,
            )
            local_file.unlink(missing_ok=True)

    print(f"Synced {len(to_upload)} verified archive(s) into {args.target_repo}@{args.fixture_tag}.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
