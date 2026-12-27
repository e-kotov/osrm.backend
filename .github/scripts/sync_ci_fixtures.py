#!/usr/bin/env python3
"""Sync immutable binary archives from e-kotov/osrm-binaries to a ci-fixtures prerelease.

Zero external dependencies (Python 3 stdlib only). Intended to run before live
tests in e-kotov/osrm.backend so repeated CI runs read from ci-fixtures instead
of inflating e-kotov/osrm-binaries release download counters.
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
            if exc.code == 404:
                return 404, exc.read()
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
            assets[name] = {
                "tag": tag,
                "name": name,
                "url": str(asset["browser_download_url"]),
                "size": int(asset.get("size", 0)),
                "digest": asset.get("digest"),
            }
    return assets


def ensure_fixture_release(
    target_repo: str,
    fixture_tag: str,
    token: str,
    dry_run: bool = False,
) -> dict[str, Any]:
    tag_url = f"https://api.github.com/repos/{target_repo}/releases/tags/{urllib.parse.quote(fixture_tag)}"
    status, body = api_request(tag_url, token=token)
    if status == 200:
        return json.loads(body.decode("utf-8"))
    if status != 404:
        raise RuntimeError(f"Unexpected HTTP {status} looking up {target_repo}@{fixture_tag}")
    if dry_run:
        return {"id": 0, "assets": [], "upload_url": ""}

    payload = json.dumps(
        {
            "tag_name": fixture_tag,
            "name": "CI Binary Fixtures (internal mirror)",
            "body": (
                "Internal CI mirror of immutable archives from e-kotov/osrm-binaries. "
                "Used by osrm.backend GitHub Actions workflows so repeated CI test runs "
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


def verify_sha256(path: Path, expected_digest: str | None) -> None:
    if not expected_digest:
        return
    if not expected_digest.startswith("sha256:"):
        raise ValueError(f"Unsupported digest format: {expected_digest}")
    expected_hex = expected_digest.split(":", 1)[1].lower()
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


def upload_release_asset(
    upload_url_template: str,
    asset_path: Path,
    token: str,
) -> None:
    base_upload = upload_url_template.split("{", 1)[0]
    upload_url = f"{base_upload}?name={urllib.parse.quote(asset_path.name)}"
    data = asset_path.read_bytes()
    status, body = api_request(
        upload_url,
        method="POST",
        token=token,
        data=data,
        content_type="application/gzip",
    )
    if status not in (200, 201):
        raise RuntimeError(f"Upload failed for {asset_path.name}: HTTP {status} {body!r}")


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
    existing_names = {str(a["name"]) for a in fixture_rel.get("assets", [])}
    missing = [source_assets[name] for name in sorted(source_assets) if name not in existing_names]

    if not missing:
        print(
            f"ci-fixtures is up to date ({len(existing_names)} assets present; 0 downloads needed)."
        )
        return 0

    print(
        f"Found {len(missing)} missing archive(s) to sync into "
        f"{args.target_repo}@{args.fixture_tag} (existing: {len(existing_names)})."
    )
    if args.dry_run:
        for item in missing:
            print(f"  [dry-run] {item['tag']}/{item['name']} ({item['size']:,} bytes)")
        return 0

    with tempfile.TemporaryDirectory() as tmp:
        tmp_dir = Path(tmp)
        for idx, item in enumerate(missing, 1):
            local_file = tmp_dir / item["name"]
            print(f"[{idx}/{len(missing)}] Syncing {item['name']} ...")
            download_to_file(item["url"], local_file)
            verify_sha256(local_file, item["digest"])
            upload_release_asset(fixture_rel["upload_url"], local_file, token)
            local_file.unlink(missing_ok=True)

    print(f"Synced {len(missing)} archive(s) into {args.target_repo}@{args.fixture_tag}.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
