#!/usr/bin/env python3
"""Unit tests for sync_ci_fixtures.py."""

from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
import sync_ci_fixtures as scf  # noqa: E402


GOOD_DIGEST = "sha256:" + "a" * 64
STALE_DIGEST = "sha256:" + "b" * 64


class TestSyncCiFixtures(unittest.TestCase):
    def test_collect_source_assets_requires_valid_digest(self) -> None:
        rels = [
            {
                "tag_name": "v26.11.0",
                "draft": False,
                "prerelease": False,
                "assets": [
                    {
                        "name": "osrm-v26.11.0-linux-x64-Release.tar.gz",
                        "browser_download_url": "https://example.com/a.tar.gz",
                        "size": 100,
                        "digest": None,
                    }
                ],
            }
        ]
        with self.assertRaises(ValueError):
            scf.collect_source_assets(rels)

    def test_plan_sync_actions_replaces_starter_and_stale_assets(self) -> None:
        source = {
            "a.tar.gz": {"tag": "v1", "name": "a.tar.gz", "url": "u", "size": 100, "digest": GOOD_DIGEST},
            "b.tar.gz": {"tag": "v1", "name": "b.tar.gz", "url": "u", "size": 200, "digest": GOOD_DIGEST},
            "c.tar.gz": {"tag": "v1", "name": "c.tar.gz", "url": "u", "size": 300, "digest": GOOD_DIGEST},
        }
        existing = [
            {"id": 1, "name": "a.tar.gz", "state": "uploaded", "size": 100, "digest": GOOD_DIGEST},
            {"id": 2, "name": "b.tar.gz", "state": "starter", "size": 0, "digest": None},
            {"id": 3, "name": "c.tar.gz", "state": "uploaded", "size": 300, "digest": STALE_DIGEST},
        ]
        to_delete, to_upload = scf.plan_sync_actions(source, existing)
        self.assertEqual([a["id"] for a in to_delete], [2, 3])
        self.assertEqual([a["name"] for a in to_upload], ["b.tar.gz", "c.tar.gz"])

    def test_upload_and_verify_recovers_from_502_starter_asset(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "osrm-v26.11.0-linux-x64-Release.tar.gz"
            payload = b"valid-bytes"
            p.write_bytes(payload)
            digest = "sha256:" + hashlib.sha256(payload).hexdigest()
            expected = {"name": p.name, "size": len(payload), "digest": digest}

            deleted_ids: list[int] = []
            attempts = {"n": 0}

            def fake_api(url, *, method="GET", **kwargs):
                if method == "POST":
                    attempts["n"] += 1
                    if attempts["n"] == 1:
                        return 502, b"bad gateway"
                    return 201, json.dumps(
                        {"id": 99, "name": p.name, "state": "uploaded", "size": len(payload), "digest": digest}
                    ).encode()
                raise AssertionError(f"Unexpected api_request: {method} {url}")

            with (
                mock.patch.object(scf, "api_request", side_effect=fake_api),
                mock.patch.object(
                    scf,
                    "fetch_paginated_release_assets",
                    return_value=[{"id": 77, "name": p.name, "state": "starter", "size": 0, "digest": None}],
                ),
                mock.patch.object(scf, "delete_release_asset", side_effect=lambda repo, aid, tok: deleted_ids.append(aid)),
                mock.patch.object(scf.time, "sleep"),
            ):
                scf.upload_and_verify_asset("r/t", 1, "https://uploads.github.com/r/t/1/assets{?name}", p, expected, "tok")

            self.assertEqual(attempts["n"], 2)
            self.assertEqual(deleted_ids, [77])

    def test_upload_and_verify_reconciles_unreadable_201_response(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "osrm-v26.11.0-linux-x64-Release.tar.gz"
            payload = b"valid-bytes-unreadable-201"
            p.write_bytes(payload)
            digest = "sha256:" + hashlib.sha256(payload).hexdigest()
            expected = {"name": p.name, "size": len(payload), "digest": digest}

            deleted_ids: list[int] = []
            attempts = {"n": 0}

            def fake_api(url, *, method="GET", **kwargs):
                if method == "POST":
                    attempts["n"] += 1
                    return 201, b"<html>truncated-gateway-body"
                raise AssertionError(f"Unexpected api_request: {method} {url}")

            with (
                mock.patch.object(scf, "api_request", side_effect=fake_api),
                mock.patch.object(
                    scf,
                    "fetch_paginated_release_assets",
                    return_value=[
                        {"id": 88, "name": p.name, "state": "uploaded", "size": len(payload), "digest": digest}
                    ],
                ),
                mock.patch.object(scf, "delete_release_asset", side_effect=lambda repo, aid, tok: deleted_ids.append(aid)),
                mock.patch.object(scf.time, "sleep"),
            ):
                scf.upload_and_verify_asset("r/t", 1, "https://uploads.github.com/r/t/1/assets{?name}", p, expected, "tok")

            self.assertEqual(attempts["n"], 1)
            self.assertEqual(deleted_ids, [])

    def test_upload_and_verify_reconciles_201_missing_digest(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "osrm-v26.11.0-linux-x64-Release.tar.gz"
            payload = b"valid-bytes-missing-digest-201"
            p.write_bytes(payload)
            digest = "sha256:" + hashlib.sha256(payload).hexdigest()
            expected = {"name": p.name, "size": len(payload), "digest": digest}

            deleted_ids: list[int] = []
            attempts = {"n": 0}

            def fake_api(url, *, method="GET", **kwargs):
                if method == "POST":
                    attempts["n"] += 1
                    return 201, json.dumps(
                        {"id": 91, "name": p.name, "state": "uploaded", "size": len(payload), "digest": None}
                    ).encode()
                raise AssertionError(f"Unexpected api_request: {method} {url}")

            with (
                mock.patch.object(scf, "api_request", side_effect=fake_api),
                mock.patch.object(
                    scf,
                    "fetch_paginated_release_assets",
                    return_value=[
                        {"id": 91, "name": p.name, "state": "uploaded", "size": len(payload), "digest": digest}
                    ],
                ),
                mock.patch.object(scf, "delete_release_asset", side_effect=lambda repo, aid, tok: deleted_ids.append(aid)),
                mock.patch.object(scf.time, "sleep"),
            ):
                scf.upload_and_verify_asset("r/t", 1, "https://uploads.github.com/r/t/1/assets{?name}", p, expected, "tok")

            self.assertEqual(attempts["n"], 1)
            self.assertEqual(deleted_ids, [])

    def test_upload_and_verify_reconciles_201_null_size(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "osrm-v26.11.0-linux-x64-Release.tar.gz"
            payload = b"valid-bytes-null-size-201"
            p.write_bytes(payload)
            digest = "sha256:" + hashlib.sha256(payload).hexdigest()
            expected = {"name": p.name, "size": len(payload), "digest": digest}

            deleted_ids: list[int] = []
            attempts = {"n": 0}

            def fake_api(url, *, method="GET", **kwargs):
                if method == "POST":
                    attempts["n"] += 1
                    return 201, json.dumps(
                        {"id": 92, "name": p.name, "state": "uploaded", "size": None, "digest": digest}
                    ).encode()
                raise AssertionError(f"Unexpected api_request: {method} {url}")

            with (
                mock.patch.object(scf, "api_request", side_effect=fake_api),
                mock.patch.object(
                    scf,
                    "fetch_paginated_release_assets",
                    return_value=[
                        {"id": 92, "name": p.name, "state": "uploaded", "size": len(payload), "digest": digest}
                    ],
                ),
                mock.patch.object(scf, "delete_release_asset", side_effect=lambda repo, aid, tok: deleted_ids.append(aid)),
                mock.patch.object(scf.time, "sleep"),
            ):
                scf.upload_and_verify_asset("r/t", 1, "https://uploads.github.com/r/t/1/assets{?name}", p, expected, "tok")

            self.assertEqual(attempts["n"], 1)
            self.assertEqual(deleted_ids, [])

    def test_verify_sha256_accepts_match_and_rejects_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            p = Path(tmp) / "test.tar.gz"
            payload = b"osrm-binary-fixture"
            p.write_bytes(payload)
            good = "sha256:" + hashlib.sha256(payload).hexdigest()
            scf.verify_sha256(p, good)
            with self.assertRaises(ValueError):
                scf.verify_sha256(p, "sha256:" + "0" * 64)


if __name__ == "__main__":
    unittest.main()
