#!/usr/bin/env python3
"""Unit tests for sync_ci_fixtures.py."""

from __future__ import annotations

import hashlib
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import sync_ci_fixtures as scf  # noqa: E402


class TestSyncCiFixtures(unittest.TestCase):
    def test_collect_source_assets_filters_drafts_prereleases_and_checksums(self) -> None:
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
                        "digest": "sha256:abc",
                    },
                    {
                        "name": "checksums.txt",
                        "browser_download_url": "https://example.com/checksums.txt",
                        "size": 10,
                    },
                ],
            },
            {
                "tag_name": "v26.12.0-rc.1",
                "draft": False,
                "prerelease": True,
                "assets": [
                    {
                        "name": "osrm-v26.12.0-rc.1-linux-x64-Release.tar.gz",
                        "browser_download_url": "https://example.com/rc.tar.gz",
                        "size": 100,
                    }
                ],
            },
        ]
        assets = scf.collect_source_assets(rels)
        self.assertEqual(list(assets.keys()), ["osrm-v26.11.0-linux-x64-Release.tar.gz"])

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
