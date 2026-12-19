"""Offline tests for Pages builds during a Chess checkpoint replacement."""
import json
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from public_overlay import CheckpointChanged, POOLS, apply_hosted, stage


class OverlayTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        root = Path(temp.name)
        self.data = root / "site"
        self.bundle = root / "seed.enc"
        self.export = root / "export"
        self.output = root / "output"
        self.summary = root / "summary"
        env = patch.dict(os.environ, GITHUB_EVENT_NAME="push",
                         GITHUB_OUTPUT=str(self.output), GITHUB_STEP_SUMMARY=str(self.summary))
        env.start()
        self.addCleanup(env.stop)
        for pool in POOLS:
            exported = root/"run/Chess/data"/pool
            for folder, day in ((self.data/pool, "2026-11-30"),
                                (exported, "2026-12-18")):
                folder.mkdir(parents=True)
                (folder/"meta.json").write_text(json.dumps({"updated_to":day}))
            (exported/"players.json").write_text('[{"id":"one"}]')
            for kind in ("games", "history"):
                (exported/kind).mkdir()
                (exported/kind/"one.json").write_text("[]")
        self.bundle.write_bytes(b"previous")
        stage(root/"seed", root/"run", self.export, self.bundle)

    def test_new_seed_defers_push_without_writing_site(self):
        self.bundle.write_bytes(b"replacement")
        apply_hosted(self.export, self.data, self.bundle)
        self.assertEqual(self.output.read_text().strip(), "deferred=true")
        self.assertIn("Validate compact Chess update", self.summary.read_text())
        self.assertEqual(len(list(self.data.rglob("*.json"))), len(POOLS))
        for pool in POOLS:
            self.assertIn("2026-11-30", (self.data/pool/"meta.json").read_text())

    def test_mismatch_still_fails_non_push(self):
        self.bundle.write_bytes(b"replacement")
        for event in ("workflow_dispatch", "workflow_run"):
            with patch.dict(os.environ, GITHUB_EVENT_NAME=event):
                with self.assertRaises(CheckpointChanged):
                    apply_hosted(self.export, self.data, self.bundle)
        self.assertFalse(self.output.exists())

    def test_matching_export_applies(self):
        apply_hosted(self.export, self.data, self.bundle)
        self.assertFalse(self.output.exists())
        for pool in POOLS:
            self.assertIn("2026-12-18", (self.data/pool/"meta.json").read_text())
            self.assertTrue((self.data/pool/"history/one.json").exists())

    def test_file_corruption_is_not_deferred(self):
        (self.export/"rapid/players.json").write_text("[]")
        with self.assertRaisesRegex(ValueError, "Invalid public Chess overlay"):
            apply_hosted(self.export, self.data, self.bundle)
        self.assertFalse(self.output.exists())

    def test_invalid_fingerprint_is_not_deferred(self):
        (self.export/"manifest.json").write_text('{"seed":"invalid"}')
        with self.assertRaisesRegex(ValueError, "Invalid Chess checkpoint"):
            apply_hosted(self.export, self.data, self.bundle)
        self.assertFalse(self.output.exists())


if __name__ == "__main__":
    unittest.main()
