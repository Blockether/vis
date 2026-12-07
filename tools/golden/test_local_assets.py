"""Check that test model packs stay separate from the gateway state."""
from pathlib import Path
import unittest
from unittest.mock import patch

import local_assets
from harness import isolated_home


class AssetsTest(unittest.TestCase):
    def test_partial_stage_is_not_ready(self):
        manifest = [{"id": "fixture", "install-dir": "demo", "requires": ["model.onnx"]}]
        with (isolated_home() as (home, _, _),
              patch.object(local_assets, "SPEECH_PACKS", {"test": ("fixture",)}),
              patch.object(local_assets, "manifest", return_value=manifest)):
            cache, state = home / "cache", home / "state"
            source = cache / "models/demo"
            source.mkdir(parents=True)
            self.assertIsNone(local_assets.staged_links("test", cache))
            (source / "model.onnx").write_text("Stage marker for the test")
            links = local_assets.staged_links("test", cache)
            self.assertEqual(links, [(source, Path("models/demo"))])
            local_assets.link_models(state, links)
            path = state / "models/demo"
            self.assertTrue(path.is_symlink())
            self.assertEqual(path.resolve(), source)
            (path.parent / "jobs").mkdir()
            self.assertFalse((source.parent / "jobs").exists())


if __name__ == "__main__":
    unittest.main()
