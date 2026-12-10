"""Check a fresh checkout of both coupled workflows without study data or PBS."""
import hashlib
from pathlib import Path
import runpy
import sys
import unittest


MODEL = Path(__file__).resolve().parents[3]
PACKAGE = MODEL / "NflowModel/coupled"


class TestRuntimePackage(unittest.TestCase):
    def test_package_manifest(self):
        records = (PACKAGE / "package.sha256").read_text(encoding="ascii").splitlines()
        listed = set()
        for record in records:
            expected, path = record.split("  ", 1)
            self.assertNotIn(path, listed)
            listed.add(path)
            with self.subTest(path=path):
                self.assertEqual(hashlib.sha256((PACKAGE / path).read_bytes()).hexdigest(), expected)
        # Catch omissions as well as mismatched hashes; settings.env is editable.
        for path in PACKAGE.rglob("*"):
            rel = path.relative_to(PACKAGE)
            if (rel.as_posix() != "gmd_river_audit_land.R" and  # standalone read-only diagnostic, not run by PBS
                    "tests" not in rel.parts and "test" not in path.stem and
                    path.suffix.lower() in {".py", ".r", ".pbs", ".sh", ".csv"}):
                self.assertIn(rel.as_posix(), listed)

    def test_fixed_code_hashes(self):
        # These exact bytes are required by gmd_plots/{maps,bars}.R and matrix_river.R.
        current = MODEL / "NflowModel/R"
        archived = PACKAGE / "gmd_plots/archive/before/NflowModel/R"
        pins = {current / "input_data_config.R": "3698568bce4e41e0b33a7250243434ad",
                archived / "RawDataProcess.R": "729762118e30f889c8fa3f4fbb4706ce",
                MODEL / "VISIToRN/scenario/run_visitorn_scenarios.R": "40a9510760bdab0e8aea8c3c6e951c64"}
        for directory in (current, archived):
            pins[directory / "Visualization_Nmodel.r"] = "76eb09fd0a5cbee7d7ecbf3bac068b68"
            pins[directory / "Visualization_Nmodel_newstyle.r"] = "2ae6918f0abfce5b3ca973da81b91259"
        for path, expected in pins.items():
            with self.subTest(path=path):
                self.assertEqual(hashlib.md5(path.read_bytes()).hexdigest(), expected)

    def test_staged_programs_are_shipped(self):
        # Read stage.py's actual lists; intentionally do not require private datasets.
        sys.path.insert(0, str(PACKAGE))
        previous = sys.dont_write_bytecode
        try:
            sys.dont_write_bytecode = True
            stage = runpy.run_path(str(PACKAGE / "stage.py"))
        finally:
            sys.path.pop(0)
            sys.dont_write_bytecode = previous
        for suite in ("gmd", "matrix16"):
            programs = [p for p in stage["stage_specs"](suite) if p.suffix.lower() == ".r"]
            self.assertTrue(programs, suite)
            stage["require_sources"](MODEL, programs)
        self.assertTrue((PACKAGE / "settings.env").is_file())


if __name__ == "__main__":
    unittest.main()
