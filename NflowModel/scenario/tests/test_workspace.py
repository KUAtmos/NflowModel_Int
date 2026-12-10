import contextlib
import importlib.util
import io
import itertools
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
spec = importlib.util.spec_from_file_location("prepare", ROOT / "prepare_workspace.py")
prepare = importlib.util.module_from_spec(spec)
spec.loader.exec_module(prepare)


class WorkspaceTests(unittest.TestCase):
    @unittest.skipUnless(shutil.which(os.environ.get("RSCRIPT", "Rscript")), "Rscript required")
    def test_coupled_workspaces_match_runtime_input_plan(self):
        def fixture(path):
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"not a scientific input")
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            data, river = base / "data", base / "river"
            for name in (*prepare.COMMON, "ISO17.csv", "global_17_IAMC_legacy.gdx", "global_17_IAMC.gdx",
                         "NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv", "Result2030.csv"):
                fixture(data / name)
            for name in (*prepare.RIVER, "River_Nitrogen_Load_Data.csv", "River_obs_analysis.txt",
                         "visit_20260311_atmosclus_NMIP3_TEST_fNleach_agronly.nc", "data_prep.gdx"):
                fixture(river / name)
            for name in (*prepare.STATIC, "regionSSP.map", "SSP_update.gdx", "EDGAR_NH3_1970_2022.csv",
                         "OUTleadis2030.rdat"):
                fixture(river / "Data_pd" / name)
            def agriculture(folder, scenario, bw, plural=False):
                for name in (("results_" if plural else "result_") + scenario + ".gdx",
                             "livdis_" + scenario + ".nc", "BW_map_" + bw + ".csv"):
                    fixture(folder / name)
            def dep(folder, prefix, years):
                for kind, year in itertools.product(("DRY", "WET"), years):
                    fixture(folder / ("0505N" + kind + "MON_" + prefix + str(year) + ".nc"))
            future = (2030, 2050, 2100)
            agriculture(data, "SSP2_BaU_NoCC", "BaU", True)
            agriculture(data, "SSP2_500C_CACN_NoCC", "500C", True)
            agriculture(data, "SSP2_BaU_NoCC_No", "BaU_No")
            dep(data, "Base", (2010, 2020) + future)
            dep(data, "500C", future)
            folder = data / "ap8_20261113"
            for cm, dfw, air in itertools.product(("BaU", "500C_2020NDC"), ("NoCC", "DEMFWR"), ("APCLE", "APMTFR")):
                scenario = "SSP2_" + cm + "_" + dfw + "_No_" + air
                fixture(folder / ("global_17_IAMC_" + air + ".gdx"))
                agriculture(folder, scenario, scenario)
                dep(folder, scenario, future)
            fixture(folder / "result_SSP2_unused.gdx")
            for suite in ("gmd", "matrix16"):
                with self.subTest(suite=suite):
                    target = base / suite
                    with self.assertRaisesRegex(ValueError, "requires --mode copy"):
                        prepare.prepare(target, data, river, "symlink", coupled=suite)
                    with contextlib.redirect_stdout(io.StringIO()):
                        prepare.prepare(target, data, river, plan_only=True, coupled=suite)
                        self.assertFalse(target.exists())
                        prepare.prepare(target, data, river, coupled=suite)
                        prepare.verify(target)
                    self.assertFalse(any((target / "NflowModel/output").iterdir()))
                    self.assertFalse((target / "NflowModel/data/Result2030.csv").exists())
                    self.assertFalse((target / "VISIToRN/Data_pd/OUTleadis2030.rdat").exists())
                    self.assertFalse((target / "NflowModel/data/ap8_20261113/result_SSP2_unused.gdx").exists())
                    self.assertEqual((target / "NflowModel/data/ap8_20261113").exists(), suite == "matrix16")
                    self.assertEqual((target / "VISIToRN/data_prep.gdx").exists(), suite == "gmd")
                    # Independent check: the shipped runner must select exactly those Nflow inputs.
                    work = target / "planned"
                    work.mkdir()
                    settings = Path("NflowModel/coupled/settings.env")
                    method = next(s[7:] for s in (target / settings).read_text(encoding="utf-8").splitlines()
                                  if s.startswith("METHOD="))
                    subprocess.run([os.environ.get("RSCRIPT", "Rscript"), "--vanilla", "NflowModel/coupled/plan.R",
                                    "prepare", ".", suite, "off" if method == "both" else method, "planned",
                                    str(settings)], check=True, cwd=target, stdout=subprocess.PIPE)
                    snapshot = json.loads((target / "INPUT_SNAPSHOT.json").read_text())["inputs"]
                    staged = {r["path"][len("NflowModel/data/"):] for r in snapshot
                              if r["path"].startswith("NflowModel/data/")}
                    self.assertSetEqual(staged, set((work / "nflow_inputs.txt").read_text().splitlines()))
            # Missing coverage must be rejected before creating a partial project.
            (river / "Data_pd/EDGAR_NH3_1970_2022.csv").unlink()
            with self.assertRaisesRegex(ValueError, "EDGAR"):
                prepare.prepare(base / "incomplete", data, river, coupled="gmd")
            self.assertFalse((base / "incomplete").exists())

    def test_isolation_and_hashes(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            nflow, river = base / "inputs/nflow", base / "inputs/river"
            for name in prepare.COMMON:
                p = nflow / name
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_bytes(b"fixture")
            for name in prepare.STATIC:
                p = river / "Data_pd" / name
                p.parent.mkdir(parents=True, exist_ok=True)
                p.write_bytes(b"fixture")
            for name in prepare.RIVER:
                (river / name).write_bytes(b"fixture")
            (nflow / "Result2030.csv").write_bytes(b"stale")
            (river / "Data_pd/OUTleadis2030.rdat").write_bytes(b"stale")
            (nflow / "global_17_IAMC.gdx").write_bytes(b"fixture")
            ap_dir = nflow / "ap8_20261113"
            ap_dir.mkdir()
            ap_names = ("global_17_IAMC_APCLE.gdx", "global_17_IAMC_APMTFR.gdx",
                        "result_SSP2_BaU_NoCC_No_APCLE.gdx", "livdis_SSP2_BaU_NoCC_No_APCLE.nc",
                        "BW_map_SSP2_BaU_NoCC_No_APCLE.csv",
                        "0505NDRYMON_SSP2_BaU_NoCC_No_APCLE2030.nc",
                        "0505NWETMON_SSP2_BaU_NoCC_No_APCLE2030.nc")
            for name in ap_names:
                (ap_dir / name).write_bytes(b"ap fixture")
            (ap_dir / "Result2030.csv").write_bytes(b"stale")
            target = base / "run"
            prepare.prepare(target, nflow, river, "copy", plan_only=True)
            self.assertFalse(target.exists())
            prepare.prepare(target, nflow, river, "copy")
            prepare.verify(target)
            self.assertFalse((target / "NflowModel/data/Result2030.csv").exists())
            self.assertFalse((target / "VISIToRN/Data_pd/OUTleadis2030.rdat").exists())
            self.assertTrue((target / "NflowModel/scenario/eight_cases.env").exists())
            self.assertTrue((target / "NflowModel/scenario/scenario_config_ap8_20261113.env").exists())
            self.assertEqual({p.name for p in target.iterdir() if p.is_dir()}, {"NflowModel", "VISIToRN"})
            self.assertTrue((target / "NflowModel/scenario/run_stage.sh").is_file())
            subprocess.run([sys.executable, "-B", "NflowModel/scenario/prepare_workspace.py",
                            "--target", ".", "--verify"], cwd=target, check=True, stdout=subprocess.PIPE)
            for name in ap_names:
                self.assertEqual((target / "NflowModel/data/ap8_20261113" / name).read_bytes(), b"ap fixture")
                self.assertFalse((target / "NflowModel/data" / name).exists())
            self.assertFalse((target / "NflowModel/data/ap8_20261113/Result2030.csv").exists())
            with self.assertRaises(FileExistsError):
                prepare.prepare(target, nflow, river, "copy")
            with self.assertRaises(ValueError):
                prepare.prepare(nflow / "nested", nflow, river, "copy")
            (target / "NflowModel/data/ap8_20261113/global_17_IAMC_APCLE.gdx").write_bytes(b"changed")
            with self.assertRaises(RuntimeError):
                prepare.verify(target)


if __name__ == "__main__":
    unittest.main()
