"""Run synthetic regression tests; no scientific input files or cluster jobs."""
import os
from pathlib import Path
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[3]
PYTHON_TESTS = (
    "NflowModel/scenario/tests/test_workspace.py",
    "NflowModel/coupled/test_driver.py",
    "NflowModel/coupled/gmd_river_test.py",
    "NflowModel/scenario/tests/test_nue_comparison.py",
    "NflowModel/scenario/tests/test_runtime_package.py",
)
R_TESTS = (
    "NflowModel/R/test_gmd_launcher.R",
    "NflowModel/R/test_manure_future_helpers.R",
    "NflowModel/scenario/tests/test_scenario_extensions.R",
    "NflowModel/scenario/tests/test_reprocess_signed_leaching.R",
    "NflowModel/scenario/tests/test_ap8_inputs.R",
    "NflowModel/scenario/tests/test_case_selection.R",
    "NflowModel/scenario/tests/test_output_protection.R",
    "NflowModel/scenario/tests/test_gas_context.R",
    "NflowModel/scenario/tests/test_grid_emissions_csv.R",
    "NflowModel/scenario/tests/test_gmd_nue2010_signed_reference.R",
    "NflowModel/scenario/tests/test_gmd_raw_passthrough.R",
    "NflowModel/scenario/tests/test_nue2010_config.R",
    "NflowModel/scenario/tests/test_nue2010_fertilizer.R",
    "NflowModel/scenario/tests/test_nue2010_raw_hook.R",
    "NflowModel/scenario/tests/test_plot_nflow_scenarios.R",
    "VISIToRN/scenario/tests/test_visitorn_scenario_pipeline.R",
    "NflowModel/coupled/gmd_river_test.R",
    "NflowModel/coupled/matrix_river_test.R",
    "NflowModel/scenario/tests/test_nue_flow_tables.R",
    "NflowModel/scenario/tests/test_reference_map.R",
)
# These fixtures explicitly take the location of their production code.
# These paths are relative to the test's own directory, not the shell's cwd.
R_ARGS = {
    "matrix_river_test.R": ("../..",),
    "test_nue_flow_tables.R": ("../../coupled/nue_flow_tables.R",),
    "test_reference_map.R": ("../../coupled/nue_reference_map.R",),
}


def run(relative, command, args=()):
    path = ROOT / relative
    print("Testing " + relative, flush=True)
    subprocess.run([*command, path.name, *args], cwd=path.parent, check=True)


if __name__ == "__main__":
    rscript = os.environ.get("RSCRIPT") or shutil.which("Rscript")
    if not rscript:
        sys.exit("Rscript not found; set RSCRIPT to its executable path.")
    for relative in PYTHON_TESTS:
        run(relative, (sys.executable, "-B"))
    for relative in R_TESTS:
        run(relative, (rscript, "--vanilla"), R_ARGS.get(Path(relative).name, ()))
    print("All synthetic regression tests passed.")
