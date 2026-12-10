"""Create an isolated run workspace without modifying any source inputs.

Python is used only for file staging/provenance, not scientific calculations.
Legacy staging defaults to symlinks and requires immutable input files. Coupled
staging uses independent copies and resolves inputs with the model's R registry.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import runpy
import shutil
import subprocess
import sys

HELPERS = Path(__file__).resolve().parent
PACKAGE = HELPERS.parents[1]  # <model root>/NflowModel/scenario/prepare_workspace.py
COMMON = (
    "FUBC_1_to_9_data.csv", "region_iso_17.map", "data_prep.gdx",
    "FAOSTAT_data_en_10-10-2024.csv", "UNSD_Methodology.csv",
    "IFADATA_Plant_Nutrition_query.csv", "resampled_df.rdat",
    "0505PRECTOT_test.nc4", "FAOSTAT_feed.csv",
    "FAOSTAT_livstock2010.csv", "WAFCT_2019.csv",
)
PATTERNS = (
    "global_17_IAMC*.gdx", "result_SSP2_*.gdx", "results_SSP2_*.gdx",
    "livdis_SSP2_*.nc", "BW_map_*.csv",
    "0505NDRYMON_*.nc", "0505NWETMON_*.nc",
)
INPUT_FAMILIES = ("ap8_20261113",)
STATIC = (
    "LandMask_Loop.rdat", "DistMat.rdat", "VISITro_nat_ag.rdat",
    "RivArea.rdat", "HumanN_future.rdat", "dat_tas.rdat", "dat_dir.rdat",
)
RIVER = ("rivnum05.asc", "rivnum05.txt", "trip_0.5x0.5.nc",
         "visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc")

# Copy named programs and configuration, never a whole working directory:
# a live checkout may also contain user data, R session state or job results.
STAGE_PROGRAMS = {
    "NflowModel/R": ("RawDataProcess.R", "input_data_config.R", "manure_future_helpers.R",
                     "grid_emissions_csv.R"),
    "NflowModel/scenario": ("run_nflow_scenarios.R", "run_nflow_plots.R", "plot_nflow_scenarios.R",
                            "export_grid_emissions.R", "prepare_workspace.py", "run_stage.sh",
                            "job_example.pbs", "eight_cases.env", "scenario_config.env",
                            "scenario_config_ap8_20261113.env"),
    "NflowModel/scenario/R": ("config.R", "scenario_registry.R", "scenario_extensions.R",
                              "nue2010_fertilizer.R"),
    "NflowModel/scenario/data": ("nue_targets.csv",),
    "VISIToRN": ("VISIToRN_func.R", "safe_save_rdata.R"),
    "VISIToRN/scenario": ("run_visitorn_scenarios.R", "prepare_natural_inputs.R"),
    "VISIToRN/scenario/R": ("visitorn_scenario_functions.R",),
}


def sha256(path):
    h = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(4 * 1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def input_plan(nflow, visitorn):
    required = [(nflow / name, Path("NflowModel/data") / name) for name in COMMON]
    required += [(visitorn / "Data_pd" / name, Path("VISIToRN/Data_pd") / name)
                 for name in STATIC]
    required += [(visitorn / name, Path("VISIToRN") / name) for name in RIVER]
    missing = [str(src) for src, _ in required if not src.is_file()]
    if missing:
        raise ValueError("Required inputs are missing:\n" + "\n".join(missing))
    optional = {(p, Path("NflowModel/data") / p.name)
                for pattern in PATTERNS for p in nflow.glob(pattern) if p.is_file()}
    # Stage only allowlisted inputs inside registered, versioned families.
    # Never flatten AP files into legacy names or import generated results.
    optional |= {(p, Path("NflowModel/data") / family / p.name)
                 for family in INPUT_FAMILIES for pattern in PATTERNS
                 for p in (nflow / family).glob(pattern) if p.is_file()}
    return sorted(set(required) | optional, key=lambda item: str(item[1]))


def coupled_plan(nflow, visitorn, suite):
    """Named code/static sets come directly from the released coupled runner."""
    if suite not in ("gmd", "matrix16"):
        raise ValueError("Unknown coupled suite: " + suite)
    root = Path("NflowModel/coupled")
    package = PACKAGE / root
    manifest = Path("package.sha256")
    package_files = {manifest, Path("settings.env"), Path("README_ja.md")}
    for line in (package / manifest).read_text(encoding="ascii").splitlines():
        digest, name = line.split("  ", 1)
        path = Path(name)
        if path.anchor or ".." in path.parts or sha256(package / path) != digest:
            raise ValueError("Invalid coupled package checksum or path: " + name)
        package_files.add(path)
    sys.path.insert(0, str(package))
    no_bytecode = sys.dont_write_bytecode
    try:
        sys.dont_write_bytecode = True
        stage = runpy.run_path(str(package / "stage.py"))
    finally:
        sys.dont_write_bytecode = no_bytecode
        sys.path.pop(0)
    gmd = suite == "gmd"
    code = {root / f for f in package_files} | stage["NFLOW"] | stage["GMD" if gmd else "MATRIX"]
    river = stage["RIVER_DATA"] | stage["GMD_WATER" if gmd else "MATRIX_WATER"]
    if gmd:
        river.add(stage["EDGAR"])
    helper = (HELPERS / "list_coupled_inputs.R").relative_to(PACKAGE).as_posix()
    cmd = [os.environ.get("RSCRIPT", "Rscript"), "--vanilla", helper, suite]
    try:
        result = subprocess.run(cmd, cwd=PACKAGE, env=dict(os.environ, NFLOW_STAGE_DATA=str(nflow)),
                                stdout=subprocess.PIPE, check=True)
    except FileNotFoundError as exc:
        raise ValueError("--coupled requires Rscript on PATH (or set RSCRIPT to its path)") from exc
    except subprocess.CalledProcessError as exc:
        raise ValueError("Could not resolve the " + suite + " inputs (see the R error above).") from exc
    # The R registry returns ASCII filenames relative to nflow, not user-provided code.
    raw = set(map(Path, result.stdout.decode("ascii").splitlines()))
    raw.update(map(Path, COMMON + ("ISO17.csv",)))
    if gmd:
        raw.add(Path("NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv"))
    if any(not p.parts or p.anchor or ".." in p.parts for p in raw):
        raise ValueError("Expected relative Nflow input paths")
    plan = [(nflow / p, Path("NflowModel/data") / p) for p in raw]
    plan += [(visitorn / p.relative_to("VISIToRN"), p) for p in river]
    required = [s for s, _ in plan] + [PACKAGE / p for p in code]
    missing = [str(p) for p in sorted(required) if not p.is_file() or not p.stat().st_size]
    if missing:
        raise ValueError("Required files are missing or empty:\n" + "\n".join(missing))
    return sorted(plan, key=lambda pair: str(pair[1])), sorted(code)


def prepare(target, nflow, visitorn, mode=None, plan_only=False, coupled=None):
    target, nflow, visitorn = [p.resolve() for p in (target, nflow, visitorn)]
    # Neither nested output nor a broad ancestor can be a safe new workspace.
    for source in (PACKAGE, nflow, visitorn):
        if source == target or source in target.parents or target in source.parents:
            raise ValueError("Workspace must be separate from the package and input sources.")
    if target.exists():
        raise FileExistsError("Workspace already exists; use a new path: " + str(target))
    mode = mode or ("copy" if coupled else "symlink")
    if coupled:
        if mode != "copy":
            raise ValueError("Coupled staging requires --mode copy: its inputs must resolve inside the project.")
        plan, code = coupled_plan(nflow, visitorn, coupled)
    else:
        plan = input_plan(nflow, visitorn)
    if plan_only:
        print(json.dumps([{"source": str(s), "destination": str(d)} for s, d in plan],
                         indent=2))
        return
    target.mkdir(parents=True, exist_ok=False)
    if coupled:
        for relative in code:
            dest = target / relative
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(PACKAGE / relative, dest)
        settings = target / "NflowModel/coupled/settings.env"
        data, count = re.subn(rb"(?m)^SUITE=[a-z0-9]+(?=\r?$)",
                              b"SUITE=" + coupled.encode("ascii"), settings.read_bytes())
        if count != 1:
            raise ValueError("Expected one SUITE assignment in settings.env")
        settings.write_bytes(data)
        (target / "NflowModel/output").mkdir()
    else:
        for directory, names in STAGE_PROGRAMS.items():
            (target / directory).mkdir(parents=True, exist_ok=True)
            for name in names:
                relative = Path(directory) / name
                shutil.copy2(PACKAGE / relative, target / relative)
    records = []
    for src, relative in plan:
        dst = target / relative
        dst.parent.mkdir(parents=True, exist_ok=True)
        before = sha256(src)
        if mode == "symlink":
            dst.symlink_to(src)
        else:
            shutil.copy2(src, dst)
        if sha256(dst) != before:
            raise RuntimeError("Input changed while staging: " + str(src))
        records.append({"path": relative.as_posix(), "source": str(src),
                        "size_bytes": dst.stat().st_size, "sha256": before})
    manifest = {"mode": mode, "inputs": records,
                "note": "Files selected by name, not a scientific compatibility approval."}
    (target / "INPUT_SNAPSHOT.json").write_text(json.dumps(manifest, indent=2) + "\n",
                                                encoding="utf-8")
    print("Prepared " + str(target))
    if coupled:
        print("Next: review NflowModel/coupled/settings.env and run bash NflowModel/coupled/run_coupled.sh check.")
    else:
        print("Next: run the R --list and --dry-run checks; verify input provenance before computing.")


def verify(target):
    manifest = json.loads((target / "INPUT_SNAPSHOT.json").read_text(encoding="utf-8"))
    for record in manifest["inputs"]:
        path = target / record["path"]
        if not path.is_file() or sha256(path) != record["sha256"]:
            raise RuntimeError("Missing or changed input: " + str(path))
    print("Verified " + str(len(manifest["inputs"])) + " input hashes.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--target", type=Path, required=True)
    parser.add_argument("--nflow-data", type=Path)
    parser.add_argument("--visitorn-source", type=Path)
    parser.add_argument("--mode", choices=("symlink", "copy"),
                        help="Default: symlink for legacy staging, copy (required) with --coupled.")
    parser.add_argument("--coupled", choices=("gmd", "matrix16"),
                        help="Stage only the selected coupled suite, including river inputs and renderer sources.")
    parser.add_argument("--plan", action="store_true")
    parser.add_argument("--verify", action="store_true")
    args = parser.parse_args()
    if args.verify:
        verify(args.target.resolve())
    else:
        if args.nflow_data is None or args.visitorn_source is None:
            parser.error("--nflow-data and --visitorn-source are required for staging")
        prepare(args.target, args.nflow_data, args.visitorn_source, args.mode, args.plan, args.coupled)


if __name__ == "__main__":
    main()
