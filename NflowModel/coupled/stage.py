"""Create a private, auditable project layout. Never import old river/cache results."""
import argparse
import csv
import hashlib
import sys
from pathlib import Path

sys.dont_write_bytecode = True  # A standalone --check must not write to the program directory.
from gmd_river_stage import NCODE, RCODE, ROUTING, WATER


def paths(directory, names):
    return {Path(directory) / name for name in names}


NFLOW = (paths("NflowModel/R", ("RawDataProcess.R", "input_data_config.R", "manure_future_helpers.R",
                               "grid_emissions_csv.R") + NCODE) |
         paths("NflowModel/scenario", ("run_nflow_scenarios.R", "R/config.R", "R/scenario_registry.R",
                                      "R/scenario_extensions.R", "R/nue2010_fertilizer.R")))
GMD = (paths("NflowModel/R", ("Visualization_Nmodel.r", "Visualization_Nmodel_newstyle.r")) |
       paths("VISIToRN", RCODE))
MATRIX = (paths("NflowModel/scenario", ("run_nflow_plots.R", "plot_nflow_scenarios.R")) |
          paths("VISIToRN", ("Run_VISIToRN.r", "VISIToRN_func.R", "safe_save_rdata.R",
                            "scenario/run_visitorn_scenarios.R", "scenario/prepare_natural_inputs.R",
                            "scenario/R/visitorn_scenario_functions.R")))
RIVER_DATA = paths("VISIToRN/Data_pd", ROUTING)
GMD_WATER = paths("VISIToRN", WATER)
# Matrix natural land is generated from the Nflow grid, not the GMD river-grid copy.
MATRIX_WATER = GMD_WATER - paths("VISIToRN", ("data_prep.gdx",
                                     "visit_20260311_atmosclus_NMIP3_TEST_fNleach_agronly.nc"))
EDGAR = Path("VISIToRN/Data_pd/EDGAR_NH3_1970_2022.csv")
RENDER = (paths("NflowModel/R", ("input_data_config.R",)) |
          paths("NflowModel/data", ("data_prep.gdx", "global_17_IAMC_legacy.gdx", "ISO17.csv",
                                     "NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv")))


def stage_specs(suite):
    if suite == "gmd":
        return NFLOW | GMD
    if suite == "matrix16":
        return NFLOW | MATRIX | MATRIX_WATER | RIVER_DATA
    raise ValueError("Unknown suite: " + suite)


def require_sources(model, specs):
    missing = [str(model / p) for p in sorted(specs)
               if not (model / p).is_file() or not (model / p).stat().st_size]
    if missing:
        raise ValueError("Missing/empty required source(s):\n" + "\n".join(missing))


def check(model, suite):
    specs = stage_specs(suite)
    if suite == "gmd":
        # GMD river inputs are copied later by gmd_river_stage, once Nflow has completed.
        specs |= GMD_WATER | RIVER_DATA | RENDER | {EDGAR}
    require_sources(model, specs)
    print("{}: {} named code/static sources present (no copies or calculations)".format(suite, len(specs)))


def copy_input(src, dst, log):
    if not src.is_file() or not src.stat().st_size:
        raise ValueError("Missing/empty source: {}".format(src))
    dst.parent.mkdir(parents=True, exist_ok=True)
    before = src.stat()
    h = hashlib.sha256()
    with src.open("rb") as source, dst.open("xb") as target:
        for buf in iter(lambda: source.read(4*1024*1024), b""):
            h.update(buf)
            target.write(buf)
    st = src.stat()
    if (before.st_size, before.st_mtime_ns) != (st.st_size, st.st_mtime_ns) or dst.stat().st_size != st.st_size:
        raise IOError("Source changed while copying: {}".format(src))
    log.writerow([src, dst, st.st_size, h.hexdigest()])


def stage(model, work, suite):
    if not (work/"nflow_inputs.txt").is_file() or any((work/d).exists() or (work/d).is_symlink()
            for d in ("NflowModel", "VISIToRN", "render", "staged_inputs.csv")):
        raise ValueError("Only a freshly planned workspace is accepted")
    specs = stage_specs(suite)
    for rel in (work/"nflow_inputs.txt").read_text().splitlines():
        p = Path(rel)
        if not p.parts or p.anchor or ".." in p.parts or "\\" in rel or ":" in rel: raise ValueError(rel)
        specs.add(Path("NflowModel/data")/p)
    if suite == "gmd" and not RENDER.issubset(specs):
        raise ValueError("Planned inputs do not include all GMD render sources")
    check(model, suite)
    require_sources(model, specs)
    with (work/"staged_inputs.csv").open("x",newline="") as out:
        log=csv.writer(out); log.writerow(["source","private_copy","bytes","sha256"])
        for p in sorted(specs): copy_input(model/p, work/p, log)
        if suite=="gmd":
            # Separate working directory for the reviewed renderer, whose upstream
            # code writes fixed filenames. These are regular copies, not links.
            rp=work/"render"
            for rel in sorted(RENDER):
                copy_input(work/rel,rp/rel,log)
            copy_input(model/EDGAR,rp/EDGAR,log)
            (rp/"NflowModel/output").mkdir()
    for d in ("NflowModel/output","VISIToRN/output","VISIToRN/Data_pd"):
        (work/d).mkdir(parents=True,exist_ok=True)


if __name__=="__main__":
    ap=argparse.ArgumentParser()
    ap.add_argument("--check", action="store_true", help="check named sources without creating any files")
    ap.add_argument("root",type=Path); ap.add_argument("workspace",nargs="?",type=Path)
    ap.add_argument("suite",choices=("gmd","matrix16"))
    a=ap.parse_args()
    if a.check == (a.workspace is not None):
        ap.error("use --check ROOT SUITE or ROOT WORKSPACE SUITE")
    if a.check:
        check(a.root.resolve(), a.suite)
    else:
        stage(a.root.resolve(),a.workspace.resolve(),a.suite)
