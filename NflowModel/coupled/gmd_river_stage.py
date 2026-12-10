"""Prepare the GMD VISIToRN inputs for exactly one completed Nflow method."""
import csv
import hashlib
import os
from pathlib import Path
import shutil
import sys

GMD = (("gmd_baseline", "BaU", "SSP2_BaU_NoCC", (2010, 2030, 2050, 2100)),
       ("gmd_500c", "500C", "SSP2_500C_CACN_NoCC", (2030, 2050, 2100)))
ROUTING = ("DistMat.rdat", "HumanN_future.rdat", "LandMask_Loop.rdat",
           "RivArea.rdat", "VISITro_nat_ag.rdat", "dat_dir.rdat", "dat_tas.rdat",
           "regionSSP.map", "SSP_update.gdx")
WATER = ("data_prep.gdx", "rivnum05.asc", "rivnum05.txt", "trip_0.5x0.5.nc",
         "River_Nitrogen_Load_Data.csv", "River_obs_analysis.txt",
         "visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc",
         "visit_20260311_atmosclus_NMIP3_TEST_fNleach_agronly.nc")
RCODE = ("Run_VISIToRN.r", "Demo_VISIToRN.R", "VISIToRN_func.R",
         "safe_save_rdata.R", "validate_leaching_arrays.R")
NCODE = ("VISIToRN_input.r", "Deco2.R")


def require(ok, msg):
    if not ok:
        raise ValueError(str(msg))


def md5(file):
    h = hashlib.md5()
    with file.open("rb") as stream:
        for chunk in iter(lambda: stream.read(4 * 1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def rows(path):
    with path.open(encoding="utf-8-sig", newline="") as src:
        return list(csv.DictReader(src))


def one(path):
    table = rows(path)
    require(len(table) == 1, path)
    return table[0]


def check_case(path, case, raw, years, mode):
    m, c = one(path / "manifest.csv"), one(path / "completion.csv")
    require(m["scenario_name"] == c["scenario_name"] == case and
            m["raw_scenario"] == raw and m["scenario_gmd_inputs"] == "TRUE" and
            m["scenario_500c"] == ("TRUE" if case == "gmd_500c" else "FALSE") and
            all(m[k] == "FALSE" for k in ("scenario_demfwr", "scenario_nue",
                                          "scenario_air_pollution")) and
            m["use_nue2010_fertilizer"] == ("TRUE" if mode == "on" else "FALSE")
            and c["status"] == "completed" and m["years"] == c["years"],
            "Incompatible cache manifest or completion: " + str(path))
    present = [int(y) for y in m["years"].split(",")]
    require(set(present) == set(years) or
            (case == "gmd_baseline" and set(present) == set(years) | {2020}),
            "Missing/extra scenario years in " + str(path))
    inv = [r for r in rows(path / "input_manifest.csv") if r["purpose"] == "scenario"]
    require(inv and all(r["scenario"] == raw for r in inv), "wrong input lineage: " + raw)
    def item(k):
        matches = [r for r in inv if r["input"] == k]
        require(len(matches) == 1, "ambiguous or missing input " + k)
        return matches[0]
    land, hub = item("aim_plum"), item("aimhub")
    require(Path(land["path"]).name == "results_" + raw + ".gdx" and
            Path(hub["path"]).name == "global_17_IAMC_legacy.gdx",
            "Not the GMD non-_No inputs: " + raw)
    return land


def stage(model, work, cases, mode):
    model, work, cases = [Path(p).resolve(strict=True) for p in (model, work, cases)]
    require(mode in {"on", "off"} and work != model, "expected private work and on/off")
    rv, data, out = work / "VISIToRN", work / "VISIToRN/Data_pd", work / "VISIToRN/output"
    for d in (rv, data, out):
        require(d.is_dir() and d.resolve() == d and d != (model / "VISIToRN").resolve()
                and (model / "VISIToRN").resolve() not in d.parents,
                "unsafe private directory " + str(d))
    require(not any(out.iterdir()), "river output must be empty: " + str(out))
    require(all(p.name in set(ROUTING) | {"data_prep.gdx"} for p in data.iterdir()),
            "unapproved/old files found in private Data_pd")
    require(not any(rv.glob("obs_compare_metrics*.rdat")), "old observation metrics")
    receipt = []
    def snapshot(src, dst, role, expected=None):
        src = Path(src).resolve(strict=True)
        require(src.is_file() and src.stat().st_size, src)
        code = md5(src)
        require(expected is None or code == expected, "upstream MD5 mismatch: " + str(src))
        if dst:
            require(work in dst.parents and dst.parent.resolve() == dst.parent and
                    not dst.is_symlink(), "unsafe destination " + str(dst))
            if not dst.exists():
                with src.open("rb") as inp, dst.open("xb") as dest:
                    shutil.copyfileobj(inp, dest, length=4 * 1024 * 1024)
            require(not os.path.samefile(str(src), str(dst)) and md5(dst) == code,
                    "not a verified private copy: " + str(dst))
        receipt.append(dict(role=role, source=str(src), staged=str(dst or ""),
                            bytes=src.stat().st_size, md5=code, mode=mode))
        return code
    for name in RCODE:
        snapshot(model / "VISIToRN" / name, rv / name, "code")
    for name in NCODE:
        rel = Path("NflowModel/R") / name
        snapshot(model / rel, work / rel, "code")
    for name in WATER:
        snapshot(model / "VISIToRN" / name, rv / name, "river_input")
    for name in ROUTING:
        snapshot(model / "VISIToRN/Data_pd" / name, data / name, "river_input")
    # Deco2 uses a fallback name when run on its own. Check that the
    # agricultural grid and the river grid are the identical binary input.
    snapshot(work / "NflowModel/data/data_prep.gdx", data / "data_prep.gdx",
             "grid", md5(rv / "data_prep.gdx"))
    for case, tag, raw, years in GMD:
        p = cases / case
        land = check_case(p, case, raw, years, mode)
        name = "results_" + raw + ".gdx"
        # Path comes from this run (can be an absolute private snapshot).
        # On Windows, accept the explicit Y: mount of the same HPC path.
        src = Path(land["path"])
        if os.name == "nt" and land["path"].startswith("/"):
            src = Path("Y:" + land["path"])
        snapshot(src, rv / name, "land_" + tag, land["md5"])
        for receipt_name in ("completion.csv", "manifest.csv", "input_manifest.csv"):
            snapshot(p / receipt_name, None, "receipt_" + tag)
        for year in years:
            suffix = str(year) + ("mit" if tag == "500C" else "")
            snapshot(p / ("nflow_%d.rdat" % year), None, "nflow_" + suffix)
            snapshot(p / ("OUTleadis%d.rdat" % year), data / ("OUTleadis" + suffix + ".rdat"),
                     "leaching_" + suffix)
    with (out / "gmd_river_inputs.csv").open("x", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=["role", "source", "staged", "bytes", "md5", "mode"])
        writer.writeheader()
        writer.writerows(receipt)


if __name__ == "__main__":
    if len(sys.argv) != 5:
        sys.exit("usage: gmd_river_stage.py MODEL_ROOT PRIVATE_WORK CASE_ROOT on|off")
    stage(*sys.argv[1:])
