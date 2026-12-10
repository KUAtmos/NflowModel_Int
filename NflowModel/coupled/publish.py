"""Publish verified coupled results. CLI: WORKSPACE DEST_MODE MODEL_ROOT SUITE MODE.

No recursive source copying. The inventories below mirror the R writers, not
the contents of the temporary tree. Runtime arrays, observation inputs, staged
programs and logs must never become results merely by sharing a result folder.
"""
import argparse
import csv
import ctypes
import errno
import hashlib
import os
from pathlib import Path
import platform
import re
import shutil
import signal
import sys
import tempfile

NOUT = Path("NflowModel/output")
NFIG = Path("NflowModel/figures")
VOUT = Path("VISIToRN/output")
MF = VOUT / "matrix_figures"
AUDIT = VOUT / "matrix_route_audit"
EXTRA = NOUT / "extra2020"
MAPS = ("C_fw_ratio_6class_", "QoutNint_geos_Nbud_", "Q_out_log_map_")
YEARS = (2030, 2050, 2100)
FLAGS = ("500c", "demfwr", "nue", "air_pollution")
MATRIX = tuple("_".join(f for i, f in enumerate(FLAGS) if b & (1 << i)) or "baseline"
               for b in range(16))
GMD = ("gmd_baseline", "gmd_500c")


def check(value, message):
    if not value:
        raise ValueError(str(message))


def table(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        reader = csv.DictReader(f)
        return reader.fieldnames, list(reader)


def put_table(path, fields, rows):
    with path.open("x", encoding="utf-8", newline="") as f:
        writer = csv.DictWriter(f, fields, lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def digest(path, kind):
    h = hashlib.new(kind)
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(4 * 1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def copy_checked(src, local, private_paths):
    """Stream once from possibly node-local storage and verify by reopening the durable copy."""
    source_hash = hashlib.sha256()
    scan = src.suffix in (".csv", ".ok")
    overlap = max(len(x) for x in private_paths) - 1
    tail = b""
    with src.open("rb") as input_file, local.open("xb") as output_file:
        for chunk in iter(lambda: input_file.read(4 * 1024 * 1024), b""):
            if scan:
                combined = tail + chunk
                check(not any(p in combined for p in private_paths),
                      "Private reference in non-metadata product: " + str(src))
                tail = combined[-overlap:]
            source_hash.update(chunk)
            output_file.write(chunk)
    check(src.stat().st_size == local.stat().st_size and source_hash.hexdigest() == digest(local, "sha256"), local)


def years(case):
    return ((2010,) if case in ("baseline", "gmd_baseline") else ()) + YEARS


class Inventory:
    def __init__(self, work, suite, mode):
        self.work, self.suite, self.mode = work, suite, mode
        self.family = Path("nue2010fert") if mode == "ON" else Path()
        self.items = {}   # private relative path -> (public relative path, treatment)

    def add(self, src, how="copy", dst=None):
        src, dst = Path(src), Path(dst or src)
        check(not any(p.is_absolute() or ".." in p.parts for p in (src, dst)), src)
        check(src not in self.items, "Duplicate output: " + str(src))
        self.items[src] = (dst, how)

    def case(self, folder, yrset, extra=False):
        def add(name, how="copy"):
            src = folder / name
            self.add(src, how, EXTRA / src.relative_to("extra2020") if extra else src)
        for name in ("manifest.csv", "input_manifest.csv", "scenario.env"):
            add(name, "paths")
        for name in ("summary.csv", "grid_emissions_columns.csv", "completion.csv"):
            add(name)
        for y in yrset:
            for name in ("nflow_{}.rdat", "OUTleadis{}.rdat", "grid_audit_{}.csv",
                         "grid_emissions_{}.csv", "grid_emissions_negative_{}.csv",
                         "grid_emissions_totals_{}.csv"):
                add(name.format(y))
            if self.mode == "ON":
                add("fertilizer_estimate_{}.csv".format(y))
            for key in ("livestock_body_weight_audit", "manure_allocation_audit"):
                name = "{}_{}.csv".format(key, y)
                if (self.work / folder / name).exists():  # conditional in save_case_outputs
                    add(name)

    def build(self):
        self.add("scenario.env", "paths")
        self.add("nue_targets.csv")
        base = NOUT / self.family / "scenarios"
        self.add(base / "scenario_matrix_manifest.csv")
        for c in GMD if self.suite == "gmd" else MATRIX:
            self.case(base / c, years(c))
        if self.suite == "gmd":
            self.gmd()
        else:
            self.matrix()
        check(len({v[0] for v in self.items.values()}) == len(self.items), "Publication collision")
        return self

    def gmd(self):
        diagnostics = NFIG / "nue_analysis"
        self.add(diagnostics / "nue_flow_timeseries.csv")
        if self.mode == "ON":
            self.add(diagnostics / "NUE_2010_cropland_map.png")
            self.add(diagnostics / "NUE_2010_cropland_grid.csv")
            # Both methods must belong to this same fresh scratch tree.
            if (self.work.parent / "OFF" / diagnostics / "nue_flow_timeseries.csv").is_file():
                self.add(diagnostics / "INfer_ON_minus_OFF.csv")
        self.add("extra2020.env", "paths", EXTRA / "scenario.env")
        self.case(Path("extra2020") / self.family / "scenarios/gmd_baseline", (2010, 2020), True)
        self.add(NFIG / "figures_manifest.csv")
        # Only filenames from the versioned 40-figure contract, not a directory glob.
        names = [r["filename"] for r in table(Path(__file__).parent / "gmd_plots/default_figures.csv")[1]]
        check(len(set(names)) == len(names) == 40, "Invalid GMD contract")
        for name in names:
            check(re.fullmatch(r"[a-zA-Z0-9_]+\.png", name), name)
            self.add(NFIG / name)
        for name in ("plot_source_global.csv", "plot_source_NH3.csv", "plot_source_species.csv"):
            self.add(NFIG / name)
        self.add(NFIG / "source_cases.csv", "paths")
        for tag in ("2010", "2030", "2050", "2100", "2030mit", "2050mit", "2100mit"):
            self.concentration(VOUT, tag)
        for name in ("Obs_compare_NMIP3.png", "River_Nload_top14_NMIP3.png",
                     "gmd_land_mapping_audit.csv", "VISIToRN_leaching_array_validation.csv",
                     "gmd_river.ok"):
            self.add(VOUT / name)
        self.add(VOUT / "gmd_river_inputs.csv", "river_inputs")
        self.add(VOUT / "gmd_river_products.csv", "river_products")
        for tag in ("BaU", "500C", "BaU_500C"):
            self.add(VOUT / ("Differential_Nload_decomposition_4factor_" + tag + "_top14.png"))
        for kind in ("long", "summary"):
            prefix = "Nload_differential_decomposition_4factor_" + kind + "_"
            folder = VOUT / "Differential_csv"
            hits = [p for p in (self.work / folder).glob(prefix + "*.csv")
                    if re.fullmatch(prefix + r"\d{8}_\d{6}\.csv", p.name)]
            check(len(hits) == 1, "Expected one timestamped " + prefix + "CSV")
            self.add(folder / hits[0].name)
        for name in ("df_river_all_NMIP3.rdat", "df_river_all_mit_NMIP3.rdat",
                     "df_Nload_differential_decomposition_4factor.rdat",
                     "df_basin_nflow_all.csv", "df_basin_nflow_load_all.csv",
                     "obs_compare_metrics_NMIP3.rdat"):
            self.add(VOUT / "river_tables" / name)

    def concentration(self, folder, tag):
        for prefix, ext in ([(p, ".png") for p in MAPS] +
                            [("C_fw_analysis_", ".rdat"), ("C_fw_summary_", ".csv")]):
            self.add(folder / (prefix + tag + "_NMIP3" + ext))

    def matrix(self):
        for name in ("global_inputs.png", "global_outputs.png", "regional_inputs.png",
                     "regional_outputs.png", "nue_comparison.png", "map_total_input.png",
                     "map_n_uptake.png", "map_gaseous_loss.png", "map_leaching.png",
                     "regional_components.csv", "global_components.csv", "global_nue.csv"):
            self.add(NFIG / name)
        self.add(NFIG / "plot_manifest.csv", "paths")
        for c in MATRIX:
            for name in ("regional_components.csv", "Input_17_stacked_components.png",
                         "Output_17_finalrep.png"):
                self.add(NFIG / "by_scenario" / c / name)
            root = VOUT / "scenarios" / c
            self.add(root / "manifest.csv", "paths")
            for yr in (*years(c), "all_years"):
                for prefix in ("river_load", "concentration_summary", "input_summary"):
                    self.add(root / "tables" / ("{}_{}.csv".format(prefix, yr)),
                             "paths" if prefix == "input_summary" else "copy")
                if yr == "all_years":
                    continue
                self.add(root / "tables" / ("routing_metadata_{}.csv".format(yr)), "paths")
                self.add(root / "raw" / str(yr) / "routing_output.rdat")  # actual three output grids
                for name in ("cumulative_n_outflow.png", "concentration_threshold_ratio.png"):
                    self.add(root / "figures" / str(yr) / name)
                self.concentration(MF / "maps" / c, "{}_{}".format(c, yr))
            for name in ("total_river_load.png", "river_load_top20.png"):
                self.add(root / "figures" / name)
            self.add(MF / "four_factor" / ("Differential_Nload_decomposition_4factor_" + c + "_top14.png"))
        for name in ("df_factor_identity_all", "df_diff_decomp_summary", "df_diff_decomp_long", "top_rivers14_diff"):
            self.add(MF / "four_factor" / (name + ".csv"))
        for name in ("matched_data.csv", "metrics.csv", "obs_compare_metrics_NMIP3.rdat", "output/Obs_compare_NMIP3.png"):
            self.add(MF / "observations" / name)
        self.add(MF / "figure_manifest.csv")
        self.add(MF / "figure_sources.csv", "paths")
        dirs = [d for d in (self.work / VOUT / "comparisons").iterdir() if d.is_dir()
                and re.fullmatch(r"all_16__[A-Za-z0-9_]+", d.name)]
        check(len(dirs) == 1, "Expected one 16-case river comparison")
        comp = VOUT / "comparisons" / dirs[0].name
        self.add(comp / "comparison_manifest.csv", "paths")
        for name in ("tables/river_load_comparison.csv", "tables/river_basin_ranking.csv",
                     "tables/river_load_change_from_reference.csv", "figures/total_river_load_comparison.png",
                     "figures/top14_river_load_comparison.png"):
            self.add(comp / name)
        for name in ("completion.csv", "routing_inputs.csv", "natural_inputs.csv"):
            self.add(AUDIT / name, "paths", VOUT / "provenance" / name)


def logical_path(text, work, model, inv):
    """Rebase published products, real original inputs, and ephemeral input identifiers separately."""
    if "|" in text:  # standard river input and routing signatures: path=md5|...
        return "|".join(logical_path(x, work, model, inv) for x in text.split("|"))
    if re.search(r"=[a-fA-F0-9]{32}$", text):
        item, md5 = text.rsplit("=", 1)
        return logical_path(item, work, model, inv) + "=" + md5
    uniform = text.replace("\\", "/")
    prefix = work.as_posix() + "/"
    if not uniform.startswith(prefix):
        check(prefix not in uniform, "Unrecognized embedded private path: " + text)
        return text
    rel = Path(uniform[len(prefix):])
    check(".." not in rel.parts and not rel.is_absolute(), text)
    if rel in inv.items:
        return inv.items[rel][0].as_posix()
    s = rel.as_posix()
    if s.startswith("NflowModel/output/") or s.startswith("VISIToRN/output/comparisons/") or s.startswith("VISIToRN/output/scenarios/"):
        return rel.as_posix()
    if s.startswith("extra2020/"):
        return (EXTRA / rel.relative_to("extra2020")).as_posix()
    if s.startswith("NflowModel/plot_stage/"):
        return NFIG.as_posix()
    if s.startswith("VISIToRN/exports/"):
        if rel.suffix == ".rdat":
            return (NOUT / rel.relative_to("VISIToRN/exports")).as_posix()  # equal to canonical result
        # This is the original execution option. This duplicate export directory is not retained.
        return "VISIToRN/" + rel.relative_to("VISIToRN").as_posix()
    if s.startswith("VISIToRN/output/matrix_route_audit/natural_by_landuse/"):
        return "intermediate:" + rel.relative_to(AUDIT).as_posix()
    if s.startswith(("NflowModel/data/", "NflowModel/scenario/", "NflowModel/R/", "VISIToRN/")):
        original = model / rel
        check(original.is_file(), "Unknown original source: " + s)
        return original.as_posix()
    raise ValueError("Unrecognized private path: " + text)


def linux_rename_new(src, dst):
    libc = ctypes.CDLL(None, use_errno=True)
    fun = getattr(libc, "renameat2", None)
    if fun is None:
        # glibc < 2.28 lacks the wrapper even when the kernel implements it.
        syscall_number = {"x86_64": 316, "aarch64": 276}.get(platform.machine())
        if syscall_number is None:
            raise OSError(errno.ENOSYS, "renameat2 not available via libc")
        result = libc.syscall(ctypes.c_long(syscall_number), ctypes.c_int(-100), os.fsencode(src),
                              ctypes.c_int(-100), os.fsencode(dst), ctypes.c_uint(1))
    else:
        fun.argtypes = [ctypes.c_int, ctypes.c_char_p, ctypes.c_int, ctypes.c_char_p, ctypes.c_uint]
        result = fun(-100, os.fsencode(src), -100, os.fsencode(dst), 1)  # AT_FDCWD, RENAME_NOREPLACE
    if result != 0:
        err = ctypes.get_errno()
        raise OSError(err, os.strerror(err), str(dst))


def claim_and_rename(src, dst):
    # The caller owns an exclusively created job root. Some NFS servers implement
    # atomic MKDIR and standard RENAME, but not RENAME_NOREPLACE. Claim the mode
    # with an exclusive MKDIR first. Only our own, still-empty inode can be
    # replaced; before the single rename, readers can see at most an empty dir.
    # No files are ever populated in a visible mode directory.
    dst.mkdir(mode=0o700)
    claim = dst.lstat()
    def owned_claim():
        try:
            return os.path.samestat(claim, dst.lstat()) and not dst.is_symlink()
        except FileNotFoundError:
            return False
    try:
        check(owned_claim() and not any(dst.iterdir()), "Mode reservation was changed: " + str(dst))
        os.rename(src, dst)
    except BaseException:
        if owned_claim():
            try:
                dst.rmdir()   # empty directory only, no recursive deletion
            except OSError:
                pass         # nonempty/replaced/unavailable: leave it intact
        raise


def atomic_new(src, dst):
    """Never merge with or replace a preexisting mode; atomically expose the full file set."""
    if os.name == "nt":
        os.rename(src, dst)  # Windows rename fails on an existing target.
    elif sys.platform.startswith("linux"):
        try:
            linux_rename_new(src, dst)
        except OSError as exc:
            if exc.errno not in (errno.ENOSYS, errno.EINVAL, errno.EOPNOTSUPP):
                raise
            claim_and_rename(src, dst)
    else:
        claim_and_rename(src, dst)


def probe(parent):
    """Test the actual output filesystem before computing. Only fresh empty test dirs."""
    parent = Path(parent).resolve(strict=True)
    with tempfile.TemporaryDirectory(dir=str(parent), prefix=".publish-capability-") as d:
        a, b = Path(d) / "a", Path(d) / "b"
        a.mkdir()
        atomic_new(a, b)
        a.mkdir()
        try:
            atomic_new(a, b)
        except FileExistsError:
            return
        raise RuntimeError("This filesystem cannot guarantee no-replace directory publication")


def publish(work, dest, model, suite, mode):
    work, model = Path(work).resolve(strict=True), Path(model).resolve(strict=True)
    mode, suite = mode.upper(), suite.lower()
    dest = Path(dest).absolute()
    check(dest.name == mode and mode in ("OFF", "ON") and suite in ("gmd", "matrix16"), dest)
    check(dest.parent.is_dir() and dest.parent.resolve() == dest.parent and not os.path.lexists(dest), dest)
    check(dest != work and work not in dest.parents and dest not in work.parents and work != model, work)
    check((work / "VERIFIED").is_file() and (work / "VERIFIED").stat().st_size, "Mode not verified")
    inv = Inventory(work, suite, mode).build()
    stage = Path(tempfile.mkdtemp(prefix=".publish-" + mode + "-", dir=str(dest.parent)))
    prefixes = {os.fsencode(work) + os.fsencode(os.sep), (work.as_posix() + "/").encode("utf-8")}
    def rewrite(x):
        return logical_path(x, work, model, inv)
    try:
        # Receipts that contain checksums of other results must be handled last.
        order = {"copy": 0, "paths": 1, "river_inputs": 2, "river_products": 3}
        for rel, (outrel, how) in sorted(inv.items.items(), key=lambda item: order[item[1][1]]):
            src, local = work / rel, stage / outrel
            check(src.is_file() and src.resolve() == src and src.stat().st_size > 0, "Missing/unsafe required output: " + str(src))
            local.parent.mkdir(parents=True, exist_ok=True)
            if how == "copy":
                copy_checked(src, local, prefixes)
            elif rel.suffix == ".env":
                lines = ["# Archived execution settings, not a launch file. Result paths are relative to the mode root.",
                         "# OUTPUT_DIR is the original pre-method-namespace option; duplicate VISITORN exports are not retained."]
                for line in src.read_text(encoding="utf-8-sig").splitlines():
                    key, sep, value = line.partition("=")
                    lines.append(key + sep + rewrite(value) if sep else line)
                local.write_text("\n".join(lines) + "\n", encoding="utf-8")
            else:
                fields, rows = table(src)
                if how == "river_products":
                    # Recompute the published manifest: runtime receipts can legitimately change
                    # when their references are rebased; unapproved files are never inherited.
                    fields = ["relative_path", "bytes", "md5", "mode"]
                    rows = [dict(relative_path=p.relative_to(stage / VOUT).as_posix(), bytes=p.stat().st_size,
                                 md5=digest(p, "md5"), mode=mode.lower())
                            for p in sorted((stage / VOUT).rglob("*")) if p.is_file() and p.name != "gmd_river.ok"]
                elif how == "river_inputs":
                    # Preserve private-runtime hashes for historical verification. The exported
                    # source/size/md5 refer to the publicly named copy or the unchanged original.
                    fields = list(fields) + ["runtime_bytes", "runtime_md5"]
                    for r in rows:
                        r["runtime_bytes"], r["runtime_md5"] = r["bytes"], r["md5"]
                        if r["staged"]:
                            staged = Path(r["staged"]).relative_to(work)
                            r["staged"] = "runtime-copy:" + staged.as_posix()
                        r["source"] = rewrite(r["source"])
                        p = Path(r["source"])
                        if not p.is_absolute():
                            check(p in {v[0] for v in inv.items.values()}, r["source"])
                            published = stage / p
                            r["bytes"], r["md5"] = published.stat().st_size, digest(published, "md5")
                else:
                    rows = [{k: rewrite(v) for k, v in row.items()} for row in rows]
                put_table(local, fields, rows)
        expected = {out for out, _ in inv.items.values()}
        actual = {p.relative_to(stage) for p in stage.rglob("*") if p.is_file()}
        check(expected == actual, "Published inventory does not match the contract")
        if suite == "gmd":
            refs = table(stage / NFIG / "source_cases.csv")[1]
            check(len(refs) == 8, "Expected the 8 plot sources, including BaU 2020")
            pairs = {(c, str(y)) for c in GMD for y in years(c)} | {("gmd_baseline", "2020")}
            check({(r["case"], r["year"]) for r in refs} == pairs, "Unexpected GMD plot sources")
            for r in refs:
                rel = Path(r["path"])
                target = ((EXTRA if r["year"] == "2020" else NOUT) / inv.family / "scenarios" /
                          r["case"] / ("nflow_" + r["year"] + ".rdat"))
                check(rel == target and r["method"].lower() == mode.lower() and digest(stage / rel, "md5") == r["md5"], rel)
        if os.name == "posix":
            # Staging uses 0700 during copying; expose completed products with
            # the job directory's accessibility, preserving any inherited setgid.
            stage.chmod((stage.stat().st_mode & 0o2000) | (dest.parent.stat().st_mode & 0o777))
        atomic_new(stage, dest)
    finally:
        # Only this process's brand-new unpublished staging directory, never work/model/dest.
        if stage.exists() and stage.parent == dest.parent and stage.name.startswith(".publish-" + mode + "-") and stage.resolve() == stage:
            shutil.rmtree(stage)
    return len(inv.items)


if __name__ == "__main__":
    # PBS may terminate the process group together. Let finally remove only
    # this process's unpublished staging tree on ordinary TERM/HUP/INT.
    def interrupted(signum, frame):
        raise SystemExit(128 + signum)
    for name in ("SIGTERM", "SIGHUP"):
        if hasattr(signal, name):
            signal.signal(getattr(signal, name), interrupted)
    if len(sys.argv) == 3 and sys.argv[1] == "--probe":
        probe(sys.argv[2])
        sys.exit(0)
    ap = argparse.ArgumentParser(description=__doc__)
    for key in ("workspace", "dest_mode", "model_root", "suite", "mode"):
        ap.add_argument(key)
    a = ap.parse_args()
    print("Published {} verified result files to {}".format(
        publish(a.workspace, a.dest_mode, a.model_root, a.suite, a.mode), a.dest_mode))
