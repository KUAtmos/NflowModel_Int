"""Package validated GMD grid CSVs for sharing, excluding binary model caches."""
import argparse
import csv
import hashlib
import io
from pathlib import Path
import zipfile

parser = argparse.ArgumentParser()
parser.add_argument("--receipt", required=True, type=Path)
parser.add_argument("--output", required=True, type=Path)
args = parser.parse_args()
receipt = args.receipt.resolve()
root = receipt.parent.parent
if not (receipt / "COMPLETED.txt").is_file():
    raise SystemExit("The GMD recalculation has not completed validation.")
with (receipt / "output_manifest.csv").open(newline="", encoding="utf-8") as handle:
    source_hashes = {Path(row["path"]).resolve(): row["md5"] for row in csv.DictReader(handle)}
files = []
for scenario, years in {
    "gmd_baseline": (2010, 2030, 2050, 2100),
    "gmd_500c": (2030, 2050, 2100),
}.items():
    files.append(root / scenario / "grid_emissions_columns.csv")
    for year in years:
        files.extend(root / scenario / f"{prefix}_{year}.csv"
                     for prefix in ("grid_emissions", "grid_emissions_totals", "grid_emissions_negative"))
for path in files:
    if not path.is_file():
        raise SystemExit(f"CSV missing: {path}")
    actual = hashlib.md5(path.read_bytes()).hexdigest()
    if source_hashes.get(path.resolve()) != actual:
        raise SystemExit(f"CSV differs from its validated output: {path}")
with (receipt / "grid_csv_validation.csv").open(newline="", encoding="utf-8") as handle:
    checks = list(csv.DictReader(handle))
expected_columns = [
    f"{species}_{land}_TgN_yr"
    for species in ("N2", "NOx", "N2O")
    for land in ("cropland", "pasture", "total")
] + ["NH3_soil_cropland_TgN_yr", "NH3_soil_pasture_TgN_yr",
     "NH3_others_TgN_yr", "NH3_total_TgN_yr"]
expected_checks = {
    (scenario, str(year), column)
    for scenario, years in {"gmd_baseline": (2010, 2030, 2050, 2100),
                            "gmd_500c": (2030, 2050, 2100)}.items()
    for year in years for column in expected_columns
}
if (len(checks) != len(expected_checks)
        or {(row["scenario_id"], row["year"], row["column"]) for row in checks} != expected_checks
        or any(row["status"] != "passed" for row in checks)):
    raise SystemExit("Grid CSV validation is incomplete.")
for path in files:
    if path.name.startswith("grid_emissions_") and path.stem.rsplit("_", 1)[-1].isdigit() \
            and not path.name.startswith("grid_emissions_totals_"):
        with path.open(newline="", encoding="utf-8") as handle:
            if next(csv.reader(handle)) != ["G", "year", "raw_scenario", "unit"] + expected_columns:
                raise SystemExit(f"Unexpected CSV columns: {path}")
readme = """GMD grid-level gaseous nitrogen emissions

Scenarios: gmd_baseline = SSP2_BaU_NoCC; gmd_500c = SSP2_500C_CACN_NoCC.
These are the non-_No GMD scenarios, recalculated on 2026-10-08.
Baseline years: 2010, 2030, 2050, 2100. 500C years: 2030, 2050, 2100.
The historical 2010 reference is common and provided under gmd_baseline.

Each grid_emissions_YEAR.csv contains one row per modeled grid, year and scenario.
G is the model grid ID. Scenarios are identified by their containing folders.
The CSV has G, year, raw_scenario, unit and 13 emission columns (schema version 2).
All *_TgN_yr fields are Tg N per grid per year (not molecular gas mass and not
an area-normalized flux). Multiply by 1e9 for kg N per grid per year.
Only modeled source grids are listed; the CSV does not fill all ocean cells.
Signed soil-model outputs are preserved without zero clipping. A few source
cells may be negative; grid_emissions_negative_YEAR.csv lists those rows
separately using the same columns, without adding a flag column.

N2, NOx and N2O each have cropland, pasture and total columns.
NH3 has soil_cropland, soil_pasture, others and total columns.
NH3_others = manure management systems + direct excretion on pasture.
For every species, total equals the sum of the nonoverlapping source columns.
The land-source arrays come directly from the model, not from a guessed
allocation of total emissions. NOx and N2O split each land-source NOx/N2O
pool in the established 5/14 and 9/14 proportions.
Totals and components overlap: do not sum every column.

grid_emissions_columns.csv describes all columns and their calculation sources.
grid_emissions_totals_YEAR.csv gives the global sum of each emission column.
grid_csv_validation.csv records the checks against source grids and model totals.
COMPLETED.txt records the completed recalculation. Binary R caches are excluded.
"""
args.output.parent.mkdir(parents=True, exist_ok=True)
validation_csv = io.StringIO(newline="")
validation_columns = [column for column in checks[0]
                      if column not in {"longitude", "latitude", "scenario_id",
                                        "scenario_label", "negative_emission_flag"}]
validation_writer = csv.DictWriter(validation_csv, fieldnames=validation_columns,
                                   extrasaction="ignore")
validation_writer.writeheader()
validation_writer.writerows(checks)
temporary = args.output.with_suffix(".zip.partial")
with zipfile.ZipFile(temporary, "w", compression=zipfile.ZIP_DEFLATED, compresslevel=6) as archive:
    for path in files:
        archive.write(path, path.relative_to(root).as_posix())
    archive.writestr("grid_csv_validation.csv", validation_csv.getvalue())
    archive.write(receipt / "COMPLETED.txt", "COMPLETED.txt")
    archive.writestr("README.txt", readme)
with zipfile.ZipFile(temporary) as archive:
    if archive.testzip() is not None:
        raise SystemExit("Archive integrity check failed.")
temporary.replace(args.output)
print(f"Created {args.output}: {args.output.stat().st_size:,} bytes; 7 grid CSVs and definitions/totals.")
