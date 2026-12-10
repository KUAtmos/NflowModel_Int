# Additional multi scenario workflow

The scientific code uses the same layout as the study cluster: `NflowModel/`
and `VISIToRN/` are at the repository root. This guide covers input staging,
scenario selection and separate-stage runs. For everyday model use, see the
root [README](../../README.md).
Commands below are run from the repository root unless a new run directory
is explicitly selected. Configuration paths refer to that new directory.

In a clone with the study inputs already installed at their native paths, the
staging helper is optional: edit `NflowModel/coupled/settings.env`, change
to `NflowModel/coupled/` and run `bash run_coupled.sh check` before submitting.
The Git copy includes small supporting inputs and their provenance. Large
input collections (including gridded deposition, livestock and land use),
previous job results, caches, backups and logs remain outside Git. The two
native `output/` directories start empty. The code license does not replace
the original terms of any third-party datasets.

## Single-job calculation, figures and river routing

Use the coupled workflow for either the GMD BaU/500C pair (`gmd`) or the
16 combinations of CM, DFW, AP and NUE policy (`matrix16`). With the study
inputs available separately, prepare a new run directory, for example:

```bash
python3 NflowModel/scenario/prepare_workspace.py --coupled gmd --mode copy \
  --nflow-data /path/to/NflowModel/data --visitorn-source /path/to/VISIToRN \
  --target /path/to/new_run
cd /path/to/new_run/NflowModel/coupled
# Edit settings.env: SUITE=gmd, METHOD=off|on|both, NODE=auto|01|02|03.
bash run_coupled.sh check
bash run_coupled.sh submit
```

For 16 scenarios, use `matrix16` both when preparing the directory and for
`SUITE`. Staging copies the checked-in settings and selects the requested
suite. Review `METHOD` and `NODE` before submitting. `METHOD=off` retains
the original fertilizer estimate; `on` uses
2010 cropland NUE to estimate future inputs; `both` compares the two. This
switch is independent of the NUE policy in the scenario matrix. One PBS job
runs NflowModel, VISIToRN, their figures, and river-load decomposition. Results
go to `NflowModel/output/coupled_<suite>_<job-id>/`, separated by method.
The supplied PBS launcher targets the study cluster. See the
[coupled guide](../../NflowModel/coupled/README_ja.md) for configuration and products.
The separate-stage interface below remains available for existing experiments.

## 1 System preparation

Use R with GAMS and its `gdxrrw` interface. The multi-scenario workflow also
requires Python 3 for input staging/checksums and a C++ toolchain for VISIToRN
(`inline` and `RcppArmadillo`). Python does not perform the scientific model
calculations. Linux/Bash is recommended for the launchers and PBS example.
On Windows, use the R/Python entry points directly; use an ASCII-only workspace
path if R or GAMS cannot handle non-ASCII command-line paths.

R dependencies used by the additional workflow include `dplyr`, `tidyr`,
`ggplot2`, `gdxrrw`, `ncdf4`, `readr`, `Amelia`, `stringr`, `purrr`,
`terra`, `scales`, `maps`, `inline`, and `RcppArmadillo`. GMD plotting
additionally uses packages declared in the retained scripts, including `sf`,
`rnaturalearth`, `rnaturalearthdata`, `ggrepel`, and `forcats`.
Headless plotting needs an R build with Cairo support.

Set `GAMS_DIR` to your installed GAMS directory. Install and test the matching
`gdxrrw` interface separately. This release does not install software, provide a
GAMS license, or change calibration parameters.

```bash
export GAMS_DIR=/path/to/gams
Rscript -e 'gdxrrw::igdx(Sys.getenv("GAMS_DIR"))'
```

Run model calculations and large input checks in a compute-node allocation,
not on an HPC login node. `job_example.pbs` is a resource template, not a runtime
or memory guarantee. Space and time scale with scenarios, years and saved grids.
This update has not benchmarked a full global run.

## 2 Additional scenarios and their inputs

Two separate input families are available. CM denotes climate mitigation, DFW
dietary change and food-waste reduction, NUE nitrogen-use efficiency, and AP
air-pollution control.

| Input family | Upstream cases | Nflow combinations |
| --- | --- | --- |
| `legacy` (separate stages, AP off) | BaU / `500C_2020NDC` × NoCC / DEMFWR, with `_No` suffix | CM × DFW × NUE: 8 cases, without AP |
| `ap8_20261113` | BaU / `500C_2020NDC` × NoCC / DEMFWR × APCLE / APMTFR, with `_No_APCLE` or `_No_APMTFR` suffix | CM × DFW × AP: 8 cases; including NUE gives 16 |

In the new family, AP off selects APCLE and AP on selects APMTFR for **all three
input streams**: AIM-Hub agricultural information, AIM-PLUM land use/livestock,
and GEOS-Chem deposition. For example, CM + DFW + AP uses
`SSP2_500C_2020NDC_DEMFWR_No_APMTFR` throughout. NUE is applied internally and
does not require an additional upstream case.

Scenario IDs join active switches in the order `500c`, `demfwr`, `nue`,
`air_pollution`; no active switches gives `baseline`. Thus CM + DFW + AP is
`500c_demfwr_air_pollution`. Run `preflight` to list the selected IDs and inputs.

The former AP and NUE + AP settings that changed deposition alone have been
removed. Legacy AP switches and AP-only deposition overrides now fail explicitly;
missing new-family files do not fall back to old AP inputs. The historical GMD
CM case is `SSP2_500C_CACN_NoCC` (without the final `_No`); it is distinct
from the 2020NDC cases above.

`SCENARIO_GMD_INPUTS=on` selects historical input names in the scenario
runner; it does not select the paper's execution sequence. Use the root GMD
guide for paper reproduction, and do not mix the two workflows' results.

NUE targets in `NflowModel/scenario/data/nue_targets.csv` are 0.60 (2020),
0.65 (2030), 0.70 (2050) and 0.75 (2100), with linear interpolation.
The adjustment determines the required nitrogen input from crop uptake and the
target NUE, then accounts for manure, deposition and fixation to obtain
synthetic fertilizer input. Check `INCLUDE_RESIDUE_IN_NUE` when interpreting
uptake. The imported code retains signed leaching and the pasture gas-context
correction; this packaging update does not add a new clipping rule.

For the new family, place matched future inputs under
`NflowModel/data/ap8_20261113/`. `input_data_config.R` is the authoritative
filename resolver:

- AIM-Hub: `global_17_IAMC_APCLE.gdx` and `global_17_IAMC_APMTFR.gdx`, each
  containing its four corresponding full scenario records.
- PLUM: `result_<scenario>.gdx` or `results_<scenario>.gdx`;
  livestock: `livdis_<scenario>.nc`.
- Body weight: `BW_map_<scenario>.csv`.
- Deposition: `0505NDRYMON_<scenario><year>.nc` and
  `0505NWETMON_<scenario><year>.nc`.

Here `<scenario>` is the full name, including `_No_APCLE` or `_No_APMTFR`.
The common 2010 reference continues to use existing Baseline inputs in
`NflowModel/data/`, including `0505NDRYMON_Base2010.nc` and
`0505NWETMON_Base2010.nc`. The new family cannot be mixed with GMD input mode
or manual deposition-prefix overrides.

Legacy inputs remain directly under `NflowModel/data/`: `global_17_IAMC.gdx`,
the four matched PLUM/livestock files, body-weight files such as
`BW_map_BaU_No.csv` and `BW_map_SSP2_500C_2020NDC_NoCC_No.csv`, and matching deposition files.
Inspect the resolved inventory, especially historical body-weight fallbacks.
Do not mix legacy and new-family results in one experiment directory. Matching
filenames alone do not prove matched meteorology, settings or policy assumptions.

Use PLUM inputs retaining the corrected new-pasture livestock allocation and
boundary-grid multiplier averaging. Those upstream PLUM changes are input
requirements, not code supplied by this repository.

VISIToRN also needs the seven static `Data_pd` arrays listed in
`prepare_workspace.py`, basin IDs/names, TRIP drainage data and the VISIT
NMIP3 natural-leaching file. The staging tool checks common required filenames;
the R preflight checks selected scenario files. Neither check proves scientific
compatibility. All large inputs remain outside this new code package.

## 3 Prepare and calculate an isolated experiment

Create a new directory outside the repository and the source input directories.
The following are templates: replace the absolute paths with your own.
Staging links only selected input files, never an entire writable `Data_pd`
directory or previous output cache. It records SHA-256 hashes.

```bash
python3 NflowModel/scenario/prepare_workspace.py \
  --target /path/to/new_run \
  --nflow-data /path/to/inputs/NflowModel/data \
  --visitorn-source /path/to/inputs/VISIToRN \
  --mode symlink --plan

# Remove --plan after inspecting the selected files.
python3 NflowModel/scenario/prepare_workspace.py \
  --target /path/to/new_run \
  --nflow-data /path/to/inputs/NflowModel/data \
  --visitorn-source /path/to/inputs/VISIToRN \
  --mode symlink
```

Source files must remain immutable during the experiment. Use `--mode copy`
for an independent input snapshot or when symlinks are unavailable.
An existing target is refused. Partial preparations are not resumed automatically.

Edit the configuration **inside the new run directory**. Paths in an env file
are relative to that file, not to the shell's current directory.

| Setting | Meaning |
| --- | --- |
| `SCENARIO_INPUT_FAMILY` | `legacy` or `ap8_20261113`; omitted means `legacy` |
| `RUN_ALL_COMBINATIONS=on` | Generate registered combinations for the selected family |
| `RUN_ALL_NUE` | With run-all: `off` excludes NUE-on cases; `on` includes both NUE states |
| `RUN_SCENARIOS` | `all` or a list of generated IDs; `eight_cases.env` selects the legacy eight-case factorial |
| Four `SCENARIO_*` switches | Select one combination when run-all is off; set `RUN_SCENARIOS=all` |
| `YEARS` | Future calculation years; default 2030, 2050, 2100 |
| `SUMMARY_REFERENCE_YEAR` | Shared 2010 Baseline reference |
| `OUTPUT_DIR` | Saved calculation directory; use a new directory for changed inputs |
| `PLOT_SCENARIOS`, `PLOT_YEARS` | Independently select saved cases/years for plotting |

```bash
cd /path/to/new_run
export GAMS_DIR=/path/to/gams
bash NflowModel/scenario/run_stage.sh preflight
bash NflowModel/scenario/run_stage.sh calculate
```

The launcher defaults to `eight_cases.env` (legacy CM × DFW × NUE). For the new
CM × DFW × AP eight-case experiment, use the dedicated configuration:

```bash
bash NflowModel/scenario/run_stage.sh preflight NflowModel/scenario/scenario_config_ap8_20261113.env
bash NflowModel/scenario/run_stage.sh calculate NflowModel/scenario/scenario_config_ap8_20261113.env
```

That file sets `RUN_ALL_NUE=off`. Change it to `on` **before calculation** to
include all sixteen combinations. For a single case, set
`RUN_ALL_COMBINATIONS=off`, `RUN_SCENARIOS=all`, and the four scenario switches.
Stage and validate all required upstream inputs before calculating; this code
update does not supply those data or claim that upstream runs have completed.

On PBS, adapt `NflowModel/scenario/job_example.pbs` and submit a stage from the repository root,
for example `qsub -v WORKSPACE=/path/to/new_run,STAGE=calculate,GAMS_DIR=/path/to/gams NflowModel/scenario/job_example.pbs`.
Node and queue names are site-specific. Staging and preflight do not submit jobs.

No Nflow-to-GEOS-Chem feedback experiment is launched by these scripts.

## 4 Plot saved results and calculate river loads

After successful Nflow calculation, plotting is a separate stage:

```bash
bash NflowModel/scenario/run_stage.sh plot
# New-family Nflow plots use the same configuration as calculation:
bash NflowModel/scenario/run_stage.sh plot NflowModel/scenario/scenario_config_ap8_20261113.env
```

The separate-stage river launchers below are for the **legacy input family
only**. For river routing with the AP8 inputs and all 16 policy combinations,
use the coupled `matrix16` workflow above. Do not use legacy natural-input
caches for AP8 outputs.

```bash
bash NflowModel/scenario/run_stage.sh natural
bash NflowModel/scenario/run_stage.sh route
bash NflowModel/scenario/run_stage.sh compare
```

`plot` reads completed Nflow outputs. Change only plotting switches to redraw
without recalculating. Global input/output comparisons default to future years;
river comparisons retain the common 2010 Baseline and show 2010, 2030, 2050 and
2100. River-load figures use Tg N per year; some intermediate tables retain
explicitly named Gg/kg columns.

`natural` prepares scenario-specific natural-leaching arrays from VISIT fluxes
and PLUM land use for 2010 and the three future years. It does not run VISIT.
`route` runs VISIToRN for all completed cases in the experiment; it uses fixed
calibrated parameters, not a new MCMC fit. `compare` redraws comparisons from
existing river results. The stage wrapper's routing/natural stages do not read
the env file's plotting selection. For subsets or custom years, invoke the R
entry points directly:

```bash
Rscript VISIToRN/scenario/run_visitorn_scenarios.R \
  --scenarios baseline,500c --years all --comparison-only on
```

Keep the Baseline result available for 2010 reference and basin ranking.
The wrapper is configured for the default `_No`, NMIP3 experiment and years;
advanced input-family experiments require corresponding natural-input settings.

Saved products include:

- `NflowModel/output/scenarios/<id>/`: summaries, per-year R data,
  grid emission/audit tables, resolved inputs, manifest and `completion.csv`.
- `VISIToRN/Data_pd/natural_by_landuse/`: new natural-input caches and metadata.
- `VISIToRN/output/scenarios/<id>/`: routing data, tables and per-case figures.
- `VISIToRN/output/comparisons/<selection>/`: global and basin comparisons.

Nflow refuses a non-empty case output directory. Use a fresh output directory
for recalculation; do not delete completion records merely to reuse old outputs.
The staging hash check detects changed inputs. VISIToRN's resume checks also
compare source signatures. A scheduler exit alone is not scientific validation:
check completion records, every requested case/year, units, input provenance
and the resulting mass balances before using results.

## 5 Verification and publication scope

The root GMD workflow uses the current NflowModel_Int_0 scientific scripts;
large inputs are distributed separately. Packaging tests do not rerun the paper.
Synthetic tests cover the scenario registry, NUE transformations, gas context,
manure helpers, grid exports, saved-result plotting, routing-input preparation
and river comparisons. They do not establish global numerical equivalence or
upstream AIM-Hub/PLUM/GEOS-Chem convergence.

```bash
python3 NflowModel/scenario/tests/run_tests.py
python3 NflowModel/scenario/prepare_workspace.py --target /path/to/new_run --verify
```

The first command needs Rscript on PATH and the relevant R dependencies.
The second checks a prepared input snapshot; it does not calculate the model.
