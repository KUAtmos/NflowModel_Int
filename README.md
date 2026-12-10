# How to use the nitrogen flow model

NflowModel estimates nitrogen inputs, crop removal and nitrogen losses from agricultural land on a global grid. VISIToRN combines agricultural leaching with natural-land inputs and routes nitrogen through rivers to their mouths. One job runs both models and produces nitrogen budgets, river loads and figures.

## 1. Prepare the inputs and software

Get the code and bundled data from the [public KUAtmos repository](https://github.com/KUAtmos/NflowModel_Int): choose **Code → Download ZIP** and extract it, or run `git clone https://github.com/KUAtmos/NflowModel_Int.git`. All paths below start at the repository root.

The workflow reads processed outputs from AIM-Hub, AIM-PLUM, GEOS-Chem and VISIT; it does not run those models. Available input files up to 100 MiB per file are included in Git. Before running the model, obtain the additional files for your suite (see “Inputs to obtain separately” below).

- `NflowModel/data/`: agricultural production, land use, livestock numbers and body weights, nitrogen deposition, and common grid and agricultural data. For the 16-scenario analysis, place the scenario-specific upstream files in `NflowModel/data/ap8_20261113/`; common and historical inputs remain in the parent directory.
- `VISIToRN/`: VISIT nitrogen leaching, river-network and basin files, and observations. Place the static routing arrays, population data and regional mappings in `VISIToRN/Data_pd/`.

The supplied job launcher targets the study's Linux PBS cluster. It requires Bash, Python 3, R with Cairo graphics support, a C++ compiler, and GAMS with its R interface (`gdxrrw`). The [runtime check](NflowModel/coupled/runtime_check.R) lists the required R packages. Set `GAMS_DIR` to your installation if it differs from the cluster default.

## 2. Choose the scenarios and fertilizer method

Edit [NflowModel/coupled/settings.env](NflowModel/coupled/settings.env). The supplied file selects `gmd`, method `on` and node `02`. To compare both fertilizer methods across the full scenario matrix instead, use:

```text
SUITE=matrix16
METHOD=both
NODE=auto
NUE_POLICY_TARGETS=0.60,0.65,0.70,0.75
```

| Setting | What it controls |
| --- | --- |
| `SUITE` | `matrix16` runs all combinations of climate mitigation (500C with 2020 NDCs), dietary change and food-waste reduction, air-pollution control, and a nitrogen-use efficiency (NUE) policy. The first three select eight upstream cases; turning the NUE policy off or on gives 16. `gmd` instead runs the historical BaU and 500C pair. |
| `METHOD` | `off` uses the original fertilizer estimate. `on` estimates future cropland fertilizer needs from 2010 cropland NUE. `both` runs the same scenarios twice, once with each method. This choice does not turn the NUE policy on or off. |
| `NODE` | `auto` lets PBS select a node. On the study cluster, use `01`, `02` or `03` to request a specific node. |
| `NUE_POLICY_TARGETS` | Four fractions for 2020, 2030, 2050 and 2100, respectively. They apply only to the eight `matrix16` cases with the NUE policy enabled. |

Both suites use a common 2010 baseline within the suite and calculate 2030, 2050 and 2100. The historical pair also uses BaU 2020 for the ammonia-emissions comparison. To run the original study's fertilizer method with that pair, choose `SUITE=gmd` and `METHOD=off`.

## 3. Check and submit the job

From the repository root, run:

```bash
cd NflowModel/coupled
bash run_coupled.sh check
```

This checks the selected inputs, software and scripts without submitting a job. If a required input is missing, install the file for that scenario and year, then repeat the check. Do not substitute a file from a different scenario.

After the check passes, submit from the same directory:

```bash
bash run_coupled.sh submit
```

The launcher checks again, requests one PBS job (6 CPUs, 96 GB) and saves the settings used at submission. The job runs NflowModel, generates its figures, passes the leaching estimates to VISIToRN, and produces river results and their factor decomposition.

## 4. Find and verify the results

Open `NflowModel/output/coupled_<suite>_<PBS-job-ID>/`. The job's `settings.env` records its configuration. Read `status.txt`: `complete` means all requested methods finished; if it says `failed`, read `FAILED.log` in the same folder.

Results are grouped under `OFF/`, `ON/`, or both. Within each method folder:

- `NflowModel/output/` contains the scenario-specific nitrogen-flow calculations.
- `NflowModel/figures/` contains nitrogen-budget figures and plotting values. For the historical pair, `nue_analysis/` also contains regional and global time series; the 2010 cropland NUE reference map is produced for `ON`.
- `VISIToRN/output/` contains river results and figures, including river-mouth nitrogen loads and factor decomposition.

For separate calculation and plotting stages or a selected subset of scenarios, see the [scenario workflow guide](NflowModel/scenario/USER_GUIDE.md). The original standalone paper launcher, [run_gmd.sh](run_gmd.sh), remains available.

## Inputs to obtain separately

The [external input list](NflowModel/data/external_inputs.txt) gives the exact filenames and paths for files over 100 MiB. Choose the group for your suite; you do not need the older experiments. To obtain the study-ready files, contact the study authors or [ask the maintainers](https://github.com/KUAtmos/NflowModel_Int/issues). Quote the suite, scenario, years and filenames. These are processed model outputs, not the raw inventories or the model source code.

- **GMD (two scenarios).** In `NflowModel/data/`, install `results_<scenario>.gdx` (land use) and `livdis_<scenario>.nc` (livestock density) for `SSP2_BaU_NoCC` and `SSP2_500C_CACN_NoCC`. For the standalone paper launcher, also place copies of both GDX files in `VISIToRN/`. The GMD AIM-Hub data are included under the name `global_17_IAMC_legacy.gdx`; do not substitute a later scenario series.
- **16-scenario analysis.** Use the AIM-PLUM land use and livestock density for the shared 2010 case (`SSP2_BaU_NoCC_No`) in `NflowModel/data/`. Place the eight future pairs (`result_<scenario>.gdx` and `livdis_<scenario>.nc`) in `NflowModel/data/ap8_20261113/`. The NUE policy does not require a second copy of these inputs.
- **River routing.** In `VISIToRN/`, install the NMIP3 VISIT file ending in `fNleach_natonly.nc` for either suite, and the matching `fNleach_agronly.nc` for GMD. Use the March 2026 files named in the list; the older experiments are not substitutes.

The 16-scenario analysis also needs 48 future GEOS-Chem deposition files that are not included here: dry and wet deposition for each of the eight upstream cases in 2030, 2050 and 2100. Ask the maintainers about availability of the processed `0505NDRYMON_<scenario><year>.nc` and `0505NWETMON_<scenario><year>.nc` files. Place them in `NflowModel/data/ap8_20261113/`, using each case’s own APCLE or APMTFR deposition. The shared 2010 deposition is included in `NflowModel/data/`. The 16-scenario workflow cannot run in full without these files. After installing external inputs, run the check in section 3.
