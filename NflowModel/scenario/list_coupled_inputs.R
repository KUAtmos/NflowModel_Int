# Resolve the same scenario inputs as coupled/plan.R from an external data root.
# Output only relative filenames: the prepared project must be self-contained.
a <- commandArgs(TRUE)
stopifnot(length(a) == 1L, a[1] %in% c("gmd", "matrix16"))
source("NflowModel/R/input_data_config.R")
source("NflowModel/scenario/R/scenario_registry.R")
data <- normalizePath(Sys.getenv("NFLOW_STAGE_DATA"), winslash = "/", mustWork = TRUE)
gmd <- a[1] == "gmd"
cases <- expand_scenario_cases(list(run_all_combinations = TRUE, run_all_nue = !gmd,
  scenario_gmd_inputs = gmd, scenario_input_family = if (gmd) "legacy" else "ap8_20261113"))
raw <- unique(cases$raw_scenario)
stopifnot(length(raw) == if (gmd) 2L else 8L)
reference <- if (gmd) "SSP2_BaU_NoCC" else "SSP2_BaU_NoCC_No"
resolve <- function(s, years) {
  inv <- nflow_validate_scenario_inputs(data, s, years, input_set = "current")
  if (gmd) {
    # gmd_river_stage.check_case requires these exact two historical inputs.
    stopifnot(basename(inv$path[inv$input == "aimhub"]) == "global_17_IAMC_legacy.gdx",
              basename(inv$path[inv$input == "aim_plum"]) == paste0("results_", s, ".gdx"))
  }
  inv$path
}
files <- unique(c(resolve(reference, if (gmd) c(2010L, 2020L) else 2010L),
                  unlist(lapply(raw, resolve, years = c(2030L, 2050L, 2100L)))))
prefix <- paste0(data, "/")
stopifnot(all(startsWith(files, prefix)))
writeLines(substring(files, nchar(prefix) + 1L))
