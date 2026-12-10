args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[[1]])
scenario_dir <- dirname(dirname(normalizePath(script, winslash = "/")))
source(file.path(scenario_dir, "R/scenario_registry.R"))
source(file.path(scenario_dir, "R/config.R"))
source(file.path(scenario_dir, "../R/input_data_config.R"))
cfg <- read_scenario_config(file.path(scenario_dir, "scenario_config_ap8_20261113.env"))
cases <- expand_scenario_cases(cfg)
stopifnot(nrow(cases) == 8L, length(unique(cases$raw_scenario)) == 8L,
          all(!cases$nue), all(cases$raw_scenario == cases$deposition_prefix))
expect_error <- function(x) stopifnot(inherits(tryCatch(force(x), error = identity), "error"))
scratch <- tempfile("ap8_mapping_")
dir.create(scratch)
dir.create(file.path(scratch, "ap8_20261113"))
for (i in seq_len(nrow(cases))) {
  cc <- make_case_config(cfg, cases[i, , drop = FALSE])
  s <- cc$base_scenario
  spec <- nflow_scenario_input_spec(s)
  air <- if (cc$scenario_air_pollution) "APMTFR" else "APCLE"
  stopifnot(endsWith(s, air), identical(spec$air_pollution, cc$scenario_air_pollution))
  paths <- c(
    hub = nflow_resolve_aimhub_file(scratch, s, must_work = FALSE),
    land = nflow_resolve_plum_file(scratch, s, must_work = FALSE),
    heads = nflow_resolve_livestock_file(scratch, s, must_work = FALSE),
    weight = nflow_resolve_body_weight_file(scratch, s, must_work = FALSE),
    dry = nflow_resolve_deposition_file(scratch, s, 2030, "dry", must_work = FALSE),
    wet = nflow_resolve_deposition_file(scratch, s, 2030, "wet", must_work = FALSE)
  )
  stopifnot(all(grepl("/ap8_20261113/", paths, fixed = TRUE)),
    endsWith(paths[['hub']], paste0("global_17_IAMC_", air, ".gdx")),
    all(grepl(s, paths[-1], fixed = TRUE)))
  expect_error(nflow_resolve_deposition_file(scratch, s, 2030, "dry"))
  # A legacy file with the exact case name must not satisfy this versioned run.
  file.create(file.path(scratch, paste0("0505NDRYMON_", s, "2030.nc")))
  expect_error(nflow_resolve_deposition_file(scratch, s, 2030, "dry"))
  expect_error(nflow_resolve_deposition_file(scratch, s, 2030, "dry",
    must_work = FALSE, deposition_prefix = "SSP2_BaU_NoCC_No"))
  expect_error(nflow_resolve_aimhub_file(scratch, s, input_set = "gmd", must_work = FALSE))
  file.create(paths[['dry']])
  stopifnot(identical(nflow_resolve_deposition_file(scratch, s, 2030, "dry"), paths[['dry']]))
  stopifnot(endsWith(nflow_resolve_deposition_file(scratch, s, 2010, "dry", must_work = FALSE),
                    "/0505NDRYMON_Base2010.nc"))
}
cfg$run_all_nue <- TRUE
stopifnot(nrow(expand_scenario_cases(cfg)) == 16L)
cfg$deposition_prefix_override <- "old"
expect_error(make_case_config(cfg, cases[1, , drop = FALSE]))
cfg$deposition_prefix_override <- ""
cfg$run_all_combinations <- FALSE
for (i in seq_len(nrow(cases))) {
  cfg$axis_switches <- as.list(cases[i, scenario_axis_registry()$id, drop = FALSE])
  stopifnot(identical(expand_scenario_cases(cfg)$raw_scenario, cases$raw_scenario[i]))
}
old <- read_scenario_config(file.path(scenario_dir, "scenario_config.env"))
stopifnot(nrow(expand_scenario_cases(old)) == 8L,
          all(!expand_scenario_cases(old)$air_pollution))
old$scenario_gmd_inputs <- TRUE
gmd <- expand_scenario_cases(old)
stopifnot(identical(gmd$raw_scenario, c("SSP2_BaU_NoCC", "SSP2_500C_CACN_NoCC")))
stopifnot(identical(nflow_scenario_input_spec("SSP2_BaU_NoCC")$deposition_prefix, "Base"))
unlink(scratch, recursive = TRUE)
cat("PASS: 8 complete mappings, 16 NUE variants, individual switches, legacy/GMD, missing/stale/mismatched input rejection.\n")
