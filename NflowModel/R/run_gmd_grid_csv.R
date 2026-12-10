# Recalculate the existing non-_No GMD cases and finish with validated CSVs.
options(warn = 1)
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_argument[[1L]]),
                              winslash = "/", mustWork = TRUE)
r_dir <- dirname(script_path)

run_gmd_grid_csv <- function() {
  setwd(r_dir)
  source("input_data_config.R")
  source("grid_emissions_csv.R")
  Sys.setenv(NFLOW_INPUT_SET = "current")
  if (!nzchar(Sys.getenv("GAMS_DIR"))) stop("GAMS_DIR must be set.")
  packages <- c("dplyr", "tidyr", "ggplot2", "gdxrrw", "ncdf4", "readr",
                "Amelia", "stringr", "purrr", "terra", "tibble")
  for (package in packages) {
    if (!requireNamespace(package, quietly = TRUE)) stop("Required R package missing: ", package)
  }
  gdxrrw::igdx(Sys.getenv("GAMS_DIR"))
  root <- normalizePath("../output/grid_emissions", winslash = "/", mustWork = TRUE)
  run_id <- paste0("gmd_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_",
                    gsub("[^A-Za-z0-9_-]", "_", Sys.getenv("PBS_JOBID", as.character(Sys.getpid()))))
  receipt_dir <- file.path(root, "runs", run_id)
  dir.create(receipt_dir, recursive = TRUE)
  lock <- file.path(root, "gmd_recalculation.lock")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Another GMD CSV run is active: ", lock)
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  writeLines(c(run_id, Sys.info()[["nodename"]]), file.path(lock, "owner.txt"))
  started <- Sys.time()
  writeLines(c(paste("run_id:", run_id), paste("host:", Sys.info()[["nodename"]]),
               paste("started:", format(started, "%Y-%m-%dT%H:%M:%S%z")),
               "input_set: current", "scenario_family: non-_No GMD",
               "random_seed: 20260918"), file.path(receipt_dir, "run.txt"))
  message("GMD CSV run receipt: ", receipt_dir)

  years <- list(SSP2_BaU_NoCC = c(2010L, 2020L, 2030L, 2050L, 2100L),
                 SSP2_500C_CACN_NoCC = c(2030L, 2050L, 2100L))
  inventory <- do.call(rbind, lapply(names(years), function(scenario) {
    nflow_validate_scenario_inputs("../data", scenario, years[[scenario]], input_set = "current")
  }))
  extra_inputs <- c("data_prep.gdx", "FUBC_1_to_9_data.csv", "region_iso_17.map",
                    "FAOSTAT_data_en_10-10-2024.csv", "UNSD_Methodology.csv",
                    "IFADATA_Plant_Nutrition_query.csv", "0505PRECTOT_test.nc4",
                    "FAOSTAT_feed.csv", "FAOSTAT_livstock2010.csv", "WAFCT_2019.csv")
  extra_paths <- file.path("../data", extra_inputs)
  if (any(!file.exists(extra_paths))) stop("Common model inputs are missing.")
  paths <- unique(c(inventory$path, normalizePath(extra_paths, winslash = "/")))
  # The complete input list is captured before computation and checked again.
  info <- file.info(paths)
  input_manifest <- data.frame(path = paths, size_bytes = info$size,
                               modified_at = format(info$mtime, "%Y-%m-%dT%H:%M:%S%z"),
                               md5 = unname(tools::md5sum(paths)), stringsAsFactors = FALSE)
  utils::write.csv(inventory, file.path(receipt_dir, "scenario_input_manifest.csv"), row.names = FALSE)
  utils::write.csv(input_manifest, file.path(receipt_dir, "input_manifest.csv"), row.names = FALSE)
  snapshot_dir <- file.path(receipt_dir, "code_snapshot")
  dir.create(snapshot_dir)
  code_files <- c("run_gmd_grid_csv.R", "Make_Result_csv.r", "RawDataProcess.R",
                  "grid_emissions_csv.R", "input_data_config.R", "manure_future_helpers.R")
  stopifnot(all(file.copy(code_files, snapshot_dir)))

  # Preserve the small result files that the established GMD calculation updates.
  backup_dir <- file.path(receipt_dir, "previous_results")
  relative_files <- c(
    unlist(lapply(c("../data", "../output"), function(directory) {
      file.path(directory, c("Result.csv", "OUTgas_species.csv", "OUTgas_species_17regions.csv",
                             "OUTgas_species_summary.csv", "OUTgas_species_validation.csv"))
    })),
    file.path("../../VISIToRN/Data_pd", c("OUTleadis2010.rdat", "OUTleadis2030.rdat",
                 "OUTleadis2050.rdat", "OUTleadis2100.rdat", "OUTleadis2030mit.rdat",
                 "OUTleadis2050mit.rdat", "OUTleadis2100mit.rdat")),
    list.files("../output/manure_diagnostics", full.names = TRUE),
    unlist(lapply(c("gmd_baseline", "gmd_500c"), function(id) {
      list.files(file.path(root, id), full.names = TRUE)
    }))
  )
  relative_files <- relative_files[file.exists(relative_files)]
  if (length(relative_files)) {
    dir.create(backup_dir)
    backup_manifest <- data.frame(original = normalizePath(relative_files, winslash = "/"),
                                   backup = sprintf("%03d_%s", seq_along(relative_files), basename(relative_files)))
    stopifnot(all(file.copy(relative_files, file.path(backup_dir, backup_manifest$backup))))
    utils::write.csv(backup_manifest, file.path(backup_dir, "manifest.csv"), row.names = FALSE)
  }
  # Keep the previously exported 2020 data in this run's backup only.
  excluded_outputs <- list.files(file.path(root, "gmd_baseline"),
    pattern = "^grid_emissions.*_2020[.](csv|rdat)$", full.names = TRUE)
  if (length(excluded_outputs)) {
    stopifnot(all(file.rename(excluded_outputs,
      file.path(backup_dir, paste0("excluded_", basename(excluded_outputs))))))
  }
  set.seed(20260918L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  message("Starting GMD nitrogen-flow recalculation and grid CSV output.")
  sys.source("Make_Result_csv.r", envir = globalenv())
  if (any(!OUTgas_species_validation$Pass)) stop("The established GMD species reconciliation failed.")

  validation <- list()
  for (index in seq_len(nrow(run_table_result))) {
    specification <- run_table_result[index, ]
    id <- if (specification$SCENARIOset == BASE_SCENARIOset) "gmd_baseline" else "gmd_500c"
    year <- as.integer(specification$YEAR)
    directory <- file.path(root, id)
    csv_path <- file.path(directory, paste0("grid_emissions_", year, ".csv"))
    cache_path <- file.path(directory, paste0("grid_emissions_source_", year, ".rdat"))
    table <- utils::read.csv(csv_path, stringsAsFactors = FALSE, colClasses = c(G = "character"))
    cache <- new.env(parent = emptyenv()); load(cache_path, envir = cache)
    expected <- nflow_build_grid_emissions(cache, year, specification$SCENARIOset, id,
                                          if (id == "gmd_baseline") "GMD Baseline" else "GMD 500C")
    if (!isTRUE(all.equal(table, expected, tolerance = 1e-12, check.attributes = FALSE))) {
      stop("CSV and saved grid source differ: ", id, " / ", year)
    }
    columns <- grep("_TgN_yr$", names(table), value = TRUE)
    scalars <- OUTgas_species_all_unrounded[
      OUTgas_species_all_unrounded$SCENARIOset == specification$SCENARIOset &
        as.character(OUTgas_species_all_unrounded$YEAR) == as.character(year), , drop = FALSE]
    for (column in columns) {
      species <- sub("_.*$", "", column)
      if (column == "NH3_total_TgN_yr") species <- "NH3_agriculture_total"
      actual <- sum(table[[column]])
      reference <- NA_real_
      if (column == "NH3_others_TgN_yr") {
        row <- scalars[scalars$Species %in% c("NH3_MMS", "NH3_direct_excretion"), , drop = FALSE]
        if (nrow(row) != 2L) stop("GMD NH3 others global output is incomplete.")
        reference <- sum(row$Total)
        nflow_assert_emission_equal(actual, reference, paste(id, year, column, "global output"))
      } else if (nrow(scalars)) {
        row <- scalars[scalars$Species == species, , drop = FALSE]
        if (nrow(row) != 1L) stop("GMD global output is not unique.")
        land <- if (grepl("_cropland_", column)) "Cropland" else
          if (grepl("_pasture_", column)) "Pasture" else "Total"
        reference <- row[[land]]
        nflow_assert_emission_equal(actual, reference, paste(id, year, column, "global output"))
      }
      validation[[length(validation) + 1L]] <- data.frame(
        scenario_id = id, raw_scenario = specification$SCENARIOset, year = year,
        grids = nrow(table), column = column, csv_total_TgN_yr = actual,
        model_global_total_TgN_yr = reference,
        absolute_gap = if (is.finite(reference)) abs(actual - reference) else NA_real_,
        status = "passed", stringsAsFactors = FALSE)
    }
    if (anyDuplicated(table$G) || any(table$year != year) ||
        any(table$raw_scenario != specification$SCENARIOset) ||
        !identical(names(table), nflow_grid_emission_columns())) {
      stop("Invalid CSV row identifiers.")
    }
    rm(table, cache, expected)
    invisible(gc(verbose = FALSE))
  }
  validation <- do.call(rbind, validation)
  utils::write.csv(validation, file.path(receipt_dir, "grid_csv_validation.csv"), row.names = FALSE, na = "")
  if (!identical(unname(tools::md5sum(paths)), input_manifest$md5)) stop("An input file changed during the run.")
  outputs <- unlist(lapply(c("gmd_baseline", "gmd_500c"), function(id) {
    list.files(file.path(root, id), full.names = TRUE)
  }))
  output_info <- file.info(outputs)
  utils::write.csv(data.frame(path = outputs, size_bytes = output_info$size,
                              md5 = unname(tools::md5sum(outputs))),
                   file.path(receipt_dir, "output_manifest.csv"), row.names = FALSE)
  finished <- Sys.time()
  writeLines(c(paste("run_id:", run_id), "status: completed", "csv_schema_version: 2",
               paste("scenario_years:", nrow(run_table_result)),
               paste("started:", format(started, "%Y-%m-%dT%H:%M:%S%z")),
               paste("finished:", format(finished, "%Y-%m-%dT%H:%M:%S%z")),
               paste("elapsed_minutes:", round(as.numeric(difftime(finished, started, units = "mins")), 2)),
               "input_checksums: unchanged", "grid_csv_validation: passed"),
             file.path(receipt_dir, "COMPLETED.txt"))
  message("GMD recalculation and all seven grid-emission CSVs completed: ", receipt_dir)
}

run_gmd_grid_csv()
