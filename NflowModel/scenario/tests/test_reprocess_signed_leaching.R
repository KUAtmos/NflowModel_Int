# Small end-to-end fixtures only: never read or recalculate production grids.
script_argument <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_argument[[1]])
test_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
scenario_dir <- normalizePath(file.path(test_dir, ".."), winslash = "/")
extension_path <- file.path(scenario_dir, "R", "scenario_extensions.R")
source(extension_path)
source(file.path(scenario_dir, "reprocess_signed_leaching.R"))

expect_equal <- function(actual, expected, tolerance = 1e-10) {
  if (!isTRUE(all.equal(actual, expected, tolerance = tolerance))) {
    stop("Unexpected result: ", paste(actual, collapse = ", "),
         "; expected: ", paste(expected, collapse = ", "))
  }
}
expect_error <- function(expression, pattern = NULL) {
  error <- tryCatch({ force(expression); NULL }, error = identity)
  if (is.null(error)) stop("Expected an error but the operation succeeded.")
  if (!is.null(pattern) && !grepl(pattern, conditionMessage(error))) {
    stop("Unexpected error: ", conditionMessage(error))
  }
  invisible(error)
}
load_environment <- function(path) {
  env <- new.env(parent = baseenv())
  load(path, envir = env)
  env
}
hash_tree <- function(directory) {
  paths <- sort(list.files(directory, full.names = TRUE, recursive = TRUE))
  paths <- paths[!file.info(paths)$isdir]
  tools::md5sum(paths)
}

run_tests <- function() {
  fixtures <- character()
  on.exit({
    # Every removable directory was uniquely created immediately below R's
    # session temp directory. Never clean a repository or caller-owned path.
    session_temp <- normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
    for (path in fixtures) {
      resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
      stopifnot(identical(dirname(resolved), session_temp))
      unlink(resolved, recursive = TRUE)
    }
  }, add = TRUE)

  make_fixture <- function() {
    repository <- tempfile("signed-leaching-test-", tmpdir = tempdir())
    dir.create(repository)
    fixtures <<- c(fixtures, repository)
    code_dir <- file.path(repository, "NflowModel/scenario/R")
    dir.create(code_dir, recursive = TRUE)
    stopifnot(file.copy(extension_path, file.path(code_dir, "scenario_extensions.R")))
    source_root <- file.path(repository, "NflowModel/output/no8_livavg_20261006")
    dir.create(source_root, recursive = TRUE)
    writeLines(c("status=completed", "case_count=8", "case_year_count=25"),
               file.path(source_root, "CALCULATION_COMPLETED.txt"))
    raw_cases <- c(baseline = "SSP2_BaU_NoCC_No", `500c` = "SSP2_500C_CACN_NoCC_No",
                   demfwr = "SSP2_BaU_DEMFWR_No", nue = "SSP2_BaU_NoCC_No",
                   `500c_demfwr` = "SSP2_500C_CACN_DEMFWR_No",
                   `500c_nue` = "SSP2_500C_CACN_NoCC_No",
                   demfwr_nue = "SSP2_BaU_DEMFWR_No",
                   `500c_demfwr_nue` = "SSP2_500C_CACN_DEMFWR_No")
    for (case in signed_cases) {
      directory <- file.path(source_root, "scenarios", case)
      dir.create(directory, recursive = TRUE)
      is_nue <- case %in% signed_nue_cases
      summaries <- list()
      years <- signed_years(case)
      for (year in years) {
        grid <- data.frame(
          # Numeric-looking identifiers must survive the quoted CSV roundtrip.
          G = c("10001", "10002"), YEMF = rep(year, 2L),
          input_crop = c(0.8, 0.2), input_pas = c(0.2, 0.1),
          input_total = c(1.0, 0.3),
          crop_n = c(0.4, 0.18), residue_n = c(0.1, 0.08),
          pasture_n = c(0.1, 0.12), gas_crop = c(0.1, 0.1),
          gas_pas = c(0.03, 0.03), gas_total = c(0.13, 0.13),
          fertilizer = c(0.5, 0.1), policy_label = c("kept", "kept"),
          stringsAsFactors = FALSE
        )
        grid <- calculate_signed_leaching(grid)
        if (is_nue) {
          grid$leach_crop <- pmax(grid$leach_crop, 0)
          grid$leach_pas <- pmax(grid$leach_pas, 0)
          grid$leach_total <- grid$leach_crop + grid$leach_pas
        }
        output <- with(grid, crop_n + residue_n + pasture_n + gas_total + leach_total)
        summary <- data.frame(
          scenario_name = case, year = year,
          nitrogen_input_total = sum(grid$input_total),
          leaching_crop = sum(grid$leach_crop),
          leaching_pasture = sum(grid$leach_pas),
          leaching_total = sum(grid$leach_total),
          nitrogen_output_total = sum(output),
          nitrogen_balance_gap = sum(grid$input_total - output),
          fixed_gas_total = sum(grid$gas_total),
          # In production this column is entirely NA_real_, even in NUE cases.
          # read.csv without explicit classes would infer logical NA instead.
          manure_recycling_target = NA_real_,
          nue_target = if (is_nue) 0.7 else NA_real_,
          stringsAsFactors = FALSE
        )
        summaries[[as.character(year)]] <- summary
        env <- new.env(parent = baseenv())
        env$scenario_audit <- grid
        env$scenario_summary <- summary
        env$OUTleadis <- grid_output(grid, "leach_total", "OUTleagrid")
        env$OUTleacropdis <- grid_output(grid, "leach_crop", "OUTleacrop")
        env$OUTleapasdis <- grid_output(grid, "leach_pas", "OUTleagrid")
        env$unrelated_object <- list(label = case, values = matrix(1:6, 2), missing = NA_real_)
        env$fixed_inputs <- grid[, c("G", "fertilizer", "gas_crop", "gas_pas")]
        save(list = ls(env), envir = env, file = file.path(directory, paste0("nflow_", year, ".rdat")))
        save(list = "OUTleadis", envir = env, file = file.path(directory, paste0("OUTleadis", year, ".rdat")))
        write.csv(grid, file.path(directory, paste0("grid_audit_", year, ".csv")), row.names = FALSE)
      }
      write.csv(do.call(rbind, summaries), file.path(directory, "summary.csv"), row.names = FALSE)
      write.csv(data.frame(scenario_name = case, raw_scenario = unname(raw_cases[[case]]),
                           scenario_air_pollution = FALSE, scenario_nue = is_nue,
                           years = paste(years, collapse = ",")),
                file.path(directory, "manifest.csv"), row.names = FALSE)
      write.csv(data.frame(scenario_name = case, status = "completed", completed_at = "test-source"),
                file.path(directory, "completion.csv"), row.names = FALSE)
      writeLines(c(paste0("SCENARIO_NAME=", case), "FIXED_SETTING=keep"), file.path(directory, "scenario.env"))
      writeLines("Extra source file retained byte-for-byte.", file.path(directory, "unchanged.txt"))
    }
    list(repository = repository, source = source_root,
         target = file.path(repository, "NflowModel/output/no8_signed_leaching_20261006"),
         exports = file.path(repository, "VISIToRN/Data_pd/no8_signed_leaching_20261006/scenarios"))
  }

  fixture <- make_fixture()
  before <- hash_tree(fixture$source)
  stopifnot(isTRUE(signed_reprocess_main(fixture$repository, preflight = TRUE)),
            !dir.exists(fixture$target), !dir.exists(fixture$exports))
  report <- signed_reprocess_main(fixture$repository)
  stopifnot(nrow(report) == 25L, sum(report$nue_reprocessed) == 12L,
            setequal(report$scenario, signed_cases),
            all(report$negative_crop_grids == 1L),
            all(report$negative_pasture_grids == 1L),
            all(report$fixed_flow_columns_unchanged))
  expect_equal(report$removed_zero_clipping[report$nue_reprocessed], rep(0.21, 12L))
  expect_equal(report$removed_zero_clipping[!report$nue_reprocessed], rep(0, 13L))
  stopifnot(identical(before, hash_tree(fixture$source)))
  marker <- readLines(file.path(fixture$target, "CALCULATION_COMPLETED.txt"))
  stopifnot(all(c("status=completed", "case_count=8", "case_year_count=25",
                  "nue_reprocessed_case_years=12", "gas_context_changed=off") %in% marker))
  stopifnot(file.exists(file.path(fixture$target, "signed_leaching_validation.csv")),
            file.exists(file.path(fixture$target, "source_checksums.csv")))
  for (case in signed_cases) {
    src <- file.path(fixture$source, "scenarios", case)
    dst <- file.path(fixture$target, "scenarios", case)
    stopifnot(identical(unname(tools::md5sum(file.path(src, "unchanged.txt"))),
                        unname(tools::md5sum(file.path(dst, "unchanged.txt")))))
    for (year in signed_years(case)) {
      old_path <- file.path(src, paste0("nflow_", year, ".rdat"))
      new_path <- file.path(dst, paste0("nflow_", year, ".rdat"))
      old <- load_environment(old_path)
      fresh <- load_environment(new_path)
      stopifnot(setequal(ls(old), ls(fresh)),
                identical(fresh$unrelated_object, old$unrelated_object),
                identical(fresh$fixed_inputs, old$fixed_inputs))
      if (!case %in% signed_nue_cases) {
        stopifnot(identical(unname(tools::md5sum(old_path)), unname(tools::md5sum(new_path))))
      }
      keep <- setdiff(names(old$scenario_audit), c("leach_crop", "leach_pas", "leach_total"))
      stopifnot(identical(old$scenario_audit[keep], fresh$scenario_audit[keep]),
                is.character(fresh$scenario_audit$G))
      expect_equal(fresh$scenario_audit$leach_crop, c(0.2, -0.16))
      expect_equal(fresh$scenario_audit$leach_pas, c(0.07, -0.05))
      expect_equal(fresh$OUTleadis$OUTleagrid, c(0.27, -0.21))
      expect_equal(fresh$scenario_summary$leaching_total, 0.06)
      expect_equal(fresh$scenario_summary$nitrogen_balance_gap, 0)
      export_path <- file.path(fixture$exports, case, paste0("OUTleadis", year, ".rdat"))
      stopifnot(identical(unname(tools::md5sum(file.path(dst, paste0("OUTleadis", year, ".rdat")))),
                          unname(tools::md5sum(export_path))))
    }
  }
  expect_error(signed_reprocess_main(fixture$repository), "already exists")
  stopifnot(identical(before, hash_tree(fixture$source)))

  partial <- make_fixture()
  write.csv(data.frame(scenario_name = "nue", status = "running"),
            file.path(partial$source, "scenarios/nue/completion.csv"), row.names = FALSE)
  expect_error(signed_reprocess_main(partial$repository, preflight = TRUE))
  stopifnot(!dir.exists(partial$target), !dir.exists(partial$exports))

  missing <- make_fixture()
  unlink(file.path(missing$source, "scenarios/500c/nflow_2050.rdat"))
  expect_error(signed_reprocess_main(missing$repository, preflight = TRUE), "Incomplete source")
  stopifnot(!dir.exists(missing$target), !dir.exists(missing$exports))

  root_partial <- make_fixture()
  writeLines(c("status=running", "case_count=8"), file.path(root_partial$source, "CALCULATION_COMPLETED.txt"))
  expect_error(signed_reprocess_main(root_partial$repository, preflight = TRUE))
  stopifnot(!dir.exists(root_partial$target))

  existing <- make_fixture()
  dir.create(file.path(existing$target, "scenarios"), recursive = TRUE)
  expect_error(signed_reprocess_main(existing$repository, preflight = TRUE), "already exists")

  existing_export <- make_fixture()
  dir.create(existing_export$exports, recursive = TRUE)
  expect_error(signed_reprocess_main(existing_export$repository, preflight = TRUE), "already exists")

  corrupt <- make_fixture()
  corrupt_path <- file.path(corrupt$source, "scenarios/nue/nflow_2030.rdat")
  corrupt_env <- load_environment(corrupt_path)
  corrupt_env$OUTleadis$OUTleagrid[[1]] <- 999
  save(list = ls(corrupt_env), envir = corrupt_env, file = corrupt_path)
  corrupt_before <- hash_tree(corrupt$source)
  expect_error(signed_reprocess_main(corrupt$repository), "source OUTleadis")
  stopifnot(!file.exists(file.path(corrupt$target, "CALCULATION_COMPLETED.txt")),
            identical(corrupt_before, hash_tree(corrupt$source)))
  expect_error(signed_reprocess_main(corrupt$repository), "already exists")

  # The stand-alone export source must match the full saved environment too.
  # This is especially important for the unchanged non-NUE cases, whose
  # stand-alone files are copied without regenerating their contents.
  stale_export <- make_fixture()
  stale_path <- file.path(stale_export$source, "scenarios/baseline/OUTleadis2010.rdat")
  stale_env <- load_environment(stale_path)
  stale_env$OUTleadis$OUTleagrid[[1]] <- 999
  save(list = "OUTleadis", envir = stale_env, file = stale_path)
  stale_before <- hash_tree(stale_export$source)
  expect_error(signed_reprocess_main(stale_export$repository))
  stopifnot(!file.exists(file.path(stale_export$target, "CALCULATION_COMPLETED.txt")),
            identical(stale_before, hash_tree(stale_export$source)))

  incomplete_env <- new.env(parent = baseenv())
  expect_error(reprocess_signed_environment(incomplete_env, 2030L, TRUE), "incomplete")
  cat("All signed-leaching reprocessor end-to-end tests passed.\n")
}

run_tests()
