# Read-only checks for the dedicated corrected-livestock VISIToRN run.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% c(2L, 3L) || !args[[2]] %in% c("preflight", "completed")) {
  stop("Usage: check_no8_livavg_visitorn.R REPOSITORY preflight|completed [RUN_FAMILY]")
}
run_family <- if (length(args) == 3L) args[[3]] else "no8_livavg_20261006"
if (!run_family %in% c("no8_livavg_20261006", "no8_signed_leaching_20261006",
                      "no8_gas_context_20261006")) {
  stop("RUN_FAMILY must name a reviewed eight-case result family.")
}
repo <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
phase <- args[[2]]
source_root <- file.path(repo, "NflowModel/output", run_family, "scenarios")
visit_dir <- file.path(repo, "VISIToRN")
output_root <- file.path(visit_dir, "output", run_family)
cat("Checking result family:", run_family, "\n")
cases <- c("baseline", "500c", "demfwr", "nue", "500c_demfwr", "500c_nue",
           "demfwr_nue", "500c_demfwr_nue")
raw <- c("SSP2_BaU_NoCC_No", "SSP2_500C_CACN_NoCC_No", "SSP2_BaU_DEMFWR_No",
         "SSP2_BaU_NoCC_No", "SSP2_500C_CACN_DEMFWR_No",
         "SSP2_500C_CACN_NoCC_No", "SSP2_BaU_DEMFWR_No", "SSP2_500C_CACN_DEMFWR_No")
names(raw) <- cases
years_for <- function(case) if (case == "baseline") c(2010L, 2030L, 2050L, 2100L) else c(2030L, 2050L, 2100L)
read_table <- function(path) utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
require_file <- function(path) {
  info <- file.info(path)
  if (anyNA(info$size) || any(info$size <= 0)) stop("Missing or empty file: ", paste(path, collapse = ", "))
  invisible(path)
}
linux_path <- function(path) sub("^[A-Za-z]:/data/", "/data/", gsub("\\\\", "/", path))
as_flag <- function(value) tolower(as.character(value)) %in% c("true", "t", "1", "on", "yes")
split_years <- function(value) as.integer(strsplit(as.character(value), ",", fixed = TRUE)[[1]])
observed <- basename(list.dirs(source_root, recursive = FALSE, full.names = TRUE))
if (!setequal(observed, cases)) stop("Source root must contain exactly the reviewed eight scenarios.")

for (case in cases) {
  directory <- file.path(source_root, case)
  required <- file.path(directory, c("completion.csv", "manifest.csv"))
  require_file(required)
  complete <- read_table(required[[1]])
  manifest <- read_table(required[[2]])
  stopifnot(nrow(complete) == 1L, complete$status == "completed", complete$scenario_name == case,
            nrow(manifest) == 1L, manifest$scenario_name == case, manifest$raw_scenario == raw[[case]],
            !as_flag(manifest$scenario_gmd_inputs), !as_flag(manifest$scenario_air_pollution),
            identical(split_years(manifest$years), years_for(case)),
            identical(split_years(complete$years), years_for(case)))
  for (year in years_for(case)) {
    require_file(file.path(directory, c(paste0("OUTleadis", year, ".rdat"), paste0("grid_audit_", year, ".csv"))))
  }
}
cat("PASS: exact eight _No scenarios; 25 source case-years including new baseline 2010.\n")

helpers <- new.env(parent = globalenv())
sys.source(file.path(visit_dir, "scenario/R/visitorn_scenario_functions.R"), envir = helpers)
parameter <- eval(formals(helpers$run_visitorn_routing)$par_fit)
stopifnot(isTRUE(all.equal(parameter, c(940.7691253, 12.04265895, 2.959583837), tolerance = 1e-12)))
cat("Calibrated parameters:", paste(parameter, collapse = ", "), "\n")
require_file(file.path(visit_dir, c("VISIToRN_func.R", "rivnum05.asc", "rivnum05.txt", "trip_0.5x0.5.nc")))
require_file(file.path(visit_dir, "Data_pd", paste0(c("LandMask_Loop", "DistMat", "VISITro_nat_ag", "RivArea", "HumanN_future", "dat_tas", "dat_dir"), ".rdat")))

natural_count <- 0L
for (land_scenario in unique(raw)) {
  natural_years <- if (land_scenario == raw[["baseline"]]) c(2010L, 2030L, 2050L, 2100L) else c(2030L, 2050L, 2100L)
  for (year in natural_years) {
    array_path <- helpers$natural_array_path(visit_dir, year, land_scenario, TRUE)
    metadata_path <- sub("\\.rdat$", "_metadata.csv", array_path)
    require_file(c(array_path, metadata_path))
    metadata <- read_table(metadata_path)
    flux_source <- file.path(visit_dir, "visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc")
    plum_source <- file.path(repo, "NflowModel/data", paste0("result_", land_scenario, ".gdx"))
    stopifnot(nrow(metadata) == 1L, metadata$land_scenario == land_scenario, metadata$year == year,
              as_flag(metadata$nmip3), metadata$flux_year == 2010L,
              linux_path(metadata$natural_nc) == linux_path(flux_source),
              linux_path(metadata$aim_plum_file) == linux_path(plum_source),
              linux_path(metadata$output_file) == linux_path(array_path))
    source_paths <- c(flux_source, plum_source, file.path(repo, "NflowModel/data/data_prep.gdx"),
                      file.path(visit_dir, "scenario/prepare_natural_inputs.R"),
                      file.path(visit_dir, "scenario/R/visitorn_scenario_functions.R"))
    require_file(source_paths)
    # safe_save_rdata deliberately preserves the file when regenerated bytes
    # have the same MD5. Its old mtime is therefore not a stale-data signal;
    # the metadata timestamp records the successful regeneration instead.
    verified_at <- as.POSIXct(metadata$created_at, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
    if (is.na(verified_at) || as.numeric(verified_at) < max(as.numeric(file.info(source_paths)$mtime))) {
      stop("Natural input provenance predates its source: ", array_path)
    }
    natural <- helpers$load_single_array(array_path)
    stopifnot(identical(dim(natural), c(720L, 360L, 12L)), all(is.finite(natural)))
    stopifnot(isTRUE(all.equal(mean(apply(natural, 3L, sum)), metadata$natural_mean_daily_kg_n,
                              tolerance = 1e-10)))
    cat("Natural input:", land_scenario, year, "MD5", unname(tools::md5sum(array_path)), "\n")
    rm(natural)
    natural_count <- natural_count + 1L
  }
}
stopifnot(natural_count == 13L)
cat("PASS: 13 natural input arrays, _No land-cover provenance, fixed 2010 NMIP3 flux.\n")

if (phase == "completed") {
  for (case in cases) {
    for (year in years_for(case)) {
      case_dir <- file.path(output_root, "scenarios", case)
      require_file(file.path(case_dir, "tables", c(paste0("routing_metadata_", year, ".csv"), paste0("river_load_", year, ".csv"), paste0("concentration_summary_", year, ".csv"))))
      require_file(file.path(case_dir, "raw", year, "routing_output.rdat"))
      require_file(file.path(case_dir, "figures", year, c("cumulative_n_outflow.png", "concentration_threshold_ratio.png")))
      river <- read_table(file.path(case_dir, "tables", paste0("river_load_", year, ".csv")))
      stopifnot(nrow(river) > 0L, all(is.finite(river$n_load_kg)), all(river$year == year))
    }
  }
  comparison_dirs <- list.dirs(file.path(output_root, "comparisons"), recursive = FALSE, full.names = TRUE)
  eight_case_dirs <- comparison_dirs[vapply(comparison_dirs, function(directory) {
    path <- file.path(directory, "comparison_manifest.csv")
    file.exists(path) && setequal(read_table(path)$scenario_name, cases)
  }, logical(1))]
  stopifnot(length(eight_case_dirs) == 1L)
  require_file(file.path(eight_case_dirs, "figures", c("total_river_load_comparison.png", "top14_river_load_comparison.png")))
  comparison <- read_table(file.path(eight_case_dirs, "tables/river_load_comparison.csv"))
  for (case in cases) stopifnot(setequal(unique(comparison$year[comparison$scenario_name == case]), c(2010L, 2030L, 2050L, 2100L)))
  cat("PASS: 25 completed routing cases and 8-scenario comparison figures including common 2010.\n")
}
cat("Dedicated VISIToRN", phase, "checks passed.\n")
