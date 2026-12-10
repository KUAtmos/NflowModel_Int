script_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  stop("Could not determine the path of validate_leaching_arrays.R.")
}

script_file <- normalizePath(
  sub("^--file=", "", script_argument),
  winslash = "/",
  mustWork = TRUE
)
script_dir <- dirname(script_file)
data_dir <- file.path(script_dir, "Data_pd")
output_dir <- file.path(script_dir, "output")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

cases <- data.frame(
  year = c(2010, 2030, 2050, 2100, 2030, 2050, 2100),
  mitigation = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
)

validate_case <- function(year, mitigation) {
  case_suffix <- if (mitigation) paste0(year, "mit") else as.character(year)
  array_name <- paste0("VISITnl_", case_suffix, "_NMIP3")
  natural_name <- paste0("VISITnl_nat_", case_suffix, "_NMIP3")
  array_file <- file.path(data_dir, paste0(array_name, ".rdat"))
  natural_file <- file.path(data_dir, paste0(natural_name, ".rdat"))
  leaching_file <- file.path(data_dir, paste0("OUTleadis", case_suffix, ".rdat"))

  required_files <- c(array_file, natural_file, leaching_file)
  if (!all(file.exists(required_files))) {
    stop(
      "Missing files for ", case_suffix, ": ",
      paste(required_files[!file.exists(required_files)], collapse = ", ")
    )
  }

  array_env <- new.env(parent = emptyenv())
  load(array_file, envir = array_env)
  load(natural_file, envir = array_env)
  load(leaching_file, envir = array_env)

  if (!exists(array_name, envir = array_env, inherits = FALSE)) {
    stop(array_name, " was not found in ", array_file)
  }
  if (!exists(natural_name, envir = array_env, inherits = FALSE)) {
    stop(natural_name, " was not found in ", natural_file)
  }
  if (!exists("OUTleadis", envir = array_env, inherits = FALSE)) {
    stop("OUTleadis was not found in ", leaching_file)
  }

  combined <- get(array_name, envir = array_env)
  natural <- get(natural_name, envir = array_env)
  outlea <- get("OUTleadis", envir = array_env)

  dimension_ok <-
    identical(dim(combined), c(720L, 360L, 12L)) &&
    identical(dim(natural), c(720L, 360L, 12L))
  finite_ok <- all(is.finite(combined)) && all(is.finite(natural))
  nonnegative_ok <- all(combined >= 0) && all(natural >= 0)

  outlea_case <- outlea[
    as.character(outlea$YEMF) == as.character(year),
    ,
    drop = FALSE
  ]
  if (nrow(outlea_case) == 0L || !"OUTleagrid" %in% names(outlea_case)) {
    stop("No OUTleagrid data for ", case_suffix)
  }

  raw_values <- as.numeric(outlea_case$OUTleagrid)
  raw_finite_ok <- all(is.finite(raw_values))
  raw_nonnegative_ok <- all(raw_values >= 0)
  raw_total_tg_n_yr <- sum(raw_values)
  raw_positive_total_tg_n_yr <- sum(pmax(raw_values, 0))
  raw_negative_count <- sum(raw_values < 0)

  agricultural_total_by_month <- vapply(
    seq_len(12L),
    function(month) {
      sum(combined[, , month] - natural[, , month]) * 365.25 / 1e9
    },
    numeric(1)
  )
  # VISIToRN_input.r applies pmax(natural + agricultural, 0) cell by
  # cell. Consequently, negative agricultural values can be partly or
  # completely clipped, and the agricultural increment in the saved array
  # is bounded by the raw total and the positive-only raw total.
  tolerance <- max(
    1e-6,
    max(abs(c(raw_total_tg_n_yr, raw_positive_total_tg_n_yr))) * 1e-8
  )
  clipping_bounds_ok <-
    all(agricultural_total_by_month >= raw_total_tg_n_yr - tolerance) &&
    all(agricultural_total_by_month <= raw_positive_total_tg_n_yr + tolerance)

  array_info <- file.info(array_file)
  leaching_info <- file.info(leaching_file)
  freshness_ok <- array_info$mtime >= leaching_info$mtime

  data.frame(
    case = case_suffix,
    array_file = basename(array_file),
    array_modified = format(array_info$mtime, tz = "Asia/Tokyo"),
    array_md5 = unname(tools::md5sum(array_file)),
    dimension_ok = dimension_ok,
    finite_ok = finite_ok,
    nonnegative_ok = nonnegative_ok,
    raw_finite_ok = raw_finite_ok,
    raw_nonnegative_ok = raw_nonnegative_ok,
    raw_negative_cell_count = raw_negative_count,
    raw_OUTleagrid_Tg_N_yr = raw_total_tg_n_yr,
    raw_positive_OUTleagrid_Tg_N_yr = raw_positive_total_tg_n_yr,
    array_agricultural_min_Tg_N_yr = min(agricultural_total_by_month),
    array_agricultural_max_Tg_N_yr = max(agricultural_total_by_month),
    clipping_bounds_ok = clipping_bounds_ok,
    freshness_ok = freshness_ok,
    pass = dimension_ok && finite_ok && nonnegative_ok && raw_finite_ok &&
      clipping_bounds_ok && freshness_ok,
    stringsAsFactors = FALSE
  )
}

validation <- do.call(
  rbind,
  Map(validate_case, cases$year, cases$mitigation)
)

validation_file <- file.path(
  output_dir,
  "VISIToRN_leaching_array_validation.csv"
)
write.csv(validation, validation_file, row.names = FALSE)
print(validation)

if (any(!validation$pass)) {
  stop(
    "One or more leaching arrays failed validation. See ",
    validation_file
  )
}

message("All updated VISIToRN leaching arrays passed validation.")
