options(warn = 1)

# Load compiled namespaces before opening a Cairo device.  On hpc_c01, opening
# Cairo first can select the Spack libtiff/libjpeg stack and subsequently make
# tibble.so fail with an undefined jpeg12_read_scanlines symbol.
required_packages <- c(
  "Amelia", "cowplot", "dplyr", "forcats", "gdxrrw", "ggplot2",
  "ggrepel", "ncdf4", "patchwork", "purrr", "readr",
  "rnaturalearth", "rnaturalearthdata", "scales", "sf", "stringr",
  "terra", "tibble", "tidyr", "viridisLite", "fields", "maps",
  "inline", "RcppArmadillo"
)
package_errors <- vapply(
  required_packages,
  function(package_name) {
    tryCatch(
      {
        loadNamespace(package_name)
        ""
      },
      error = function(error) conditionMessage(error)
    )
  },
  character(1),
  USE.NAMES = TRUE
)
failed_packages <- names(package_errors)[nzchar(package_errors)]
if (length(failed_packages) > 0L) {
  stop(
    "Main-process R package preflight failed:\n",
    paste0(
      "  - ", failed_packages, ": ", package_errors[failed_packages],
      collapse = "\n"
    )
  )
}
message("Main-process R package preflight passed.")

# This script runs as a separate R process from the shell preflight, so set and
# test the bitmap backend again here after the compiled namespaces are loaded.
if (.Platform$OS.type != "windows") {
  if (!isTRUE(capabilities("cairo"))) {
    stop("This R installation has no Cairo graphics support.")
  }
  options(bitmapType = "cairo")

  # Test an unqualified png() call in this same process.  The plotting code
  # uses png() without type=, so this verifies the option before the expensive
  # N-flow stage starts.
  graphics_test_file <- tempfile(fileext = ".png")
  grDevices::png(graphics_test_file, width = 64, height = 64)
  graphics::par(mar = rep(0, 4))
  graphics::plot.new()
  grDevices::dev.off()
  if (
    !file.exists(graphics_test_file) ||
      is.na(file.info(graphics_test_file)$size) ||
      file.info(graphics_test_file)$size <= 0
  ) {
    stop("Main-process Cairo PNG preflight failed.")
  }
  unlink(graphics_test_file)
  message("Main-process Cairo PNG preflight passed.")
}

script_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  stop("Could not determine the path of run_deco_calibrated.R.")
}

script_file <- normalizePath(
  sub("^--file=", "", script_argument),
  winslash = "/",
  mustWork = TRUE
)
r_dir <- dirname(script_file)
project_root <- normalizePath(
  file.path(r_dir, "../.."),
  winslash = "/",
  mustWork = TRUE
)
visitorn_dir <- file.path(project_root, "VISIToRN")

run_stage <- function(label, file, working_dir) {
  setwd(working_dir)
  stage_start <- Sys.time()
  message("\n===== ", label, " started at ", format(stage_start), " =====")
  sys.source(file, envir = globalenv())
  stage_end <- Sys.time()
  message(
    "===== ", label, " finished at ", format(stage_end),
    " (", round(as.numeric(difftime(stage_end, stage_start, units = "mins")), 1),
    " min) =====\n"
  )
}

pipeline_start <- Sys.time()

# Deco2.R consumes objects created by both preceding stages. They therefore
# must run in this single R process.
run_stage(
  "N-flow objects for calibrated decomposition",
  file.path(r_dir, "Make_Result_csv.r"),
  r_dir
)
run_stage(
  "Calibrated VISIToRN river calculation",
  file.path(r_dir, "VISIToRN_input.r"),
  r_dir
)
run_stage(
  "Basin aggregation and differential decomposition",
  file.path(r_dir, "Deco2.R"),
  visitorn_dir
)

pipeline_end <- Sys.time()
message(
  "Calibrated decomposition R pipeline finished in ",
  round(as.numeric(difftime(pipeline_end, pipeline_start, units = "mins")), 1),
  " min."
)
