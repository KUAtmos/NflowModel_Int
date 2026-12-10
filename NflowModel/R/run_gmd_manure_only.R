options(warn = 1)

script_argument <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_argument) != 1L) {
  stop("Could not determine the path of run_gmd_manure_only.R.")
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
setwd(r_dir)

required_packages <- c(
  "Amelia", "cowplot", "dplyr", "forcats", "gdxrrw", "ggplot2",
  "ggrepel", "ncdf4", "patchwork", "purrr", "readr",
  "rnaturalearth", "rnaturalearthdata", "scales", "sf", "stringr",
  "terra", "tibble", "tidyr", "viridisLite"
)

# Load compiled package namespaces before opening the Cairo device.  On this
# cluster, loading Cairo first can resolve shared libraries in an order that
# makes otherwise installed packages appear unavailable on hpc_c01.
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
  package_error_lines <- paste0(
    "  - ", failed_packages, ": ", package_errors[failed_packages]
  )
  stop(
    "R package preflight failed:\n",
    paste(package_error_lines, collapse = "\n")
  )
}
message("R package preflight passed: ", paste(required_packages, collapse = ", "))

# Compute nodes have no X11 display.  Force R's built-in Cairo bitmap device
# so every ggsave() and png() call in the sourced plotting scripts works in a
# headless PBS job.
if (.Platform$OS.type != "windows") {
  if (!isTRUE(capabilities("cairo"))) {
    stop(
      "This R installation has no Cairo graphics support. ",
      "A headless PNG device is required on the compute node."
    )
  }
  options(bitmapType = "cairo")

  graphics_test_file <- tempfile(fileext = ".png")
  graphics_test <- try(
    {
      grDevices::png(
        filename = graphics_test_file,
        width = 128,
        height = 128,
        type = "cairo"
      )
      graphics::par(mar = rep(0, 4))
      graphics::plot.new()
      grDevices::dev.off()
    },
    silent = TRUE
  )
  if (grDevices::dev.cur() > 1L) {
    grDevices::dev.off()
  }
  unlink(graphics_test_file)
  if (inherits(graphics_test, "try-error")) {
    stop(
      "Cairo PNG preflight failed before the N-flow calculation: ",
      conditionMessage(attr(graphics_test, "condition"))
    )
  }
  message("Headless graphics preflight passed: bitmapType=cairo")
}

run_stage <- function(label, file) {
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
run_stage("N-flow calculation and CSV export", file.path(r_dir, "Make_Result_csv.r"))

# Visualization_Nmodel_newstyle.r consumes the per-case objects assembled by
# Make_Result_csv.r, so both must run in this same R session.
setwd(r_dir)
run_stage(
  "N-flow visualization",
  file.path(r_dir, "Visualization_Nmodel_newstyle.r")
)

# VISIToRN_input.r moves its working directory to VISIToRN and runs
# Run_VISIToRN.r. Deco.R expects that VISIToRN working directory.
setwd(r_dir)
run_stage("VISIToRN input, river calculation, and plots", file.path(r_dir, "VISIToRN_input.r"))
setwd(visitorn_dir)
run_stage("Basin aggregation and decomposition plots", file.path(r_dir, "Deco.R"))

pipeline_end <- Sys.time()
completion_file <- file.path(
  project_root,
  "NflowModel",
  "output",
  "gmd_manure_only_pipeline_completed.txt"
)
writeLines(
  c(
    paste("started:", format(pipeline_start, tz = "Asia/Tokyo")),
    paste("finished:", format(pipeline_end, tz = "Asia/Tokyo")),
    paste(
      "elapsed_minutes:",
      round(as.numeric(difftime(pipeline_end, pipeline_start, units = "mins")), 1)
    ),
    "scenarios: SSP2_BaU_NoCC, SSP2_500C_CACN_NoCC",
    "method: old model with future-livestock-density manure update only"
  ),
  completion_file
)
message("Pipeline completed. Completion record: ", completion_file)
