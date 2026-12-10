# Orchestrate the current NflowModel_Int_0 GMD scripts.
# All stages share .GlobalEnv because figures/decomposition use prior objects.
run_gmd_workflow <- function(root) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!nzchar(Sys.getenv("GAMS_DIR"))) {
    stop("Set GAMS_DIR to the installed GAMS directory before running.")
  }
  original_wd <- getwd()
  on.exit(setwd(original_wd), add = TRUE)
  nflow_dir <- file.path(root, "NflowModel", "R")
  river_dir <- file.path(root, "VISIToRN")
  dir.create(file.path(root, "NflowModel", "output"), recursive = TRUE,
             showWarnings = FALSE)
  dir.create(file.path(river_dir, "output"), recursive = TRUE,
             showWarnings = FALSE)
  stages <- c("Make_Result_csv.r", "Visualization_Nmodel_newstyle.r",
              "VISIToRN_input.r", "Deco2.R")
  for (stage in stages) {
    setwd(if (stage == "Deco2.R") river_dir else nflow_dir)
    message("GMD stage: ", stage)
    source(file.path(nflow_dir, stage), local = .GlobalEnv)
  }
  # Deco2 writes the combined panel. Also export its existing single-case plots.
  for (scenario in c("BaU", "500C")) {
    plot_differential_decomposition_top14(scenario, out_dir = "output")
  }
  message("GMD workflow completed. Check outputs and scientific diagnostics.")
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(script_arg) != 1L) stop("Cannot identify the launcher path.")
  script_path <- normalizePath(sub("^--file=", "", script_arg),
                               winslash = "/", mustWork = TRUE)
  # This entry point lives in <repository>/NflowModel/R/.
  run_gmd_workflow(file.path(dirname(script_path), "..", ".."))
}
