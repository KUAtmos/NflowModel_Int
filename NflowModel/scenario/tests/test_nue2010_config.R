# Exercise the real scenario readers with temp configs. No scientific data or jobs.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1]])
scenario <- dirname(dirname(normalizePath(script, winslash = "/")))
source(file.path(scenario, "R", "scenario_registry.R"))
source(file.path(scenario, "R", "config.R"))
main <- function() {
  p <- tempfile(fileext = ".env")
  on.exit(unlink(p))
  paths <- c("OUTPUT_DIR=outputs/scenarios", "PLOT_OUTPUT_DIR=figures",
             "VISITORN_OUTPUT_DIR=routing/scenarios")
  template <- readLines(file.path(scenario, "scenario_config_ap8_20261113.env"))
  keys <- c("USE_NUE2010_FERTILIZER", "RUN_ALL_NUE", "OUTPUT_DIR", "PLOT_OUTPUT_DIR",
            "VISITORN_OUTPUT_DIR", "SUMMARY_REFERENCE_YEAR", "INCLUDE_RESIDUE_IN_NUE")
  template <- template[!grepl(paste0("^(", paste(keys, collapse = "|"), ")="), template)]
  read_case <- function(switch = NULL, year = 2010, residues = "on") {
    writeLines(c(template, paths, "RUN_ALL_NUE=on",
                 if (!is.null(switch)) paste0("USE_NUE2010_FERTILIZER=", switch),
                 paste0("SUMMARY_REFERENCE_YEAR=", year),
                 paste0("INCLUDE_RESIDUE_IN_NUE=", residues)), p)
    read_scenario_config(p, validate_calculation_files = FALSE)
  }
  old <- read_case()
  off <- read_case("off")
  on <- read_case("on")
  cases <- expand_scenario_cases(on)
  stopifnot(!old$use_nue2010_fertilizer, identical(old, off), on$use_nue2010_fertilizer,
            nrow(cases) == 16L, identical(cases, expand_scenario_cases(off)))
  for (k in c("output_dir", "plot_output_dir", "visitorn_output_dir")) {
    stopifnot(identical(basename(dirname(on[[k]])), "nue2010fert"),
              identical(basename(on[[k]]), basename(off[[k]])))
  }
  stopifnot(inherits(try(read_case("on", 2015), silent = TRUE), "try-error"),
            inherits(try(read_case("on", residues = "off"), silent = TRUE), "try-error"),
            inherits(try(read_case("maybe"), silent = TRUE), "try-error"))
}
main()
message("PASS: default compatibility, 16 independent cases, output isolation and invalid configs")
