# Recalculate only the signed N residual from completed, saved model outputs.
# Do not rerun policy optimization, gas equations, or any upstream model.
signed_cases <- c("baseline", "500c", "demfwr", "nue", "500c_demfwr",
                  "500c_nue", "demfwr_nue", "500c_demfwr_nue")
signed_nue_cases <- c("nue", "500c_nue", "demfwr_nue", "500c_demfwr_nue")
signed_years <- function(case) if (case == "baseline") c(2010L, 2030L, 2050L, 2100L) else c(2030L, 2050L, 2100L)
signed_read_csv <- function(path) read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
signed_column_classes <- function(frame) vapply(frame, function(column) {
  if (is.character(column)) "character" else if (is.logical(column)) "logical" else if (is.integer(column)) "integer" else "numeric"
}, character(1))
signed_equal <- function(a, b, label, tolerance = 1e-10) {
  if (!isTRUE(all.equal(a, b, tolerance = tolerance, check.attributes = FALSE))) {
    stop("Signed-leaching validation failed: ", label)
  }
}
signed_save <- function(env, object_names, path) {
  if (file.exists(path)) stop("Refusing to overwrite: ", path)
  temporary <- tempfile(".signed-", tmpdir = dirname(path))
  on.exit(if (file.exists(temporary)) unlink(temporary), add = TRUE)
  save(list = object_names, envir = env, file = temporary)
  if (!file.rename(temporary, path)) stop("Could not install: ", path)
}
signed_copy <- function(source, destination) {
  if (file.exists(destination) || !file.copy(source, destination, overwrite = FALSE)) {
    stop("Could not copy to a fresh destination: ", destination)
  }
  if (unname(tools::md5sum(source)) != unname(tools::md5sum(destination))) {
    stop("Copy checksum mismatch: ", destination)
  }
}

reprocess_signed_environment <- function(env, year, is_nue) {
  required <- c("scenario_audit", "scenario_summary", "OUTleadis", "OUTleacropdis", "OUTleapasdis")
  if (!all(vapply(required, exists, logical(1), envir = env, inherits = FALSE))) {
    stop("The saved environment is incomplete.")
  }
  old <- env$scenario_audit
  fields <- c("input_crop", "input_pas", "input_total", "crop_n", "residue_n",
              "pasture_n", "gas_crop", "gas_pas", "gas_total", "leach_crop", "leach_pas", "leach_total")
  stopifnot(nrow(old) > 0L, !anyDuplicated(old$G), all(old$YEMF == year),
            all(vapply(old[fields], function(x) all(is.finite(x)), logical(1))))
  mappings <- list(OUTleadis = c("leach_total", "OUTleagrid"),
                   OUTleacropdis = c("leach_crop", "OUTleacrop"),
                   OUTleapasdis = c("leach_pas", "OUTleagrid"))
  for (name in names(mappings)) {
    spec <- mappings[[name]]
    signed_equal(env[[name]], grid_output(old, spec[[1]], spec[[2]]), paste("source", name))
  }
  fresh <- calculate_signed_leaching(old)
  changed <- c("leach_crop", "leach_pas", "leach_total")
  if (is_nue) {
    signed_equal(old$leach_crop, pmax(fresh$leach_crop, 0), "source NUE crop zero clipping")
    signed_equal(old$leach_pas, pmax(fresh$leach_pas, 0), "source NUE pasture zero clipping")
    stopifnot(identical(old[setdiff(names(old), changed)], fresh[setdiff(names(old), changed)]))
    env$scenario_audit <- fresh
    for (name in names(mappings)) {
      spec <- mappings[[name]]
      env[[name]] <- grid_output(fresh, spec[[1]], spec[[2]])
    }
    previous_summary <- env$scenario_summary
    stopifnot(nrow(previous_summary) == 1L, previous_summary$year == year)
    summary <- previous_summary
    summary$leaching_crop <- sum(fresh$leach_crop)
    summary$leaching_pasture <- sum(fresh$leach_pas)
    summary$leaching_total <- sum(fresh$leach_total)
    summary$nitrogen_output_total <- sum(fresh$crop_n + fresh$residue_n + fresh$pasture_n + fresh$gas_total + fresh$leach_total)
    summary$nitrogen_balance_gap <- sum(fresh$input_total - fresh$crop_n - fresh$residue_n - fresh$pasture_n - fresh$gas_total - fresh$leach_total)
    allowed <- c("leaching_crop", "leaching_pasture", "leaching_total", "nitrogen_output_total", "nitrogen_balance_gap")
    stopifnot(identical(previous_summary[setdiff(names(summary), allowed)], summary[setdiff(names(summary), allowed)]))
    env$scenario_summary <- summary
  } else {
    for (field in changed) signed_equal(old[[field]], fresh[[field]], paste("non-NUE signed", field))
    fresh <- old
  }
  balance <- fresh$input_total - fresh$crop_n - fresh$residue_n - fresh$pasture_n - fresh$gas_total - fresh$leach_total
  if (max(abs(balance)) > 1e-10) stop("Grid N balance does not close.")
  data.frame(year = year, nue_reprocessed = is_nue,
             old_leaching = sum(old$leach_total), new_leaching = sum(fresh$leach_total),
             removed_zero_clipping = sum(old$leach_total - fresh$leach_total),
             negative_crop_grids = sum(fresh$leach_crop < 0),
             negative_pasture_grids = sum(fresh$leach_pas < 0),
             max_abs_balance_gap = max(abs(balance)),
             fixed_flow_columns_unchanged = TRUE)
}

signed_reprocess_main <- function(repository, preflight = FALSE) {
  repository <- normalizePath(repository, winslash = "/", mustWork = TRUE)
  source_root <- file.path(repository, "NflowModel/output/no8_livavg_20261006")
  target_root <- file.path(repository, "NflowModel/output/no8_signed_leaching_20261006")
  export_root <- file.path(repository, "VISIToRN/Data_pd/no8_signed_leaching_20261006/scenarios")
  source(file.path(repository, "NflowModel/scenario/R/scenario_extensions.R"), local = environment())
  marker <- readLines(file.path(source_root, "CALCULATION_COMPLETED.txt"))
  stopifnot("status=completed" %in% marker, "case_count=8" %in% marker)
  for (case in signed_cases) {
    directory <- file.path(source_root, "scenarios", case)
    complete <- signed_read_csv(file.path(directory, "completion.csv"))
    manifest <- signed_read_csv(file.path(directory, "manifest.csv"))
    stopifnot(nrow(complete) == 1L, complete$status == "completed",
              complete$scenario_name == case, manifest$scenario_name == case,
              endsWith(manifest$raw_scenario, "_No"), !manifest$scenario_air_pollution,
              isTRUE(manifest$scenario_nue) == (case %in% signed_nue_cases))
    for (year in signed_years(case)) {
      paths <- file.path(directory, c(paste0("nflow_", year, ".rdat"),
                        paste0("grid_audit_", year, ".csv"), paste0("OUTleadis", year, ".rdat")))
      if (anyNA(file.info(paths)$size) || any(file.info(paths)$size <= 0)) stop("Incomplete source: ", case, " ", year)
    }
  }
  target_scenarios <- file.path(target_root, "scenarios")
  if (dir.exists(target_scenarios) || dir.exists(export_root)) stop("New result destination already exists; inspect it before retrying.")
  message("Preflight passed: completed eight-case source; fresh destination; no upstream recalculation.")
  if (preflight) return(invisible(TRUE))
  dir.create(target_root, recursive = TRUE, showWarnings = FALSE)
  if (!dir.create(file.path(target_root, "CALCULATION_LOCK"), showWarnings = FALSE)) stop("Destination already reserved.")
  dir.create(target_scenarios)
  dir.create(export_root, recursive = TRUE)
  report <- list()
  provenance <- list()
  for (case in signed_cases) {
    src <- file.path(source_root, "scenarios", case)
    dst <- file.path(target_scenarios, case)
    exp <- file.path(export_root, case)
    dir.create(dst)
    dir.create(exp)
    years <- signed_years(case)
    is_nue <- case %in% signed_nue_cases
    source_files <- list.files(src, full.names = TRUE)
    if (any(file.info(source_files)$isdir)) stop("Unexpected nested source case directory: ", src)
    before <- tools::md5sum(source_files)
    generated <- c("completion.csv", if (is_nue) c("summary.csv", "manifest.csv", "scenario.env",
      paste0("nflow_", years, ".rdat"), paste0("grid_audit_", years, ".csv"), paste0("OUTleadis", years, ".rdat")))
    for (path in source_files[!basename(source_files) %in% generated]) signed_copy(path, file.path(dst, basename(path)))
    summaries <- NULL
    for (year in years) {
      env <- new.env(parent = baseenv())
      object_names <- load(file.path(src, paste0("nflow_", year, ".rdat")), envir = env)
      if (is.null(summaries)) {
        # Entirely missing numeric policy columns otherwise become logical NA
        # when read.csv infers types (e.g. the non-NUE target column).
        summaries <- read.csv(file.path(src, "summary.csv"), stringsAsFactors = FALSE,
                              check.names = FALSE, colClasses = signed_column_classes(env$scenario_summary))
      }
      source_export <- new.env(parent = baseenv())
      export_objects <- load(file.path(src, paste0("OUTleadis", year, ".rdat")), envir = source_export)
      stopifnot(identical(export_objects, "OUTleadis"))
      signed_equal(source_export$OUTleadis, env$OUTleadis, paste("source OUTleadis standalone vs saved environment", case, year))
      summary_row <- which(summaries$year == year)
      stopifnot(length(summary_row) == 1L)
      signed_equal(summaries[summary_row, , drop = FALSE], env$scenario_summary,
                   paste(case, year, "summary CSV vs saved environment"))
      original_audit <- env$scenario_audit
      # Quoted grid IDs are character keys. Preserve the saved column types
      # rather than allowing read.csv to infer them as numbers.
      audit_classes <- signed_column_classes(original_audit)
      disk_audit <- read.csv(file.path(src, paste0("grid_audit_", year, ".csv")),
                             stringsAsFactors = FALSE, check.names = FALSE,
                             colClasses = audit_classes)
      signed_equal(disk_audit, original_audit, paste(case, year, "CSV vs saved audit"))
      previous <- as.list(env, all.names = TRUE)
      record <- reprocess_signed_environment(env, year, is_nue)
      unchanged_names <- setdiff(object_names, c("scenario_audit", "scenario_summary", "OUTleadis", "OUTleacropdis", "OUTleapasdis"))
      stopifnot(all(vapply(unchanged_names, function(name) identical(previous[[name]], env[[name]]), logical(1))))
      if (is_nue) {
        signed_save(env, object_names, file.path(dst, paste0("nflow_", year, ".rdat")))
        signed_save(env, "OUTleadis", file.path(dst, paste0("OUTleadis", year, ".rdat")))
        write.csv(env$scenario_audit, file.path(dst, paste0("grid_audit_", year, ".csv")), row.names = FALSE, na = "")
        verified_csv <- read.csv(file.path(dst, paste0("grid_audit_", year, ".csv")),
                                 stringsAsFactors = FALSE, check.names = FALSE, colClasses = audit_classes)
        signed_equal(verified_csv, env$scenario_audit, paste(case, year, "written CSV"))
        row <- which(summaries$year == year)
        stopifnot(length(row) == 1L, identical(names(summaries), names(env$scenario_summary)))
        summaries[row, ] <- env$scenario_summary
        verified <- new.env(parent = baseenv())
        loaded <- load(file.path(dst, paste0("nflow_", year, ".rdat")), envir = verified)
        stopifnot(setequal(loaded, object_names), all(vapply(object_names, function(name) identical(verified[[name]], env[[name]]), logical(1))))
        rm(verified)
      }
      signed_copy(file.path(dst, paste0("OUTleadis", year, ".rdat")), file.path(exp, paste0("OUTleadis", year, ".rdat")))
      record$scenario <- case
      report[[length(report) + 1L]] <- record
      message(case, " ", year, ": leaching ", signif(record$old_leaching, 7), " -> ", signif(record$new_leaching, 7), " Tg N/yr")
      rm(env, source_export, previous, original_audit, disk_audit)
      invisible(gc(FALSE))
    }
    if (is_nue) {
      write.csv(summaries, file.path(dst, "summary.csv"), row.names = FALSE, na = "")
      manifest <- signed_read_csv(file.path(src, "manifest.csv"))
      manifest$source_output_dir <- src
      manifest$leaching_negative_policy <- "signed"
      manifest$reprocessed_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
      write.csv(manifest, file.path(dst, "manifest.csv"), row.names = FALSE, na = "")
      writeLines(c(readLines(file.path(src, "scenario.env")), "LEACHING_NEGATIVE_POLICY=signed", paste0("REPROCESSED_FROM=", src)), file.path(dst, "scenario.env"))
    }
    after <- tools::md5sum(source_files)
    stopifnot(identical(before, after))
    provenance[[case]] <- data.frame(source_file = names(before), md5 = unname(before))
    complete <- signed_read_csv(file.path(src, "completion.csv"))
    if (is_nue) {
      complete$completed_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
      complete$leaching_negative_policy <- "signed"
    }
    write.csv(complete, file.path(dst, "completion.csv"), row.names = FALSE, na = "")
  }
  report <- do.call(rbind, report)
  stopifnot(nrow(report) == 25L, sum(report$nue_reprocessed) == 12L,
            max(report$max_abs_balance_gap) < 1e-10,
            all(report$removed_zero_clipping[!report$nue_reprocessed] == 0))
  write.csv(report, file.path(target_root, "signed_leaching_validation.csv"), row.names = FALSE)
  write.csv(do.call(rbind, provenance), file.path(target_root, "source_checksums.csv"), row.names = FALSE)
  writeLines(c("status=completed", "case_count=8", "case_year_count=25", "nue_reprocessed_case_years=12",
               "upstream_recalculated=off", "gas_context_changed=off", "leaching_negative_policy=signed",
               paste0("source=", source_root), paste0("completed=", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))),
             file.path(target_root, "CALCULATION_COMPLETED.txt"))
  invisible(report)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) < 1L || length(args) > 2L || (length(args) == 2L && args[[2]] != "--preflight")) {
    stop("Usage: Rscript reprocess_signed_leaching.R REPOSITORY [--preflight]")
  }
  # Helpers use the same equations as future full Nflow runs.
  source(file.path(args[[1]], "NflowModel/scenario/R/scenario_extensions.R"))
  signed_reprocess_main(args[[1]], preflight = length(args) == 2L)
}
