# AP8 x policy NUE, for ONE fertilizer method in a new private run directory.
# Usage: Rscript matrix_river.R --workspace DIR --nflow-root DIR --method on|off
# No production source, shared Data_pd, or historical result is modified/reused.
mr_path <- function(x) normalizePath(x, winslash = "/", mustWork = TRUE)
mr_check <- function(ok, ...) if (!isTRUE(ok)) stop(..., call. = FALSE)
mr_files <- function(paths) {
  size <- file.info(paths)$size
  bad <- !file.exists(paths) | dir.exists(paths) | !is.finite(size) | size <= 0
  mr_check(!any(bad), "Required file(s) missing/empty: ", paste(paths[bad], collapse = ", "))
}
mr_read <- function(path, cols, one = FALSE) {
  mr_files(path)
  x <- utils::read.csv(path, colClasses = "character", check.names = FALSE,
                       na.strings = character(), stringsAsFactors = FALSE)
  mr_check(all(cols %in% names(x)) && nrow(x) > 0L && (!one || nrow(x) == 1L),
           "Invalid table/schema: ", path)
  x
}
mr_eq <- function(actual, expected, what) {
  mr_check(identical(unname(as.character(actual)), unname(as.character(expected))),
           "Mismatch in ", what, ": expected ", paste(expected, collapse = ","),
           "; observed ", paste(actual, collapse = ","))
}
mr_args <- function(x) {
  usage <- "Usage: Rscript matrix_river.R --workspace DIR --nflow-root DIR --method on|off"
  mr_check(length(x) == 6L, usage)
  keys <- x[c(1, 3, 5)]; vals <- stats::setNames(x[c(2, 4, 6)], keys)
  mr_check(setequal(keys, c("--workspace", "--nflow-root", "--method")) &&
             vals[["--method"]] %in% c("on", "off"), usage)
  list(w = mr_path(vals[["--workspace"]]), n = mr_path(vals[["--nflow-root"]]),
       method = vals[["--method"]])
}
mr_cases <- function() {
  a <- c("500c", "demfwr", "nue", "air_pollution")
  x <- expand.grid(rep(list(c(FALSE, TRUE)), 4L), KEEP.OUT.ATTRS = FALSE)
  names(x) <- paste0("scenario_", a)
  x$scenario_name <- apply(x, 1L, function(r) if (any(r)) paste(a[r], collapse = "_") else "baseline")
  x$raw_scenario <- paste0("SSP2_", ifelse(x$scenario_500c, "500C_2020NDC", "BaU"),
      "_", ifelse(x$scenario_demfwr, "DEMFWR", "NoCC"), "_No_",
      ifelse(x$scenario_air_pollution, "APMTFR", "APCLE"))
  x
}
mr_md5_cache <- function() {
  cache <- new.env(parent = emptyenv())
  function(path) {
    path <- mr_path(path)
    if (!exists(path, cache, inherits = FALSE)) {
      h <- unname(tools::md5sum(path)); mr_check(!is.na(h), "Failed checksum: ", path)
      assign(path, h, cache)
    }
    get(path, cache, inherits = FALSE)
  }
}
mr_natural_path <- function(audit, land, year) file.path(audit, "natural_by_landuse", land,
                                 paste0("VISITnl_nat_", year, "_NMIP3.rdat"))

mr_plan <- function(o, audit, md5, api) {
  x <- mr_cases(); yrs <- c(2030L, 2050L, 2100L); ref <- "SSP2_BaU_NoCC_No"
  ndata <- mr_path(file.path(o$w, "NflowModel", "data"))
  mr_eq(ndata, file.path(o$w, "NflowModel", "data"), "private nitrogen data directory")
  family <- if (o$method == "on") "nue2010fert" else character()
  method_path <- function(parts) do.call(file.path, as.list(parts))
  mr_eq(o$n, method_path(c(o$w, "NflowModel", "output", family, "scenarios")), "private method case root")
  ex_expected <- method_path(c(o$w, "VISIToRN", "exports", family, "scenarios"))
  exports <- mr_path(ex_expected); mr_eq(exports, ex_expected, "private method export root")
  all_dirs <- list.dirs(o$n, full.names = TRUE, recursive = FALSE)
  roots <- basename(all_dirs[file.exists(file.path(all_dirs, "manifest.csv"))])
  mr_check(length(roots) == 16L && setequal(roots, x$scenario_name), "Expected exactly 16 Nflow case manifests")
  results <- list()
  for (i in seq_len(nrow(x))) {
    case <- x[i,,drop = FALSE]; nm <- case$scenario_name; raw <- case$raw_scenario
    dir <- file.path(o$n, nm); years <- if (nm == "baseline") c(2010L, yrs) else yrs
    manifest <- mr_read(file.path(dir, "manifest.csv"), c(names(case), "years", "use_nue2010_fertilizer", "deposition_prefix", "scenario_gmd_inputs"), TRUE)
    completion <- mr_read(file.path(dir, "completion.csv"), c("scenario_name", "status", "years"), TRUE)
    mr_eq(manifest[names(case)] |> unlist(use.names = FALSE), unlist(lapply(case, as.character), use.names = FALSE), nm)
    mr_eq(manifest$use_nue2010_fertilizer, toupper(as.character(o$method == "on")), paste(nm, "method"))
    mr_eq(manifest$scenario_gmd_inputs, "FALSE", nm); mr_eq(manifest$deposition_prefix, raw, nm)
    mr_eq(completion$scenario_name, nm, "completion case"); mr_eq(completion$status, "completed", nm)
    year_text <- paste(years, collapse = ","); mr_eq(completion$years, year_text, nm); mr_eq(manifest$years, year_text, nm)
    inv <- mr_read(file.path(dir, "input_manifest.csv"), c("scenario", "purpose", "input_set", "input", "path", "md5"))
    # Both purpose blocks must match their exact current-family resolver paths AND the hashes
    # recorded by this Nflow run. Check deposition, livestock and AIM-Hub too, not only PLUM.
    for (purpose in c("scenario", "summary_reference")) {
      land <- if (purpose == "scenario") raw else ref
      expected <- api$nflow_validate_scenario_inputs(ndata, land, if (purpose == "scenario") yrs else 2010L,
                                                    input_set = "current")
      actual <- inv[inv$purpose == purpose,,drop = FALSE]
      mr_check(nrow(actual) == nrow(expected) && !anyDuplicated(actual$input) && setequal(actual$input, expected$input),
               "Bad input inventory for ", nm, " / ", purpose)
      actual <- actual[match(expected$input, actual$input),,drop = FALSE]
      mr_eq(actual$scenario, expected$scenario, nm); mr_eq(actual$input_set, expected$input_set, nm)
      mr_eq(mr_path(actual$path), mr_path(expected$path), paste(nm, purpose, "sources"))
      mr_eq(vapply(actual$path, md5, character(1)), actual$md5, paste(nm, purpose, "source hashes"))
    }
    for (yr in years) {
      hist <- yr == 2010L; land <- if (hist) ref else raw
      row <- inv[inv$purpose == (if (hist) "summary_reference" else "scenario") & inv$input == "aim_plum",,drop = FALSE]
      ag <- file.path(dir, paste0("OUTleadis", yr, ".rdat")); grid <- file.path(dir, paste0("grid_audit_", yr, ".csv"))
      mr_files(c(ag, grid)); export <- ""
      if (!hist) {
        export <- file.path(exports, nm, basename(ag)); mr_files(export)
        mr_eq(md5(ag), md5(export), paste(nm, yr, "canonical / exported OUTleadis"))
      }
      results[[length(results)+1L]] <- data.frame(scenario_name = nm, raw_scenario = raw, land_scenario = land,
        year = yr, use_nue2010_fertilizer = o$method, aim_plum_file = mr_path(row$path), aim_plum_md5 = row$md5,
        agricultural_file = mr_path(ag), agricultural_md5 = md5(ag), grid_audit_file = mr_path(grid),
        grid_audit_md5 = md5(grid), exported_file = export,
        natural_input_file = mr_natural_path(audit, land, yr), stringsAsFactors = FALSE)
    }
  }
  plan <- do.call(rbind, results)
  mr_check(nrow(plan) == 49L && length(unique(plan$natural_input_file)) == 25L,
           "Expected 48 future routes plus one historical route, from 24 + 1 natural arrays")
  plan
}

# Import only the standard runner's pure preparation functions (its top-level CLI runs a
# hard-coded legacy matrix). Do not duplicate the flux/area formulas or normalize AP aliases.
mr_prep_api <- function(path) {
  wanted <- c("read_natural_flux", "read_land_use_parameter", "make_grid_reference", "make_natural_land_area", "make_natural_array")
  env <- new.env(parent = .GlobalEnv)
  code <- parse(path, keep.source = FALSE)
  for (nm in wanted) {
    matched <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) &&
                        identical(e[[2L]], as.name(nm)) && is.call(e[[3L]]) &&
                        identical(e[[3L]][[1L]], as.name("function")), as.list(code))
    mr_check(length(matched) == 1L, "Standard natural preparation API changed: ", nm)
    eval(matched[[1L]], env)
  }
  env
}
mr_prepare <- function(plan, o, v, audit, md5) {
  prep_script <- file.path(v, "scenario", "prepare_natural_inputs.R")
  api <- mr_prep_api(prep_script)
  sys.source(file.path(v, "safe_save_rdata.R"), envir = api)
  nc <- file.path(v, "visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc")
  grid <- file.path(o$w, "NflowModel", "data", "data_prep.gdx")
  mr_files(c(nc, grid)); gdx <- Sys.getenv("GAMS_DIR")
  mr_check(nzchar(gdx) && dir.exists(gdx), "Missing GAMS_DIR")
  gdxrrw::igdx(gdx)
  flux <- api$read_natural_flux(nc, 2010L); ref <- api$make_grid_reference(grid)
  one <- unique(plan[c("land_scenario", "year", "aim_plum_file", "aim_plum_md5", "natural_input_file")])
  mr_check(nrow(one) == 25L && !anyDuplicated(one$natural_input_file), "Inconsistent land source within a policy NUE pair")
  one$flux_file <- mr_path(nc); one$flux_year <- 2010L; one$flux_md5 <- md5(nc)
  one$grid_file <- mr_path(grid); one$grid_md5 <- md5(grid); one$prepare_script_md5 <- md5(prep_script)
  for (land in unique(one$land_scenario)) {
    ii <- which(one$land_scenario == land); src <- unique(one$aim_plum_file[ii]); mr_check(length(src)==1L, "Multiple GDX: ", land)
    message("Reading AIM-PLUM land cover: ", src)
    p <- api$read_land_use_parameter(src)
    for (i in ii) {
      area <- api$make_natural_land_area(p$data, ref, one$year[i]); out <- one$natural_input_file[i]
      VISITnl_nat <- api$make_natural_array(flux, area)
      mr_check(identical(dim(VISITnl_nat), c(720L,360L,12L)) && all(is.finite(VISITnl_nat)) && sum(area$area_ha) > 0,
               "Invalid natural array for ", land, " / ", one$year[i])
      api$safe_save_rdata("VISITnl_nat", out, envir = environment(), compress = TRUE)
      one$land_use_parameter[i] <- p$name; one$natural_land_area_ha[i] <- sum(area$area_ha)
      one$natural_mean_daily_kg_n[i] <- mean(apply(VISITnl_nat, 3L, sum)); one$natural_md5[i] <- md5(out)
      rm(VISITnl_nat, area); invisible(gc())
    }
    rm(p); invisible(gc())
  }
  utils::write.csv(one, file.path(audit, "natural_inputs.csv"), row.names = FALSE)
  plan$natural_md5 <- one$natural_md5[match(plan$natural_input_file, one$natural_input_file)]
  utils::write.csv(plan, file.path(audit, "routing_inputs.csv"), row.names = FALSE)
  plan
}

# The original runner determines land once per case. For AP8, future Baseline=APCLE
# but historical Baseline=the historical *_No GDX. Insert an explicit per-year lookup
# after its verified year assignment. All model functions, original loops, CSVs, maps,
# comparisons and reference selection are executed by the standard runner.
mr_driver <- function(path) {
  # This exact reference is archived once with the reviewed in-memory variant.
  # If the upstream runner changes, review it first and renew both snapshots.
  mr_check(unname(tools::md5sum(path)) == "40a9510760bdab0e8aea8c3c6e951c64",
           "Standard VISIToRN runner differs from the archived matrix driver: ", path)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  anchor <- which(trimws(lines) == "year <- years[[year_index]]")
  mr_check(length(anchor) == 1L, "VISIToRN year-loop interface changed: ", path)
  append(lines, "    natural_land_scenario <- matrix_land_for_case_year(name, year)", after = anchor)
}

# Retain the original comparison/plot code, but give 16 curves a four-row
# legend, compact labels and one colour per upstream case. NUE policy pairs
# then have the same colour and are distinguished by line type and marker.
mr_comparison_plotter <- function(v) {
  plotting <- new.env(parent = .GlobalEnv)
  sys.source(file.path(v, "scenario", "R", "visitorn_scenario_functions.R"), envir = plotting)
  standard_scales <- plotting$river_comparison_scales
  plotting$river_comparison_scales <- function(styles) {
    s <- standard_scales(styles)
    mr_check(length(s) == 4L, "Standard river comparison legend interface changed")
    s[[4L]] <- ggplot2::guides(colour = ggplot2::guide_legend(nrow = 4L),
       linetype = ggplot2::guide_legend(nrow = 4L), shape = ggplot2::guide_legend(nrow = 4L))
    s
  }
  x <- mr_cases(); flags <- names(x)[seq_len(4L)]
  labels <- stats::setNames(apply(x[flags], 1L, function(r)
    if (any(r)) paste(c("CM","DFW","NUE","AP")[r], collapse = "+") else "REF"), x$scenario_name)
  colours <- stats::setNames(c("#333333","#D55E00","#0072B2","#009E73","#CC79A7","#882255","#117733","#332288"),
                             unique(x$raw_scenario))
  plotting$river_scenario_styles <- function(manifests) {
    i <- match(manifests$scenario_name, x$scenario_name)
    mr_check(!anyNA(i), "Unexpected case in standard river comparison")
    data.frame(scenario_name = x$scenario_name[i], scenario_label = unname(labels[x$scenario_name[i]]),
       colour = unname(colours[x$raw_scenario[i]]), linetype = ifelse(x$scenario_nue[i],"longdash","solid"),
       shape = ifelse(x$scenario_nue[i],17L,16L), stringsAsFactors = FALSE)
  }
  function(river, manifests, ...) {
    river$scenario_label <- unname(labels[as.character(river$scenario_name)])
    manifests$scenario_label <- unname(labels[as.character(manifests$scenario_name)])
    mr_check(!anyNA(river$scenario_label) && !anyNA(manifests$scenario_label), "Unknown comparison label")
    plotting$save_comparison_outputs(river, manifests, ...)
  }
}
mr_run <- function(plan, o, v) {
  script <- file.path(v, "scenario", "run_visitorn_scenarios.R")
  out <- file.path(v, "output"); dest <- file.path(out, "scenarios"); cmp <- file.path(out, "comparisons")
  args <- c("--scenario-root", o$n, "--visitorn-dir", v, "--output-root", dest,
            "--comparison-root", cmp, "--reference-year", "2010", "--reference-river-file",
            file.path(dest, "baseline", "tables", "river_load_2010.csv"),
            "--scenarios", "all", "--years", "all", "--nmip3", "on", "--resume", "off")
  driver <- mr_driver(script)
  e <- new.env(parent = .GlobalEnv)
  e$save_comparison_outputs <- mr_comparison_plotter(v)
  e$commandArgs <- function(trailingOnly = FALSE) if (trailingOnly) args else c("Rscript", paste0("--file=", script), "--args", args)
  e$normalize_natural_land_scenario <- function(scenario) {
    mr_check(length(scenario) == 1L && scenario %in% unique(plan$raw_scenario), "Unregistered AP raw scenario: ", scenario)
    scenario
  }
  e$matrix_land_for_case_year <- function(nm, yr) {
    r <- plan[plan$scenario_name == nm & plan$year == yr,,drop = FALSE]
    mr_check(nrow(r) == 1L, "No unique route input for ", nm, " / ", yr); r$land_scenario
  }
  e$natural_array_path <- function(visitorn_dir, year, land_scenario, nmip3) {
    mr_check(isTRUE(nmip3) && identical(visitorn_dir, v), "Unexpected VISIToRN source mode")
    files <- unique(plan$natural_input_file[plan$land_scenario == land_scenario & plan$year == year]);
    mr_check(length(files) == 1L, "Missing exact natural land / year: ", land_scenario, " / ", year)
    files
  }
  # Force resolution of the validated Nflow source and actual runner, not files
  # relative to the caller's directory. Original standard sources load into .GlobalEnv.
  # The original locates its sources using e$commandArgs and explicitly loads them
  # into .GlobalEnv; it does not introspect a source file or depend on chdir.
  # Match sys.source's top-level environment and sequential evaluation semantics.
  previous <- options(topLevelEnvironment=e, keep.source=FALSE, keep.parse.data=FALSE)
  on.exit(options(previous), add=TRUE)
  expressions <- parse(text=driver, keep.source=FALSE)
  for (i in seq_along(expressions)) eval(expressions[i], envir=e)
  invisible(NULL)
}

mr_verify <- function(plan, v, audit) {
  root <- file.path(v, "output", "scenarios"); cmp_root <- file.path(v, "output", "comparisons")
  for (i in seq_len(nrow(plan))) {
    r <- plan[i,,drop = FALSE]; nm <- r$scenario_name; yr <- r$year; folder <- file.path(root, nm)
    summary <- mr_read(file.path(folder,"tables",paste0("input_summary_",yr,".csv")),
                       c("scenario_name","year","natural_input_file","natural_land_scenario","input_source_signature"), TRUE)
    mr_eq(summary$scenario_name, nm, "routed case"); mr_eq(summary$year, yr, "routed year")
    mr_eq(summary$natural_land_scenario,r$land_scenario,"routed land"); mr_eq(mr_path(summary$natural_input_file),mr_path(r$natural_input_file),"routed natural file")
    sig <- paste(paste(c(r$natural_input_file, r$agricultural_file, r$grid_audit_file),
                       c(r$natural_md5, r$agricultural_md5, r$grid_audit_md5), sep = "="), collapse = "|")
    mr_eq(summary$input_source_signature, sig, "routed combined source checksum")
    meta <- mr_read(file.path(folder,"tables",paste0("routing_metadata_",yr,".csv")), c("scenario_name","year","routing_source_signature"), TRUE)
    mr_check(startsWith(meta$routing_source_signature, paste0(sig,"|")), "Routing used different inputs: ", nm, " / ", yr)
    mr_files(c(file.path(folder, "inputs", paste0("VISITnl_",nm,"_",yr,".rdat")),
      file.path(folder, "raw", yr, "routing_output.rdat"),
      file.path(folder, "tables", paste0(c("river_load_", "concentration_summary_"), yr, ".csv")),
      file.path(folder, "figures", yr, c("cumulative_n_outflow.png", "concentration_threshold_ratio.png")),
      file.path(folder, "figures", c("river_load_top20.png", "total_river_load.png"))))
  }
  cmp <- list.dirs(cmp_root, recursive = FALSE); mr_check(length(cmp) == 1L, "Expected one fresh 16-case comparison")
  cm <- mr_read(file.path(cmp,"comparison_manifest.csv"), c("scenario_name", "is_reference"))
  mr_check(nrow(cm) == 16L && setequal(cm$scenario_name, plan$scenario_name) &&
    identical(cm$scenario_name[tolower(cm$is_reference) == "true"], "baseline"), "Bad river comparison members/reference")
  comparison <- mr_read(file.path(cmp,"tables","river_load_comparison.csv"),c("scenario_name","rivnum","year","n_load_gg","is_common_reference_year"))
  keys <- unique(paste(comparison$scenario_name, comparison$year)); expected <- expand.grid(unique(plan$scenario_name), c(2010,2030,2050,2100))
  mr_check(length(keys)==64L && setequal(keys, paste(expected[[1]],expected[[2]])) &&
    !anyDuplicated(comparison[c("scenario_name","rivnum","year")]) &&
    all(is.finite(suppressWarnings(as.numeric(comparison$n_load_gg)))) &&
    all((comparison$year == "2010") == (tolower(comparison$is_common_reference_year) == "true")),
    "Incomplete/invalid river comparison")
  hist <- comparison[comparison$year == "2010",]; baseline <- hist[hist$scenario_name == "baseline",]
  for (nm in unique(plan$scenario_name)) {
    member <- hist[hist$scenario_name == nm,]; mr_check(setequal(member$rivnum,baseline$rivnum),"Different historical basins")
    mr_eq(member$n_load_gg[match(baseline$rivnum,member$rivnum)],baseline$n_load_gg,"common 2010 load")
  }
  mr_files(c(file.path(cmp,"figures",c("total_river_load_comparison.png","top14_river_load_comparison.png")),
             file.path(cmp,"tables",c("river_basin_ranking.csv","river_load_change_from_reference.csv"))))
  utils::write.csv(data.frame(method = unique(plan$use_nue2010_fertilizer),
    routed_case_years = nrow(plan), natural_arrays = length(unique(plan$natural_input_file)), comparison = cmp,
    completed_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")), file.path(audit,"completion.csv"), row.names = FALSE)
}

mr_main <- function(argv) {
  o <- mr_args(argv); v <- mr_path(file.path(o$w,"VISIToRN")); out <- file.path(v,"output"); audit <- file.path(out,"matrix_route_audit")
  mr_eq(v, file.path(o$w,"VISIToRN"), "private VISIToRN directory")
  if (file.exists(out)) mr_eq(mr_path(out),out,"private VISIToRN output directory")
  for (p in c(audit,file.path(out,"scenarios"),file.path(out,"comparisons"))) {
    mr_check(!file.exists(p) || (dir.exists(p) && length(list.files(p,all.files=TRUE,no..=TRUE)) == 0L), "Refusing existing output: ",p)
    if (file.exists(p)) mr_eq(mr_path(p), p, "private destination (no redirected output)")
  }
  for (pkg in c("gdxrrw","dplyr","tidyr","readr","ggplot2","maps","ncdf4","inline","RcppArmadillo"))
    mr_check(requireNamespace(pkg,quietly = TRUE), "Missing R package: ",pkg)
  mr_files(c(file.path(v,c("safe_save_rdata.R","VISIToRN_func.R","rivnum05.asc","rivnum05.txt","trip_0.5x0.5.nc",
                          "visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc")),
             file.path(v,"Data_pd",paste0(c("LandMask_Loop","DistMat","VISITro_nat_ag","RivArea","HumanN_future","dat_tas","dat_dir"),".rdat")),
             file.path(v,"scenario",c("prepare_natural_inputs.R","run_visitorn_scenarios.R","R/visitorn_scenario_functions.R"))))
  api <- new.env(parent = .GlobalEnv); sys.source(file.path(o$w,"NflowModel","R","input_data_config.R"), envir = api)
  md5 <- mr_md5_cache(); plan <- mr_plan(o, audit, md5, api)
  dir.create(audit, recursive = TRUE, showWarnings = FALSE); mr_eq(mr_path(audit),audit,"private audit output")
  setwd(audit) # Any R graphics/compiler side files belong to this private run.
  plan <- mr_prepare(plan,o,v,audit,md5)
  mr_run(plan,o,v)
  mr_verify(plan,v,audit); message("Completed 16 VISIToRN cases / 49 routings: ", out)
}
if (sys.nframe() == 0L) mr_main(commandArgs(trailingOnly = TRUE))
