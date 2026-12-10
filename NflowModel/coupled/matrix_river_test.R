# Synthetic file/provenance test only. No model, routing, GDX reading or qsub.
# Run: Rscript matrix_river_test.R /path/to/real/read-only/project
argv <- commandArgs(trailingOnly = TRUE)
stopifnot(length(argv) == 1L)
src <- normalizePath(argv[[1L]], winslash = "/", mustWork = TRUE)
me <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1]])
source(file.path(dirname(me), "matrix_river.R"), encoding = "UTF-8")
mr_test <- function() {
  project <- tempfile("matrix_river_fixture_"); dir.create(project)
  project <- mr_path(project)
  # R's own session-temp directory is removed on normal exit; production inputs are read-only.
  api <- new.env(parent = .GlobalEnv); sys.source(file.path(src,"NflowModel","R","input_data_config.R"), api)
  visit <- file.path(src,"VISIToRN","scenario")
  stopifnot(length(ls(mr_prep_api(file.path(visit,"prepare_natural_inputs.R")))) == 5L)
  driver <- mr_driver(file.path(visit,"run_visitorn_scenarios.R"))
  stopifnot(is.expression(parse(text=driver)), sum(grepl("matrix_land_for_case_year", driver, fixed=TRUE)) == 1L)
  ndata <- file.path(project,"NflowModel","data"); ap_dir <- file.path(ndata,"ap8_20261113")
  dir.create(ap_dir,recursive=TRUE)
  stub <- function(p) {dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE); writeLines(p,p)}
  x <- mr_cases(); yrs <- c(2030L,2050L,2100L); ref <- "SSP2_BaU_NoCC_No"
  plot <- mr_comparison_plotter(file.path(src,"VISIToRN")); pv <- environment(plot)$plotting
  styles <- pv$river_scenario_styles(x)
  stopifnot(length(unique(styles$scenario_label)) == 16L,
            length(unique(styles$colour)) == 8L,
            all(vapply(split(styles$colour,x$raw_scenario), function(a) length(unique(a)) == 1L, logical(1))),
            length(pv$river_comparison_scales(styles)) == 4L)
  for (land in c(ref,unique(x$raw_scenario))) {
    hist <- land == ref; y <- if (hist) 2010L else yrs
    for (fun in c("nflow_resolve_aimhub_file","nflow_resolve_plum_file","nflow_resolve_livestock_file","nflow_resolve_body_weight_file"))
      stub(api[[fun]](ndata, land, must_work = FALSE))
    for (yr in y) for (d in c("dry","wet")) stub(api$nflow_resolve_deposition_file(ndata,land,yr,d,must_work=FALSE))
  }
  nroot <- file.path(project,"NflowModel","output","scenarios")
  exroot <- file.path(project,"VISIToRN","exports","scenarios")
  csv <- function(d,p) utils::write.csv(d,p,row.names=FALSE)
  for (i in seq_len(nrow(x))) {
    case <- x[i,,drop=FALSE]; nm <- case$scenario_name; raw <- case$raw_scenario
    years <- if (nm=="baseline") c(2010L,yrs) else yrs; yf <- paste(years, collapse=",")
    dir <- file.path(nroot,nm); ex <- file.path(exroot,nm)
    dir.create(dir,recursive=TRUE); dir.create(ex,recursive=TRUE)
    csv(transform(case,years=yf,use_nue2010_fertilizer=FALSE,deposition_prefix=raw,scenario_gmd_inputs=FALSE),
        file.path(dir,"manifest.csv"))
    csv(data.frame(scenario_name=nm, status="completed",years=yf),file.path(dir,"completion.csv"))
    inv <- rbind(transform(api$nflow_validate_scenario_inputs(ndata, raw, yrs,"current"),purpose="scenario"),
                 transform(api$nflow_validate_scenario_inputs(ndata, ref, 2010L,"current"),purpose="summary_reference"))
    inv$md5 <- unname(tools::md5sum(inv$path)); csv(inv,file.path(dir,"input_manifest.csv"))
    for (yr in years) {
      p <- file.path(dir,paste0("OUTleadis",yr,".rdat")); stub(p)
      if (yr!=2010L) stopifnot(file.copy(p,ex))
      stub(file.path(dir,paste0("grid_audit_",yr,".csv")))
    }
  }
  audit <- file.path(project,"VISIToRN","output","matrix_route_audit")
  o <- mr_args(c("--workspace",project,"--nflow-root",nroot,"--method","off"))
  check <- function() mr_plan(o, audit, mr_md5_cache(), api)
  result <- check()
  stopifnot(nrow(result)==49L, length(unique(result$aim_plum_file))==9L,
    sum(result$year==2010L)==1L, result$land_scenario[result$year==2010L]==ref,
    length(unique(result$natural_input_file))==25L,
    all(result$raw_scenario[result$year!=2010L]==result$land_scenario[result$year!=2010L]))
  # A stray baseline/CLE GDX in an MTFR manifest must be rejected even with a matching MD5.
  p <- file.path(nroot,"air_pollution","input_manifest.csv")
  inv <- mr_read(p,c("input","purpose","path","md5")); changed <- inv
  idx <- changed$input=="aim_plum" & changed$purpose=="scenario"
  changed$path[idx] <- api$nflow_resolve_plum_file(ndata,x$raw_scenario[1],"current")
  changed$md5[idx] <- unname(tools::md5sum(changed$path[idx])); csv(changed,p)
  stopifnot(inherits(try(check(),silent=TRUE),"try-error")); csv(inv,p)
  # Altering a transferred agricultural result must also be rejected.
  export <- file.path(exroot,"air_pollution","OUTleadis2050.rdat"); writeLines("wrong case",export)
  stopifnot(inherits(try(check(),silent=TRUE),"try-error"))
  message("PASS: actual runner interface; 16 cases/8 AP land sources + historical; 49/25 route/array plan; rejected swapped PLUM and exports.")
}
mr_test()
