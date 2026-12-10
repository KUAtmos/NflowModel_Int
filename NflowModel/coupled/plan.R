# Settings are data, never shell or R expressions. All commands use this parser.
# settings FILE | pbs FILE | check ROOT SUITE MODE FILE | prepare ROOT SUITE MODE WORK FILE
a <- commandArgs(TRUE)
argc <- c(settings=2L,pbs=2L,check=5L,prepare=6L)
if (!length(a) || !a[1] %in% names(argc) || length(a)!=argc[[a[1]]])
  stop("plan.R: settings FILE | pbs FILE | check ROOT SUITE MODE FILE | prepare ROOT SUITE MODE WORK FILE",call.=FALSE)
defaults <- c("0.60","0.65","0.70","0.75") # reviewed Nflow NUE policy trajectory
policy_years <- c(2020L,2030L,2050L,2100L)
read_settings <- function(path) {
  lines <- readLines(path,warn=FALSE,encoding="UTF-8")
  if(length(lines)) lines[1] <- sub("^\uFEFF","",lines[1])
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines,"#")]
  # One assignment per line; whitespace around '=' is harmless. No substitutions, quotes or inline comments.
  if(any(!grepl("^[A-Z][A-Z0-9_]*[[:blank:]]*=",lines)))
    stop("Expected one KEY=VALUE per settings line.",call.=FALSE)
  keys <- trimws(sub("=.*$","",lines))
  vals <- setNames(trimws(sub("^[^=]*=","",lines)),keys)
  required <- c("SUITE","METHOD","NODE","NUE_POLICY_TARGETS")
  if(anyDuplicated(keys)) stop("Duplicate setting: ",keys[anyDuplicated(keys)],call.=FALSE)
  if(length(extra <- setdiff(keys,required))) stop("Unknown setting: ",paste(extra,collapse=", "),call.=FALSE)
  if(length(absent <- setdiff(required,keys))) stop("Missing setting: ",paste(absent,collapse=", "),call.=FALSE)
  if(!vals[["SUITE"]] %in% c("gmd","matrix16")) stop("SUITE must be gmd or matrix16.",call.=FALSE)
  if(!vals[["METHOD"]] %in% c("both","off","on")) stop("METHOD must be both, off or on.",call.=FALSE)
  node <- vals[["NODE"]]
  if(grepl("^0[123]$",node)) node <- paste0("hpc_c",node)
  if(!node %in% c("auto","hpc_c01","hpc_c02","hpc_c03")) stop("NODE must be auto, hpc_c01, hpc_c02 or hpc_c03 (01/02/03 also accepted).",call.=FALSE)
  raw <- vals[["NUE_POLICY_TARGETS"]]
  # Requiring exactly three commas also rejects a trailing separator, which strsplit would drop.
  targets <- trimws(strsplit(raw,",",fixed=TRUE)[[1]])
  if(length(targets)!=4L || endsWith(raw,",") ||
     any(!grepl("^([0-9]+([.][0-9]+)?|[.][0-9]+)$",targets)) ||
     any(!is.finite(as.numeric(targets)) | as.numeric(targets)<=0 | as.numeric(targets)>1))
    stop("NUE_POLICY_TARGETS must contain four fractions in (0,1] for 2020,2030,2050,2100.",call.=FALSE)
  list(suite=vals[["SUITE"]],method=vals[["METHOD"]],node=node,targets=targets)
}
s <- read_settings(a[[length(a)]])
if(a[1]=="settings") { cat(s$suite,s$method,sep=" "); cat("\n"); quit(save="no",status=0) }
if(a[1]=="pbs") { cat(s$node,"\n",sep=""); quit(save="no",status=0) }
if(a[3]!=s$suite || !a[4] %in% c("off","on") || !s$method %in% c(a[4],"both"))
  stop("Suite or estimator conflicts with the submitted settings.",call.=FALSE)
root <- normalizePath(a[2],winslash="/",mustWork=TRUE); gmd <- a[3]=="gmd"; mode <- a[4]
nf <- file.path(root,"NflowModel"); dat <- file.path(nf,"data")
source(file.path(nf,"scenario","R","scenario_registry.R"))
source(file.path(nf,"scenario","R","config.R"))
source(file.path(nf,"R","input_data_config.R"))
w <- if(a[1]=="prepare") normalizePath(a[5],winslash="/",mustWork=TRUE) else tempdir()
ref <- if(gmd) "SSP2_BaU_NoCC" else "SSP2_BaU_NoCC_No"
target_lines <- c("year,nue_target",paste(policy_years,if(gmd) defaults else s$targets,sep=","))
config <- function(extra=FALSE, src=nf, targets=file.path(w,"nue_targets.csv")) {
  dst <- if(extra) file.path(w,"extra2020") else file.path(w,"NflowModel","output")
  opts <- c(RUN_ALL_COMBINATIONS=if(extra)"off" else "on",
    RUN_ALL_NUE=if(gmd)"off" else "on", USE_NUE2010_FERTILIZER=mode,
    SCENARIO_INPUT_FAMILY=if(gmd)"legacy" else "ap8_20261113", SCENARIO_GMD_INPUTS=if(gmd)"on" else "off",
    SCENARIO_500C="off",SCENARIO_DEMFWR="off",SCENARIO_AIR_POLLUTION="off",SCENARIO_NUE="off",
    INPUT_SET="current",YEARS=if(extra)"2020" else "2030,2050,2100",
    SUMMARY_REFERENCE_YEAR="2010",SUMMARY_REFERENCE_SCENARIO=ref,RANDOM_SEED_BASE="20260918",
    INCLUDE_RESIDUE_IN_NUE="on",BASELINE_MANURE_RECYCLING_RATE="0.4",
    NUE_TARGET_FILE=targets,
    RAW_MODEL_SCRIPT=file.path(src,"R","RawDataProcess.R"),OUTPUT_DIR=file.path(dst,"scenarios"),
    EXPORT_VISITORN=if(extra)"off" else "on",VISITORN_OUTPUT_DIR=file.path(w,"VISIToRN","exports","scenarios"),
    PLOT_SCENARIOS=if(gmd)"gmd_baseline,gmd_500c" else "all",
    PLOT_YEARS=if(gmd)"2030,2050,2100" else "2010,2030,2050,2100",PLOT_MAPS="on",
    PLOT_OUTPUT_DIR=file.path(w,"NflowModel","plot_stage","standard"),FAIL_FAST="on")
  paste0(names(opts),"=",unname(opts))
}
checked_config <- function() {
  cfgpath <- tempfile(); targets <- tempfile(fileext=".csv")
  on.exit(unlink(c(cfgpath,targets)))
  writeLines(target_lines,targets); writeLines(config(targets=targets),cfgpath)
  stopifnot(identical(read_nue_schedule(targets)$year,policy_years))
  read_scenario_config(cfgpath)
}
cfg <- checked_config(); cases <- expand_scenario_cases(cfg)
stopifnot(nrow(cases)==if(gmd)2L else 16L,!anyDuplicated(cases$scenario_id),
          length(unique(cases$raw_scenario))==if(gmd)2L else 8L,
          sum(cases$nue)==if(gmd)0L else 8L, cfg$use_nue2010_fertilizer==(mode=="on"))
inputs <- function(s,ys) c(
  nflow_resolve_aimhub_file(dat,s,"current",FALSE),nflow_resolve_plum_file(dat,s,"current",FALSE),
  nflow_resolve_livestock_file(dat,s,FALSE),nflow_resolve_body_weight_file(dat,s,FALSE),
  unlist(lapply(ys,function(y) vapply(c("dry","wet"),function(k)
    nflow_resolve_deposition_file(dat,s,y,k,must_work=FALSE),character(1))),use.names=FALSE))
static <- c("data_prep.gdx","FUBC_1_to_9_data.csv","region_iso_17.map","FAOSTAT_data_en_10-10-2024.csv",
  "UNSD_Methodology.csv","IFADATA_Plant_Nutrition_query.csv","resampled_df.rdat","0505PRECTOT_test.nc4",
  "FAOSTAT_feed.csv","FAOSTAT_livstock2010.csv","WAFCT_2019.csv","ISO17.csv")
if(gmd) static <- c(static,"NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv")
files <- unique(c(inputs(ref,2010L),unlist(lapply(unique(cases$raw_scenario),inputs,ys=c(2030L,2050L,2100L))),
                  if(gmd)inputs(ref,2020L),file.path(dat,static)))
river <- file.path(root,"VISIToRN")
shared <- file.path(river,c("safe_save_rdata.R","VISIToRN_func.R","Run_VISIToRN.r","rivnum05.asc","rivnum05.txt",
  "trip_0.5x0.5.nc","visit_20260311_atmosclus_NMIP3_TEST_fNleach_natonly.nc",
  "River_Nitrogen_Load_Data.csv","River_obs_analysis.txt"))
riverstatic <- c(paste0(c("LandMask_Loop","DistMat","VISITro_nat_ag","RivArea","HumanN_future","dat_tas","dat_dir"),".rdat"),
                 "SSP_update.gdx","regionSSP.map")
shared <- c(shared,file.path(river,"Data_pd",riverstatic),
  if(gmd)file.path(river,c("visit_20260311_atmosclus_NMIP3_TEST_fNleach_agronly.nc","Data_pd/EDGAR_NH3_1970_2022.csv")))
missing <- function(p) p[is.na(file.info(p)$size) | file.info(p)$size<=0]
bad <- unique(missing(c(files,shared)))
cat(a[3],mode,":",nrow(cases),"Nflow cases;",length(unique(cases$raw_scenario)),"future upstream scenarios.\n")
if(length(bad)) {
  writeLines(bad,stderr())
  stop(length(bad)," required files absent/empty (listed above); no fallback.",call.=FALSE)
}
if(a[1]=="prepare") {
  private <- file.path(w,"NflowModel")
  outputs <- file.path(w,c("scenario.env","nflow_inputs.txt","planned_cases.csv","nue_targets.csv",if(gmd)"extra2020.env"))
  stopifnot(dir.exists(w),!any(file.exists(outputs)),all(startsWith(files,paste0(dat,"/"))))
  writeLines(config(src=private),outputs[1])
  writeLines(substring(files,nchar(dat)+2L),outputs[2])
  write.csv(cases,outputs[3],row.names=FALSE)
  writeLines(target_lines,outputs[4])
  if(gmd) writeLines(config(TRUE,private),outputs[5])
}
cat("Source file and registry preflight passed. No model was run by this check.\n")
