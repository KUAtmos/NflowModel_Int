# GMD diagnostics only: no recalculation, graphics, clipping or rounding of flows.
# Usage: Rscript --vanilla nue_flow_tables.R WORKSPACE CASES MODE FIGDIR
# CASES = method-specific scenarios dir; FIGDIR is a fresh diagnostics directory.
# One shared historical reference (gmd_baseline/2010); 500C starts in 2030.
args <- commandArgs(TRUE)
stopifnot(length(args) == 4L)
work <- normalizePath(args[1], winslash="/", mustWork=TRUE)
cases <- normalizePath(args[2], winslash="/", mustWork=TRUE)
mode <- toupper(args[3])
fig <- normalizePath(args[4], winslash="/", mustWork=TRUE)
fail <- function(s) stop(s, call.=FALSE)
check <- function(ok, s) if (!isTRUE(ok)) fail(s)
close_enough <- function(a, b, message) {
  check(length(a) == length(b) && all(is.finite(c(a,b))) &&
          all(abs(a-b) <= 1e-9 * pmax(1,abs(a),abs(b))), message)
}
check(mode %in% c("ON","OFF") && dir.exists(work) && dir.exists(fig) && dir.exists(cases),"Invalid paths or method")
dest <- file.path(fig,"nue_flow_timeseries.csv")
check(!file.exists(dest),"Refusing to replace existing nue_flow_timeseries.csv")
aim17 <- c("BRA","CAN","CHN","CIS","IND","JPN","TUR","USA","XAF","XER",
           "XE25","XLM","XME","XNF","XOC","XSA","XSE")
spec <- list(gmd_baseline=c(2010L,2030L,2050L,2100L),gmd_500c=c(2030L,2050L,2100L))
raw <- c(gmd_baseline="SSP2_BaU_NoCC",gmd_500c="SSP2_500C_CACN_NoCC")
cols <- c("INfer_cropland_TgN_yr","INfer_pasture_TgN_yr","INfer_total_TgN_yr",
          "OUTcrop_cropland_TgN_yr","OUTres_cropland_TgN_yr")
summary_cols <- c("fertilizer_crop","fertilizer_pasture","fertilizer_total","crop_n","residue_n")
read_table <- function(p) utils::read.csv(p, stringsAsFactors=FALSE, check.names=FALSE)

aggregate_one <- function(id,y,folder,summary) {
  e <- new.env(parent=emptyenv()); loaded <- load(file.path(folder,paste0("nflow_",y,".rdat")),envir=e)
  check(all(c("scenario_audit","scenario_summary") %in% loaded) &&
          (("nflow_fertilizer_estimate_audit" %in% loaded) == (mode=="ON")), "Method or contents of .rdat inconsistent")
  row <- summary[summary$year==y,,drop=FALSE]
  sc <- e$scenario_summary
  check(nrow(row)==1L && nrow(sc)==1L && sc$year==y && sc$scenario_name==id &&
          identical(as.character(sc$flow_unit),"Tg N yr-1"), "Wrong scenario/year/unit in embedded summary")
  d <- e$scenario_audit
  need <- c("G","YEMF","RegionCode","fert_crop","fert_pas","crop_n","residue_n")
  check(all(need %in% names(d)) && nrow(d)>0 && !anyNA(d[need]) &&
          !anyDuplicated(as.character(d$G)) && all(nzchar(as.character(d$G))) &&
          all(as.character(d$YEMF)==as.character(y)),paste("Invalid grid IDs/years/metadata:", id, y))
  region <- as.character(d$RegionCode)
  check(setequal(unique(region),aim17),paste("Unknown or absent AIM17 region:",id,y))
  flows <- as.matrix(d[c("fert_crop","fert_pas","crop_n","residue_n")])
  check(is.numeric(flows) && all(is.finite(flows)),paste("Non-finite or non-numeric flux:",id,y))
  # Values in scenario_audit are already Tg N per model grid per year.
  # The audited RegionCode is assigned once per grid; do not reapply border
  # shares or the legacy plot's year-2010 display correction (238/243).
  # fert_crop is the model INfer including recycled residue, NOT synthetic_fert_crop.
  # crop_n is cropland harvest; pasture_n is never added. residue_n is OUTres.
  flows <- cbind(flows[,1],flows[,2],flows[,1]+flows[,2],flows[,3],flows[,4])
  colnames(flows) <- cols
  reg <- rowsum(flows,group=region,reorder=FALSE)[aim17,,drop=FALSE]
  global <- colSums(flows)
  close_enough(colSums(reg),global,paste("World != sum of 17 regions:",id,y))
  close_enough(global,as.numeric(unlist(row[1,summary_cols],use.names=FALSE)),
               paste("Disagreement with saved full-precision summary.csv:",id,y))
  close_enough(global,as.numeric(unlist(sc[1,summary_cols],use.names=FALSE)),
               paste("Disagreement with embedded summary:",id,y))
  result <- rbind(World=global,reg)
  data.frame(method=mode,scenario=id,year=y,region=rownames(result),result,
             row.names=NULL,stringsAsFactors=FALSE,check.names=FALSE)
}
out <- list()
for (id in names(spec)) {
  folder <- file.path(cases,id)
  meta <- read_table(file.path(folder,"manifest.csv"))
  summary <- read_table(file.path(folder,"summary.csv"))
  years <- spec[[id]]
  # The runner saves a shared 2010 grid archive under BaU only, but computes
  # and records the same historical scalar row in every case's summary.csv.
  summary_years <- sort(unique(c(2010L,years)))
  check(nrow(meta)==1L && meta$scenario_name==id && meta$raw_scenario==unname(raw[id]) &&
          isTRUE(meta$scenario_gmd_inputs) && identical(meta$use_nue2010_fertilizer,mode=="ON") &&
          identical(meta$years,paste(years,collapse=",")) &&
          all(summary$scenario_name==id) && all(summary$flow_unit=="Tg N yr-1") &&
          nrow(summary)==length(summary_years) && setequal(summary$year,summary_years),paste("Unexpected case metadata:",id))
  hist <- as.numeric(unlist(summary[summary$year==2010L,summary_cols],use.names=FALSE))
  if (id == "gmd_baseline") baseline_hist <- hist else
    close_enough(hist,baseline_hist,"500C and BaU disagree on the common 2010 reference")
  for (y in years) out[[length(out)+1L]] <- aggregate_one(id,y,folder,summary)
}
out <- do.call(rbind,out)
stopifnot(nrow(out)==126L,!anyDuplicated(out[c("method","scenario","year","region")]))
write.csv(out,dest,row.names=FALSE,na="")
cat("Verified 7 case-years x (World + 17 regions), Tg N yr-1:",dest,"\n")
