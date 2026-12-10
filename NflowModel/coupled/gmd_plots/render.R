# One clean R process per method; input/output directories prepared by the PBS wrapper.
a <- commandArgs(TRUE); stopifnot(length(a)==6L)
model <- normalizePath(a[1],mustWork=TRUE); rawroot <- normalizePath(a[2],mustWork=TRUE)
extra <- normalizePath(a[3],mustWork=TRUE); mode <- tolower(a[4]); support <- normalizePath(a[5],mustWork=TRUE)
arch <- normalizePath(a[6],mustWork=TRUE)
stopifnot(mode %in% c("on","off"),dir.exists("../output"),!length(list.files("../output",all.files=FALSE)))
for(pkg in c("gdxrrw","dplyr","tidyr","readr","ggplot2","sf","rnaturalearth","rnaturalearthdata","cowplot","patchwork","scales","purrr","tibble","stringr","grid")) {
  loadNamespace(pkg)
}
stopifnot(capabilities("cairo")); options(bitmapType="cairo",warn=1)
suppressPackageStartupMessages(library(gdxrrw))
gdxrrw::igdx(Sys.getenv("GAMS_DIR"))
read_base <- function(path, fmt) read.csv(file.path(path,fmt),stringsAsFactors=FALSE)
oldbase <- file.path(rawroot,"gmd_baseline")
same_inputs <- function(p) {
  z <- read_base(p,"input_manifest.csv"); z<-z[z$purpose=="summary_reference",c("input","scenario","md5"),drop=FALSE]
  z<-z[order(z$input),,drop=FALSE];rownames(z)<-NULL;z
}
stopifnot(nrow(same_inputs(oldbase))>=6L,identical(same_inputs(oldbase),same_inputs(extra)))
for(p in c(oldbase,extra)) {
  md<-read_base(p,"manifest.csv");stopifnot(nrow(md)==1L,md$raw_scenario=="SSP2_BaU_NoCC",md$use_nue2010_fertilizer==(mode=="on"),!md$scenario_nue,md$random_seed_base==20260918L)
}
# The extra-year job reconstructed the same base-year state for the NUE reference.
# Compare actual values, not filename or timestamps.
read_base_obj <- function(p) {e<-new.env();load(file.path(p,"nflow_2010.rdat"),e);e}
xb<-read_base_obj(oldbase); xe<-read_base_obj(extra)
for(v in c("INfercropdis","INferdis","OUTgasdis_NH3","OUTleadis")) stopifnot(identical(xb[[v]],xe[[v]]))
rm(xb,xe);invisible(gc())
for (f in c("adapter.R","bars.R","maps.R")) sys.source(file.path(support,f), .GlobalEnv)
message("Preparing GMD objects for ",mode," from ",rawroot)
prov <- prepare_gmd_plot_env(model,rawroot,extra,mode)
stopifnot(is.data.frame(prov),nrow(prov)==8L)
utils::write.csv(prov,"../output/source_cases.csv",row.names=FALSE)
message("Rendering GMD global, regional and ammonia figures: ",mode)
render_gmd_bars(model)
utils::write.csv(get("Result",.GlobalEnv), "../output/plot_source_global.csv",row.names=FALSE)
utils::write.csv(get("OUTgas_species",.GlobalEnv), "../output/plot_source_species.csv",row.names=FALSE)
utils::write.csv(get("NH3_comp",.GlobalEnv), "../output/plot_source_NH3.csv",row.names=FALSE)
message("Rendering GMD current and legacy maps: ",mode)
render_gmd_maps(model,rawroot,script_dir=file.path(arch,"before","NflowModel","R"))
message("Rendering finished for ",mode)
