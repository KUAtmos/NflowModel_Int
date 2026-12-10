# Read-only contract and mathematical parity tests; no routing or figure writes.
# Rscript matrix_figures_test.R <model_root_with_paper_archive>
args <- commandArgs(TRUE)
stopifnot(length(args)==1L)
root <- normalizePath(args[1], mustWork=TRUE)
script <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE))
source(file.path(dirname(script),"matrix_figures.R"),encoding="UTF-8")
suppressPackageStartupMessages(library(dplyr))
bad <- function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
dummy <- rbind(data.frame(scenario_name="baseline",year=2010L),
               expand.grid(scenario_name=matrix_cases(),year=c(2030L,2050L,2100L)))
dummy$aim_plum_file <- script
matrix_validate_plan(dummy)
bad(matrix_validate_plan(rbind(dummy,dummy[1,])))
bad(matrix_validate_plan(dummy[-2,]))
bad(matrix_reselect(quote(c("REF","CM")),quote(c("BaU","500C")),quote(new)))
rv <- file.path(root,"VISIToRN")
deco <- matrix_read_program(file.path(root,"NflowModel/R/Deco2.R"))
# Populate all 16 case labels from historical paper fixtures so the same
# scientific inputs can be compared to the existing 4-factor tables.
# This replication is exclusively a parity TEST, not a scenario result.
read1 <- function(file,name) {
  u <- new.env(parent=emptyenv()); load(file.path(rv,"Data_pd",file),u); u[[name]]
}
archive <- "df_Nload_differential_decomposition_4factor.rdat"
truth <- read1(archive,"df_diff_decomp_summary_4f")
ref <- read1(archive,"df_factor_identity_4f")
top <- ref %>% filter(scenario_case=="BaU",year==2010L) %>% arrange(desc(abs(Nload_GgN))) %>% head(14)
ids <- as.character(top$rivnum)
e <- new.env(parent=.GlobalEnv)
for (nm in c("df_basin_agarea_per_pop_all","df_basin_input_per_area_all","df_basin_load_per_leach_all")) {
  one <- read1(paste0(nm,".rdat"),nm)
  one <- one[as.character(one$rivnum) %in% ids,]
  e[[nm]] <- bind_rows(lapply(matrix_cases(),function(n) {
    f <- if(n=="baseline") "BaU" else "500C"
    z <- one[one$scenario_case==f & (n=="baseline" | one$year!=2010L),]
    z$scenario_case <- n
    z
  }))
}
matrix_decompose(deco,e)
got <- e$df_diff_decomp_summary
orig <- truth[as.character(truth$rivnum) %in% ids,]
quant <- c("delta_Nload_original_GgN","contrib_POP_GgN","contrib_Area_POP_GgN",
           "contrib_Ninput_Area_GgN","contrib_Nload_Ninput_GgN","interaction_residual_GgN")
key <- function(z) paste(z$year,z$rivnum)
for (n in matrix_cases()) {
  a <- got[got$scenario_case==n,]; b <- orig[orig$scenario_case==(if(n=="baseline") "BaU" else "500C"),]
  i <- match(key(a),key(b)); stopifnot(nrow(a)==42L,!anyNA(i))
  for (col in quant) stopifnot(isTRUE(all.equal(a[[col]],b[[col]][i],tolerance=1e-10)))
}
stopifnot(identical(as.character(e$top_rivers14_diff$rivnum),ids))
cat("PASS: 16-case keys, invalid/missing inputs rejected, top-14 ranking and all four first-order terms, interaction and total match the archived paper results.\n")
# For a routed scenario fixture, confirm supplying its serialized cumulative
# water as one time slice exactly preserves the paper routine's concentration.
route <- new.env(parent=emptyenv())
scenario <- file.path(rv,"output/scenarios/baseline")
load(file.path(scenario,"raw/2010/routing_output.rdat"), route)
water <- apply(array(route$Qout_int,c(720L,360L,1L)),c(1,2),sum,na.rm=TRUE)
conc <- route$QoutNint / water
conc[water <= 0 | !is.finite(conc)] <- NA_real_
stopifnot(isTRUE(all.equal(conc*1e6,route$C_fw_mgL)))
# Run the ORIGINAL observation joins and conversions up to positive matched
# loads, stopping before plotting, regression or any output to source folders.
r <- matrix_read_program(file.path(rv,"Run_VISIToRN.r"))
matrix_eval(r,"make_obs_compare_plot",e)
obs_steps <- as.list(body(e$make_obs_compare_plot))[-1]
pos <- which(vapply(obs_steps,function(x) is.call(x) && identical(x[[1]],quote(`<-`)) &&
                       identical(x[[2]],quote(dat_pos)),logical(1)))
stopifnot(length(pos)==1L)
o <- new.env(parent=.GlobalEnv)
o$model_df <- utils::read.csv(file.path(scenario,"tables/river_load_2010.csv"),stringsAsFactors=FALSE)
o$model_df$Nload <- o$model_df$n_load_kg
setwd(rv)
for (step in obs_steps[seq_len(pos)]) eval(step,o)
stopifnot(nrow(o$dat_pos)>=3, !anyDuplicated(o$dat_pos$csv_name),
          all(o$dat_pos$Nload_Tg>0), all(o$dat_pos$DIN_load_Tg>0))
cat("PASS: saved cumulative water reproduces concentration; original observation joins yielded",
    nrow(o$dat_pos),"positive matched basins.\n")
