# Run: Rscript --vanilla test_nue_flow_tables.R /path/to/nue_flow_tables.R
test <- function() {
  exe <- normalizePath(commandArgs(TRUE)[1],winslash="/",mustWork=TRUE)
  r <- file.path(R.home("bin"),"Rscript")
  td <- tempfile("nflow-table-test-"); dir.create(td); on.exit(unlink(td,recursive=TRUE))
  cases<-file.path(td,"cases"); dir.create(cases)
  figs <- function(i) {x<-file.path(td,paste0("fig",i));dir.create(x);x}
  dirs <- sapply(1:4,figs)
  regions<-c("BRA","CAN","CHN","CIS","IND","JPN","TUR","USA","XAF","XER","XE25","XLM","XME","XNF","XOC","XSA","XSE")
  specs<-list(gmd_baseline=c(2010,2030,2050,2100),gmd_500c=c(2030,2050,2100))
  raw<-c(gmd_baseline="SSP2_BaU_NoCC",gmd_500c="SSP2_500C_CACN_NoCC")
  for (id in names(specs)) {
    years<-specs[[id]]; dd<-file.path(cases,id);dir.create(dd); ss<-list()
    meta<-data.frame(scenario_name=id,raw_scenario=unname(raw[id]),scenario_gmd_inputs=TRUE,use_nue2010_fertilizer=TRUE,years=paste(years,collapse=","))
    write.csv(meta,file.path(dd,"manifest.csv"),row.names=FALSE)
    for (y in years) {
      # Negative signed value must survive; pasture harvest is a deliberate distractor.
      scenario_audit<-data.frame(G=seq_along(regions),YEMF=y,RegionCode=regions,
        fert_crop=1:17,fert_pas=2:18,crop_n=c(-1,2:17),residue_n=17:1/2,synthetic_fert_crop=0,pasture_n=999)
      nflow_fertilizer_estimate_audit<-data.frame(G=seq_along(regions))
      scenario_summary<-with(scenario_audit,data.frame(year=y,scenario_name=id,flow_unit="Tg N yr-1",
        fertilizer_crop=sum(fert_crop),fertilizer_pasture=sum(fert_pas),fertilizer_total=sum(fert_crop+fert_pas),
        crop_n=sum(crop_n),residue_n=sum(residue_n)))
      ss[[length(ss)+1L]]<-scenario_summary
      save(scenario_audit,scenario_summary,nflow_fertilizer_estimate_audit,file=file.path(dd,paste0("nflow_",y,".rdat")))
    }
    if (id=="gmd_500c") { shared<-ss[[1]];shared$year<-2010L;ss<-c(list(shared),ss) }
    write.csv(do.call(rbind,ss),file.path(dd,"summary.csv"),row.names=FALSE)
  }
  run<-function(d,mode="on") {
    out<-suppressWarnings(system2(r,c("--vanilla",shQuote(exe),shQuote(td),shQuote(cases),mode,shQuote(d)),stdout=TRUE,stderr=TRUE))
    if(is.null(attr(out,"status"))) 0L else attr(out,"status")
  }
  stopifnot(run(dirs[1])==0)
  out<-read.csv(file.path(dirs[1],"nue_flow_timeseries.csv"))
  bra<-subset(out,scenario=="gmd_baseline"&year==2010&region=="BRA")
  stopifnot(nrow(out)==126,bra$OUTcrop_cropland_TgN_yr==-1,bra$OUTres_cropland_TgN_yr==8.5,bra$INfer_total_TgN_yr==3,
            all(subset(out,region=="World")$INfer_cropland_TgN_yr==153))
  stopifnot(run(dirs[1])!=0,run(dirs[2],"off")!=0)
  sp<-file.path(cases,"gmd_500c","summary.csv"); s<-read.csv(sp);s$fertilizer_total[1]<-s$fertilizer_total[1]+1
  write.csv(s,sp,row.names=FALSE);stopifnot(run(dirs[3])!=0, !file.exists(file.path(dirs[3],"nue_flow_timeseries.csv")))
  cat("PASS: 7 x 18; signed and cropland-only outputs; regional sums; no clobber; wrong mode and altered totals rejected.\n")
}
test()
