# Read-only check of the actual source GDXs (including unused CM 2010).
# Rscript --vanilla gmd_river_audit_land.R MODEL_ROOT GAMS_DIR
a <- commandArgs(TRUE); stopifnot(length(a)==2L)
gdxrrw::igdx(a[2L])
data <- file.path(a[1L],"NflowModel/data"); grid <- file.path(data,"data_prep.gdx")
ga <- gdxrrw::rgdx.param(grid,"GA"); mp <- gdxrrw::rgdx.set(grid,"MAP_GIJ")
stopifnot(!anyDuplicated(ga$G),!anyDuplicated(mp$G))
for(s in c("SSP2_BaU_NoCC","SSP2_500C_CACN_NoCC")) {
  f <- file.path(data,paste0("results_",s,".gdx"))
  x <- gdxrrw::rgdx(f,list(name="VY_load",form="sparse"))
  years <- x$uels[[2]][x$val[,2]]
  for(yr in c("2010","2030","2050","2100")) {
    z <- x$val[years==yr,,drop=FALSE]; g <- x$uels[[4]][z[,4]]
    i <- match(g,as.character(ga$G)); j <- match(g,as.character(mp$G))
    area <- z[,5]*ga$GA[i]*1000
    print(data.frame(raw=s,year=yr,records=nrow(z),unmapped=sum(is.na(j)),no_ga=sum(is.na(i)),
          invalid_mapped_area=sum(!is.na(j)&!is.finite(area)),
          mapped_area_ha=sum(area[!is.na(j)],na.rm=TRUE)),row.names=FALSE)
    stopifnot(nrow(z)>0L, all(is.finite(area[!is.na(j)])))
  }
  rm(x);gc(verbose=FALSE)
}
