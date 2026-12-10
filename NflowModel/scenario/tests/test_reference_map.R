# Standalone numerical test, no external model input or R packages needed.
args<-commandArgs(TRUE)
stopifnot(length(args)==1)
source(args[1])
a<-data.frame(G=c("11","12","13","14"),year=2010,scenario="SSP2_BaU_NoCC",
              source=c("grid2010","grid2010","undefined2010","excluded_signed2010"),
              crop_n_prelimit=c(1,2,0,-1),residue_n_prelimit=c(1,2,0,0),
              manure=c(1,0,1,0),deposition=c(1,1,0,0),fixation=0,
              residue_return=c(1,0,0,0),legacy_infer=c(2,1,0,0),
              signed_fields=c("","","","harvest"),efficiency=c(.5,2,NA,NA))
g<-data.frame(G=as.character(11:15),YEMF=2010,RegionCode="R",grid_i=200L,
              grid_j=11:15,latitude=90.25-200*.5,longitude=(11:15)*.5-180.25)
x<-nue2010_table(a,g[5:1,])
stopifnot(identical(x$reference_status,c("grid2010","grid2010","undefined2010","excluded_signed2010","no_reference_record")),
          identical(x$NUE_percent,c(50,200,NA_real_,NA_real_,NA_real_)))
fail<-function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
b<-a;b$efficiency[1]<-.4;fail(nue2010_table(b,g))
b<-a;b$source[4]<-"grid2010";fail(nue2010_table(b,g))
fail(nue2010_table(a,g[-1,]))
g$longitude[1]<-0;fail(nue2010_table(a,g))
message("PASS: exact prelimit ratio including residue returns only once, >100%, undefined vs signed vs missing, coordinate and data-integrity checks.")
