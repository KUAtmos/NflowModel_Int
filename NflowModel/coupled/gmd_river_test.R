# Read-only. Supply model_root, OFF scenario root, ON scenario root for the
# optional real-data compatibility test. Does not route, fit or create files.
argv <- commandArgs(TRUE)
myfile <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE))
source(file.path(dirname(myfile),"gmd_river.R"))
check_fails <- function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
x <- data.frame(G=c("a","b","a"),YEMF=c(2030,2030,2050),SCENARIO="A",v=c(1,2,3))
stopifnot(identical(gmd_case_slice(x,2030,"A","v")$v,c(1,2)))
check_fails(gmd_case_slice(rbind(x,x),2030,"A","v"))
check_fails(gmd_case_slice(x,2030,"B","v"))
check_fails(gmd_case_slice(transform(x,v=Inf),2030,"A","v"))
rgdx.param <- function(f, s) if(s=="GA") data.frame(G=c("a","b"),GA=c(12,3)) else
  data.frame(i4=c("b","a"),i2=c("2030","2050"),i3=c("PAS","PDRIR"),VY_load=c(.3,.4))
rgdx.set <- function(...) data.frame(G=c("a","b"),I=c("5","6"),J=c("7","8"))
expected <- gmd_land_for_deco("land","grid",c(2030,2050))
stopifnot(isTRUE(all.equal(expected$LUAREA,c(900,4800))),identical(expected$lat,c(6,5)))
check_fails(gmd_land_for_deco("land","grid",2100))
# Unmapped PLUM-only row is absent from every basin, just as in Deco2.R.
old_par <- rgdx.param
rgdx.param <- function(f,s) if (s=="VY_load") rbind(old_par(f,s),
  data.frame(i4="outside", i2="2030", i3="PAS", VY_load=.2)) else old_par(f,s)
z <- gmd_land_for_deco("land","grid",c(2030,2050))
stopifnot(identical(expected$LUAREA,z$LUAREA),
          identical(unname(attr(z,"mapping_audit")$missing_MAP_GIJ_rows),c(1L,0L)))
# Mapped row lacking an area must not disappear into the dropped-row tally.
rgdx.set <- function(...) data.frame(G=c("a","b","outside"),I=5,J=c(6,7,8))
check_fails(gmd_land_for_deco("land","grid",c(2030,2050)))
rgdx.param <- function(f,s) if (s=="GA") data.frame(G=c("a","b"),GA=c(NA_real_,3)) else old_par(f,s)
check_fails(gmd_land_for_deco("land","grid",c(2030,2050)))
if(length(argv)) {
  stopifnot(length(argv)==3L)
  root <- normalizePath(argv[1]); wd <- file.path(root,"VISIToRN")
  # Verify archived river output and factor data have identical basin keys,
  # units and case coverage as the live-run checks assume.
  read_obj <- function(nm, file) {e<-new.env(parent=emptyenv());load(file,e); e[[nm]]}
  ref <- rbind(transform(read_obj("df_river_all",file.path(wd,"Data_pd/df_river_all_NMIP3.rdat")),scenario_case="BaU"),
               transform(read_obj("df_river_all_mit",file.path(wd,"Data_pd/df_river_all_mit_NMIP3.rdat")),scenario_case="500C"))
  fac <- read_obj("df_factor_identity_4f",file.path(wd,"Data_pd/df_Nload_differential_decomposition_4factor.rdat"))
  key <- function(d) paste(d$scenario_case,d$year,as.character(d$rivnum),sep="/")
  ix <- match(key(ref),key(fac))
  stopifnot(!anyDuplicated(key(ref)),!anyNA(ix),isTRUE(all.equal(as.numeric(ref$Nload),as.numeric(fac$Nload_GgN[ix]),tolerance=1e-10)))
  for(i in 2:3){
    cache <- file.path(argv[i],"gmd_500c")
    e <- new.env(parent=emptyenv()); load(file.path(cache,"nflow_2030.rdat"),e)
    l <- read_obj("OUTleadis", file.path(cache,"OUTleadis2030.rdat"))
    stopifnot(identical(l,e$OUTleadis))
    for (spec in c("Inputdis:Input","INferdis:Fert_Use_Grid","INmandis:ManureGrid",
                   "INdepdis:N_deposition_grid","INfixdis:N_fix","OUTcropdis:CropN",
                   "OUTcropcropdis:CropN","OUTcroppasdis:OUTcroppas","OUTresdis:OUTresgrid",
                   "OUTgasdis:OUTgasgrid","OUTgascropdis:OUTgascropgrid","OUTgaspasdis:OUTgaspasgrid",
                   "OUTgasdis_N2:OUTgasgrid","OUTgasdis_NH3:OUTgasgrid","OUTgasdis_NOx:OUTgasgrid","OUTleadis:OUTleagrid")) {
      s <- strsplit(spec,":",fixed=TRUE)[[1]]
      invisible(gmd_case_slice(e[[s[1]]],2030,"SSP2_500C_CACN_NoCC",s[2]))
    }
    message("PASS: 16 grid tables, 500C 2030, ",c("off","on")[i-1])
    rm(e,l); gc(verbose=FALSE)
  }
}
cat("PASS: nutrient-flow lineage, agricultural area and GMD archive contracts\n")
