# Read an explicit, completed N-flow case root; do not rerun the nitrogen model.
# Call in an isolated scratch NflowModel/R with an empty (for these filenames)
# ../output. No writes to the live NflowModel/output, data or run directories.
gmd_map_filenames <- function() list(
  current=c("Input_2010.png","Input_Base_2100.png","Input_500C_2100.png",
    "Input_difference_500C_minus_Baseline_2100.png","Input_combined_2100.png",
    "outgas_2010.png","outgas_Base_2100.png","outgas_500C_2100.png",
    "outgas_difference_500C_minus_Baseline_2100.png","Outgas_combined_2100.png",
    "outlea_2010.png","outlea_Base_2050.png","outlea_500C_2050.png","Outlea_combined_2050.png",
    "outcrop_2010.png","outcrop_Base_2050.png","outcrop_500C_2050.png","Outcrop_combined_2050.png"),
  legacy=c("Input_Base_2100_ver2.png","Input_combined_rev.png","outgas_Base_2100_ver2.png","Outgas_combined.png"))

render_gmd_maps <- function(model_root, scenario_root, script_dir=file.path(model_root,"NflowModel","R")) {
  root <- normalizePath(model_root,mustWork=TRUE)
  raw <- normalizePath(scenario_root,mustWork=TRUE)
  output <- normalizePath("../output",mustWork=TRUE)
  if(identical(output,normalizePath(file.path(root,"NflowModel","output")))) stop("Refusing the live output directory")
  data <- file.path(root,"NflowModel","data")
  wanted <- gmd_map_filenames()
  if(any(file.exists(file.path(output,unlist(wanted))))) stop("Map output must start clean")
  data_prep <- file.path(data,"data_prep.gdx")
  cases <- c(gmd_baseline="SSP2_BaU_NoCC",gmd_500c="SSP2_500C_CACN_NoCC")
  tags <- c(gmd_baseline="BaU",gmd_500c="500C")
  for(pkg in c("sf","ggplot2","rnaturalearth","rnaturalearthdata","cowplot","scales","grid","gdxrrw","dplyr"))
    suppressPackageStartupMessages(library(pkg,character.only=TRUE))
  # The original two map scripts resolve their named data through globalenv().
  # Bind that lookup to this run's private context instead of trusting any
  # objects left behind by the other method or another script in the R session.
  e <- new.env(parent=globalenv()); e$globalenv <- function() e
  e$select <- dplyr::select
  paths <- file.path(script_dir,c("RawDataProcess.R","Visualization_Nmodel_newstyle.r","Visualization_Nmodel.r"))
  expected <- c("729762118e30f889c8fa3f4fbb4706ce","2ae6918f0abfce5b3ca973da81b91259","76eb09fd0a5cbee7d7ecbf3bac068b68")
  if(!identical(unname(tools::md5sum(paths)),expected)) stop("GMD map source changed; review expressions before running")
  trees <- lapply(paths,parse,encoding="UTF-8",keep.source=FALSE)
  lhs <- function(x) if(is.call(x) && identical(x[[1L]],as.name("<-")) && is.name(x[[2L]]))
    as.character(x[[2L]]) else ""
  unique_def <- function(tree,name) {i<-which(vapply(as.list(tree),lhs,"")==name);stopifnot(length(i)==1);i}
  # Same land-use symbol selection as the GMD calculation; source ONLY the
  # reader definition, not the raw model's executable expressions.
  eval(trees[[1]][[unique_def(trees[[1]],"read_plum_landuse")]],e)
  if(nzchar(Sys.getenv("GAMS_DIR"))) gdxrrw::igdx(Sys.getenv("GAMS_DIR"))
  map <- gdxrrw::rgdx.set(data_prep,"MAP_GIJ")
  stopifnot(all(c("G","I","J")%in%names(map)),!anyNA(map),!anyDuplicated(map$G))
  e$MAP_GIJ <- dplyr::transmute(map,G=G,lat=round(as.numeric(as.character(I)),1),lon=round(as.numeric(as.character(J)),1))
  stopifnot(all(e$MAP_GIJ$lat %in% 1:360),all(e$MAP_GIJ$lon %in% 1:720),!anyDuplicated(e$MAP_GIJ[c("lat","lon")]))
  garea <- gdxrrw::rgdx.param(data_prep,"GAIJ")
  stopifnot(ncol(garea)==3);names(garea)<-c("lat","lon","area")
  # RawDataProcess.R uses as.numeric (not an inferred lon/lat regridding).
  e$gridarea2 <- dplyr::mutate(garea,dplyr::across(c("lat","lon"),as.numeric))
  stopifnot(!anyDuplicated(e$gridarea2[c("lat","lon")]),all(is.finite(e$gridarea2$area)))
  ga <- gdxrrw::rgdx.param(data_prep,"GA")
  stopifnot(all(c("G","GA")%in%names(ga)),!anyNA(ga),!anyDuplicated(ga$G))
  classes <- c("PDRIR","WHTIR","GROIR","OSDIR","C_BIR","PDRRF","WHTRF","GRORF","OSDRF","C_BRF","OTH_A","PAS")
  for(id in names(cases)) {
    sce<-cases[[id]];tag<-tags[[id]]; yy<-if(id=="gmd_baseline") c(2010L,2050L,2100L) else c(2050L,2100L)
    d<-file.path(raw,id)
    inventory<-utils::read.csv(file.path(d,"input_manifest.csv"),stringsAsFactors=FALSE)
    source<-inventory[inventory$purpose=="scenario"&inventory$scenario==sce&inventory$input=="aim_plum",,drop=FALSE]
    stopifnot(nrow(source)==1L,basename(source$path)==paste0("results_",sce,".gdx"))
    plum<-file.path(data,basename(source$path))
    stopifnot(unname(tools::md5sum(plum))==source$md5)
    lu<-e$read_plum_landuse(plum)
    # Only these rows/fields enter the GMD maps. For a given i2/i3/G,
    # value*GA*1000 (ha) is the original map formula, not an area proxy.
    lu<-dplyr::filter(lu,as.character(i2)%in%as.character(intersect(yy,c(2010L,2100L))),as.character(i3)%in%classes)
    lu<-dplyr::rename(lu,G=i4)
    lu<-dplyr::left_join(lu,ga,by="G")
    lu<-dplyr::left_join(lu,e$MAP_GIJ,by="G")
    lu<-dplyr::transmute(lu,i2=as.numeric(as.character(i2)),i3=as.character(i3),lat=lat,lon=lon,LUAREA=value*GA*1000)
    stopifnot(nrow(lu)>0L,all(is.finite(lu$lat)),all(is.finite(lu$lon)),all(is.finite(lu$LUAREA)))
    for(y in yy) {
      physics<-new.env(parent=emptyenv())
      objects<-load(file.path(d,paste0("nflow_",y,".rdat")),envir=physics)
      required<-if(y==2050L)c("OUTleadis","OUTcropdis") else if(y==2010L)c("Inputdis","OUTgasdis","OUTleadis","OUTcropdis") else c("Inputdis","OUTgasdis")
      stopifnot(all(required %in% objects))
      for(prefix in required) {
        x<-physics[[prefix]]
        stopifnot(is.data.frame(x),all(c("G","YEMF")%in%names(x)),any(as.character(x$YEMF)==as.character(y)))
        x<-x[as.character(x$YEMF)==as.character(y),,drop=FALSE]
        stopifnot(!anyNA(x$G),!anyDuplicated(x$G),all(as.character(x$G)%in%as.character(e$MAP_GIJ$G)))
        if("SCENARIO"%in%names(x))stopifnot(all(as.character(x$SCENARIO)==sce))
        e[[paste(prefix,tag,y,sep="_")]]<-x
      }
      if(y!=2050L) {
        x<-lu[lu$i2==y,,drop=FALSE];stopifnot(nrow(x)>0)
        e[[paste("VY_load2",tag,y,sep="_")]]<-x
      }
      rm(physics);invisible(gc())
    }
    rm(lu);invisible(gc())
  }
  eval_map <- function(tree, start, allow, skip=character()) {
    written<-character()
    e$ggsave<-function(filename,...) {
      fname<-basename(filename)
      if(!identical(filename,paste0("../output/",fname))) stop("Unexpected GMD output target: ",filename)
      if(fname %in% skip) return(invisible(NULL))
      if(!fname %in% allow || fname %in% written || file.exists(filename))stop("Unplanned or pre-existing map: ",fname)
      ggplot2::ggsave(filename=filename,...)
      stopifnot(file.info(filename)$size>8L,
          identical(readBin(filename,"raw",8L),as.raw(c(137,80,78,71,13,10,26,10))))
      written <<- c(written,fname)
    }
    for(i in seq.int(start,length(tree)))eval(tree[[i]],e)
    stopifnot(length(written)==length(allow),setequal(written,allow))
  }
  new <- trees[[2]]
  for(n in c("crs_lonlat","moll_proj4","crs_moll","map_lat_min","map_lat_max"))
    eval(new[[unique_def(new,n)]],e)
  eval_map(new,unique_def(new,"world_lonlat"),wanted$current)
  # Render the old 3-panel maps with their OWN version's units, area bases
  # and layout. Its four overlapping single-panel filenames belong to the
  # new version and must not be silently overwritten.
  legacy_world <- which(vapply(as.list(trees[[3]]),lhs,"")=="world")
  stopifnot(length(legacy_world)==2L)
  eval_map(trees[[3]],legacy_world[2L],wanted$legacy,
           skip=c("Input_2010.png","Input_500C_2100.png","outgas_2010.png","outgas_500C_2100.png"))
  message("Rendered all 18 current + 4 legacy-only GMD map PNGs from: ",raw)
  invisible(unlist(wanted,use.names=FALSE))
}
