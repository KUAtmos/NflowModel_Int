# GMD river stage of a coupled PBS job. No qsub: the existing allocation
# sequentially executes this file once per requested fertilizer method.
check_file <- function(paths) {
  bad <- !file.exists(paths) | is.na(file.size(paths)) | file.size(paths) <= 0
  if (any(bad)) stop("Missing/empty file: ",paste(paths[bad],collapse=", "))
}
check_png <- function(path) {
  check_file(path)
  con <- file(path, "rb"); on.exit(close(con))
  stopifnot(identical(as.integer(readBin(con, "raw", n=8)), c(137L,80L,78L,71L,13L,10L,26L,10L)))
}
gmd_case_slice <- function(x, year, raw, value) {
  stopifnot(all(c("G", "YEMF", value) %in% names(x)), is.numeric(x[[value]]))
  keep <- as.character(x$YEMF) %in% as.character(year)
  if ("SCENARIO" %in% names(x)) keep <- keep & as.character(x$SCENARIO) %in% raw
  z <- x[keep,,drop=FALSE]
  stopifnot(nrow(z) > 0L, !anyNA(z$G), all(nzchar(as.character(z$G))),
            !anyDuplicated(z$G), all(is.finite(z[[value]])))
  z
}

# RawDataProcess.R constructs the area of each land-use class from the same
# GDX as routing. Its VY_load2 is not serialized by save_case_outputs().
# These are exactly the columns Deco2 consumes; the region area ratio is
# not used there. GDX readers below are those defined by VISIToRN_input.r.
gmd_land_for_deco <- function(land, grid, years) {
  lu <- rgdx.param(land, "VY_load")
  ga <- rgdx.param(grid, "GA")
  gi <- rgdx.set(grid, "MAP_GIJ")
  stopifnot(all(c("i2","i3","i4","VY_load") %in% names(lu)),
            all(c("G","GA") %in% names(ga)), all(c("G","I","J") %in% names(gi)),
            !anyDuplicated(ga$G), !anyDuplicated(gi$G))
  lu <- lu[as.character(lu$i2) %in% as.character(years),,drop=FALSE]
  g <- as.character(lu$i4); a <- match(g,ga$G); ij <- match(g,gi$G)
  # Deco2.R joins by grid coordinates and then removes missing/zero river
  # IDs. A PLUM-only cell absent from MAP_GIJ cannot contribute to any
  # basin, including the G -> basin mapping. Do not drop a *mapped* cell
  # for a missing GA: that would silently change basin area/input.
  mapped <- !is.na(ij)
  stopifnot(nrow(lu)>0, all(!is.na(a[mapped])))
  lu_year <- as.integer(as.character(lu$i2))
  before <- vapply(years,function(y) sum(lu_year==y),integer(1))
  unmapped <- vapply(years,function(y) sum(lu_year==y & !mapped),integer(1))
  lu <- lu[mapped,,drop=FALSE]; g <- g[mapped]; a <- a[mapped]; ij <- ij[mapped]
  z <- data.frame(G=g, i2=as.integer(as.character(lu$i2)), i3=as.character(lu$i3),
                  LUAREA=as.numeric(lu$VY_load)*as.numeric(ga$GA[a])*1000,
                  lat=as.numeric(as.character(gi$I[ij])), lon=as.numeric(as.character(gi$J[ij])),
                  stringsAsFactors=FALSE)
  stopifnot(setequal(unique(z$i2), years), all(is.finite(z$LUAREA)),
            all(z$lat %in% 1:360), all(z$lon %in% 1:720))
  kept <- vapply(years,function(y) sum(z$i2==y),integer(1))
  stopifnot(identical(before, kept + unmapped))
  attr(z,"mapping_audit") <- data.frame(year=years,landuse_rows=before,
      missing_MAP_GIJ_rows=unmapped,area_rows=kept,
      mapped_landuse_area_ha=vapply(years,function(y)sum(z$LUAREA[z$i2==y]),numeric(1)))
  z
}

gmd_river_main <- function(args=commandArgs(TRUE)) {
  if (length(args) != 4L) stop("gmd_river.R MODEL_ROOT PRIVATE_WORK NFLOW_CASE_ROOT on|off")
  model <- normalizePath(args[1L],mustWork=TRUE); work <- normalizePath(args[2L],mustWork=TRUE)
  cases <- normalizePath(args[3L],mustWork=TRUE); mode <- tolower(args[4L])
  stopifnot(mode %in% c("on","off"), model != work, isTRUE(capabilities("cairo")))
  self <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE))
  stopifnot(length(self)==1L)
  pkg <- dirname(normalizePath(self,mustWork=TRUE))
  argquote <- function(x) vapply(as.character(x),shQuote,character(1),USE.NAMES=FALSE)
  run <- function(exe, params) {
    status <- system2(exe,argquote(params))
    if (status != 0L) stop("Error exit ",status," from ",exe,": ",params[1L])
  }
  run("python3",c(file.path(pkg,"gmd_river_stage.py"),model,work,cases,mode))
  rv <- file.path(work,"VISIToRN"); dat <- file.path(rv,"Data_pd"); out <- file.path(rv,"output")
  rsrc <- file.path(work,"NflowModel","R")
  receipt <- read.csv(file.path(out,"gmd_river_inputs.csv"),stringsAsFactors=FALSE)
  stopifnot(all(receipt$mode==mode), !anyDuplicated(receipt$role[startsWith(receipt$role,"nflow_")]))
  tags <- c("BaU","500C")
  names(tags) <- c("gmd_baseline","gmd_500c")
  raw <- c(BaU="SSP2_BaU_NoCC","500C"="SSP2_500C_CACN_NoCC")
  years <- list(BaU=c(2010L,2030L,2050L,2100L),"500C"=c(2030L,2050L,2100L))
  suffixes <- c(as.character(years$BaU),paste0(years[["500C"]],"mit"))
  specs <- c(Inputdis="Input", INferdis="Fert_Use_Grid", INmandis="ManureGrid",
             INdepdis="N_deposition_grid", INfixdis="N_fix", OUTcropdis="CropN",
             OUTcropcropdis="CropN", OUTcroppasdis="OUTcroppas", OUTresdis="OUTresgrid",
             OUTgasdis="OUTgasgrid", OUTgascropdis="OUTgascropgrid", OUTgaspasdis="OUTgaspasgrid",
             OUTgasdis_N2="OUTgasgrid", OUTgasdis_NH3="OUTgasgrid", OUTgasdis_NOx="OUTgasgrid",
             OUTleadis="OUTleagrid")
  for (case in names(tags)) {
    tag <- tags[[case]]
    for (yr in years[[tag]]) {
      label <- paste0(yr, if(tag=="500C") "mit" else "")
      nfile <- file.path(cases,case,paste0("nflow_",yr,".rdat"))
      lefile <- file.path(dat,paste0("OUTleadis",label,".rdat"))
      rec <- receipt[match(paste0(c("nflow_","leaching_"),label),receipt$role),]
      stopifnot(identical(unname(tools::md5sum(c(nfile,lefile))),rec$md5))
      e <- new.env(parent=emptyenv()); ref <- new.env(parent=emptyenv())
      load(nfile,e); load(lefile,ref)
      stopifnot(identical(e$OUTleadis, ref$OUTleadis), all(names(specs) %in% ls(e)))
      # The unmodified GMD river input reader selects by year only. Reject
      # ambiguous scenario rows in its dedicated per-case artifact.
      flow <- e$OUTleadis[as.character(e$OUTleadis$YEMF) %in% as.character(yr),,drop=FALSE]
      stopifnot(!anyDuplicated(flow$G),
                !"SCENARIO" %in% names(flow) || all(as.character(flow$SCENARIO)==raw[[tag]]))
      for (nm in names(specs))
        assign(paste(nm,tag,yr,sep="_"),gmd_case_slice(e[[nm]],yr,raw[[tag]],specs[[nm]]),
               envir=.GlobalEnv)
      rm(e,ref,flow); gc(verbose=FALSE)
    }
  }
  options(bitmapType="cairo")
  Sys.unsetenv("VISITORN_CASES")
  Sys.setenv(VISITORN_ARRAY_ONLY="off",VISITORN_REUSE_ARRAYS="off",VISITORN_ARRAY_OUTPUT_DIR=dat)
  assign("ParFit_input",c(940.7691253,12.04265895,2.959583837),envir=.GlobalEnv)
  setwd(rsrc)
  sys.source(file.path(rsrc,"VISIToRN_input.r"),envir=.GlobalEnv)
  stopifnot(normalizePath(getwd())==normalizePath(rv), isTRUE(NMIP3),
            identical(ParFit_input,c(940.7691253,12.04265895,2.959583837)),
            identical(names(results),suffixes), !reuse_existing_arrays, isTRUE(run_river_after_array),
            normalizePath(array_output_dir)==normalizePath(dat))
  run(file.path(R.home("bin"),"Rscript"),c("--vanilla", file.path(rv,"validate_leaching_arrays.R")))
  val <- read.csv(file.path(out,"VISIToRN_leaching_array_validation.csv"),stringsAsFactors=FALSE)
  stopifnot(nrow(val)==7L,setequal(val$case,suffixes),all(val$pass))
  # Free daily model buffers and maps before loading the two PLUM GDXs.
  # Keep per-case river-mouth tables, basin/grid maps and the GDX readers
  # that the original Deco2.R consumes from this R session.
  drop <- c(ls(.GlobalEnv,pattern="^(VISITnl_|conc_result_)"),
            intersect(ls(.GlobalEnv),c("VISITro_nat_ag","RivArea","dat_tas","DistMat",
                     "HumanN_future","LandMask_Loop","dat_dir")))
  rm(list=drop,envir=.GlobalEnv); gc(verbose=FALSE)
  land_audit <- list()
  for (tag in tags) {
    z <- gmd_land_for_deco(file.path(rv,paste0("results_",raw[[tag]],".gdx")),
                           file.path(rv,"data_prep.gdx"),years[[tag]])
    land_audit[[tag]] <- transform(attr(z,"mapping_audit"), scenario=raw[[tag]],
                                   source_role=paste0("land_",tag), method=mode)
    for (yr in years[[tag]])
      assign(paste("VY_load2",tag,yr,sep="_"), z[z$i2==yr,,drop=FALSE],envir=.GlobalEnv)
    rm(z); gc(verbose=FALSE)
  }
  write.csv(do.call(rbind,land_audit),file.path(out,"gmd_land_mapping_audit.csv"),row.names=FALSE)
  sys.source(file.path(rsrc,"Deco2.R"), envir=.GlobalEnv)
  for(tag in tags) invisible(plot_differential_decomposition_top14(scenario_name=tag, out_dir=out))
  top <- df_diff_decomp_summary_4f[df_diff_decomp_summary_4f$rivnum %in% top_rivers14_diff$rivnum,]
  vals <- c("delta_Nload_original_GgN","contrib_POP_GgN","contrib_Area_POP_GgN",
            "contrib_Ninput_Area_GgN","contrib_Nload_Ninput_GgN","interaction_residual_GgN",
            "closure_error_GgN")
  stopifnot(length(unique(top_rivers14_diff$rivnum))==14L,nrow(top)==84L,
            !anyDuplicated(top[c("scenario_case","year","rivnum")]),
            setequal(top$scenario_case,tags),setequal(top$year, years[["500C"]]),
            all(vapply(top[vals],function(x) all(is.finite(x)),logical(1))),
            max(abs(top$closure_error_GgN)) < 1e-8)
  routed <- rbind(transform(df_river_all,scenario_case="BaU"),
                  transform(df_river_all_mit,scenario_case="500C"))
  key <- function(d) paste(d$scenario_case,d$year,as.character(d$rivnum),sep="/")
  f <- df_factor_identity_4f
  # Outlet tables are authoritative; full joins may also retain land-only
  # basins without outlet data. Verify all routed keys, not merely top 14.
  ix <- match(key(routed),key(f))
  stopifnot(!anyDuplicated(key(routed)),!anyNA(ix),
            isTRUE(all.equal(as.numeric(routed$Nload),as.numeric(f$Nload_GgN[ix]),tolerance=1e-10)))
  cmp <- file.path(out,"Differential_csv")
  for (kind in c("long","summary")) {
    hits <- list.files(cmp,pattern=paste0("^Nload_differential_decomposition_4factor_",kind,"_.*[.]csv$"))
    stopifnot(length(hits)==1L); check_file(file.path(cmp,hits))
  }
  pngs <- c("Obs_compare_NMIP3.png","River_Nload_top14_NMIP3.png",
            unlist(lapply(c("C_fw_ratio_6class_","Q_out_log_map_","QoutNint_geos_Nbud_"),
                          function(k) paste0(k,suffixes,"_NMIP3.png"))),
            paste0("Differential_Nload_decomposition_4factor_",c("BaU","500C","BaU_500C"),"_top14.png"))
  invisible(lapply(file.path(out,pngs),check_png))
  for (lab in suffixes) {
    fcsv <- file.path(out,paste0("C_fw_summary_",lab,"_NMIP3.csv"))
    check_file(c(fcsv, file.path(out,paste0("C_fw_analysis_",lab,"_NMIP3.rdat"))))
    z <- read.csv(fcsv,stringsAsFactors=FALSE)
    stopifnot(nrow(z)==1L, as.character(z$case_label)==lab, z$n_valid>0L, is.finite(z$mean_mgN_L))
  }
  keep <- c(file.path(dat,c("df_river_all_NMIP3.rdat","df_river_all_mit_NMIP3.rdat",
                           "df_Nload_differential_decomposition_4factor.rdat",
                           "df_basin_nflow_all.csv","df_basin_nflow_load_all.csv")),
            file.path(rv,"obs_compare_metrics_NMIP3.rdat"))
  check_file(keep)
  store <- file.path(out,"river_tables")
  stopifnot(dir.create(store), all(file.copy(keep,store,overwrite=FALSE)),
            identical(unname(tools::md5sum(keep)),unname(tools::md5sum(file.path(store,basename(keep))))))
  save <- list.files(out,recursive=TRUE,full.names=TRUE)
  write.csv(data.frame(relative_path=substring(save,nchar(out)+2L),bytes=file.size(save),
                       md5=unname(tools::md5sum(save)),mode=mode),
            file.path(out,"gmd_river_products.csv"),row.names=FALSE)
  writeLines(c(paste0("fertilizer_method=",mode),"gmd_non_No_cases=BaU,500C","case_years=7",
               paste0("verified_pngs=",length(pngs)),"top14_decomposition_rows=84",
               paste0("max_closure_error_GgN=",max(abs(top$closure_error_GgN)))),
             file.path(out,"gmd_river.ok"))
}
if(sys.nframe()==0L) gmd_river_main()
