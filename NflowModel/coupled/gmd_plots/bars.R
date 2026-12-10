# Render from the in-memory objects of *one* method in a disposable GMD
# layout. No Make_Result_csv.r model loop, old Result.csv or PNG is read.
# Run in a clean R process for each method, before the map renderer.
gmd_bars_names <- function() {
  c("plot1_finalrep.png", "OUTgas_species_global.png",
    paste0("Nflow_global_regional_combined",c("","_code"),".png"),
    paste0("NH3_emiRegion",c("_2010","_2020","_code_2010","_code_2020"),".png"),
    as.vector(outer(c("Input_17_stacked_components","Output_17_finalrep"),
                    c("","_code","_500C","_500C_code"),function(x,y) paste0(x,y,".png"))),
    "Input_17_revised2.png","Input_17_revised2_500C.png")
}

render_gmd_bars <- function(model_root) {
  req <- function(x,msg) if(!isTRUE(x))stop(msg,call.=FALSE)
  g <- .GlobalEnv
  canon <- function(p) normalizePath(p,winslash="/",mustWork=TRUE)
  model_root <- canon(model_root)
  out <- canon("../output")
  prod <- canon(file.path(model_root,"NflowModel","output"))
  req(out!=prod && canon(".")!=canon(file.path(model_root,"NflowModel","R")),
      "Refusing to draw in the shared GMD source/output directory.")
  products <- gmd_bars_names()
  req(length(products)==18L && !anyDuplicated(products) &&
      !any(file.exists(file.path(out,products))),"A requested bar figure already exists.")

  # Both originals are reviewed; never run a changed top-level program blindly.
  original <- file.path(model_root,"NflowModel","R")
  modern <- file.path(original,"Visualization_Nmodel_newstyle.r")
  old <- file.path(original,"Visualization_Nmodel.r")
  req(identical(unname(tools::md5sum(c(modern,old))),
                c("2ae6918f0abfce5b3ca973da81b91259","76eb09fd0a5cbee7d7ecbf3bac068b68")),
      "GMD plotting sources differ from the reviewed versions.")
  req(identical(unname(tools::md5sum("input_data_config.R")),"3698568bce4e41e0b33a7250243434ad"),
      "Not using the reviewed AIM-Hub selector.")
  input_selector <- new.env(parent=g)
  sys.source("input_data_config.R",input_selector)
  hub <- input_selector$nflow_resolve_aimhub_file("../data","SSP2_BaU_NoCC")
  req(identical(basename(hub),"global_17_IAMC_legacy.gdx") &&
      identical(unname(tools::md5sum(hub)),"e112ae7023b1782748068d91c3385e77"),
      paste("NH3: the non-_No GMD IAMC file is required; selected:",hub))
  req(all(file.exists(c("../data/data_prep.gdx","../data/ISO17.csv",
      "../data/NH3_CEDS_emissions_by_country_sector_v_2025_03_18.csv",
      "../../VISIToRN/Data_pd/EDGAR_NH3_1970_2022.csv"))),
      "One or more original GMD comparison data files are missing.")

  sc_labels <- c("Base2010","Base2030","Base2050","Base2100","Mit2030","Mit2050","Mit2100")
  needed <- c("Result","OUTgas_species","OUTgasdis_NH3_2010","OUTgasdis_NH3_2020")
  for (tag in c("BaU","500C")) for (y in if(tag=="BaU")c(2010,2030,2050,2100) else c(2030,2050,2100)) {
    needed <- c(needed,paste(c("INferdis","INmandis","INdepdis","INfixdis","OUTcropdis",
           "OUTresdis","OUTgasdis","OUTleadis","Input_R"),tag,y,sep="_"))
  }
  missing <- setdiff(needed,ls(g))
  req(!length(missing),paste("Fresh GMD objects missing; refusing legacy CSV fallback:",paste(missing,collapse=", ")))
  for(name in c("Result","OUTgas_species")){
    tab <- get(name,envir=g,inherits=FALSE)
    req(is.data.frame(tab)&&setequal(as.character(tab$SCENARIO),sc_labels)&&
        length(tab$Total)==nrow(tab)&&all(is.finite(tab$Total)),paste("Incomplete fresh table:",name))
  }
  for (y in c(2010L,2020L)){
    z<-get(paste0("OUTgasdis_NH3_",y),envir=g,inherits=FALSE)
    mask<-as.character(z$SCENARIO)=="SSP2_BaU_NoCC" & as.character(z$YEMF)==as.character(y)
    req(is.data.frame(z)&&sum(mask,na.rm=TRUE)>0L&&all(is.finite(z$OUTgasgrid[which(mask)])),
        paste("Missing/invalid Baseline NH3 inventory for",y))
  }
  # Evaluate precisely the unmodified historical/regional/global drawing block,
  # ending before the map code, which is handled separately. The original
  # intentionally locates method-specific objects explicitly in globalenv().
  top <- parse(modern,encoding="UTF-8",keep.source=FALSE)
  cutoff <- which(vapply(top,function(x)is.call(x) &&
      identical(x[[1L]],quote(ggplot2::ggsave)) &&
      identical(x[["filename"]],"../output/Nflow_global_regional_combined_code.png"),logical(1)))
  req(length(cutoff)==1L,"Cannot identify the end of the reviewed GMD bar plots.")
  for(i in seq_len(cutoff)) eval(top[[i]],envir=g)
  # The official code checks the AIM-Hub subset. In addition, check the
  # table actually sent to ggplot: all 17 regions and all four inventories.
  h <- get("NH3_comp",g,inherits=FALSE)
  k <- paste(h$year,as.character(h$region),as.character(h$Source),sep="|")
  expected <- expand.grid(year=c(2010,2020),region=names(get("region_lab",g,inherits=FALSE)),
      Source=c("This_study","AIM-Hub","CEDS","EDGAR"),stringsAsFactors=FALSE)
  want <- with(expected,paste(year,region,Source,sep="|"))
  req(length(want)==136L && all(want %in% k) && !anyDuplicated(k[k %in% want]) &&
      all(is.finite(h$Value[k %in% want])),"Incomplete GMD NH3 comparison: not all 4 source series/regions/years are present.")

  # Two legacy GMD filenames are no longer emitted by the newstyle wrapper.
  # Evaluate the actual legacy definitions and the two actual legacy save
  # calls only. Other, similarly named plots from the old code must not
  # overwrite the current paper-style files.
  oldcode <- parse(old,encoding="UTF-8",keep.source=FALSE)
  legacy_env <- new.env(parent=g)
  for(fn in c("format_region_labels","save_input_total_plot")) {
    ids <- which(vapply(oldcode,function(x) is.call(x) &&
      identical(x[[1L]],as.name("<-")) && identical(x[[2L]],as.name(fn)),logical(1)))
    req(length(ids)==1L,paste("Missing/ambiguous legacy function:",fn))
    eval(oldcode[[ids]],envir=legacy_env)
  }
  saves <- which(vapply(oldcode,function(x)is.call(x) && identical(x[[1L]],as.name("save_input_total_plot")),logical(1)))
  req(length(saves)==2L && setequal(vapply(saves,function(i)oldcode[[i]][[3L]],""),
      paste0("../output/",c("Input_17_revised2.png","Input_17_revised2_500C.png"))),"Unexpected legacy plot targets.")
  for(i in saves)eval(oldcode[[i]],envir=legacy_env)
  for(p in file.path(out,products))req(file.exists(p)&&file.info(p)$size>16L&&
      identical(readBin(p,"raw",8L),as.raw(c(137,80,78,71,13,10,26,10))),paste("Missing/corrupt figure:",p))
  invisible(products)
}
