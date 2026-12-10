# Standalone plotting input adapter: no calls to RawDataProcess or writes into
# data/, output/ or VISIToRN. One fresh R process per method is required.
gmd_draw_cases <- c(gmd_baseline="SSP2_BaU_NoCC", gmd_500c="SSP2_500C_CACN_NoCC")
gmd_draw_years <- c(2030L,2050L,2100L)
gmd_draw_f <- list(
  INfer=c("INfercropdis:Fert_Use_Grid","INferpasdis:Fert_Use_Grid","INferdis:Fert_Use_Grid"),
  INman=c("INmancropdis:ManureCropGrid","INmanpasdis:ManurePasGrid","INmandis:ManureGrid"),
  INdep=c("INdepcropdis:N_deposition_Crop","INdeppasdis:N_deposition_Pas","INdepdis:N_deposition_grid"),
  INfix=c("INfixcropdis:N_fix_crop","INfixpasdis:N_fix_pas","INfixdis:N_fix"),
  OUTcrop=c("OUTcropcropdis:CropN","OUTcroppasdis:OUTcroppas","OUTcropdis:CropN"),
  OUTres=c("OUTresdis:OUTresgrid",NA,"OUTresdis:OUTresgrid"),
  OUTgas=c("OUTgascropdis:OUTgascropgrid","OUTgaspasdis:OUTgaspasgrid","OUTgasdis:OUTgasgrid"),
  OUTlea=c("OUTleacropdis:OUTleacrop","OUTleapasdis:OUTleagrid","OUTleadis:OUTleagrid")
)
gmd_draw_check <- function(ok,msg) if (!isTRUE(ok)) stop(msg,call.=FALSE)
gmd_draw_near <- function(a,b,msg) {
  gmd_draw_check(length(a)==length(b) && all(is.finite(a)) && all(is.finite(b)) &&
                   all(abs(a-b)<1e-9+1e-10*pmax(abs(a),abs(b))),msg)
}
# Only the requested grid/year/scenario. Species archives can contain
# more than one scenario and/or year; never blindly sum their full objects.
gmd_draw_slice <- function(env,key,year,sce) {
  p<-strsplit(key,":",fixed=TRUE)[[1L]]
  x<-get(p[1L],env,inherits=FALSE)
  gmd_draw_check(all(c("G","YEMF",p[2L]) %in% names(x)),paste("Missing grid fields",key))
  it<-as.character(x$YEMF) %in% as.character(year)
  if ("SCENARIO" %in% names(x)) it<-it & as.character(x$SCENARIO) %in% sce
  keep<-c("G","YEMF",intersect("SCENARIO",names(x)),p[2L])
  x<-as.data.frame(x[it,keep,drop=FALSE])
  x$G<-as.character(x$G)
  x$YEMF<-as.integer(as.character(x$YEMF))
  gmd_draw_check(nrow(x)>0 && !anyNA(x$G) && !any(!nzchar(x$G)) && !anyDuplicated(x$G) &&
                   is.numeric(x[[p[2L]]]) && all(is.finite(x[[p[2L]]])),
                 paste("Invalid grid records",key,sce,year))
  x
}
gmd_draw_tables <- function(env,year,sce,map_rg) {
  keys<-unique(na.omit(unlist(gmd_draw_f,use.names=FALSE)))
  gascols<-c(OUTgascropdis="OUTgascropgrid",OUTgaspasdis="OUTgaspasgrid",OUTgasdis="OUTgasgrid")
  for (suffix in c("N2","NH3","NOx"))
    keys<-c(keys,paste0(names(gascols),"_",suffix,":",unname(gascols)))
  got<-setNames(lapply(keys,function(k)gmd_draw_slice(env,k,year,sce)),keys)
  sums<-vapply(got,function(x)sum(x[[ncol(x)]]),numeric(1L))
  vals<-t(vapply(gmd_draw_f,function(k){
    ret<-numeric(3L); ret[!is.na(k)]<-unname(sums[k[!is.na(k)]]);ret
  },numeric(3L)))
  colnames(vals)<-c("Cropland","Pasture","Total")
  # Validate against the scenario workflow's separately saved per-land
  # summaries. Original all-land tables can have a distinct aggregation path.
  sc<-get("scenario_summary",env,inherits=FALSE)
  refcol<-c("fertilizer","manure","deposition","biological_fixation","crop_n",
            "residue_n","gaseous_loss","leaching")
  for(j in seq_along(refcol)){
    nm<-refcol[j]
    cols<-if(nm=="crop_n") c("crop_n","pasture_n") else if(nm=="residue_n") c("residue_n",NA) else paste0(nm,c("_crop","_pasture"))
    for(k in which(!is.na(cols)))gmd_draw_near(vals[j,k],sc[[cols[k]]],paste("Scalar/grid mismatch:",sce,year,nm,cols[k]))
  }
  # One Inputdis row per union of the four input tables. Missing rows in
  # sparse tables represent zero; existing missing/nonfinite values fail.
  inputs<-vapply(gmd_draw_f[1:4],function(k)k[3L],character(1))
  ids<-unique(unlist(lapply(got[inputs],function(x)x$G),use.names=FALSE))
  total<-numeric(length(ids))
  for(nm in inputs){z<-got[[nm]]; at<-match(z$G,ids);total[at]<-total[at]+z[[ncol(z)]]}
  # Feed the saved GMD input field itself to maps and regional plots;
  # independently rebuild it from its four source flows as a grid-level check.
  Inputdis<-gmd_draw_slice(env,"Inputdis:Input",year,sce)
  gmd_draw_check(setequal(ids,Inputdis$G),"Inputdis grid coverage differs from its four inputs")
  gmd_draw_near(Inputdis$Input,total[match(Inputdis$G,ids)],"Inputdis differs from its four inputs by grid")
  gmd_draw_near(sum(total),sum(vals[1:4,"Total"]),"Inputdis sum differs from four independent tables")
  pieces<-lapply(gmd_draw_f,function(k)got[[k[3L]]]);names(pieces)<-sub(":.*","",vapply(gmd_draw_f,function(k)k[3L],character(1L)))
  # Original per-region total plot uses the MAP_RG mapping (not scenario audit's
  # border allocator), including the historical presentation factor 238/243.
  mr<-dplyr::left_join(Inputdis,map_rg,by="G")
  rr<-dplyr::summarise(dplyr::group_by(mr,R),Input=sum(Input,na.rm=TRUE),.groups="drop")
  if(year==2010L)rr$Input<-rr$Input*(238/243)
  names(rr)[names(rr)=="Input"]<-paste0("Input",year)
  label<-paste0(if(sce==gmd_draw_cases[[1]])"Base" else "Mit",year)
  result<-data.frame(Nf=rownames(vals),SCENARIO=label,round(vals,1),row.names=NULL)
  onegas<-function(tail)unname(sums[paste0(names(gascols),tail,":",unname(gascols))])
  stable<-get("NH3_loss1",env,inherits=FALSE)$ManureStable
  direct<-get("NH3_loss2",env,inherits=FALSE)$ManurePas
  gmd_draw_check(is.numeric(stable)&&is.numeric(direct)&&length(stable)>0L&&length(direct)>0L&&
                 all(is.finite(c(stable,direct))),"Missing manure NH3")
  stable<-sum(stable);direct<-sum(direct); nh3<-onegas("_NH3");no<-onegas("_NOx")
  gases<-rbind(N2=onegas("_N2"),NH3=nh3,NH3_MMS=c(0,0,stable),NH3_direct_excretion=c(0,0,direct),
               NH3_agriculture_total=nh3+c(0,0,stable+direct),NOx=no*(5/14),N2O=no*(9/14),Total=onegas(""))
  colnames(gases)<-colnames(vals)
  gmd_draw_near(colSums(gases[c("N2","NH3","NOx","N2O"),,drop=FALSE]),gases["Total",],paste(sce,year,"inconsistent soil species"))
  species<-data.frame(Nf="OUTgas",Species=rownames(gases),SCENARIO=label,SCENARIOset=sce,YEAR=as.character(year),round(gases,1),
    Manure_management_systems=round(ifelse(rownames(gases)%in%c("NH3_MMS","NH3_agriculture_total"),stable,0),1),
    Direct_excretion=round(ifelse(rownames(gases)%in%c("NH3_direct_excretion","NH3_agriculture_total"),direct,0),1),
    Unit="Tg N yr^-1",row.names=NULL)
  list(plots=c(pieces,list(Inputdis=Inputdis,Input_R=rr)),nflow=result,species=species,nh3=got[["OUTgasdis_NH3:OUTgasgrid"]])
}
prepare_gmd_plot_env <- function(model_root,scenario_root,baseline2020,method) {
  method<-match.arg(tolower(method),c("off","on"))
  root<-normalizePath(model_root,mustWork=TRUE); main<-normalizePath(scenario_root,mustWork=TRUE)
  h2020<-normalizePath(baseline2020,mustWork=TRUE)
  gmd_draw_check(basename(h2020)=="gmd_baseline" && normalizePath(file.path(main,"gmd_baseline"),mustWork=TRUE)!=h2020,
                 "Pass the separately calculated 2020 gmd_baseline directory, not an existing/main case")
  gmd_draw_check(!any(vapply(c("Result","OUTgas_species","Inputdis_BaU_2010","OUTgasdis_NH3_2020"),exists,
                                logical(1),envir=.GlobalEnv,inherits=FALSE)),"Start a fresh R session for each method")
  gdxrrw::igdx(Sys.getenv("GAMS_DIR"))
  map<-gdxrrw::rgdx.set(file.path(root,"NflowModel","data","data_prep.gdx"),"MAP_RG")
  gmd_draw_check(all(c("R","G")%in%names(map)) && length(unique(as.character(map$R)))==17L,"Invalid static MAP_RG")
  map$G<-as.character(map$G)
  assign("MAP_RG",map,.GlobalEnv)
  roots<-c(file.path(main,"gmd_baseline"),file.path(main,"gmd_500c"),h2020)
  ids<-c("gmd_baseline","gmd_500c","gmd_baseline")
  expected<-list(c(2010L,gmd_draw_years),gmd_draw_years,2020L)
  results<-list(); gases<-list(); provenance<-list()
  assign_one<-function(x,n){gmd_draw_check(!exists(n,.GlobalEnv,inherits=FALSE),paste("Duplicate plot object",n));assign(n,x,.GlobalEnv)}
  for(j in seq_along(roots)) {
    id<-ids[j]; sce<-unname(gmd_draw_cases[id]); tag<-if(id=="gmd_baseline")"BaU" else "500C"
    d<-roots[j];meta<-read.csv(file.path(d,"manifest.csv"),stringsAsFactors=FALSE)
    done<-read.csv(file.path(d,"completion.csv"),stringsAsFactors=FALSE)
    gmd_draw_check(nrow(meta)==1L&&meta$scenario_name==id&&meta$raw_scenario==sce&&
                   isTRUE(meta$scenario_gmd_inputs)&&identical(meta$use_nue2010_fertilizer,method=="on")&&
                   identical(meta$scenario_nue,FALSE)&&identical(meta$scenario_air_pollution,FALSE)&&
                   identical(meta$scenario_demfwr,FALSE)&&meta$random_seed_base==20260918L&&
                   nrow(done)==1L&&done$status=="completed"&&done$scenario_name==id&&
                   all(expected[[j]] %in% as.integer(strsplit(as.character(done$years),",",fixed=TRUE)[[1L]])),
                   paste("Incorrect or incomplete input",d,method))
    for(yr in expected[[j]]) {
      f<-file.path(d,paste0("nflow_",yr,".rdat"));gmd_draw_check(isTRUE(file.info(f)$size>0),paste("Missing",f))
      e<-new.env(parent=emptyenv());load(f,envir=e)
      check_summary<-e$scenario_summary
      gmd_draw_check(nrow(check_summary)==1L && as.integer(check_summary$year)==yr &&
                     as.character(check_summary$scenario_name)==id && isTRUE(meta$scenario_500c==(id=="gmd_500c")) &&
                     identical(exists("nflow_fertilizer_estimate_audit",e,inherits=FALSE),method=="on"),
                     paste("Wrong results namespace or method",f))
      provenance[[length(provenance)+1L]]<-data.frame(method=method,case=id,year=yr,path=normalizePath(f),md5=unname(tools::md5sum(f)))
      if(yr==2020L) assign_one(gmd_draw_slice(e,"OUTgasdis_NH3:OUTgasgrid",yr,sce),"OUTgasdis_NH3_2020")
      else {
        t<-gmd_draw_tables(e,yr,sce,map)
        for(k in names(t$plots))assign_one(t$plots[[k]],paste(k,tag,yr,sep="_"))
        if(yr==2010L)assign_one(t$nh3,"OUTgasdis_NH3_2010")
        results[[length(results)+1L]]<-t$nflow;gases[[length(gases)+1L]]<-t$species
      }
      rm(e);invisible(gc())
    }
  }
  res<-do.call(rbind,results);sp<-do.call(rbind,gases);rownames(res)<-rownames(sp)<-NULL
  gmd_draw_check(nrow(res)==56L&&nrow(sp)==56L,"Incomplete global plot tables")
  assign_one(res,"Result");assign_one(sp,"OUTgas_species")
  invisible(do.call(rbind,provenance))
}
