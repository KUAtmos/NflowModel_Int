# Observed model reference, not a future estimate. OFF does not record the
# before-recovery-limiter operands; never infer the reference from OFF outputs.
# CLI: Rscript --vanilla nue_reference_map.R WORKSPACE CASES on FIGDIR
nue2010_table <- function(a, g) {
  need <- function(x, n) stopifnot(all(n %in% names(x)), nrow(x) > 0, !anyNA(x$G),
                                    all(nzchar(x$G)), !anyDuplicated(x$G))
  flows <- c("crop_n_prelimit","residue_n_prelimit","residue_return","manure","deposition","fixation","legacy_infer")
  need(a,c("G","year","scenario","source","efficiency","signed_fields",flows))
  need(g,c("G","YEMF","RegionCode","grid_i","grid_j","longitude","latitude"))
  stopifnot(all(a$year == 2010), all(a$scenario == "SSP2_BaU_NoCC"), all(g$YEMF == 2010),
            all(vapply(a[flows], function(x) is.numeric(x) && all(is.finite(x)), logical(1))),
            is.numeric(a$efficiency), all(a$G %in% g$G), !anyDuplicated(g[c("grid_i","grid_j")]),
            all(g$grid_i %in% 1:360), all(g$grid_j %in% 1:720),
            all(g$longitude == g$grid_j*.5-180.25), all(g$latitude == 90.25-g$grid_i*.5))
  # Independent arithmetic check against the historical estimator audit. All
  # are cropland flows in Tg N/grid/yr. INfer includes residue return already.
  above <- a$crop_n_prelimit + a$residue_n_prelimit
  below <- a$legacy_infer + a$manure + a$deposition + a$fixation
  bad <- rowSums(a[flows] < 0) > 0
  ok <- !bad & above > 0 & below > 0
  expected_status <- ifelse(bad,"excluded_signed2010",ifelse(ok,"grid2010","undefined2010"))
  eta <- above[ok]/below[ok]
  stopifnot(any(ok), all(a$source == expected_status),
            all(is.na(a$efficiency[!ok])), all(is.finite(a$efficiency[ok])),
            all(abs(a$efficiency[ok]-eta) <= 1e-12*pmax(1,abs(eta))))
  m <- match(g$G,a$G)
  g$reference_status <- ifelse(is.na(m),"no_reference_record",a$source[m])
  g$NUE_ratio <- a$efficiency[m]
  g$NUE_percent <- 100*g$NUE_ratio
  g$crop_plus_residue_prelimit_TgN_yr <- above[m]
  g$cropland_total_input_TgN_yr <- below[m]
  g$signed_fields <- a$signed_fields[m]
  g[order(g$grid_i,g$grid_j),c("G","RegionCode","grid_i","grid_j","longitude","latitude",
                               "reference_status","NUE_ratio","NUE_percent","crop_plus_residue_prelimit_TgN_yr",
                               "cropland_total_input_TgN_yr","signed_fields")]
}

nue2010_draw <- function(g, path) {
  # Match GMD gas/leaching: 0.5-degree grid, -60..70 degrees in the figure,
  # nearest-neighbour Mollweide 50-km plotting raster, Natural Earth borders,
  # 10 x 6 inches at 300 dpi. All latitudes and unbinned values remain in CSV.
  crs <- "+proj=moll +lon_0=0 +datum=WGS84 +units=m +no_defs"
  r <- terra::rast(nrows=360,ncols=720,xmin=-180,xmax=180,ymin=-90,ymax=90,crs="EPSG:4326")
  v <- rep(NA_integer_,terra::ncell(r))
  valid <- g$reference_status == "grid2010"
  breaks <- c(0,25,50,75,100,125,150,Inf)
  labs <- c("(0, 25]","(25, 50]","(50, 75]","(75, 100]","(100, 125]","(125, 150]",">150")
  bin <- cut(g$NUE_percent[valid],breaks=breaks,labels=FALSE)
  stopifnot(!anyNA(bin))
  v[terra::cellFromRowCol(r,g$grid_i[valid],g$grid_j[valid])] <- bin
  terra::values(r) <- v
  small <- terra::crop(r,terra::ext(-180,180,-60,70))
  mp <- terra::project(small,crs,res=50000,method="near")
  d <- as.data.frame(mp,xy=TRUE,na.rm=TRUE)
  stopifnot(nrow(d)>0,all(d[[3]] %in% seq_along(labs)))
  d$NUE <- factor(d[[3]],levels=seq_along(labs),labels=labs)
  world <- rnaturalearth::ne_countries(scale="medium",returnclass="sf")
  box <- sf::st_bbox(c(xmin=-179.999,ymin=-60,xmax=179.999,ymax=70),crs=sf::st_crs(4326))
  old <- sf::sf_use_s2(); on.exit(suppressMessages(sf::sf_use_s2(old)),add=TRUE)
  suppressMessages(sf::sf_use_s2(FALSE))
  crop <- function(x) sf::st_transform(sf::st_make_valid(suppressWarnings(sf::st_crop(x,box))),crs)
  world <- crop(world)
  world <- world[as.character(sf::st_geometry_type(world)) %in% c("POLYGON","MULTIPOLYGON"),]
  stopifnot(nrow(world)>100)
  coast <- crop(rnaturalearth::ne_coastline(scale="medium",returnclass="sf"))
  # Categorical fill has separate bins above 100%, not a capped color scale.
  palette <- c("#e0f3f8","#abd9e9","#74add1","#4575b4","#fee090","#f46d43","#a50026")
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data=world,fill="grey89",color=NA) +
    ggplot2::geom_tile(data=d,ggplot2::aes(x=x,y=y,fill=NUE),
                       width=terra::res(mp)[1],height=terra::res(mp)[2]) +
    ggplot2::geom_sf(data=world,fill=NA,color="grey25",linewidth=.22) +
    ggplot2::geom_sf(data=coast,color="black",linewidth=.35) +
    ggplot2::scale_fill_manual(values=stats::setNames(palette,labs),drop=FALSE,
                               name="Cropland NUE (%)",guide=ggplot2::guide_legend(nrow=1,byrow=TRUE)) +
    ggplot2::coord_sf(crs=sf::st_crs(crs),default_crs=sf::st_crs(crs),datum=NA,expand=FALSE) +
    ggplot2::labs(title="Cropland nitrogen use efficiency in 2010",
      subtitle="Grid reference for future fertilizer estimation",
      caption="Grey land: no eligible 2010 grid reference. Regional fallback values are not mapped.") +
    ggplot2::theme_void(base_size=13) +
    ggplot2::theme(legend.position="bottom",legend.box="vertical",
        plot.title=ggplot2::element_text(face="bold"),plot.caption=ggplot2::element_text(hjust=0,color="grey30",size=10),
        plot.margin=ggplot2::margin(12,16,12,16))
  # PBS has no X11 display. Use Cairo explicitly in this --vanilla R process.
  if (!capabilities("cairo")) stop("Cairo PNG support is required for the NUE map.")
  grDevices::png(filename=path, width=10, height=6, units="in",
                 res=300, bg="white", type="cairo")
  tryCatch(print(p), finally=grDevices::dev.off())
  stopifnot(identical(readBin(path,"raw",8L),as.raw(c(137,80,78,71,13,10,26,10))))
}

nue2010_main <- function(args) {
  stopifnot(length(args)==4,tolower(args[3])=="on",dir.exists(args[1]),dir.exists(args[4]))
  case <- file.path(args[2],"gmd_baseline")
  dest <- file.path(args[4],c("NUE_2010_cropland_grid.csv","NUE_2010_cropland_map.png"))
  stopifnot(!any(file.exists(dest)))
  as_csv <- function(name, cols=NULL) {
    p <- file.path(case,name)
    if(is.null(cols))return(utils::read.csv(p,colClasses=c(G="character"),stringsAsFactors=FALSE))
    h <- names(utils::read.csv(p,nrows=0))
    types <- stats::setNames(rep("NULL",length(h)),h); stopifnot(all(names(cols)%in%h))
    types[names(cols)] <- cols
    utils::read.csv(p,colClasses=types,stringsAsFactors=FALSE)
  }
  a <- as_csv("fertilizer_estimate_2010.csv")
  g <- as_csv("grid_audit_2010.csv",c(G="character",YEMF="integer",RegionCode="character",
               grid_i="integer",grid_j="integer",longitude="numeric",latitude="numeric"))
  out <- nue2010_table(a,g)
  nue2010_draw(out,dest[2]); utils::write.csv(out,dest[1],row.names=FALSE,na="")
  message("NUE 2010: ",nrow(out)," mapped-grid records; ",sum(!is.na(out$NUE_ratio)),
          " eligible; ",sum(out$NUE_ratio>1,na.rm=TRUE)," above 100%.")
}
if (sys.nframe()==0L) nue2010_main(commandArgs(TRUE))
