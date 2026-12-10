# Extra paper-style figures from the CURRENT switch's saved output, no routing.
# Run in its own Rscript process after matrix_route; it needs no other run.
matrix_read_program <- function(path) {
  x <- as.list(parse(file = path, encoding = "UTF-8", keep.source = FALSE))
  names(x) <- vapply(x, function(z) {
    if (is.call(z) && identical(z[[1]], quote(`<-`)) && is.symbol(z[[2]]))
      as.character(z[[2]]) else ""
  }, character(1))
  x
}
matrix_anchor <- function(x, key) {
  i <- which(names(x) == key)
  if (length(i) != 1L) stop("missing/ambiguous source anchor: ", key)
  i
}
matrix_eval <- function(x, keys, e) {
  for (key in keys) eval(x[[matrix_anchor(x, key)]], e)
}
matrix_span <- function(x, start, end, e) {
  i <- matrix_anchor(x, start); j <- matrix_anchor(x, end)
  stopifnot(i <= j)
  for (z in x[i:j]) eval(z, e)
}
# Replace precisely the two original scenario-selection constants, never the
# mathematical expressions. Stop rather than guessing if the selector changes.
matrix_reselect <- function(z, old, new) {
  n <- 0L
  sub <- function(v) {
    if (identical(v, old)) { n <<- n + 1L; return(new) }
    if (is.call(v)) for (j in seq_along(v)) v[[j]] <- sub(v[[j]])
    v
  }
  ans <- sub(z)
  if (n != 1L) stop("unexpected source scenario selector")
  ans
}
matrix_cases <- function() {
  flags <- c("500c", "demfwr", "nue", "air_pollution")
  vapply(0:15, function(i) {
    on <- as.logical(intToBits(i)[1:4])
    if (any(on)) paste(flags[on], collapse = "_") else "baseline"
  }, character(1))
}
matrix_validate_plan <- function(plan) {
  cases <- matrix_cases()
  expected <- rbind(data.frame(scenario_name = "baseline", year = 2010L),
                    expand.grid(scenario_name = cases, year = c(2030L, 2050L, 2100L)))
  key <- function(x) paste(x$scenario_name, x$year)
  stopifnot(all(c("scenario_name","year","aim_plum_file") %in% names(plan)),
            nrow(plan) == nrow(expected), !anyDuplicated(key(plan)),
            setequal(key(plan), key(expected)), all(file.exists(plan$aim_plum_file)))
}
matrix_decompose <- function(d, e) {
  e$matrix_cases_for_figures <- matrix_cases()
  matrix_span(d, "factor_key", "df_factor_for_diff", e)
  for (nm in c("base_2010_diff", "future_diff", "diff_pairs", "df_diff_decomp_summary",
               "df_diff_decomp_long", "clean_river_name", "top_rivers14_diff",
               "plot_differential_decomposition_top14")) {
    z <- d[[matrix_anchor(d, nm)]]
    if (nm %in% c("base_2010_diff","top_rivers14_diff"))
      z <- matrix_reselect(z, "BaU", "baseline")
    if (nm == "future_diff")
      z <- matrix_reselect(z, quote(c("BaU","500C")), quote(matrix_cases_for_figures))
    eval(z, e)
  }
  x <- e$df_diff_decomp_summary
  top <- e$top_rivers14_diff
  stopifnot(nrow(top) == 14L, !anyDuplicated(top$rivnum), !anyDuplicated(top$river_label))
  xx <- x[x$rivnum %in% top$rivnum, ]
  stopifnot(nrow(xx) == 16L * 3L * 14L, !anyDuplicated(xx[c("scenario_case","year","rivnum")]),
            all(is.finite(xx$sum_first_order_GgN)), all(is.finite(xx$interaction_residual_GgN)))
  for (yr in c("0", "t")) {
    a <- xx[[paste0("Y_", yr, "_product_GgN")]]
    b <- xx[[paste0("Y_", yr, "_original_GgN")]]
    stopifnot(all(is.finite(a)), all(is.finite(b)), all(abs(a-b) <= 1e-8*pmax(1,abs(b))))
  }
  stopifnot(all(abs(xx$closure_error_GgN) <= 1e-8*pmax(1,abs(xx$delta_Nload_original_GgN))))
}
matrix_river_figures <- function(work, cases_root) {
  work <- normalizePath(work, mustWork = TRUE)
  cases_root <- normalizePath(cases_root, mustWork = TRUE)
  rv <- file.path(work, "VISIToRN"); nflow <- file.path(work, "NflowModel")
  abs <- function(p) normalizePath(p, winslash = "/", mustWork = TRUE)
  outbase <- file.path(rv, "output")
  out <- file.path(outbase, "matrix_figures")
  if (file.exists(out) || !identical(abs(outbase), file.path(abs(work), "VISIToRN/output")))
    stop("need fresh private figure directory: ", out)
  plan <- utils::read.csv(file.path(outbase, "matrix_route_audit/routing_inputs.csv"), stringsAsFactors = FALSE)
  matrix_validate_plan(plan)
  mode <- unique(as.character(plan$use_nue2010_fertilizer))
  stopifnot(length(mode)==1L, mode %in% c("on","off"))
  family <- if (mode=="on") "nue2010fert/scenarios" else "scenarios"
  stopifnot(identical(abs(cases_root), abs(file.path(nflow,"output",family))),
            all(vapply(seq_len(nrow(plan)),function(i)
              identical(abs(plan$agricultural_file[i]),
                        abs(file.path(cases_root,plan$scenario_name[i],
                                      paste0("OUTleadis",plan$year[i],".rdat")))),logical(1))))
  lands <- unique(plan[c("aim_plum_file","aim_plum_md5")])
  stopifnot(!anyDuplicated(lands$aim_plum_file),
            identical(unname(tools::md5sum(lands$aim_plum_file)),lands$aim_plum_md5))
  # Load compiled libraries before Cairo (batch nodes have conflicting TIFF stacks).
  packages <- c("ggplot2","dplyr","tidyr","readr","stringr","sf","terra","fields",
                "ggrepel","scales","rnaturalearth","rnaturalearthdata","gdxrrw","tibble")
  for (pkg in packages) suppressPackageStartupMessages(library(pkg, character.only = TRUE))
  if (.Platform$OS.type != "windows") {
    stopifnot(capabilities("cairo")); options(bitmapType = "cairo")
  }
  gdxrrw::igdx(abs(Sys.getenv("GAMS_DIR")))
  files <- c(river = file.path(rv, "Run_VISIToRN.r"), deco = file.path(nflow, "R/Deco2.R"),
             raw = file.path(nflow,"R/RawDataProcess.R"), gdx = file.path(nflow,"R/VISIToRN_input.r"))
  programs <- lapply(files, matrix_read_program)
  d <- programs$deco; r <- programs$river; raw <- programs$raw
  e <- new.env(parent = .GlobalEnv)
  e$data_prep <- abs(file.path(nflow, "data/data_prep.gdx"))
  orig <- getwd(); on.exit(setwd(orig), add = TRUE)
  setwd(rv)
  # Original projection, boundaries, grid orientation and figure definitions.
  matrix_span(r, "crs_lonlat", "plot_window_moll", e)
  matrix_eval(r, c("matrix_to_lonlat_df","project_grid_to_mollweide","plot_ratio_class_map",
                   "plot_continuous_map","analyze_concentration","make_obs_compare_plot",
                   "rivnum_values","rivnum_matrix","riv_table"), e)
  stopifnot(length(e$rivnum_values) == 720L*360L)
  # Recompute the SSP2 basin population once from original POP and MAP_RIJ.
  # No saved GMD run, population result, or GMD land area is reused.
  matrix_eval(programs$gdx, c("rgdx.param","rgdx.set"), e)
  matrix_eval(d, c("target_years","crop_classes","pasture_classes","idx_to_lon","idx_to_lat",
                   "lon_to_idx","lat_to_idx","standardize_grid_index","make_basin_grid"), e)
  matrix_span(d, "Global", "df_basin_pop", e)
  stopifnot(!anyDuplicated(e$df_basin_pop[c("year","rivnum")]))
  rm(POPratio, envir = e); invisible(gc())
  matrix_eval(d, c("aggregate_one_vyload2_area_pop","aggregate_one_input_per_area"), e)
  # The Nflow runner uses gdxrrw's readers; use its identical VY_load/VYL
  # fallback and LUAREA construction against each row's audited AIM/PLUM file.
  land <- new.env(parent = .GlobalEnv)
  land$data_prep <- e$data_prep
  matrix_eval(raw, c("read_plum_landuse","GA"), land)
  # MAP_GIJ is later redefined for deposition, after the land area block.
  grid_idx <- matrix_anchor(raw,"GA")+1L
  stopifnot(names(raw)[grid_idx] == "MAP_GIJ")
  eval(raw[[grid_idx]], land)
  if (anyDuplicated(land$GA$G) || anyDuplicated(land$MAP_GIJ$G)) stop("ambiguous G mapping")
  vy <- which(names(raw) == "VY_load2")
  stopifnot(length(vy) == 2, matrix_anchor(raw,"LUAREA_Region") == vy[1]+1L,
            vy[2] == vy[1]+2L)
  if (!dir.create(out)) stop("cannot create output: ", out)
  # Original plotting functions sometimes print() before saving. Suppress the
  # implicit Rplots.pdf in the model source directory; ggsave uses its own device.
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  dir.create(file.path(out,"maps")); dir.create(file.path(out,"four_factor"))
  obsdir <- file.path(out,"observations"); dir.create(obsdir)
  for (f in c("River_Nitrogen_Load_Data.csv","River_obs_analysis.txt")) {
    if (!file.copy(file.path(rv,f), file.path(obsdir,f))) stop("cannot stage ",f)
  }
  table_path <- function(n, year)
    file.path(outbase,"scenarios",n,"tables",paste0("river_load_",year,".csv"))
  rows_area <- rows_in <- rows_load <- list()
  for (g in unique(plan$aim_plum_file)) {
    land$AIMPLUM_BaU <- abs(g)
    matrix_eval(raw, "VY_load", land)
    # Filter to requested years before the join (year is a grouping key).
    ii <- which(plan$aim_plum_file == g)
    land$VY_load <- land$VY_load[as.character(land$VY_load$i2) %in% plan$year[ii], ]
    for (j in vy[1]:vy[2]) eval(raw[[j]], land)
    rm(VY_load, LUAREA_Region, envir = land)
    for (i in ii) {
      n <- plan$scenario_name[i]; year <- plan$year[i]; tag <- paste(n,year,sep="_")
      message("Paper-style matrix river products: ", tag)
      river <- utils::read.csv(table_path(n,year), stringsAsFactors = FALSE)
      stopifnot(nrow(river)>0, all(river$scenario_name == n), all(river$year == year),
                !anyDuplicated(river$rivnum), all(is.finite(river$n_load_gg)),
                isTRUE(all.equal(river$n_load_gg, river$n_load_kg / 1e6)))
      if (year == 2010L) {
        setwd(obsdir)
        river$Nload <- river$n_load_kg   # original routine expects kg, not Gg
        obs <- e$make_obs_compare_plot(river, nmip3 = TRUE)
        stopifnot(obs$metrics$n >= 3L, all(is.finite(obs$metrics$RMSE)))
        readr::write_csv(obs$matched_data,"matched_data.csv")
        readr::write_csv(obs$metrics,"metrics.csv")
        setwd(rv)
      }
      route <- new.env(parent = emptyenv())
      loaded <- load(file.path(outbase,"scenarios",n,"raw",as.character(year),"routing_output.rdat"), route)
      stopifnot(all(c("QoutNint","Qout_int","C_fw_mgL") %in% loaded))
      for (k in c("QoutNint","Qout_int","C_fw_mgL"))
        stopifnot(identical(dim(route[[k]]), c(720L,360L)))
      # Original analyze_concentration sums water over its 3rd dimension.
      # Saved Qout_int is that exact sum; a singleton third dimension preserves it.
      maps <- e$analyze_concentration(list(QoutNint = route$QoutNint,
                                           Qout = array(route$Qout_int, c(720L,360L,1L))),
                                      case_label = tag, nmip3 = TRUE,
                                      out_dir = file.path(out,"maps",n))
      stopifnot(isTRUE(all.equal(maps$C_fw_mgL, route$C_fw_mgL)),
                any(is.finite(route$C_fw_mgL)))
      rm(route,maps)
      env <- new.env(parent=emptyenv())
      loaded <- load(file.path(cases_root,n,paste0("nflow_",year,".rdat")), env)
      stopifnot("Inputdis" %in% loaded, "Input" %in% names(env$Inputdis),
                all(as.character(env$Inputdis$YEMF) == as.character(year)),
                all(is.finite(env$Inputdis$Input)))
      in_flow <- env$Inputdis
      rm(env)
      v <- land$VY_load2[as.character(land$VY_load2$i2) == year, ]
      # Raw land files include sparse records for cells outside data_prep's
      # grid (all three fields missing). Deco2 excludes them at basin join.
      # Do not turn them into zero; reject a missing area in a mapped cell.
      unmapped <- is.na(v$lat) & is.na(v$lon)
      stopifnot(nrow(v)>0, any(!unmapped), all(is.na(v$lat)==is.na(v$lon)),
                all(is.finite(v$LUAREA[!unmapped])), all(v$LUAREA[!unmapped]>=0))
      rows_area[[i]] <- e$aggregate_one_vyload2_area_pop(v,n,year,e$rivnum_matrix,e$riv_table,e$df_basin_pop)
      rows_in[[i]] <- e$aggregate_one_input_per_area(in_flow,v,n,year,e$rivnum_matrix,
                                                    e$riv_table,rows_area[[i]])
      rows_load[[i]] <- dplyr::transmute(river, scenario_case=n, year=.data$year,
          rivnum=.data$rivnum, river_basin_name=.data$river_basin_name, Nload_GgN=.data$n_load_gg)
      rm(v,in_flow); invisible(gc())
    }
    rm(VY_load2,envir=land); invisible(gc())
  }
  e$df_basin_agarea_per_pop_all <- dplyr::bind_rows(rows_area)
  e$df_basin_input_per_area_all <- dplyr::bind_rows(rows_in)
  e$df_basin_load_per_leach_all <- dplyr::bind_rows(rows_load)
  matrix_decompose(d,e)
  dest <- file.path(out,"four_factor")
  for (nm in matrix_cases()) e$plot_differential_decomposition_top14(nm,dest)
  for (nm in c("df_factor_identity_all","df_diff_decomp_summary","df_diff_decomp_long","top_rivers14_diff"))
    readr::write_csv(e[[nm]], file.path(dest,paste0(nm,".csv")))
  # An exact per-case/year inventory. A count alone cannot detect substitutions.
  expected <- c("observations/output/Obs_compare_NMIP3.png",
                file.path("four_factor",paste0("Differential_Nload_decomposition_4factor_",
                                                matrix_cases(),"_top14.png")))
  for (i in seq_len(nrow(plan))) {
    n <- plan$scenario_name[i]; tag <- paste0(n,"_",plan$year[i],"_NMIP3.png")
    expected <- c(expected,file.path("maps",n,paste0(c("C_fw_ratio_6class_","QoutNint_geos_Nbud_",
                                                        "Q_out_log_map_"),tag)))
  }
  actual <- list.files(out,pattern="[.]png$",recursive=TRUE)
  stopifnot(length(expected)==164L, setequal(actual, expected))
  paths <- file.path(out,expected)
  for (p in paths) {
    con <- file(p,"rb"); magic <- readBin(con,"raw",8L); close(con)
    stopifnot(identical(magic, as.raw(c(137,80,78,71,13,10,26,10))), file.size(p)>4096)
  }
  readr::write_csv(data.frame(path=files,md5=unname(tools::md5sum(files))),file.path(out,"figure_sources.csv"))
  readr::write_csv(data.frame(path=expected,bytes=file.size(paths),md5=unname(tools::md5sum(paths))),
                   file.path(out,"figure_manifest.csv"))
}
if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args)!=2L) stop("Usage: Rscript matrix_figures.R private_workspace nflow_case_root")
  matrix_river_figures(args[1],args[2])
}
