options(warn = 1)
setwd("/data/Individual/yosugi/NflowModel_Int_0/NflowModel/R")
Sys.setenv(NFLOW_INPUT_SET = "current")
set.seed(20260918L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
source("grid_emissions_csv.R")
env <- new.env(parent = globalenv())
env$SCENARIOset <- "SSP2_BaU_NoCC"
env$YEAR <- "2010"
sys.source("RawDataProcess.R", envir = env)
destination <- "../output/grid_emissions/runs/gmd_diagnostic_20261008"
dir.create(destination, recursive = TRUE)
sources <- nflow_emission_sources()
cache <- new.env(parent = emptyenv())
report <- list()
for (index in seq_len(nrow(sources))) {
  object <- sources$object[index]
  x <- get(object, envir = env, inherits = FALSE)
  keep <- !is.na(x$YEMF) & as.character(x$YEMF) == "2010"
  if ("SCENARIO" %in% names(x)) keep <- keep & !is.na(x$SCENARIO) & x$SCENARIO == "SSP2_BaU_NoCC"
  x <- as.data.frame(x[keep, ], stringsAsFactors = FALSE)
  assign(object, x, envir = cache)
  value <- as.numeric(as.character(x[[sources$value[index]]]))
  bad_key <- is.na(x$G) | !nzchar(as.character(x$G))
  bad_value <- !is.finite(value) | value < 0
  report[[index]] <- data.frame(object = object, rows = nrow(x), invalid_grid = sum(bad_key),
                                nonfinite = sum(!is.finite(value)), negative = sum(value < 0, na.rm = TRUE),
                                minimum = min(value, na.rm = TRUE), total = sum(value, na.rm = TRUE))
  utils::write.csv(x[bad_key | bad_value, ], file.path(destination, paste0(object, "_invalid_rows.csv")), row.names = FALSE)
}
for (object in c("NH3_loss1", "NH3_loss2", "OUTgas", "OUTgas_N2", "OUTgas_NH3", "OUTgas_NOx",
                 "MAP_GIJ", "OUTgasdis_NO_agriculture", "OUTgasdis_NH3_agriculture")) {
  if (exists(object, envir = env, inherits = FALSE)) assign(object, get(object, envir = env), envir = cache)
}
save(list = ls(cache), envir = cache, file = file.path(destination, "gmd_raw_grid_sources_2010.rdat"))
report <- do.call(rbind, report)
utils::write.csv(report, file.path(destination, "component_diagnostics.csv"), row.names = FALSE)
print(report)
