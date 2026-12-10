# GMD reference selection is bookkeeping, not an input-data repair.
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))))
source(file.path(here, "..", "R", "nue2010_fertilizer.R"))
arg <- commandArgs(trailingOnly = TRUE)
source(if (length(arg)) arg[[1]] else file.path(here, "..", "R", "scenario_extensions.R"))
case <- "SSP2_BaU_NoCC"
fixture <- function(year, gmd = TRUE) {
  e <- new.env(parent = globalenv())
  ids <- c("12", "45", "67")
  flux <- function(col, x) {
    a <- data.frame(G = ids, YEMF = as.integer(year), SCENARIO = case)
    a[[col]] <- x
    a
  }
  e$NFLOW_GMD_PRESERVE_INPUTS <- gmd
  e$grid_region_map <- data.frame(G = ids, RegionCode = "R")
  e$OUTcropcropdis <- flux("CropN", c(40, -2, 0))
  e$OUTresdis <- flux("OUTresgrid", c(10, 15, 0))
  e$residue_reuse_grid <- flux("INfer_EX", c(5, 1, 0))
  e$INmancropdis <- flux("ManureCropGrid", c(10, 2, -0.01))
  e$INdepcropdis <- flux("N_deposition_Crop", c(5, 2, 0))
  e$INfixcropdis <- flux("N_fix_crop", c(5, 2, 0))
  e$INfercropdis <- flux("Fert_Use_Grid", c(80, -1, 0))
  e$INferpasdis <- flux("Fert_Use_Grid", c(3, 4, 5))
  e$INferdis <- flux("Fert_Use_Grid", e$INfercropdis$Fert_Use_Grid + e$INferpasdis$Fert_Use_Grid)
  e
}
invoke <- function(e, yr) nflow_set_nue2010_fertilizer(e, as.integer(yr), case, e$OUTcropcropdis)
error_text <- function(f) tryCatch({ f(); "" }, error = conditionMessage)
old <- fixture(2010)
keys <- ls(old)
raw <- mget(keys, old, inherits=FALSE)
invoke(old,2010)
stopifnot(identical(raw,mget(keys,old,inherits=FALSE)))
ref <- old$NFLOW_NUE2010_REFERENCE
a <- old$nflow_fertilizer_estimate_audit
stopifnot(identical(names(ref$cell),"12"), ref$cell[["12"]] == 0.5, ref$region[["R"]] == 0.5,
          identical(a$infer,c(80,-1,0)), identical(a$synthetic,c(75,-2,0)),
          identical(a$source,c("grid2010","excluded_signed2010","excluded_signed2010")),
          identical(a$signed_fields,c("","harvest;infer","manure")))
stopifnot(nzchar(error_text(function() invoke(fixture(2010,FALSE),2010))))
nonfinite <- fixture(2010); nonfinite$INdepcropdis$N_deposition_Crop[1] <- NaN
stopifnot(nzchar(error_text(function() invoke(nonfinite,2010))))
f <- fixture(2030)
f$NFLOW_NUE2010_REFERENCE <- ref
fields <- c("OUTcropcropdis","OUTresdis","INmancropdis","INdepcropdis","INfixcropdis","INferpasdis","residue_reuse_grid")
# A valid future cell uses the original regional fallback despite its signed
# historical data; the future legacy INfer is not a term in the NUE equation.
f$OUTcropcropdis$CropN[2] <- 5
f$INmancropdis$ManureCropGrid[3] <- 0
untouched <- mget(fields,f,inherits=FALSE)
invoke(f,2030)
stopifnot(identical(untouched,mget(fields,f,inherits=FALSE)),
          identical(f$nflow_fertilizer_estimate_audit$source,c("grid2010","region2010","inactive")),
          identical(f$INfercropdis$Fert_Use_Grid,c(80,34,0)),
          identical(f$INferdis$Fert_Use_Grid,c(83,38,5)))
bad <- fixture(2030); bad$NFLOW_NUE2010_REFERENCE <- ref
# Six operand types above/below zero independently, including negative
# recycled residues. Nonzero signed legacy INfer is a diagnostic only and
# must not be used as a fallback. Use negative residual on 12 but positive
# harvest (demand=80); on 45 only harvest is negative (demand=30).
bad$OUTresdis$OUTresgrid[1] <- -3
bad$residue_reuse_grid$INfer_EX[1] <- -1
bad$INmancropdis$ManureCropGrid[1] <- -4
bad$INdepcropdis$N_deposition_Crop[1] <- -5
bad$INfixcropdis$N_fix_crop[1] <- -6
snap <- mget(fields,bad,inherits=FALSE)
invoke(bad,2030)
stopifnot(identical(snap,mget(fields,bad,inherits=FALSE)))
a <- bad$nflow_fertilizer_estimate_audit
ops <- c("harvest","residue","recycled","manure","dep","fix")
raw <- a[paste0("raw_",ops)]; effective <- a[paste0("effective_",ops)]
for(k in seq_along(ops)) stopifnot(identical(effective[[k]],pmax(0,raw[[k]])))
stopifnot(identical(a$source,c("grid2010","region2010","inactive")),
          identical(a$signed_fields,c("residue;recycled;manure;dep;fix","harvest","manure")),
          identical(a$zeroed_field_count,c(5L,1L,1L)),
          all(a$zeroed_grid_count==3L),all(a$zeroed_value_count==7L),
          identical(a$synthetic,c(80,23,0)),identical(a$infer,c(80,24,0)),
          identical(a$infer,a$synthetic+a$effective_recycled),
          identical(a$legacy_infer,c(80,-1,0)),
          identical(a$residue_return,c(-1,1,0)),
          identical(bad$INfercropdis$Fert_Use_Grid,c(80,24,0)),
          identical(bad$INferdis$Fert_Use_Grid,c(83,28,5)),
          !any(c("raw_harvest","effective_harvest","zeroed_grid_count") %in%
                 names(old$nflow_fertilizer_estimate_audit)))
# Once source data are truly nonfinite, structurally invalid, or a valid
# cell lacks history/region, zero-flooring must not convert an error to a run.
b <- fixture(2030); b$NFLOW_NUE2010_REFERENCE <- ref
b$residue_reuse_grid$INfer_EX[2] <- NaN
stopifnot(nzchar(error_text(function() invoke(b,2030))))
b <- fixture(2030); b$NFLOW_NUE2010_REFERENCE <- ref
b$INmancropdis <- rbind(b$INmancropdis,b$INmancropdis[2,])
stopifnot(nzchar(error_text(function() invoke(b,2030))))
b <- fixture(2030,FALSE); b$NFLOW_NUE2010_REFERENCE <- ref
stopifnot(nzchar(error_text(function() invoke(b,2030))))
b <- fixture(2030); b$NFLOW_NUE2010_REFERENCE <- ref
b$grid_region_map$RegionCode[2] <- "unavailable"
stopifnot(nzchar(error_text(function() invoke(b,2030))))
message("PASS: 2010 unchanged; GMD future zeroes only signed operands, records every effective value, adjusts INfer (not legacy fallback), keeps strict controls")
