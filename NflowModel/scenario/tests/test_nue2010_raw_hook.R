# Exercise the actual raw-model hook and table schemas without requiring the
# production grids, GAMS or GEOS-Chem. Optional argument: scenario_extensions.R
# from the same checkout when testing a sparse staging directory.
args <- commandArgs(trailingOnly = TRUE)
test_dir <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)))
model_dir <- file.path(test_dir, "..", "..")
scenario_r <- file.path(model_dir, "scenario", "R")
source(if (length(args)) args[[1]] else file.path(scenario_r, "scenario_extensions.R"))
source(file.path(scenario_r, "nue2010_fertilizer.R"))

raw <- parse(file.path(model_dir, "R", "RawDataProcess.R"), keep.source = FALSE)
tokens <- vapply(raw, function(x) paste(deparse(x), collapse = " "), "")
hook <- grep("nflow_set_nue2010_fertilizer", tokens, fixed = TRUE)
stopifnot(length(hook) == 1L, any(grepl("^OUTcropcropdis <-", tokens[seq_len(hook - 1L)])),
          any(grepl("^residue_reuse_grid <-", tokens[seq_len(hook - 1L)])),
          hook < which(startsWith(tokens, "SOC_Fert <-"))[1],
          hook < which(startsWith(tokens, "ratio_df <-"))[1])

fixture <- function(year) {
  # 102 is no longer cropped in 2030; 103 is new in 2030 and absent from
  # BOTH legacy fertilizer grids. 199 is pasture only.
  e <- new.env(parent = globalenv())
  e$YEAR <- as.character(year)
  e$SCENARIOset <- if (year == 2010L) "REF" else "CM"
  e$grid_region_map <- data.frame(G = c("101", "102", "103", "199"), RegionCode = "R")
  old <- identical(year, 2010L)
  g <- if (old) c("101","102") else c("101","103")
  flux <- function(key, val, name, case = FALSE) {
    x <- data.frame(G = key, YEMF = year, stringsAsFactors = FALSE)
    if (case) x$SCENARIO <- e$SCENARIOset
    x[[name]] <- val
    x
  }
  fert <- function(key, val) {
    a <- flux(key, val, "Fert_Use_Grid", TRUE)
    rbind(a,
          transform(a[1,], SCENARIO = "not_selected", Fert_Use_Grid = 801),
          transform(a[1,], YEMF = 2050L, Fert_Use_Grid = 802))
  }
  summary_table <- function(val, col, incl_residue) {
    x <- data.frame(YEMF = c(year, year, 2050L), SCENARIO = c(e$SCENARIOset, "not_selected", e$SCENARIOset))
    if (incl_residue) x$INfer_EX <- if (old) c(6,31,32) else c(8,31,32)
    x[[col]] <- c(val, 803, 804)
    x
  }
  e$OUTcropcropdis <- flux(g, if (old) c(40,6) else c(40,23), "CropN")
  e$OUTresdis <- flux(g, if (old) c(10,2) else c(10,6), "OUTresgrid")
  e$residue_reuse_grid <- flux(g, if (old) c(5,1) else c(5,3), "INfer_EX")
  e$INmancropdis <- flux(g, if (old) c(10,1) else c(10,2), "ManureCropGrid", TRUE)
  e$INdepcropdis <- flux(g, if (old) c(5,1) else c(4,1), "N_deposition_Crop")
  e$INfixcropdis <- flux(g, if (old) c(5,0) else c(5,1), "N_fix_crop")
  crop <- if (old) c(80,8) else c(234,9)
  e$INfercropdis <- fert(c("101","102"),crop)
  e$INferpasdis <- fert(c("101","102","199"), c(20,6,9))
  e$INferdis <- fert(c("101","102","199"), c(crop,0) + c(20,6,9))
  e$INfercrop <- e$INfercropex <- summary_table(sum(crop), "INfercrop", TRUE)
  e$INfer <- e$INferex <- summary_table(sum(crop) + 35, "INfer", TRUE)
  e$INfercroptotal <- summary_table(sum(crop) - if (old) 6 else 8, "INfercrop", FALSE)
  e
}
fert_tables <- c("INfercropdis","INferpasdis","INferdis","INfercrop","INfercropex",
                 "INfer","INferex","INfercroptotal")
snap <- function(e) mget(fert_tables, envir = e, inherits = FALSE)
check <- function(a,b) stopifnot(isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10)))
evaluate <- function(e) eval(raw[[hook]], envir = e)

# Absent/off switch must not even require a historical object or alter tables.
off <- fixture(2030L)
before <- snap(off)
evaluate(off)
stopifnot(identical(before, snap(off)), !exists("NFLOW_NUE2010_REFERENCE", off, inherits = FALSE))
off$NFLOW_USE_NUE2010_FERT <- FALSE
evaluate(off)
stopifnot(identical(before, snap(off)))

# Historical raw data stay byte-for-byte identical when calculating the
# reference. Future runs use this common historical reference, not CM at 2010.
historical <- fixture(2010L)
historical$NFLOW_USE_NUE2010_FERT <- TRUE
before <- snap(historical)
evaluate(historical)
stopifnot(identical(before, snap(historical)), !is.null(historical$NFLOW_NUE2010_REFERENCE))

future <- fixture(2030L)
future$NFLOW_USE_NUE2010_FERT <- TRUE
future$NFLOW_NUE2010_REFERENCE <- historical$NFLOW_NUE2010_REFERENCE
before <- snap(future)
evaluate(future)
after <- snap(future)
selected <- function(x) as.integer(as.character(x$YEMF)) == 2030L & as.character(x$SCENARIO) == "CM"
for (k in fert_tables) {
  stopifnot(identical(names(before[[k]]), names(after[[k]])))
  noncase <- function(x) {
    x <- as.data.frame(x[!selected(x),, drop = FALSE]); rownames(x) <- NULL; x
  }
  stopifnot(identical(noncase(before[[k]]), noncase(after[[k]])))
}
stopifnot(identical(future$INferpasdis, before$INferpasdis))
cell_values <- function(x, key) {
  x <- x[selected(x),, drop = FALSE]
  stopifnot(!anyDuplicated(as.character(x$G)))
  x$Fert_Use_Grid[match(key, as.character(x$G))]
}
check(cell_values(future$INfercropdis, c("101","102","103")), c(81,0,51))
check(cell_values(future$INferdis, c("101","102","103","199")), c(101,6,51,9))
# 132 cropland INfer = 124 synthetic + 8 returned residue; pasture adds 35.
for (k in c("INfer","INferex")) check(after[[k]]$INfer[selected(after[[k]])], 167)
for (k in c("INfercrop","INfercropex")) check(after[[k]]$INfercrop[selected(after[[k]])], 132)
check(future$INfercroptotal$INfercrop[selected(future$INfercroptotal)], 124)
stopifnot(is.data.frame(future$nflow_fertilizer_estimate_audit))
message("PASS: raw hook sequencing, OFF isolation, unchanged 2010, historical reference, new/deactivated grids, pasture, scenarios/years and INfer summaries")
