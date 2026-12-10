# Cropland only. All flows are Tg N per grid per year. "infer" already
# includes returned residues; "synthetic" never does. Use production-derived
# crop and residue N BEFORE the raw all-land 90% recovery limiter in both years.
nflow_check_nue2010_grid <- function(d, allow_signed = character()) {
  flows <- c("harvest", "residue", "recycled", "manure", "dep", "fix", "infer")
  stopifnot(all(c("G", "RegionCode", flows) %in% names(d)), nrow(d) > 0L)
  if (anyNA(d$G) || any(!nzchar(as.character(d$G))) || anyDuplicated(d$G))
    stop("Missing or duplicated fertilizer grid ID.")
  for (k in flows) {
    if (!is.numeric(d[[k]]) || any(!is.finite(d[[k]])) ||
        (!(k %in% allow_signed) && any(d[[k]] < 0)))
      stop("Invalid fertilizer estimator input: ", k)
  }
}

nflow_nue2010_reference <- function(d) {
  nflow_check_nue2010_grid(d)
  h <- d$harvest + d$residue
  a <- d$infer + d$manure + d$dep + d$fix
  if (any(d$recycled > d$infer + 1e-12)) stop("2010 INfer is below its residue return.")
  ok <- h > 0 & a > 0
  if (!any(ok) || anyNA(d$RegionCode[ok]) || any(!nzchar(as.character(d$RegionCode[ok]))))
    stop("No valid 2010 reference or missing region on active reference grids.")
  region <- as.character(d$RegionCode[ok])
  # Ratio of sums, not an unweighted mean of cell ratios. Use the same
  # reference population (positive crop N and inputs) as the grid estimator.
  efficiencies <- list(
    cell = setNames(h[ok] / a[ok], as.character(d$G[ok])),
    region = tapply(h[ok], region, sum) / tapply(a[ok], region, sum)
  )
  if (any(!is.finite(unlist(efficiencies))) || any(unlist(efficiencies) <= 0))
    stop("Non-finite or zero historical fertilizer efficiency.")
  efficiencies
}

nflow_nue2010_estimate <- function(d, reference, legacy_infer_diagnostic_only = FALSE) {
  # This historical quantity is not an operand of the future NUE equation.
  nflow_check_nue2010_grid(d, if (legacy_infer_diagnostic_only) "infer" else character())
  active <- (d$harvest + d$residue) > 0
  eta <- unname(reference$cell[as.character(d$G)])
  fallback <- active & is.na(eta)
  eta[fallback] <- reference$region[as.character(d$RegionCode[fallback])]
  if (any(active & (!is.finite(eta) | eta <= 0)))
    stop("No valid 2010 grid or regional fertilizer efficiency for grid(s): ",
         paste(head(d$G[active & (!is.finite(eta) | eta <= 0)]), collapse = ", "))
  eta[!active] <- NA_real_
  required <- numeric(nrow(d))
  required[active] <- (d$harvest[active] + d$residue[active]) / eta[active]
  balance <- required - d$manure - d$dep - d$fix - d$recycled
  if (any(!is.finite(balance))) stop("Non-finite inferred fertilizer demand.")
  synthetic <- pmax(0, balance)
  data.frame(G = as.character(d$G), efficiency = eta,
             source = ifelse(!active, "inactive", ifelse(fallback, "region2010", "grid2010")),
             required_input = required, floor_limited = balance < -1e-12,
             synthetic = synthetic, infer = synthetic + d$recycled,
             stringsAsFactors = FALSE)
}

# The historical GMD inputs include a small number of signed land-derived
# flows. Diagnose the cells without repairing physical inputs. Invalid keys,
# nonnumeric and nonfinite values remain errors, including in GMD mode.
nflow_gmd_signed_fields <- function(d, fields) {
  nflow_check_nue2010_grid(d, allow_signed = c("harvest", "residue", "recycled",
                                               "manure", "dep", "fix", "infer"))
  reason <- rep("", nrow(d))
  for (k in fields) {
    neg <- d[[k]] < 0
    reason[neg] <- ifelse(nzchar(reason[neg]), paste(reason[neg], k, sep = ";"), k)
  }
  reason
}

# Read one raw-model slice without changing the order or types of its keys.
# Absent grid records represent zero in the existing raw model. A whole
# missing year/scenario, duplicate records or a non-finite flow is not zero.
nflow_fert_slice <- function(x, year, scenario) {
  keep <- as.character(x$YEMF) %in% as.character(year)
  if ("SCENARIO" %in% names(x)) keep <- keep & as.character(x$SCENARIO) %in% scenario
  keep
}

nflow_fert_vector <- function(x, column, year, scenario) {
  stopifnot(all(c("G", "YEMF", column) %in% names(x)))
  x <- x[nflow_fert_slice(x, year, scenario), , drop = FALSE]
  if (!nrow(x) || anyNA(x$G) || anyDuplicated(x$G) ||
      !is.numeric(x[[column]]) || any(!is.finite(x[[column]])))
    stop("Missing or invalid grid records for ", column, " in ", scenario, "/", year)
  setNames(x[[column]], as.character(x$G))
}

nflow_fert_align <- function(ids, values) {
  index <- match(ids, names(values))
  result <- numeric(length(ids))
  hit <- !is.na(index)
  result[hit] <- values[index[hit]]
  result
}

nflow_fert_replace <- function(x, values, year, scenario) {
  rows <- which(nflow_fert_slice(x, year, scenario))
  if (!length(rows)) stop("Missing fertilizer slice: ", scenario, "/", year)
  ids <- as.character(x$G[rows])
  stopifnot(!anyNA(ids), !anyDuplicated(ids), all(ids %in% names(values)))
  x$Fert_Use_Grid[rows] <- unname(values[ids])
  add <- setdiff(names(values)[values != 0], ids)
  if (length(add)) {
    newrows <- x[rep(rows[1], length(add)), , drop = FALSE]
    newrows$G <- if (is.factor(x$G)) factor(add, levels = union(levels(x$G), add)) else
      switch(typeof(x$G), integer = as.integer(add), double = as.numeric(add), character = add,
             stop("Unsupported grid id type."))
    stopifnot(identical(as.character(newrows$G), add), !anyNA(newrows$G))
    newrows$Fert_Use_Grid <- unname(values[add])
    x <- dplyr::bind_rows(x, newrows)
  }
  x
}

nflow_set_nue2010_fertilizer <- function(env, year, scenario, harvest_grid) {
  stopifnot(length(year) == 1L, year >= 2010, length(scenario) == 1L)
  read <- function(x, k) nflow_fert_vector(x, k, year, scenario)
  parts <- list(
    harvest = read(harvest_grid, "CropN"),
    residue = read(env$OUTresdis, "OUTresgrid"),
    recycled = read(env$residue_reuse_grid, "INfer_EX"),
    manure = read(env$INmancropdis, "ManureCropGrid"),
    dep = read(env$INdepcropdis, "N_deposition_Crop"),
    fix = read(env$INfixcropdis, "N_fix_crop"),
    infer = read(env$INfercropdis, "Fert_Use_Grid")
  )
  ids <- unique(unlist(lapply(parts, names), use.names = FALSE))
  d <- data.frame(G = ids, lapply(parts, function(v) nflow_fert_align(ids, v)),
                  stringsAsFactors = FALSE)
  regions <- build_region_map(env, year)
  d$RegionCode <- as.character(regions$RegionCode[match(d$G, regions$G)])
  gmd_preserve <- isTRUE(get0("NFLOW_GMD_PRESERVE_INPUTS", envir = env, inherits = FALSE))
  operands <- c("harvest", "residue", "recycled", "manure", "dep", "fix")
  if (year == 2010L) {
    # Signed cells are not eligible reference observations. Neither the
    # raw model's 2010 fertilizer nor its downstream flows are overwritten.
    signed <- if (gmd_preserve) nflow_gmd_signed_fields(d, c(operands, "infer")) else rep("", nrow(d))
    eligible <- !nzchar(signed)
    if (!any(eligible))
      stop("No eligible 2010 fertilizer reference observations in ", scenario, ".")
    ref <- nflow_nue2010_reference(d[eligible, , drop = FALSE])
    env$NFLOW_NUE2010_REFERENCE <- ref
    eta <- unname(ref$cell[ids])
    audit <- data.frame(G = ids, efficiency = eta,
                        source = ifelse(!eligible, "excluded_signed2010",
                                        ifelse(is.na(eta), "undefined2010", "grid2010")),
                        required_input = NA_real_, floor_limited = FALSE,
                        synthetic = if (gmd_preserve) d$infer - d$recycled else
                          pmax(0, d$infer - d$recycled), infer = d$infer)
    if (gmd_preserve) audit$signed_fields <- signed
    # The historical run is calibration only: never rewrite any flow.
  } else {
    ref <- env$NFLOW_NUE2010_REFERENCE
    if (is.null(ref)) stop("Future fertilizer estimate requires the 2010 run first.")
    if (gmd_preserve) {
      signed <- nflow_gmd_signed_fields(d, operands)
      # Only these six local estimator operands change. The historical
      # efficiencies, raw land/flow tables and legacy-INfer diagnostic do not.
      # The same effective return is subtracted before deriving synthetic N
      # and added back exactly once in reported cropland INfer.
      effective <- d
      for (k in operands) effective[[k]] <- pmax(0, d[[k]])
      audit <- nflow_nue2010_estimate(effective, ref, legacy_infer_diagnostic_only = TRUE)
      audit$signed_fields <- signed
      for (k in operands) {
        audit[[paste0("raw_", k)]] <- d[[k]]
        audit[[paste0("effective_", k)]] <- effective[[k]]
      }
      audit$zeroed_field_count <- as.integer(rowSums(d[operands] < 0))
      audit$zeroed_grid_count <- sum(audit$zeroed_field_count > 0L)
      audit$zeroed_value_count <- sum(audit$zeroed_field_count)
      message("GMD fertilizer ", scenario, "/", year, ": treated ",
              sum(audit$zeroed_field_count), " negative operand(s) in ",
              sum(nzchar(signed)), " grid(s) as zero in the estimator only.")
    } else audit <- nflow_nue2010_estimate(d, ref)
    crop <- setNames(audit$infer, ids)
    pas <- read(env$INferpasdis, "Fert_Use_Grid")
    old_total <- read(env$INferdis, "Fert_Use_Grid")
    all_ids <- Reduce(union, list(names(crop), names(pas), names(old_total)))
    total <- setNames(nflow_fert_align(all_ids, crop) + nflow_fert_align(all_ids, pas), all_ids)
    env$INfercropdis <- nflow_fert_replace(env$INfercropdis, crop, year, scenario)
    env$INferdis <- nflow_fert_replace(env$INferdis, total, year, scenario)
    # Raw scalar tables are indexed by scenario/year (some contain other cases).
    # INfercroptotal is the pre-return synthetic-only aggregate in the raw model.
    update_sum <- function(obj, column, value) {
      if (!exists(obj, env, inherits = FALSE)) return()
      x <- env[[obj]]
      use <- nflow_fert_slice(x, year, scenario)
      if (sum(use) != 1L || !column %in% names(x)) stop("Invalid fertilizer aggregate: ", obj)
      x[[column]][use] <- value
      env[[obj]] <- x
    }
    for (obj in c("INfer", "INferex")) update_sum(obj, "INfer", sum(total))
    for (obj in c("INfercrop", "INfercropex")) update_sum(obj, "INfercrop", sum(crop))
    update_sum("INfercroptotal", "INfercrop", sum(audit$synthetic))
  }
  env$nflow_fertilizer_estimate_audit <- data.frame(
    year = year, scenario = scenario, RegionCode = d$RegionCode, audit,
    crop_n_prelimit = d$harvest, residue_n_prelimit = d$residue, residue_return = d$recycled,
    manure = d$manure, deposition = d$dep, fixation = d$fix,
    legacy_infer = d$infer, stringsAsFactors = FALSE)
  invisible(NULL)
}
