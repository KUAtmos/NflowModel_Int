# Regression: a GMD reporting pass is not a second policy calculation.
# No external data, plotting or output-file writes.
script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
sys.source(file.path(dirname(normalizePath(script)), "..", "R", "scenario_extensions.R"),
           envir = environment())

year <- 2010L
scenario <- "SSP2_BaU_NoCC"
ids <- c("91867", "82436", "1")
fields <- list(
  INfercropdis = c("Fert_Use_Grid", -.03, .09, .11),
  INferpasdis = c("Fert_Use_Grid", 0, .01, .05),
  INmancropdis = c("ManureCropGrid", -.002, .02, .03),
  INmanpasdis = c("ManurePasGrid", 0, .001, .001),
  INdepcropdis = c("N_deposition_Crop", -.001, .002, .002),
  INdeppasdis = c("N_deposition_Pas", 0, .001, .001),
  INfixcropdis = c("N_fix_crop", 0, .005, .005),
  INfixpasdis = c("N_fix_pas", 0, .001, .001),
  OUTcropcropdis = c("CropN", 0, -.0001, .06),
  OUTcroppasdis = c("OUTcroppas", 0, .001, .01),
  OUTresdis = c("OUTresgrid", 0, -.00001, .01),
  OUTgascropdis = c("OUTgascropgrid", -.0003, .005, .01),
  OUTgaspasdis = c("OUTgaspasgrid", 0, .001, .001),
  OUTleacropdis = c("OUTleacrop", -.002, .02, .03),
  OUTleapasdis = c("OUTleagrid", 0, .001, .005),
  residue_reuse_grid = c("INfer_EX", -.01, -.000001, .02),
  OUTgasdis_NO_agriculture = c("OUTgasgrid", -.00001, .001, .003),
  OUTgasdis_NH3_agriculture = c("OUTgasgrid", -.0001, .001, .004)
)
make_env <- function() {
  env <- new.env(parent = emptyenv())
  for (obj in names(fields)) {
    s <- fields[[obj]]
    x <- data.frame(G = ids, YEMF = year, SCENARIO = scenario)
    x[[s[1L]]] <- as.numeric(s[-1L])
    env[[obj]] <- x
  }
  env$grid_region_map <- data.frame(G = ids, RegionCode = "XNF")
  env$SOC_Fert_P <- data.frame(G = ids[1:2], YEMF = year, SCENARIO = scenario,
                              GA = c(-40.4665, 202), SOC = c(.4375, 1), PREC = c(200, 300))
  env
}
cfg <- list(scenario_gmd_inputs = TRUE, nue_mitigation = FALSE,
            scenario_name = "gmd_baseline", base_scenario = scenario,
            scenario_500c = FALSE, scenario_demfwr = FALSE,
            baseline_manure_recycling_rate = 0.4, include_residue_in_nue = TRUE,
            nue_adjustment_mode = "fertilizer_input", manure_recycling_mitigation = FALSE)
for (flag in c(FALSE, TRUE)) {
  env <- make_env()
  cfg$use_nue2010_fertilizer <- flag
  raw <- as.list(env)
  apply_nflow_scenario(env, cfg, year)
  stopifnot(all(vapply(names(raw), function(k) identical(raw[[k]], env[[k]]), logical(1))))
  a <- env$scenario_audit[match(ids, env$scenario_audit$G), ]
  s <- env$scenario_summary
  stopifnot(identical(a$fert_crop, raw$INfercropdis$Fert_Use_Grid),
            identical(a$manure_crop, raw$INmancropdis$ManureCropGrid),
            identical(a$residue_recycled, raw$residue_reuse_grid$INfer_EX),
            identical(a$synthetic_fert_crop, a$fert_crop - a$residue_recycled),
            identical(a$gas_crop, raw$OUTgascropdis$OUTgascropgrid),
            identical(a$gas_pas, raw$OUTgaspasdis$OUTgaspasgrid),
            identical(a$leach_crop, raw$OUTleacropdis$OUTleacrop),
            identical(a$leach_pas, raw$OUTleapasdis$OUTleagrid),
            identical(a$crop_n, raw$OUTcropcropdis$CropN),
            identical(a$residue_n, raw$OUTresdis$OUTresgrid),
            identical(a$GA[1], -40.4665), is.na(a$GA[3]), is.na(a$SOC[3]),
            identical(s$fertilizer_crop, sum(raw$INfercropdis$Fert_Use_Grid)),
            identical(s$gaseous_loss_crop, sum(raw$OUTgascropdis$OUTgascropgrid)),
            identical(s$leaching_crop, sum(raw$OUTleacropdis$OUTleacrop)))
}
# The strict routes still reject invalid gas inputs; the permissive input
# option cannot be used with a policy recalculation even by a direct caller.
expect_error <- function(expr, pattern) {
  msg <- tryCatch({force(expr); ""}, error = conditionMessage)
  stopifnot(grepl(pattern, msg, fixed = TRUE))
}
for (flags in list(c(FALSE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE))) {
  strict <- cfg
  strict$scenario_gmd_inputs <- flags[1L]
  strict$nue_mitigation <- flags[2L]
  expect_error(apply_nflow_scenario(make_env(),strict,year), "invalid gas context")
}
expect_error(apply_scenario_to_grid(data.frame(), TRUE, raw_passthrough = TRUE),
             "cannot be used to recalculate")
cat("GMD raw passthrough and strict policy guards passed.\n")

# Only the future ON fertilizer split uses the zeroed return; the raw
# returned-residue table, other physical flows and OFF presentation stay signed.
year <- 2030L
for (flag in c(FALSE, TRUE)) {
  env <- make_env()
  env$INfercropdis$Fert_Use_Grid <- c(.01, .03, .06)
  cfg$use_nue2010_fertilizer <- flag
  original <- as.list(env)
  apply_nflow_scenario(env,cfg,year)
  stopifnot(all(vapply(names(original),function(k) identical(original[[k]],env[[k]]), logical(1))))
  a <- env$scenario_audit[match(ids,env$scenario_audit$G),]
  raw_return <- original$residue_reuse_grid$INfer_EX
  used <- if (flag) pmax(raw_return,0) else raw_return
  stopifnot(identical(a$residue_recycled_model,raw_return),identical(a$residue_recycled,used),
            identical(a$synthetic_fert_crop,original$INfercropdis$Fert_Use_Grid-used),
            isTRUE(all.equal(env$scenario_summary$synthetic_fertilizer_crop, sum(a$synthetic_fert_crop))),
            identical(a$manure_crop,original$INmancropdis$ManureCropGrid))
}
cat("Future ON fertilizer split preserves signed source and matches the estimator.\n")
