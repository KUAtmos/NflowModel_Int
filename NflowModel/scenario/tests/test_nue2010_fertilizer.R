# Run with Rscript from any working directory; no model inputs or packages required.
file_arg <- grep("^--file=", commandArgs(), value = TRUE)
stopifnot(length(file_arg) == 1L)
test_dir <- dirname(normalizePath(sub("^--file=", "", file_arg), mustWork = TRUE))
source(file.path(test_dir, "..", "R", "nue2010_fertilizer.R"))

near <- function(actual, expected) {
  if (length(actual) != length(expected) ||
      !isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = 1e-10))) {
    stop("Expected ", paste(expected, collapse = ", "), "; got ", paste(actual, collapse = ", "))
  }
}
reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))
get_cell <- function(result, id) {
  z <- result[result$G == id, , drop = FALSE]
  stopifnot(nrow(z) == 1L)
  z
}

# Historical efficiencies are 50/100 and 8/10; an inactive historical cell
# must not supply a bogus zero efficiency when it first becomes cropland.
base <- data.frame(
  G = c("1", "2", "3"), RegionCode = c("A", "A", "A"),
  harvest = c(40, 6, 0), residue = c(10, 2, 0), recycled = c(5, 1, 0),
  manure = c(10, 1, 0), dep = c(5, 1, 0), fix = c(5, 0, 0),
  infer = c(80, 8, 0), stringsAsFactors = FALSE
)
ref <- nflow_nue2010_reference(base[c(2, 3, 1), ])
hindcast <- nflow_nue2010_estimate(base, ref)
rec <- hindcast[match(c("1", "2"), hindcast$G), ]
near(rec$efficiency, c(0.5, 0.8))
near(rec$synthetic, c(75, 7))
near(rec$infer, c(80, 8))
stopifnot(all(rec$source == "grid2010"), !any(rec$floor_limited))

# Lowering deposition by one unit at fixed crop N demand raises synthetic
# fertilizer by one, with no change in residue return. The former fertilizer
# estimate is deliberately varied to catch leakage from the legacy method.
ap <- base[1, , drop = FALSE]
ap$dep <- ap$dep - 1
ap$infer <- 200
ap_out <- get_cell(nflow_nue2010_estimate(ap, ref), "1")
near(ap_out$synthetic, 76)
near(ap_out$infer, 81)
near(ap_out$infer + ap$manure + ap$dep + ap$fix, 100)

# Inputs other than synthetic fertilizer can exceed the requirement: clamp
# synthetic only and retain the entire physical return of crop residues.
floor_case <- base[1, , drop = FALSE]
floor_case$manure <- 110
floor_out <- get_cell(nflow_nue2010_estimate(floor_case, ref), "1")
near(floor_out$synthetic, 0)
near(floor_out$infer, floor_case$recycled)
stopifnot(isTRUE(floor_out$floor_limited))

# A newly active cell and an entirely new ID both use the regional ratio of
# sums (58/110), not the arithmetic mean of the two ratios (0.65).
future <- base[c(1, 1, 3), ]
future$G <- c("3", "4", "5")
new_out <- nflow_nue2010_estimate(future[c(3, 1, 2), ], ref)
for (id in c("3", "4")) {
  z <- get_cell(new_out, id)
  stopifnot(z$source == "region2010")
  near(z$efficiency, 58 / 110)
  near(z$synthetic, 50 / (58 / 110) - 20 - 5)
  near(z$infer, z$synthetic + 5)
}
no_crop <- get_cell(new_out, "5")
near(no_crop$synthetic, 0)
near(no_crop$infer, 0)
stopifnot(no_crop$source == "inactive")

orphan <- future[1, , drop = FALSE]
orphan$G <- "no-history"
orphan$RegionCode <- "no-reference-region"
reject(nflow_nue2010_estimate(orphan, ref))
reject(nflow_nue2010_reference(rbind(base, base[1, ])))
reject(nflow_nue2010_estimate(rbind(ap, ap), ref))
bad <- base
bad$dep[1] <- Inf
reject(nflow_nue2010_reference(bad))
bad <- ap
bad$harvest <- -1
reject(nflow_nue2010_estimate(bad, ref))

message("PASS: 2010 fertilizer reconstruction, AP substitution, floor, regional fallback, inactive grids and input checks")
