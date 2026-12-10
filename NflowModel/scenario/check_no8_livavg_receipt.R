# Read-only content validation of the four installed PLUM livestock files.
# Execute on a compute node; reading the large NC files is intentional.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: Rscript check_no8_livavg_receipt.R RECEIPT.json DATA_DIRECTORY")
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("Package 'jsonlite' is required to validate the livestock installation receipt.")
}
receipt_path <- normalizePath(args[[1]], winslash = "/", mustWork = TRUE)
data_dir <- normalizePath(args[[2]], winslash = "/", mustWork = TRUE)
receipt <- jsonlite::fromJSON(receipt_path, simplifyDataFrame = TRUE)
if (!identical(as.character(receipt$source_job), "19251.hpc_h02") ||
    !identical(as.character(receipt$variant), "mean_r17_avg") ||
    !identical(as.character(receipt$status), "INSTALLED_SHA256_VERIFIED")) {
  stop("Receipt must identify verified installation, source_job=19251.hpc_h02 and variant=mean_r17_avg.")
}
expected <- paste0("livdis_", c(
  "SSP2_BaU_NoCC_No", "SSP2_500C_CACN_NoCC_No",
  "SSP2_BaU_DEMFWR_No", "SSP2_500C_CACN_DEMFWR_No"
), ".nc")
files <- receipt$files
required <- c("filename", "sha256", "bytes")
if (!is.data.frame(files) || !all(required %in% names(files)) ||
    nrow(files) != length(expected) || anyDuplicated(files$filename) ||
    !setequal(as.character(files$filename), expected)) {
  stop("Receipt must contain exactly the four registered _No livestock NC files.")
}
sha_command <- Sys.which("sha256sum")
if (!nzchar(sha_command)) stop("sha256sum was not found.")
for (filename in expected) {
  row <- files[files$filename == filename, , drop = FALSE]
  expected_hash <- as.character(row$sha256[[1]])
  expected_bytes <- as.numeric(row$bytes[[1]])
  if (!grepl("^[0-9a-f]{64}$", expected_hash) ||
      !is.finite(expected_bytes) || expected_bytes <= 0) {
    stop("Invalid hash or size in receipt for ", filename)
  }
  path <- file.path(data_dir, filename)
  if (!file.exists(path) || is.na(file.info(path)$size) ||
      file.info(path)$size != expected_bytes) {
    stop("Installed livestock file is missing or has an unexpected size: ", path)
  }
  result <- system2(sha_command, shQuote(path), stdout = TRUE, stderr = TRUE)
  status <- attr(result, "status")
  if ((!is.null(status) && status != 0L) || length(result) != 1L ||
      !identical(substr(result[[1]], 1L, 64L), expected_hash)) {
    stop("Installed livestock SHA-256 does not match the receipt: ", filename)
  }
  cat("Validated: ", filename, "  ", expected_hash, "\n", sep = "")
}
cat("Corrected livestock installation validated: job 19251, mean_r17_avg.\n")
