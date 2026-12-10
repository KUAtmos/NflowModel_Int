#!/usr/bin/env bash
# Portable launcher for the NflowModel_Int_0 GMD workflow.
set -euo pipefail
root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
: "${GAMS_DIR:?Set GAMS_DIR to the installed GAMS directory}"
export GAMS_DIR
export NFLOW_INPUT_SET=current
unset VISITORN_CASES VISITORN_ARRAY_ONLY VISITORN_ARRAY_OUTPUT_DIR
# Plotting and decomposition depend on objects retained in the same R session.
exec Rscript "$root/NflowModel/R/run_gmd.R"
