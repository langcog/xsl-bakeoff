#!/bin/bash
# Robustness checks on the v05 ranking: rerun every model at its stored v05
# parameters (each with the XSLmodels library its fit used), then analyse.
# About 5 minutes on 10 cores. Run from the repository root.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
R_LIBS=$(pwd)/fits/v05/Rlib        Rscript fits/v06/robustness/rerun_preds.R v05
R_LIBS=$(pwd)/fits/v05/tilles/Rlib Rscript fits/v06/robustness/rerun_preds.R tilles
R_LIBS=$(pwd)/fits/v05/rwkf/Rlib   Rscript fits/v06/robustness/rerun_preds.R rwkf
Rscript fits/v06/robustness/analyse.R
