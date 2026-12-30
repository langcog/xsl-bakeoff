#!/usr/bin/env bash
# Run the whole v07 refit, then assemble it. Resumable: finished fits are
# skipped, so just run it again. Keeps the computer awake while it runs.
# Usage (from xsl-bakeoff/):  nohup bash fits/v07/run_v07.sh [workers] > /dev/null 2>&1 &
set -uo pipefail
cd "$(dirname "$0")/../.."
export R_LIBS="$(pwd)/fits/v07/Rlib" N_WORKERS="${1:-10}"
caffeinate -i -w $$ &
Rscript fits/v07/refit.R >> fits/v07/refit.log 2>&1
Rscript fits/v07/refit.R --assemble >> fits/v07/refit.log 2>&1
