#!/usr/bin/env bash
# Run the whole v07 refit, then assemble it. Shows progress here and adds it to
# fits/v07/refit.log. Stop with Ctrl-C; run it again to resume: finished fits
# are skipped, and only the fit in progress is lost. Failed fits are tried
# again too. Keeps the computer from idle sleep while it runs.
# Usage:  bash fits/v07/run_v07.sh [workers, default 10]
set -uo pipefail
cd "$(dirname "$0")/../.."
if pgrep -f 'file=fits/v07/refit.R' > /dev/null; then
  echo "The v07 refit is already running." >&2; exit 1
fi
export R_LIBS="$(pwd)/fits/v07/Rlib" N_WORKERS="${1:-10}"
log=fits/v07/refit.log
if [ "${SMOKE:-}" = 1 ]; then mkdir -p fits/v07/smoke; log=fits/v07/smoke/refit.log; fi
trap 'echo "Stopped. Run the same command to resume."; exit 130' INT TERM
caffeinate -i -w $$ &
Rscript fits/v07/refit.R 2>&1 | tee -a "$log" || exit 1
Rscript fits/v07/refit.R --assemble 2>&1 | tee -a "$log"
