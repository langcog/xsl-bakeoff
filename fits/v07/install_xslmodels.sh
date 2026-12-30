#!/usr/bin/env bash
# Install the XSLmodels commit in fits/v07/XSLMODELS_COMMIT into the private
# library fits/v07/Rlib, which every v07 script uses (R_LIBS, so DEoptim's
# workers inherit it). Never reinstall while a fit is running.
# Usage (from xsl-bakeoff/):  bash fits/v07/install_xslmodels.sh
set -euo pipefail
cd "$(dirname "$0")/../.."
COMMIT="$(cat fits/v07/XSLMODELS_COMMIT)"
SRC="$(mktemp -d)/XSLmodels"
mkdir -p fits/v07/Rlib "$SRC"
git -C ../XSLmodels archive "$COMMIT" | tar -x -C "$SRC"
R CMD INSTALL --no-test-load --library=fits/v07/Rlib "$SRC"
echo "Installed XSLmodels @ $COMMIT into fits/v07/Rlib"
