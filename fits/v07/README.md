# v07: the full refit

Every model fit again with one XSLmodels commit (`XSLMODELS_COMMIT`: master
12202d0), on the corrected data, with leave-one-experiment-out
cross-validation. Plan and reasons: `paper/REVISION_PLAN.md`, R4.8. v05 and
v06 stay as the record of the fits now in the paper.

What differs from v05/v06:

- **Data:** conditions 204, 224 and 225 corrected (XSLmodels PR #50).
- **Models:** `propose_but_verify()` fixed on one-word trials (PR #52), and one
  commit for all models instead of four.
- **Folds:** 8 experiments (`folds.R`) instead of 5 random folds.
- **Search for the stochastic models:** see `search.R` and the pilot below.
- **Predictions of stochastic models** average 2,000 simulated learners, not 200.

| file | what |
|---|---|
| `install_xslmodels.sh` | builds the private library `Rlib/` (not tracked) |
| `folds.R` | the 8 folds, with checks |
| `search.R` | objective, search and re-scoring, shared by the scripts below |
| `pilot_search.R` | compares search settings on GnT and PbV |
| `refit.R` | the refit; `--assemble` writes `group_fits.Rdata` and `cv_fits.Rdata` in v05's format |
| `run_v07.sh` | runs all of it, resumable |

## Checks (2026-12-29)

- At the paper's current group parameters, all 17 deterministic models with
  parameters reproduce the stored predictions exactly, except in 204, 224 and
  225. The six stochastic models differ from them by no more than two new
  simulations differ from each other (PbV: also excluding 211, 215, 221, 222).
- `SMOKE=1` runs every model and fold with a tiny search, then assembles.

## Pilot

Not finished. `refit.R` won't fit a stochastic model until the pilot has been
read and `STOCHASTIC_SETTLED` is set.
