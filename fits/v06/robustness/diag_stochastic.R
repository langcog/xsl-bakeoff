# Why per-learner scoring changes the stochastic models' predictions (check 3):
# at the group-fit parameters, the share of (learner, word) matrix rows with no
# positive entry -- a learner with no hypothesis for that word. Luce choice on
# the summed matrix ignores such learners (they add nothing to the row), so it
# predicts accuracy among learners who hold a hypothesis; scored per learner
# they guess at chance (get_perf / predict_referent give 1/k to an empty row).
#   R_LIBS=$(pwd)/fits/v05/Rlib Rscript fits/v06/robustness/diag_stochastic.R
suppressPackageStartupMessages({library(XSLmodels); library(here); library(purrr)})
source(here("fits/v05/specs.R"))
gf <- new.env(); load(here("fits/v05/adults/group_fits.Rdata"), envir = gf)
for (m in c("kachergis_sampling", "trueswell2012", "guess-and-test", "pursuit", "softmax_rl", "minerva2")) {
  set.seed(1)
  r <- xsl_run(specs_v04[[m]]$constructor(unname(gf$group_fits[[m]]$optim$bestmem)), xsl_datasets,
               xslControl(n_sim = 200, keep_sims = TRUE))
  rows <- unlist(map(r$fits, \(f) map(f$sims, \(s) rowSums(pmax(s$matrix, 0)) == 0)))
  npos <- unlist(map(r$fits, \(f) map(f$sims, \(s) rowSums(s$matrix > 0)[rowSums(s$matrix > 0) > 0])))
  cat(sprintf("%-20s empty rows %.3f; median objects with positive strength per non-empty row %g\n",
              m, mean(rows), median(npos)))
}
