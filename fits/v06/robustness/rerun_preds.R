# Robustness checks on the v05 ranking (fits/v06/robustness/RESULTS.md):
# re-simulate each model at its stored v05 parameters -- no refitting -- to get
# the predictions that cv_fits.Rdata does not keep.
#
# For every CV model and each of the 5 folds, run the model at that fold's
# parameters on ALL 47 conditions. The fold's training conditions feed check 2
# (a lapse rate fit within the fold); its held-out conditions reproduce
# cv_fits' testdf (exactly, for deterministic models: asserted below).
# Stochastic models are also run at their group-fit parameters, and every
# stochastic run keeps its simulated learners (keep_sims = TRUE) so that check 3
# can score each learner by Luce choice and average, alongside xsl_run()'s
# Luce choice on the matrix summed over learners.
#
# Each model runs with the XSLmodels its v05 fit used (as paper/load_fits.R
# reads them): tilles from fits/v05/tilles/Rlib, the RW/KF redesigns from
# fits/v05/rwkf/Rlib, the rest from fits/v05/Rlib. So run this once per library:
#   R_LIBS=$(pwd)/fits/v05/Rlib        Rscript fits/v06/robustness/rerun_preds.R v05
#   R_LIBS=$(pwd)/fits/v05/tilles/Rlib Rscript fits/v06/robustness/rerun_preds.R tilles
#   R_LIBS=$(pwd)/fits/v05/rwkf/Rlib   Rscript fits/v06/robustness/rerun_preds.R rwkf
# (run_robustness.sh does all three, then analyse.R.) Output:
# fits/v06/robustness/preds/<model>.rds. About 5 minutes in all on 10 cores.

suppressPackageStartupMessages({
  library(XSLmodels); library(here); library(purrr); library(dplyr); library(parallel)
})

lib <- commandArgs(trailingOnly = TRUE)[1]
stopifnot(lib %in% c("v05", "tilles", "rwkf"))
lib_dir <- c(v05 = "fits/v05/Rlib", tilles = "fits/v05/tilles/Rlib", rwkf = "fits/v05/rwkf/Rlib")[[lib]]
if (!startsWith(find.package("XSLmodels"), here(lib_dir)))
  stop("run with R_LIBS=$(pwd)/", lib_dir, " (found ", find.package("XSLmodels"), ")")

source(here("fits/v05/specs.R"))   # specs_v04, RWKF_MODELS
OUT <- here("fits/v06/robustness/preds"); dir.create(OUT, showWarnings = FALSE)
N_SIM <- 200L                     # as in the v05 fits
N_WORKERS <- as.integer(Sys.getenv("N_WORKERS", "10"))

cv <- new.env(); load(here("fits/v05/adults/cv_fits.Rdata"), envir = cv)
gf <- new.env(); load(here("fits/v05/adults/group_fits.Rdata"), envir = gf)
cv_fits <- Filter(\(x) !is.null(x$testdf), cv$cv_fits)

models <- switch(lib,
  v05    = setdiff(names(cv_fits), c("tilles", RWKF_MODELS)),
  tilles = "tilles",
  rwkf   = intersect(names(cv_fits), RWKF_MODELS))
if (lib == "v05") models <- c(models, "baseline")   # no params, not CV'd: one run

data_all <- xsl_datasets
stopifnot(length(data_all) == 47)
labels <- map_chr(data_all, "label")

# number of response alternatives per item: the test display if there is one,
# otherwise every referent in training (get_perf() is Luce over the matrix row)
n_alt <- function(fit) {
  if (length(fit$data$test) > 0) lengths(fit$data$test$objects) else rep(ncol(fit$matrix), length(fit$perf))
}

# Luce choice per simulated learner, averaged over learners (check 3). Same
# scoring rule as xsl_run() (get_perf / mafc_test, with ch_dec if present),
# applied to each learner's matrix instead of their sum.
per_learner_perf <- function(fit, params) {
  d <- params[["ch_dec"]]
  pl <- map(fit$sims, \(s) {
    if (length(fit$data$test) > 0) XSLmodels:::mafc_test(s$matrix, XSLmodels:::labelled_test(fit$data$test), d = d)
    else XSLmodels:::get_perf(s$matrix, d = d)
  })
  Reduce(`+`, pl) / length(pl)
}

run_one <- function(m, par, run, seed) {
  spec <- specs_v04[[m]]
  set.seed(seed)
  ctrl <- if (spec$stochastic) xslControl(n_sim = N_SIM, keep_sims = TRUE) else xslControl()
  model <- spec$constructor(unname(par))
  res <- xsl_run(model, data_all, control = ctrl)
  map(res$fits, \(f) tibble(
    Model = m, run = run, condnum = f$data$label, item = seq_along(f$perf),
    ModelPerf = as.vector(f$perf),
    ModelPerf_pl = if (spec$stochastic) as.vector(per_learner_perf(f, model$params)) else NA_real_,
    HumanPerf = f$data$accuracy, Nsubj = f$data$n_subj, k = n_alt(f))) |> list_rbind()
}

jobs <- list()
for (m in models) {
  if (m == "baseline") {
    jobs[[length(jobs) + 1]] <- list(m = m, par = numeric(0), run = "group", seed = 1)
    next
  }
  for (i in 1:5) jobs[[length(jobs) + 1]] <- list(m = m, par = cv_fits[[m]]$folds[[i]]$par,
                                                 run = paste0("fold", i), seed = 1000 + i)
  if (specs_v04[[m]]$stochastic)
    jobs[[length(jobs) + 1]] <- list(m = m, par = gf$group_fits[[m]]$optim$bestmem, run = "group", seed = 1)
}

message(format(Sys.time()), "  ", lib, ": ", length(jobs), " runs of ", length(models), " models")
out <- mclapply(jobs, \(j) run_one(j$m, j$par, j$run, j$seed), mc.cores = N_WORKERS, mc.preschedule = FALSE)
errs <- map_lgl(out, \(x) inherits(x, "try-error"))
if (any(errs)) stop("failed runs: ", paste(map_chr(jobs[errs], \(j) paste(j$m, j$run)), collapse = ", "),
                    "\n", out[errs][[1]])
preds <- list_rbind(out)

# fold membership, and the check that deterministic reruns reproduce cv_fits
fold_of <- imap(cv_fits[[1]]$folds, \(f, i) tibble(condnum = f$test_conditions, fold = paste0("fold", i))) |> list_rbind()
preds <- left_join(preds, fold_of, by = "condnum") |> mutate(held_out = run == fold)

for (m in setdiff(models, "baseline")) {
  p <- filter(preds, Model == m, held_out)
  t <- cv_fits[[m]]$testdf
  key <- \(d) paste(d$condnum, ave(seq_along(d$condnum), d$condnum, FUN = seq_along))
  t <- t[match(key(p), key(t)), ]
  stopifnot(nrow(p) == 924, !anyNA(t$ModelPerf), all.equal(p$HumanPerf, t$HumanPerf))
  dev <- max(abs(p$ModelPerf - t$ModelPerf))
  if (!specs_v04[[m]]$stochastic && dev > 1e-8)
    stop(m, ": rerun at fold parameters differs from cv_fits testdf by ", signif(dev, 3))
  message(sprintf("  %-32s held-out rerun vs cv_fits: max |diff| = %.2g, r = %.4f", m, dev, cor(p$ModelPerf, t$ModelPerf)))
  saveRDS(filter(preds, Model == m), file.path(OUT, paste0(m, ".rds")))
}
if ("baseline" %in% models) saveRDS(filter(preds, Model == "baseline"), file.path(OUT, "baseline.rds"))
message(format(Sys.time()), "  done: ", lib)
