# Refit the six stochastic models with per-learner scoring (v06, 2026-12-05).
#
# Why: XSLmodels::xsl_run() scores a stochastic model by choice on the
# association matrix SUMMED over its simulated learners. That is a
# strength-weighted average over learners, and learners whose hypothesis is
# not among a test display's alternatives drop out instead of guessing (see
# fits/v06/robustness/RESULTS.md, check 3): it predicts 1.000 for
# propose-but-verify and guess-and-test on every filtering item. Here each
# simulated learner answers the test by itself, and the model's prediction is
# the average of its learners' choice probabilities, which is what a sample of
# participants produces.
#
# Choice rule per learner: each model's own test rule.
#  - kachergis_sampling, trueswell2012, guess-and-test, pursuit, minerva2:
#    Luce choice over the learner's matrix, among the test display's
#    alternatives (or all objects when the condition has no test display), as
#    xsl_run() applies it (get_perf() / mafc_test()).
#  - softmax_rl: softmax(beta * Q) over the same alternatives, the rule the
#    model itself uses at test (R/model-softmax_rl.R) and that the paper
#    describes. xsl_run() instead applies Luce to the summed Q matrix.
#
# Otherwise exactly as v05 (fits/v05/refit.R): the same specs and bounds
# (fits/v05/specs.R), XSLmodels e70c10c (fits/v05/Rlib), n_subj-weighted SSE,
# n_sim = 200, DEoptim NP = 100, itermax = 30, reltol = .001, the same 5 CV
# folds (fits/v05/adults/cv_fits.Rdata). One addition: each fit's initial
# population includes that same fit's v05 optimum (the group fit's for the
# group fit, fold i's for fold i; fit to the same training data, so no
# held-out information), plus 99 random members.
#
# Resumable: every finished fit is saved to perlearner_fits.Rdata.
#
# Usage (from xsl-bakeoff/):
#   R_LIBS=fits/v05/Rlib N_WORKERS=12 Rscript fits/v06/perlearner/refit_perlearner.R [model ...]
#   SMOKE=1 ...   score the v05 group parameters per learner (no fitting) and exit

suppressMessages({
  library(XSLmodels)
  library(purrr)
  library(dplyr)
  library(here)
})
DIR <- here("fits/v06/perlearner")
if (!startsWith(find.package("XSLmodels"), here("fits/v05/Rlib"))) {
  stop("run with R_LIBS=fits/v05/Rlib (found ", find.package("XSLmodels"), ")")
}
source(here("fits/v05/specs.R"))  # specs_v04

MODELS <- c("softmax_rl", "minerva2", "guess-and-test", "trueswell2012", "kachergis_sampling", "pursuit")
args <- commandArgs(trailingOnly = TRUE)
models <- if (length(args)) args else MODELS
stopifnot(all(models %in% MODELS))
N_WORKERS <- as.integer(Sys.getenv("N_WORKERS", "12"))
N_SIM     <- as.integer(Sys.getenv("N_SIM", "200"))
SMOKE     <- identical(Sys.getenv("SMOKE"), "1")
options(mc.cores = N_WORKERS)
stamp <- function(...) message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  ", ...)

data_all <- xsl_datasets
labels <- map_chr(data_all, "label")
stopifnot(length(data_all) == 47)
v05g <- new.env(); load(here("fits/v05/adults/group_fits.Rdata"), envir = v05g)
v05c <- new.env(); load(here("fits/v05/adults/cv_fits.Rdata"), envir = v05c)
folds <- v05c$folds
stopifnot(length(folds) == 5)

# Per-learner scoring, built inside a factory so that DEoptim's PSOCK workers
# receive every helper in the objective's closure (and nothing from the
# global environment)
make_scorer <- function(rule) {
  force(rule)
  # probability that one learner (matrix m) picks the correct object on each item
  learner_perf <- function(m, dat, params) {
    choose <- if (rule == "softmax") {
      beta <- params[["beta"]]
      function(v) { z <- exp(beta * (v - max(v))); z / sum(z) }
    } else {
      d <- params[["ch_dec"]]; if (is.null(d)) d <- 1
      function(v) { v <- pmax(v, 0)^d; if (sum(v) > 0) v / sum(v) else rep(1 / length(v), length(v)) }
    }
    on <- colnames(m); wn <- rownames(m)
    if (length(dat$test) > 0) {
      t <- XSLmodels:::labelled_test(dat$test)
      vapply(seq_along(t$words), function(i) {
        alts <- t$objects[[i]]; w <- t$words[[i]]
        target <- if (is.null(t$correct)) w else t$correct[[i]]
        wi <- match(w, wn)
        v <- if (is.na(wi)) rep(0, length(alts)) else
          vapply(alts, \(o) { j <- match(o, on); if (is.na(j)) 0 else m[wi, j] }, numeric(1))
        choose(v)[match(target, alts)]
      }, numeric(1))
    } else {
      vapply(seq_len(nrow(m)), function(i) choose(m[i, ])[i], numeric(1))
    }
  }
  # one condition's per-learner prediction: the mean over its simulated learners
  cond_perf <- function(f, params) {
    rowMeans(vapply(f$sims, \(s) learner_perf(s$matrix, f$data, params), numeric(length(f$data$accuracy))))
  }
  run <- function(model, data, n_sim) {
    res <- XSLmodels::xsl_run(model, data, control = XSLmodels::xslControl(n_sim = n_sim, keep_sims = TRUE))
    perf <- lapply(res$fits, \(f) cond_perf(f, model$params))
    sse <- mapply(\(p, f) sum((p - f$data$accuracy)^2), perf, res$fits)
    n <- vapply(res$fits, \(f) f$data$n_subj, numeric(1))
    list(perf = perf, fits = res$fits, sse = sum(sse * n) / sum(n),
         summed_perf = lapply(res$fits, \(f) as.vector(f$perf)))
  }
  list(run = run, cond_perf = cond_perf)
}
rule_of <- function(m) if (m == "softmax_rl") "softmax" else "luce"

perf_df <- function(m, out) {
  map2(out$fits, seq_along(out$fits), \(f, k) tibble(
    Model = m, condnum = f$data$label, Condition = f$data$condition,
    ModelPerf = out$perf[[k]], ModelPerf_summed = out$summed_perf[[k]],
    HumanPerf = f$data$accuracy, Nsubj = f$data$n_subj)) |> list_rbind()
}

ERR_FILE <- file.path(DIR, "objective_errors.log")
fit_one <- function(m, data, seed_par, seed, label) {
  force(data); force(label)
  spec <- specs_v04[[m]]
  model <- spec$constructor(spec$lower)
  scorer <- make_scorer(rule_of(m))
  n_sim <- N_SIM; err_file <- ERR_FILE
  objective <- function(p) {
    v <- tryCatch(scorer$run(XSLmodels::update_params(model, p), data, n_sim)$sse,
                  error = function(e) {
                    cat(format(Sys.time(), "%F %T"), " [", label, "] p = ", paste(signif(p, 4), collapse = ","),
                        " :: ", conditionMessage(e), "\n", sep = "", file = err_file, append = TRUE)
                    NA_real_
                  })
    if (is.na(v)) Inf else v
  }
  set.seed(seed)
  np <- 100
  pop <- sapply(seq_along(spec$lower), \(j) runif(np, spec$lower[j], spec$upper[j]))
  pop <- matrix(pop, nrow = np)
  pop[1, ] <- pmin(pmax(seed_par, spec$lower), spec$upper)
  fit <- DEoptim::DEoptim(objective, lower = spec$lower, upper = spec$upper,
                          control = DEoptim::DEoptim.control(
                            reltol = .001, trace = FALSE, NP = np, itermax = 30, initialpop = pop,
                            parallelType = "parallel", packages = list("XSLmodels")))
  if (!is.finite(fit$optim$bestval)) stop("[", label, "] every evaluation failed; see ", err_file)
  fit
}

## ---- smoke test: v05 group parameters, scored per learner ----------------------------------
if (SMOKE) {
  for (m in models) {
    spec <- specs_v04[[m]]; par <- unname(v05g$group_fits[[m]]$optim$bestmem)
    set.seed(2026)
    t0 <- Sys.time()
    out <- make_scorer(rule_of(m))$run(spec$constructor(par), data_all, N_SIM)
    w_sum <- with(perf_df(m, out) |> group_by(condnum) |>
                    summarise(s = sum((ModelPerf_summed - HumanPerf)^2), n = first(Nsubj)), sum(s * n) / sum(n))
    stamp(sprintf("%-18s rule %-7s group SSE: summed %.3f, per learner %.3f  (%.0f s per evaluation)",
                  m, rule_of(m), w_sum, out$sse, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  quit(save = "no")
}

## ---- fits (resumable) ----------------------------------------------------------------------
prog_file <- file.path(DIR, "perlearner_fits.Rdata")
prog <- list()
if (file.exists(prog_file)) load(prog_file)  # prog
save_prog <- function() save(prog, file = prog_file)

for (m in models) {
  spec <- specs_v04[[m]]
  if (is.null(prog[[m]])) prog[[m]] <- list(group = NULL, folds = list())
  if (is.null(prog[[m]]$group)) {
    stamp("group  ", m, " (", rule_of(m), ", ", N_WORKERS, " workers)")
    t0 <- Sys.time()
    f <- fit_one(m, data_all, unname(v05g$group_fits[[m]]$optim$bestmem), 2026, paste(m, "group"))
    set.seed(2026)
    out <- make_scorer(rule_of(m))$run(spec$constructor(f$optim$bestmem), data_all, N_SIM)
    prog[[m]]$group <- list(fit = f, sse = out$sse, df = perf_df(m, out))
    save_prog()
    stamp(sprintf("  done in %.0f min: bestval %.4f, re-simulated %.4f at %s",
                  as.numeric(difftime(Sys.time(), t0, units = "mins")), f$optim$bestval, out$sse,
                  paste(signif(f$optim$bestmem, 3), collapse = ", ")))
  }
  for (i in seq_along(folds)) {
    if (length(prog[[m]]$folds) >= i && !is.null(prog[[m]]$folds[[i]])) next
    stamp("cv     ", m, "  fold ", i, "/5")
    t0 <- Sys.time()
    split <- get_train_test_split(folds[[i]], data_all)
    f <- fit_one(m, split$train, unname(v05c$cv_fits[[m]]$folds[[i]]$par), 2026 + i, paste(m, "fold", i))
    set.seed(2026 + i)
    out <- make_scorer(rule_of(m))$run(spec$constructor(f$optim$bestmem), split$test, N_SIM)
    prog[[m]]$folds[[i]] <- list(par = f$optim$bestmem, train_sse = f$optim$bestval, test_sse = out$sse,
                                 testdf = perf_df(m, out), test_conditions = labels[folds[[i]]])
    save_prog()
    stamp(sprintf("  done in %.0f min: train %.4f, test %.4f",
                  as.numeric(difftime(Sys.time(), t0, units = "mins")), f$optim$bestval, out$sse))
  }
  # pooled out-of-fold SSE, as in Table 1
  td <- list_rbind(map(prog[[m]]$folds, "testdf"))
  prog[[m]]$cv_sse <- td |> group_by(condnum) |> summarise(s = sum((ModelPerf - HumanPerf)^2), n = first(Nsubj)) |>
    summarise(v = sum(s * n) / sum(n)) |> pull(v)
  save_prog()
  stamp(sprintf("%s complete: group %.4f, CV %.4f", m, prog[[m]]$group$sse, prog[[m]]$cv_sse))
}
stamp("per-learner refit done: ", paste(models, collapse = ", "))
