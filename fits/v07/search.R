# Fitting functions shared by v07's refit.R and pilot_search.R.
#
# Objective: xsl_run()'s n_subj-weighted SSE. The six stochastic models are
# scored per learner (xslControl(scoring = "per_learner"); decision D7).
#
# Search: DEoptim. For stochastic models the objective can use a FIXED random
# seed, so that a parameter vector always gets the same score. Scoring each
# evaluation with fresh simulations (as v05 and v06 did) rewards lucky draws:
# the reported optimum is too low, and the search keeps a lucky point even if
# a better one comes along. To avoid choosing parameters that only suit the
# fixed seed, the best few distinct members of the final population are
# re-scored with new, larger simulations (rescore()) and the best of those is
# kept.

suppressMessages({ library(XSLmodels); library(purrr); library(dplyr); library(here) })
V07 <- here("fits/v07")
if (!startsWith(find.package("XSLmodels"), file.path(V07, "Rlib"))) {
  stop("run with R_LIBS=$(pwd)/fits/v07/Rlib (found ", find.package("XSLmodels"), ")")
}
source(here("fits/v05/specs.R"))  # specs_v04, GROUP_ONLY, RUN_ORDER (unchanged since v05)
source(file.path(V07, "folds.R")) # EXPERIMENTS, make_folds()

stamp <- function(...) message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  ", ...)

start_workers <- function(n) {
  cl <- parallel::makePSOCKcluster(n)
  # every worker must use the same private library as this session
  lib <- unlist(parallel::clusterEvalQ(cl, { suppressMessages(library(XSLmodels)); find.package("XSLmodels") }))
  stopifnot(all(lib == find.package("XSLmodels")))
  cl
}

# Score one parameter vector. Runs on the workers, so it takes everything it
# needs as arguments. Errors are logged and scored Inf. seed = NULL: fresh
# simulations every time.
score_par <- function(p, model, data, stochastic, n_sim, seed, err_file, label) {
  if (!is.null(seed)) set.seed(seed)
  ctrl <- if (stochastic) XSLmodels::xslControl(n_sim = n_sim, scoring = "per_learner") else XSLmodels::xslControl()
  v <- tryCatch(XSLmodels::xsl_run(XSLmodels::update_params(model, p), data, control = ctrl)$sse,
                error = function(e) {
                  cat(format(Sys.time(), "%F %T"), " [", label, "] p = ", paste(signif(p, 4), collapse = ","),
                      " :: ", conditionMessage(e), "\n", sep = "", file = err_file, append = TRUE)
                  NA_real_
                })
  if (is.na(v)) Inf else v
}
# keep the worker from receiving this session's globals with the function
environment(score_par) <- baseenv()

# One DEoptim run. `fixed_seed`: NULL for fresh simulations at every evaluation.
search_once <- function(spec, data, seed, cl, label, err_file, NP, itermax, n_sim = 200,
                        fixed_seed = NULL, steptol = itermax, keep_pops = FALSE) {
  parallel::clusterSetRNGStream(cl, seed)  # workers' simulations, when not fixed
  set.seed(seed)                           # DEoptim's own draws
  fit <- DEoptim::DEoptim(
    score_par, lower = unname(spec$lower), upper = unname(spec$upper),
    control = DEoptim::DEoptim.control(
      NP = NP, itermax = itermax, reltol = .001, steptol = steptol, trace = FALSE, cluster = cl,
      storepopfrom = if (keep_pops) 1 else itermax + 1),
    model = spec$constructor(spec$lower), data = data, stochastic = spec$stochastic,
    n_sim = n_sim, seed = fixed_seed, err_file = err_file, label = label)
  if (!is.finite(fit$optim$bestval)) stop("[", label, "] every evaluation failed; see ", err_file)
  fit
}

# Mean score of each row of `pars` over `blocks` independent simulations of
# n_sim learners, with its standard error. The same seeds are used for every
# row, so rows can be compared.
rescore <- function(pars, spec, data, cl, err_file, label, blocks = 10, n_sim = 200, seed = 90000) {
  if (!spec$stochastic) blocks <- 1
  jobs <- expand.grid(b = seq_len(blocks), i = seq_len(nrow(pars)))
  v <- parallel::clusterApplyLB(cl, map2(jobs$i, jobs$b, \(i, b) list(p = unname(pars[i, ]), seed = seed + b)),
    fun = function(j, score_par, ...) score_par(p = j$p, seed = j$seed, ...),
    score_par = score_par, model = spec$constructor(spec$lower), data = data, stochastic = spec$stochastic,
    n_sim = n_sim, err_file = err_file, label = label) |> unlist()
  m <- matrix(v, nrow = blocks)
  tibble(sse = colMeans(m), se = if (blocks > 1) apply(m, 2, sd) / sqrt(blocks) else 0)
}

# The k best distinct members of a run's final population
top_members <- function(fit, k) {
  pop <- unname(fit$member$pop)
  # DEoptim doesn't return the members' values, so take those nearest the optimum
  best <- unname(fit$optim$bestmem)
  scale <- pmax(apply(pop, 2, sd), 1e-12)
  d <- sqrt(colSums(((t(pop) - best) / scale)^2))
  unique(rbind(best, pop[order(d), , drop = FALSE]))[seq_len(min(k, nrow(unique(rbind(best, pop))))), , drop = FALSE]
}
