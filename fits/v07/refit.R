# v07: the full refit (REVISION_PLAN R4.8). Every model, one XSLmodels commit
# (XSLMODELS_COMMIT), the 47 corrected xsl_datasets conditions, a group fit
# and leave-one-experiment-out cross-validation (folds.R), with the search in
# search.R. Specs and bounds are v05's (fits/v05/specs.R). No fit is started
# from earlier estimates, since those were fit to the held-out conditions.
#
# Each fit is saved as soon as it is done, to fits/<model>/<group or fold>.rds,
# and skipped if it exists, so the run can be stopped and restarted.
#
# Usage (from xsl-bakeoff/), with R_LIBS=$(pwd)/fits/v07/Rlib:
#   N_WORKERS=10 Rscript fits/v07/refit.R [model ...]   fit (default: every model)
#   Rscript fits/v07/refit.R --assemble                 write group_fits.Rdata and cv_fits.Rdata
#   SMOKE=1 ...                                         tiny version, in fits/v07/smoke/
source(here::here("fits/v07/search.R"))
SMOKE <- identical(Sys.getenv("SMOKE"), "1")
OUT <- if (SMOKE) file.path(V07, "smoke") else V07
FITS <- file.path(OUT, "fits"); dir.create(FITS, showWarnings = FALSE, recursive = TRUE)
ERR <- file.path(OUT, "objective_errors.log")
args <- commandArgs(trailingOnly = TRUE)

# ---- search settings ---------------------------------------------------------
# Deterministic: v05's, best of 3 searches (one search left FU-P and TF in poor
# basins). Stochastic: from the pilot (README.md). Error stopped improving by
# about 1,200 evaluations for the 2-parameter models, so NP is 20 per parameter
# for 30 iterations, twice from different starts in case one ends in a poor
# basin (the 3-parameter models weren't piloted); then each search's 6
# finalists are re-scored. refit.R won't fit a stochastic model until
# STOCHASTIC_SETTLED is TRUE.
STOCHASTIC_SETTLED <- TRUE  # pilot read 2026-12-30
SEARCH <- list(
  deterministic = list(NP = 100, itermax = 100, steptol = 100, restarts = 3, finalists = 1),
  stochastic    = list(NP_per_par = 20, itermax = 30, steptol = 30, restarts = 2, finalists = 6))
N_SIM <- 200; BLOCKS <- 10  # predictions average BLOCKS x N_SIM simulated learners
if (SMOKE) {
  SEARCH <- map(SEARCH, \(s) { s$NP_per_par <- NULL; s$NP <- 10; s$itermax <- 2; s$steptol <- 2; s$restarts <- 2; s$finalists <- 2; s })
  N_SIM <- 5; BLOCKS <- 2
}

data_all <- xsl_datasets; labels <- map_chr(data_all, "label")
folds <- make_folds(data_all)
commit <- trimws(readLines(file.path(V07, "XSLMODELS_COMMIT")))

# Item predictions on `data` at `par`. Stochastic: averaged over BLOCKS runs.
predict_items <- function(m, par, data, seed) {
  spec <- specs_v04[[m]]; mod <- spec$constructor(unname(par))
  one <- function(b) {
    set.seed(seed + b)
    ctrl <- if (spec$stochastic) xslControl(n_sim = N_SIM, scoring = "per_learner") else xslControl()
    xsl_run(mod, data, control = ctrl)$fits
  }
  runs <- map(seq_len(if (spec$stochastic) BLOCKS else 1), one)
  imap(runs[[1]], \(f, k) tibble(
    Model = m, condnum = f$data$label, Condition = f$data$condition,
    ModelPerf = rowMeans(do.call(cbind, map(runs, \(r) as.vector(r[[k]]$perf)))),
    HumanPerf = f$data$accuracy, Nsubj = f$data$n_subj)) |> list_rbind()
}
weighted_sse <- function(df) df |> group_by(condnum) |>
  summarise(s = sum((ModelPerf - HumanPerf)^2), n = first(Nsubj)) |> summarise(v = sum(s * n) / sum(n)) |> pull(v)

fit_job <- function(m, job, cl) {
  file <- file.path(FITS, m, paste0(job, ".rds"))
  if (file.exists(file)) return(invisible(NULL))
  dir.create(dirname(file), showWarnings = FALSE)
  spec <- specs_v04[[m]]; set <- SEARCH[[if (spec$stochastic) "stochastic" else "deterministic"]]
  if (is.null(set$NP)) set$NP <- set$NP_per_par * length(spec$lower)
  test_idx <- if (job == "group") integer(0) else folds[[job]]
  train <- if (length(test_idx)) data_all[-test_idx] else data_all
  seed <- 10000 + 100 * match(job, c("group", names(folds)))
  label <- paste(m, job); t0 <- Sys.time()
  stamp(label, ": started")
  if (length(spec$lower) == 0) {
    par <- numeric(0); train_sse <- xsl_run(spec$constructor(par), train)$sse; searches <- finalists <- NULL
  } else {
    searches <- map(seq_len(set$restarts), \(r) search_once(
      spec, train, seed + r, cl, label, ERR, NP = set$NP, itermax = set$itermax, steptol = set$steptol,
      n_sim = N_SIM, fixed_seed = if (spec$stochastic) seed + 50 + r))
    pars <- unique(do.call(rbind, map(searches, \(f) top_members(f, set$finalists))))
    sc <- rescore(pars, spec, train, cl, ERR, label, blocks = BLOCKS, n_sim = N_SIM)
    best <- which.min(sc$sse); par <- pars[best, ]; train_sse <- sc$sse[best]
    finalists <- list(pars = pars, scores = sc)
    searches <- map(searches, \(f) list(bestmem = unname(f$optim$bestmem), bestval = f$optim$bestval,
                                        iterations = f$optim$iter, trajectory = f$member$bestvalit))
  }
  df <- predict_items(m, par, if (length(test_idx)) data_all[test_idx] else data_all, seed + 90)
  res <- list(model = m, job = job, par = par, train_sse = train_sse, sse = weighted_sse(df), df = df,
              test_conditions = labels[test_idx], searches = searches, finalists = finalists, settings = set,
              n_sim = if (spec$stochastic) N_SIM * BLOCKS else 1, xslmodels_commit = commit,
              minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")))
  tmp <- paste0(file, ".tmp"); saveRDS(res, tmp); file.rename(tmp, file)  # never leaves half a file
  stamp(sprintf("%s: %.1f min, train %.4f, %s %.4f at %s", label, res$minutes, train_sse,
                if (job == "group") "all" else "held out", res$sse, paste(signif(par, 3), collapse = ", ")))
}

if (identical(args, "--assemble")) {
  jobs <- c("group", names(folds))
  read <- \(m, j) { f <- file.path(FITS, m, paste0(j, ".rds")); if (file.exists(f)) readRDS(f) }
  group <- compact(map(set_names(RUN_ORDER), \(m) read(m, "group")))
  group_fits <- map(group, \(g) list(optim = list(bestmem = g$par, bestval = g$train_sse), finalists = g$finalists))
  gfd <- list_rbind(map(unname(group), "df"))
  cv_fits <- compact(map(set_names(setdiff(RUN_ORDER, GROUP_ONLY)), function(m) {
    fs <- map(set_names(names(folds)), \(j) read(m, j)); if (any(map_lgl(fs, is.null))) return(NULL)
    list(folds = map(fs, \(f) list(par = f$par, train_sse = f$train_sse, test_sse = f$sse, testdf = f$df,
                                   test_conditions = f$test_conditions)),
         pars = do.call(rbind, map(fs, "par")), testdf = list_rbind(map(unname(fs), "df")))
  }))
  for (m in names(cv_fits)) stopifnot(setequal(unique(cv_fits[[m]]$testdf$condnum), labels))
  meta <- list(xslmodels_commit = commit, n_conditions = length(labels), conditions = labels,
               cv = "leave one experiment out", experiments = EXPERIMENTS, scoring = "per_learner (stochastic models)",
               search = SEARCH, n_sim = N_SIM, blocks = BLOCKS, smoke = SMOKE, updated = format(Sys.time()))
  save(group_fits, gfd, meta, file = file.path(OUT, "group_fits.Rdata"))
  save(cv_fits, folds, meta, file = file.path(OUT, "cv_fits.Rdata"))
  by_exp <- \(m) map_dbl(cv_fits[[m]]$folds, "test_sse")
  tab <- tibble(model = names(cv_fits), group = map_dbl(names(cv_fits), \(m) weighted_sse(filter(gfd, Model == m))),
                cv = map_dbl(names(cv_fits), \(m) weighted_sse(cv_fits[[m]]$testdf)),
                cv_equal_experiments = map_dbl(names(cv_fits), \(m) mean(by_exp(m)))) |> arrange(cv)
  stamp(length(group_fits), " group fits; ", length(cv_fits), " of ", length(setdiff(RUN_ORDER, GROUP_ONLY)), " models cross-validated")
  print(as.data.frame(tab), digits = 3, row.names = FALSE)
  quit(save = "no")
}

models <- if (length(args)) args else RUN_ORDER
stopifnot(all(models %in% names(specs_v04)))
if (!SMOKE && !STOCHASTIC_SETTLED && any(map_lgl(specs_v04[models], "stochastic"))) {
  stop("the stochastic models' search settings aren't settled: read the pilot, set SEARCH$stochastic, ",
       "then set STOCHASTIC_SETTLED <- TRUE")
}
cl <- start_workers(as.integer(Sys.getenv("N_WORKERS", "10")))
stamp("v07 refit: XSLmodels ", substr(commit, 1, 7), ", ", length(cl), " workers, ", length(models), " models")
jobs <- list_rbind(map(models, \(m) tibble(m = m, job = c("group", if (!m %in% GROUP_ONLY) names(folds)))))
n_done <- \() sum(file.exists(file.path(FITS, jobs$m, paste0(jobs$job, ".rds"))))
stamp(n_done(), " of ", nrow(jobs), " fits already done")
for (m in models) for (job in c("group", if (!m %in% GROUP_ONLY) names(folds))) {
  tryCatch(fit_job(m, job, cl), error = \(e) stamp("FAILED ", m, " ", job, ": ", conditionMessage(e)))
}
parallel::stopCluster(cl)
stamp("v07 refit: ", n_done(), " of ", nrow(jobs), " fits done", if (n_done() < nrow(jobs)) "; run again to retry the rest")
