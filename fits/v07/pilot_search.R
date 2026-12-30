# Pilot for the v07 refit: which search settings to use for the stochastic
# models (REVISION_PLAN R4.8 item 45). Fits GnT and PbV to all 47 conditions
# with each setting, for the same number of evaluations (about 3,000 per run):
#   old      NP 100, 30 iterations, fresh simulations at every evaluation
#            (v05's and v06's setting)
#   fixed_a  NP 40, 75 iterations, one fixed simulation seed
#   fixed_b  the same with other seeds (does a second search find better?)
# Every run's best-so-far parameters at several points are then re-scored on
# the same independent simulations (10 x 200 learners), so settings and run
# lengths can be compared fairly. Saved after every run; rerun to resume.
#
# Usage (from xsl-bakeoff/):
#   R_LIBS=$(pwd)/fits/v07/Rlib N_WORKERS=10 Rscript fits/v07/pilot_search.R
#   SMOKE=1 ...  tiny version, written to fits/v07/smoke/
source(here::here("fits/v07/search.R"))
SMOKE <- identical(Sys.getenv("SMOKE"), "1")
OUT <- if (SMOKE) file.path(V07, "smoke/pilot") else file.path(V07, "pilot")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
ERR <- file.path(OUT, "objective_errors.log")
MODELS <- c("guess-and-test", "trueswell2012")
SETTINGS <- list(
  old     = list(NP = 100, itermax = 30, seed = 2026, fixed = NULL),
  fixed_a = list(NP = 40,  itermax = 75, seed = 2026, fixed = 7001),
  fixed_b = list(NP = 40,  itermax = 75, seed = 3026, fixed = 8001))
if (SMOKE) SETTINGS <- map(SETTINGS, \(s) { s$NP <- 10; s$itermax <- 2; s })
data_all <- if (SMOKE) xsl_datasets[c(1, 8)] else xsl_datasets
N_SIM <- if (SMOKE) 5 else 200

cl <- start_workers(as.integer(Sys.getenv("N_WORKERS", "10")))
for (s in names(SETTINGS)) for (m in MODELS) {
  f <- file.path(OUT, paste0(m, "__", s, ".rds")); if (file.exists(f)) next
  spec <- specs_v04[[m]]; set <- SETTINGS[[s]]; label <- paste(m, s)
  stamp(label, ": search")
  t0 <- Sys.time()
  fit <- search_once(spec, data_all, set$seed, cl, label, ERR, NP = set$NP, itermax = set$itermax,
                     n_sim = N_SIM, fixed_seed = set$fixed, keep_pops = TRUE)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  # best parameters after each checkpoint (iterations)
  it <- unique(pmax(1, pmin(round(set$itermax * c(.2, .4, .6, .8, 1)), nrow(fit$member$bestmemit))))
  pars <- rbind(unname(fit$member$bestmemit[it, , drop = FALSE]), unname(top_members(fit, 6)))
  sc <- rescore(pars, spec, data_all, cl, ERR, label, blocks = if (SMOKE) 2 else 10, n_sim = N_SIM)
  tab <- tibble(model = m, setting = s, what = c(paste0("iter", it), paste0("top", seq_len(nrow(pars) - length(it)))),
                evaluations = c(it, rep(max(it), nrow(pars) - length(it))) * set$NP,
                claimed = c(fit$member$bestvalit[it], rep(NA, nrow(pars) - length(it))),
                rescored = sc$sse, se = sc$se, par = map_chr(seq_len(nrow(pars)), \(i) paste(signif(pars[i, ], 3), collapse = ", ")))
  saveRDS(list(fit = fit, table = tab, minutes = mins, setting = set), f)
  stamp(sprintf("%s: %.0f min, claimed %.4f, re-scored %.4f (se %.4f) at %s", label, mins, fit$optim$bestval,
                tab$rescored[length(it)], tab$se[length(it)], tab$par[length(it)]))
}
parallel::stopCluster(cl)
res <- map(list.files(OUT, "__.*\\.rds$", full.names = TRUE), readRDS)
tab <- list_rbind(map(res, "table")); saveRDS(tab, file.path(OUT, "pilot_summary.rds"))
print(as.data.frame(tab), digits = 4, row.names = FALSE)
stamp("pilot done")
