# Three robustness checks on the v05 model ranking (Table 1 of
# paper/journal-paper.Rmd). Reads the v05 fits through paper/load_fits.R and
# the reruns at the stored parameters from rerun_preds.R (preds/*.rds).
# Nothing is refit. Writes tables.md (the tables in RESULTS.md) and
# robustness.rds.
#
#   Rscript fits/v06/robustness/analyse.R
#
# Metric throughout, as in Table 1: each condition's SSE summed over its items,
# averaged over conditions weighted by n_subj; CV SSE scores each condition
# once, out of fold. The baseline has no parameters, so its "CV" predictions
# are its group predictions.

suppressPackageStartupMessages({library(here); library(dplyr); library(purrr); library(tidyr)})
source(here("paper/load_fits.R"))   # gfd, cvg, cv_group_fits
DIR <- here("fits/v06/robustness")

abbr <- c(kachergis = "FU", kachergis_sampling = "FUs", fazly = "PA", novelty = "Nov",
          uncertainty = "Unc", strength = "Str", Bayesian_decay = "BD", `rescorla-wagner` = "R-W",
          trueswell2012 = "PbV", `guess-and-test` = "GnT", pursuit = "Pur", uncfam_attention = "FU-A",
          uncfam_predictive = "FU-P", uncfam_gamma = "FU-G", uncfam_elimination = "FU-E",
          kalman_filter = "KF", tilles = "TF", softmax_rl = "RL", minerva2 = "M2", baseline = "Base",
          `rescorla-wagner_softmax` = "R-W-S", `rescorla-wagner_discriminative` = "R-W-D",
          kalman_filter_full = "KF-F", baseline_softmax = "Base-S")
STOCH <- c("kachergis_sampling", "trueswell2012", "guess-and-test", "pursuit", "softmax_rl", "minerva2")
HT    <- c("trueswell2012", "guess-and-test")

# out-of-fold predictions for every model, baseline from its group fit
oof <- bind_rows(cvg, filter(gfd, Model == "baseline")) |>
  filter(!is.na(HumanPerf)) |>
  mutate(filt = grepl("^filt[0-9]+E_[0-9]+L$", condnum))
stopifnot(n_distinct(oof$Model) == 24, sum(oof$filt) / 24 == 288,
          n_distinct(oof$condnum[oof$filt]) == 12)

# per-condition SSE -> weighted (n_subj) or equal-weight mean over conditions
cond_sse <- \(df, pred = "ModelPerf") df |> group_by(Model, condnum) |>
  summarise(sse = sum((.data[[pred]] - HumanPerf)^2), n = first(Nsubj), .groups = "drop")
wsse <- \(df, pred = "ModelPerf", weighted = TRUE) cond_sse(df, pred) |> group_by(Model) |>
  summarise(v = if (weighted) sum(sse * n) / sum(n) else mean(sse), .groups = "drop") |>
  (\(d) setNames(d$v, d$Model))()

f3   <- \(x) sub("^(-?)0\\.", "\\1.", sprintf("%.3f", x))
rk   <- \(x) rank(x, ties.method = "min")
rho  <- \(a, b) cor(a, b, method = "spearman")
top5 <- \(x) paste(abbr[names(sort(x))[1:5]], collapse = ", ")
md_table <- function(df) {
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(ifelse(map_lgl(df, is.numeric), "---:", ":---"), collapse = "|"), "|"),
    apply(df, 1, \(r) paste0("| ", paste(trimws(r), collapse = " | "), " |")))
}
out <- character()
emit <- \(...) out <<- c(out, ...)

## ---------------------------------------------------------------------------
## Check 1: drop the 12 filtering conditions; equal condition weights
## ---------------------------------------------------------------------------
full <- wsse(oof)
mods <- names(sort(full))
c1 <- tibble(Model = mods,
             full = full[mods],
             nofilt = wsse(filter(oof, !filt))[mods],
             filt_only = wsse(filter(oof, filt))[mods],
             equal = wsse(oof, weighted = FALSE)[mods],
             equal_nofilt = wsse(filter(oof, !filt), weighted = FALSE)[mods])
share_filt <- oof |> filter(Model == mods[1]) |> distinct(condnum, Nsubj, filt) |>
  summarise(w = sum(Nsubj[filt]) / sum(Nsubj), c = mean(filt))
# how much of the spread between models comes from the filtering conditions:
# each condition's contribution to the weighted SSE, its variance across models
contrib <- cond_sse(oof) |> group_by(Model) |> mutate(c = sse * n / sum(n)) |> ungroup() |>
  mutate(filt = grepl("^filt", condnum))
spread <- contrib |> group_by(Model, filt) |> summarise(c = sum(c), .groups = "drop") |>
  pivot_wider(names_from = filt, values_from = c) |>
  summarise(sd_filt = sd(`TRUE`), sd_other = sd(`FALSE`), sd_total = sd(`TRUE` + `FALSE`))

tab1 <- c1 |> transmute(
  Model = abbr[Model],
  `CV SSE (Table 1)` = f3(full), rank = rk(full),
  `no filt*` = f3(nofilt), `rank ` = rk(nofilt),
  `filt* only` = f3(filt_only), `rank  ` = rk(filt_only),
  `equal wt` = f3(equal), `rank   ` = rk(equal),
  `equal wt, no filt*` = f3(equal_nofilt), `rank    ` = rk(equal_nofilt))
summ1 <- tibble(
  Ranking = c("Table 1 (n_subj-weighted, 47 conditions)", "no filt* (35 conditions)",
              "filt* only (12 conditions)", "equal condition weights", "equal weights, no filt*"),
  `Spearman rho vs Table 1` = c(1, rho(c1$full, c1$nofilt), rho(c1$full, c1$filt_only),
                                rho(c1$full, c1$equal), rho(c1$full, c1$equal_nofilt)) |> sprintf(fmt = "%.3f"),
  `top 5` = c(top5(full), top5(setNames(c1$nofilt, mods)), top5(setNames(c1$filt_only, mods)),
              top5(setNames(c1$equal, mods)), top5(setNames(c1$equal_nofilt, mods))),
  `HT ranks (PbV, GnT)` = map_chr(list(c1$full, c1$nofilt, c1$filt_only, c1$equal, c1$equal_nofilt),
                                  \(v) paste(rk(v)[match(c("trueswell2012", "guess-and-test"), mods)], collapse = ", ")))
emit("## Check 1 tables", "",
     sprintf("filt* conditions: %d of 47 conditions, %.0f%% of participants (n_subj weight), 288 of 924 items.",
             12L, 100 * share_filt$w),
     sprintf("SD across the 24 models of each block's contribution to the weighted CV SSE: filt* %.3f, other %.3f, total %.3f.",
             spread$sd_filt, spread$sd_other, spread$sd_total), "",
     md_table(summ1), "", md_table(tab1), "")

## ---------------------------------------------------------------------------
## Check 2: one lapse rate per model, prediction (1 - eps) p + eps / k
## ---------------------------------------------------------------------------
preds <- list.files(file.path(DIR, "preds"), full.names = TRUE) |> map(readRDS) |> list_rbind() |>
  filter(!is.na(HumanPerf))
stopifnot(setequal(unique(preds$Model), mods))
kk <- preds |> filter(Model == "baseline") |> select(condnum, item, k)
oof <- oof |> group_by(Model, condnum) |> mutate(item = row_number()) |> ungroup() |>
  left_join(kk, by = c("condnum", "item"))
stopifnot(!anyNA(oof$k))

# least-squares eps under the n_subj weighting, clamped to [0, 1]: with
# residual r = h - p and direction d = 1/k - p, eps = sum w r d / sum w d^2
# (w = condition n_subj; the normalising sum n is a constant)
fit_eps <- \(df) with(df, min(max(sum(Nsubj * (HumanPerf - ModelPerf) * (1 / k - ModelPerf)) /
                                   sum(Nsubj * (1 / k - ModelPerf)^2), 0), 1))
lapse <- \(df, eps) mutate(df, ModelPerf = (1 - eps) * ModelPerf + eps / k)

# (a) eps fit to the scored out-of-fold predictions themselves (optimistic)
eps_a <- map_dbl(set_names(mods), \(m) fit_eps(filter(oof, Model == m)))
oof_a <- map(mods, \(m) lapse(filter(oof, Model == m), eps_a[[m]])) |> list_rbind()
# (b) eps fit within each CV training fold, on the fold's training conditions
# at the fold's parameters, then applied to its held-out conditions
fold_of <- map(seq_along(cv_group_fits[[1]]$folds), \(i)
  tibble(condnum = cv_group_fits[[1]]$folds[[i]]$test_conditions, fold = paste0("fold", i))) |> list_rbind()
eps_b <- map(mods, \(m) map_dbl(set_names(paste0("fold", 1:5)), \(f) {
  tr_run <- if (m == "baseline") "group" else f
  fit_eps(filter(preds, Model == m, run == tr_run, fold != f))
})) |> set_names(mods)
oof_b <- oof |> left_join(fold_of, by = "condnum") |>
  mutate(eps = map2_dbl(Model, fold, \(m, f) eps_b[[m]][[f]]),
         ModelPerf = (1 - eps) * ModelPerf + eps / k)
cv_a <- wsse(oof_a); cv_b <- wsse(oof_b)
tab2 <- tibble(Model = mods) |> transmute(
  Model = abbr[Model],
  `CV SSE` = f3(full[mods]), rank = rk(full[mods]),
  `eps (a)` = sprintf("%.3f", eps_a[mods]), `CV SSE (a)` = f3(cv_a[mods]), `rank (a)` = rk(cv_a[mods]),
  `eps (b), folds` = map_chr(mods, \(m) sprintf("%.3f-%.3f", min(eps_b[[m]]), max(eps_b[[m]]))),
  `CV SSE (b)` = f3(cv_b[mods]), `rank (b)` = rk(cv_b[mods]),
  `change (b)` = f3(cv_b[mods] - full[mods]))
summ2 <- tibble(
  Ranking = c("Table 1", "(a) eps fit on scored out-of-fold predictions", "(b) eps fit within each training fold"),
  `Spearman rho vs Table 1` = sprintf("%.3f", c(1, rho(full[mods], cv_a[mods]), rho(full[mods], cv_b[mods]))),
  `top 5` = c(top5(full), top5(cv_a), top5(cv_b)),
  `HT ranks (PbV, GnT)` = map_chr(list(full, cv_a, cv_b), \(v) paste(rk(v[mods])[match(HT, mods)], collapse = ", ")))
emit("## Check 2 tables", "", md_table(summ2), "", md_table(tab2), "")

## ---------------------------------------------------------------------------
## Check 3: stochastic models scored per learner
## ---------------------------------------------------------------------------
st <- filter(preds, Model %in% STOCH)
grp_gfd <- wsse(filter(gfd, Model %in% STOCH, !is.na(HumanPerf)))
grp_sum <- wsse(filter(st, run == "group"))
grp_pl  <- wsse(filter(st, run == "group"), "ModelPerf_pl")
cv_sum  <- wsse(filter(st, held_out))
cv_pl   <- wsse(filter(st, held_out), "ModelPerf_pl")
# substitute the per-learner CV SSE into Table 1: shift each stochastic model's
# Table 1 CV SSE by its paired (same simulated learners) per-learner change
cv_sub <- full; cv_sub[STOCH] <- full[STOCH] + (cv_pl[STOCH] - cv_sum[STOCH])
# per-learner scoring plus a lapse fit within each training fold (checks 2b + 3)
st_pl <- mutate(st, ModelPerf = ModelPerf_pl)
eps_pl <- map(set_names(STOCH), \(m) map_dbl(set_names(paste0("fold", 1:5)), \(f)
  fit_eps(filter(st_pl, Model == m, run == f, fold != f))))
cv_pl_lapse <- st_pl |> filter(held_out) |>
  mutate(eps = map2_dbl(Model, fold, \(m, f) eps_pl[[m]][[f]]),
         ModelPerf = (1 - eps) * ModelPerf + eps / k) |> wsse()
# every model with a within-fold lapse (check 2b), stochastic models also
# scored per learner (shifted by the paired change, as cv_sub)
cv_sub2 <- cv_b; cv_sub2[STOCH] <- full[STOCH] + (cv_pl_lapse[STOCH] - cv_sum[STOCH])
mean_pred <- st |> filter(run == "group") |> group_by(Model) |>
  summarise(sum = mean(ModelPerf), pl = mean(ModelPerf_pl), r = cor(ModelPerf, ModelPerf_pl))
tab3 <- tibble(Model = STOCH) |> left_join(mean_pred, by = "Model") |> transmute(
  ` ` = abbr[Model],
  `group SSE (gfd)` = f3(grp_gfd[Model]),
  `group SSE, summed (rerun)` = f3(grp_sum[Model]), `group SSE, per learner` = f3(grp_pl[Model]),
  `change` = f3(grp_pl[Model] - grp_sum[Model]),
  `mean pred summed / per learner` = paste(sprintf("%.3f", sum), "/", sprintf("%.3f", pl)),
  `r(summed, per learner)` = sprintf("%.3f", r),
  `CV SSE (Table 1)` = f3(full[Model]),
  `CV SSE, summed (rerun)` = f3(cv_sum[Model]), `CV SSE, per learner` = f3(cv_pl[Model]),
  `Table 1 rank` = rk(full[mods])[match(Model, mods)],
  `rank, per learner` = rk(cv_sub[mods])[match(Model, mods)],
  `eps (b), per learner` = map_chr(Model, \(m) sprintf("%.3f-%.3f", min(eps_pl[[m]]), max(eps_pl[[m]]))),
  `CV SSE, per learner + lapse (b)` = f3(cv_pl_lapse[Model]),
  `rank, all lapse (b) + per learner` = rk(cv_sub2[mods])[match(Model, mods)]) |>
  rename(Model = ` `)
summ3 <- tibble(
  Ranking = c("Table 1", "stochastic models per learner", "all models lapse (b); stochastic per learner"),
  `Spearman rho vs Table 1` = sprintf("%.3f", c(1, rho(full[mods], cv_sub[mods]), rho(full[mods], cv_sub2[mods]))),
  `top 5` = c(top5(full), top5(cv_sub), top5(cv_sub2)),
  `HT ranks (PbV, GnT)` = map_chr(list(full, cv_sub, cv_sub2), \(v) paste(rk(v[mods])[match(HT, mods)], collapse = ", ")),
  `bottom 5 (worst last)` = map_chr(list(full, cv_sub, cv_sub2), \(v) paste(abbr[names(sort(v))[20:24]], collapse = ", ")))
emit("## Check 3 tables", "",
     "Rankings substitute each stochastic model's Table 1 CV SSE shifted by its paired change (same simulated learners), so simulation noise between the rerun and the v05 run does not enter.", "",
     md_table(summ3), "", md_table(tab3), "")

writeLines(out, file.path(DIR, "tables.md"))
saveRDS(list(check1 = c1, check1_summary = summ1, eps_a = eps_a, eps_b = eps_b, check2 = tab2,
             check2_summary = summ2, check3 = tab3, check3_summary = summ3, eps_pl = eps_pl, cv_per_learner_lapse = cv_sub2, cv_lapse_a = cv_a, cv_lapse_b = cv_b,
             cv_per_learner = cv_sub, spread = spread, share_filt = share_filt),
        file.path(DIR, "robustness.rds"))
cat(out, sep = "\n")
