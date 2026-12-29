# Held-out data and summary for the generalization test, shared by
# fits/v05/generalize.R (summed scoring) and
# fits/v06/perlearner/generalize_perlearner.R (per-learner scoring). Split out
# of generalize.R 2026-12-29, unchanged. See generalize.R for the data sets.
#
# Defines: item_sets, mean_sets, medina, MEDINA_BLOCK, summarise_generalization()
# Needs: XSLmodels, purrr, dplyr, here

# ---- held-out data ----------------------------------------------------------
item_sets <- list(
  benitez2020 = benitez2020,
  kachergis_initial_accuracy = kachergis_initial_accuracy
)
mean_sets <- list(suanda2014 = suanda2014, koehne2013 = koehne2013)

# Smith & Yu (2008): 6 pairs, 2 pairs per trial, 30 trials; each word tested
# twice in 2AFC against two different foils; infants learned ~4 of 6 words.
sy_ord <- as.matrix(read.table(here("other_exps/SmithYu2008-2x2-6w.txt"), header = FALSE, sep = "\t"))
sy_trials <- lapply(seq_len(nrow(sy_ord)), \(i) as.integer(sy_ord[i, ]))
mean_sets$smith_yu2008 <- list(`Smith & Yu 2008` = xslData(
  train = list(words = sy_trials, objects = sy_trials),
  test = list(words = as.list(c(1:6, 1:6)),
              objects = list(c(1, 2), c(2, 3), c(3, 4), c(4, 5), c(5, 6), c(6, 3),
                             c(1, 3), c(2, 4), c(3, 5), c(4, 6), c(5, 1), c(6, 2))),
  accuracy = rep(2 / 3, 12), n_subj = 28, label = "SmithYu2008", condition = "Smith & Yu 2008"))

# Vlach & DeBrock (2017, Exp. 1): every word against every other learned object
# as the 2AFC foil (132 trials); its mean is the model's expected accuracy under
# random foil assignment. Human: the reported mean, .5583 (sd .1975), n = 47.
vd <- vlach_debrock2017
vd_words <- sort(unique(unlist(vd$train$words)))
stopifnot(identical(as.numeric(vd_words), as.numeric(sort(unique(unlist(vd$train$objects))))))
vd_pairs <- expand.grid(foil = vd_words, word = vd_words) |> subset(foil != word)
mean_sets$vlach_debrock2017 <- list(`Vlach & DeBrock 2017` = xslData(
  train = vd$train,
  test = list(words = as.list(vd_pairs$word), objects = map2(vd_pairs$word, vd_pairs$foil, c)),
  accuracy = rep(.5583, nrow(vd_pairs)), n_subj = vd$n_subj,
  label = "VlachDeBrock2017", condition = "Vlach & DeBrock 2017"))

# Medina et al. (2011): 12 words, 60 trials, one word per trial with 2 (high
# informative) or 5 (low informative) referents; conditions differ in where the
# block of HI trials falls. Human accuracy per 12-trial block (their Fig. 2).
e <- new.env(); load(here("other_exps/Medina2013orders.RData"), envir = e)
medina <- map(e$Medina, function(cond) {
  w <- as.integer(cond$train$words[, 1])
  o <- lapply(seq_len(nrow(cond$train$objs)), \(i) { x <- cond$train$objs[i, ]; as.integer(x[!is.na(x)]) })
  list(words = w, objects = o, human = cond$HumBlockAcc)
})
MEDINA_BLOCK <- 12

# ---- summary over every model -------------------------------------------------
# gen_items: one row per model x scored item; gfd, group_fits, cv_fits: the fits
# whose in-sample and CV error go in the summary
summarise_generalization <- function(gen_items, gfd, group_fits, cv_fits) {
  gen_items <- gen_items |>
    mutate(group = case_when(set == "benitez2020" & grepl("kids$", condition) ~ "benitez2020 children",
                             set == "benitez2020" ~ "benitez2020 adults",
                             TRUE ~ set))

  gen_cond <- gen_items |>
    group_by(model, set, group, condition, level, n_subj) |>
    summarise(model_mean = mean(model_perf), human_mean = mean(human),
              item_mse = mean((model_perf - human)^2), .groups = "drop") |>
    mutate(mean_error = model_mean - human_mean)

  item_fit <- gen_items |> filter(level == "item") |>
    group_by(model, group) |>
    summarise(mse = mean((model_perf - human)^2),
              r = if (sd(model_perf) > 0) cor(model_perf, human) else NA_real_, .groups = "drop") |>
    tidyr::pivot_wider(names_from = group, values_from = c(mse, r), names_glue = "{group}_{.value}")
  mean_fit <- gen_cond |> filter(level == "mean") |>
    group_by(model, set) |>
    summarise(mae = mean(abs(mean_error)), .groups = "drop") |>
    tidyr::pivot_wider(names_from = set, values_from = mae, names_glue = "{set}_mean_abs_error")
  medina_fit <- gen_items |> filter(set == "medina2011") |>
    group_by(model) |>
    summarise(medina2011_rmse = sqrt(mean((model_perf - human)^2)),
              medina2011_r = if (sd(model_perf) > 0) cor(model_perf, human) else NA_real_, .groups = "drop")

  in_sample <- gfd |> group_by(model = Model) |>
    summarise(in_sample_mse = mean((ModelPerf - HumanPerf)^2, na.rm = TRUE),
              in_sample_r = cor(ModelPerf, HumanPerf, use = "complete.obs"), .groups = "drop") |>
    mutate(in_sample_sse = map_dbl(model, \(m) group_fits[[m]]$optim$bestval))
  cv <- imap(Filter(\(x) !is.null(x$testdf), cv_fits), \(x, m) {
    d <- x$testdf; tibble(model = m, cv_mse = mean((d$ModelPerf - d$HumanPerf)^2, na.rm = TRUE),
                          cv_r = cor(d$ModelPerf, d$HumanPerf, use = "complete.obs"))
  }) |> list_rbind()

  gen_summary <- in_sample |> left_join(cv, by = "model") |>
    inner_join(item_fit, by = "model") |> left_join(mean_fit, by = "model") |> left_join(medina_fit, by = "model") |>
    mutate(n_params = map_int(model, \(m) length(group_fits[[m]]$optim$bestmem)), .after = model) |>
    arrange(`benitez2020 children_mse`)
  list(gen_items = gen_items, gen_cond = gen_cond, gen_summary = gen_summary)
}
