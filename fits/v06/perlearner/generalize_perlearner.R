# Generalization test (Table 3) with the six stochastic models scored per
# learner (2026-12-29): the held-out data and scoring of fits/v05/generalize.R,
# at the per-learner refit's group parameters (perlearner_fits.Rdata), with
# xslControl(scoring = "per_learner") (XSLmodels PR #49). Each simulated
# learner answers alone, on tests and on every Medina trial, and the
# prediction is the mean of their choice probabilities. No refitting.
# The deterministic models are the same under either scoring, so their rows
# are taken from fits/v05/generalization/.
#
# Library: fits/v06/perlearner/Rlib, XSLmodels at the commit in
# XSLMODELS_COMMIT (git archive + R CMD INSTALL, as in
# fits/v05/install_pinned_xslmodels.sh). The refit itself used e70c10c, which
# has no `scoring` option; the six models' code gives the same results in both.
#
# Usage (from xsl-bakeoff/), with R_LIBS=$(pwd)/fits/v06/perlearner/Rlib:
#   Rscript fits/v06/perlearner/generalize_perlearner.R <model>             score one model
#   Rscript fits/v06/perlearner/generalize_perlearner.R <model> --validate  summed scoring at the
#       v05 parameters, against fits/v05/generalization/<model>.rds. Every set
#       but Medina must match exactly. Medina differs by simulation noise
#       (< .05 per block): the stored files were made by a draft of
#       fits/v05/generalize.R that also ran the model for words not yet heard,
#       which only shifts the random-number stream. With those runs added, all
#       six models reproduce the stored Medina values exactly (2026-12-29).
#   Rscript fits/v06/perlearner/generalize_perlearner.R --summary           combine all models
# Output: generalization/<model>.rds, generalization/generalization.Rdata

suppressMessages({ library(XSLmodels); library(purrr); library(dplyr); library(here) })
DIR <- here("fits/v06/perlearner")
if (!startsWith(find.package("XSLmodels"), file.path(DIR, "Rlib"))) {
  stop("run with R_LIBS=$(pwd)/fits/v06/perlearner/Rlib (found ", find.package("XSLmodels"), ")")
}
OUT_DIR <- file.path(DIR, "generalization"); dir.create(OUT_DIR, showWarnings = FALSE)
source(here("fits/v05/specs.R"))            # specs_v04
source(here("fits/v05/generalize_data.R"))  # item_sets, mean_sets, medina, MEDINA_BLOCK, summarise_generalization()
MODELS <- c("softmax_rl", "minerva2", "guess-and-test", "trueswell2012", "kachergis_sampling", "pursuit")
N_SIM <- 200
args <- commandArgs(trailingOnly = TRUE)
v05_file <- \(m) here("fits/v05/generalization", paste0(m, ".rds"))

# One learner's (or the summed) probability of choosing object `target` among
# `objs` for word `w`, from its matrix. Objects not met in training have
# strength 0. RL learners use their own softmax rule (inverse temperature
# beta); the others use Luce choice, as predict_referent() does in
# fits/v05/generalize.R, guessing if no alternative has any strength.
p_target <- function(mat, w, objs, target, beta = NULL) {
  if (is.null(beta)) return(predict_referent(mat, as.character(w), as.character(objs))[match(target, objs)])
  v <- mat[as.character(w), match(as.character(objs), colnames(mat))]; v[is.na(v)] <- 0
  z <- exp(beta * (v - max(v)))
  unname(z[match(target, objs)] / sum(z))
}

# As score_model() in fits/v05/generalize.R (same seed and order of runs)
score_model <- function(m, par, scoring) {
  mod <- specs_v04[[m]]$constructor(par)
  stopifnot(isTRUE(mod$stochastic))
  per_learner <- scoring == "per_learner"
  ctrl <- xslControl(n_sim = N_SIM, scoring = scoring)
  ctrl_medina <- xslControl(n_sim = N_SIM, keep_sims = per_learner)
  set.seed(2026)
  per_cond <- function(sets, level) imap(sets, \(set, set_name) imap(set, function(dat, cn) {
    f <- xsl_run(mod, dat, control = ctrl)$fits[[1]]
    tibble(model = m, set = set_name, condition = cn, level = level, n_subj = dat$n_subj,
           item = seq_along(dat$accuracy), model_perf = as.vector(f$perf), human = dat$accuracy)
  }) |> list_rbind()) |> list_rbind()
  items <- bind_rows(per_cond(item_sets, "item"), per_cond(mean_sets, "mean"))
  # Medina: on trial t, test word t among the objects on trial t, after
  # training on trials 1..t-1; a word not yet heard is a guess
  med <- imap(medina, function(cond, cn) {
    p <- map_dbl(seq_along(cond$words), function(t) {
      objs <- cond$objects[[t]]; past <- seq_len(t - 1)
      if (!cond$words[t] %in% cond$words[past]) return(1 / length(objs))
      dat <- xslData(train = list(words = as.list(cond$words[past]), objects = cond$objects[past]))
      f <- xsl_run(mod, dat, control = ctrl_medina)$fits[[1]]
      w <- cond$words[t]
      if (!per_learner) return(p_target(f$matrix, w, objs, w))
      beta <- if (is.null(mod$softmax_param)) NULL else mod$params[[mod$softmax_param]]
      mean(map_dbl(f$sims, \(s) p_target(s$matrix, w, objs, w, beta)))
    })
    tibble(model = m, set = "medina2011", condition = cn, level = "trajectory", n_subj = NA_real_,
           item = seq_along(cond$human),
           model_perf = as.vector(tapply(p, ceiling(seq_along(p) / MEDINA_BLOCK), mean)), human = cond$human)
  }) |> list_rbind()
  bind_rows(items, med) |> mutate(par = list(par), lib = "v06/perlearner")
}

if (identical(args, "--summary")) {
  old <- new.env(); load(here("fits/v05/generalization/generalization.Rdata"), envir = old)
  cols <- setdiff(names(old$gen_items), "group")
  new <- map(MODELS, \(m) readRDS(file.path(OUT_DIR, paste0(m, ".rds")))) |> list_rbind()
  key <- \(d) d |> select(model, set, condition, level, item, human) |> arrange(model, set, condition, item)
  stopifnot(isTRUE(all.equal(key(new), key(filter(old$gen_items, model %in% MODELS)))))  # same items, same humans
  gen_items <- bind_rows(filter(old$gen_items[cols], !model %in% MODELS), new[cols])
  source(here("paper/load_fits.R"))  # gfd, group_fits, cv_group_fits, with the per-learner refit in place
  list2env(summarise_generalization(gen_items, gfd, group_fits, cv_group_fits), environment())
  meta <- list(n_sim = N_SIM, libs = distinct(gen_items, model, lib), medina_block = MEDINA_BLOCK,
               per_learner = MODELS, xslmodels_commit = readLines(file.path(DIR, "XSLMODELS_COMMIT")),
               v05_meta = old$meta, updated = format(Sys.time()))
  save(gen_items, gen_cond, gen_summary, meta, file = file.path(OUT_DIR, "generalization.Rdata"))
  print(as.data.frame(gen_summary), digits = 3, row.names = FALSE)
  quit(save = "no")
}

m <- args[1]; stopifnot(m %in% MODELS)
if ("--validate" %in% args) {
  old <- readRDS(v05_file(m))
  now <- score_model(m, old$par[[1]], "summed")
  stopifnot(identical(now[c("set", "condition", "item")], old[c("set", "condition", "item")]))
  d <- abs(now$model_perf - old$model_perf); med <- old$set == "medina2011"
  stopifnot(max(d[!med]) < 1e-12, max(d[med]) < .05, isTRUE(all.equal(now$human, old$human)))
  cat(sprintf("%-18s summed scoring reproduces v05: item and mean sets exactly; Medina within %.3f\n", m, max(d[med])))
} else {
  load(file.path(DIR, "perlearner_fits.Rdata"))  # prog
  res <- score_model(m, unname(prog[[m]]$group$fit$optim$bestmem), "per_learner")
  saveRDS(res, file.path(OUT_DIR, paste0(m, ".rds")))
  cat(sprintf("%-18s scored per learner: %d rows, NA %d\n", m, nrow(res), sum(is.na(res$model_perf))))
}
