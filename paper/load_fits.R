# Shared fit loader for journal-paper.Rmd and appendix.Rmd, so both documents
# always read the same fits.
#
# Loads the v05 refit (fits/v05/adults/): all 47 xsl_datasets conditions
# (adults; Suanda 2014 and Koehne 2013 are held-out generalization sets, and
# there is no separate children fit), 19 models + baseline, group fit and
# 5-fold CV. Fit with XSLmodels e70c10c, except tilles, which was refit with
# its corrected model at b44b9fa (fits/v05/tilles/; see meta$tilles_refit).
# gfd's group SSE is re-simulated at the best parameters at fit time, so the
# documents never re-run a model. The six stochastic models' fits come from the
# per-learner refit (fits/v06/perlearner/) instead; see below. There are no
# fallbacks: earlier rounds
# (fits/v04/, round 1) fit different data and must not be mixed in.
#
# Defines: gfd, group_fits, cv_group_fits, cvg, PERLEARNER_MODELS,
# cvg_summed, FITS_META, FITS_SOURCE,
# FITS_PRELIMINARY (always FALSE; kept for the documents' draft banner)

suppressMessages(library(here))

.v05_dir   <- here("fits/v05/adults")
.v05_group <- file.path(.v05_dir, "group_fits.Rdata")
.v05_cv    <- file.path(.v05_dir, "cv_fits.Rdata")
if (!file.exists(.v05_group) || !file.exists(.v05_cv)) {
  stop("v05 fits not found in ", .v05_dir, " (expected group_fits.Rdata and cv_fits.Rdata)", call. = FALSE)
}

local({
  e <- new.env(); load(.v05_group, envir = e)
  gfd <<- e$gfd; group_fits <<- e$group_fits; .group_meta <<- e$meta
})
local({
  e <- new.env(); load(.v05_cv, envir = e)
  # only models with all 5 folds done carry $testdf
  cv_group_fits <<- Filter(\(x) !is.null(x$testdf), e$cv_fits)
  .n_cv_models <<- length(e$cv_fits)
})
stopifnot(.group_meta$n_conditions == 47, length(unique(gfd$condnum)) == 47,
          length(cv_group_fits) == .n_cv_models)
# The six stochastic models are scored per learner (decision D7, 2026-12-29;
# REVISION_PLAN R4.7): each simulated learner answers the test alone and the
# prediction is the mean of their choice probabilities. Their v05 fits (choice
# on the matrix summed over learners) are replaced by the per-learner refit in
# fits/v06/perlearner/: same XSLmodels pin, specs, objective and CV folds.
# Deterministic models are the same under either scoring.
PERLEARNER_MODELS <- c("kachergis_sampling", "trueswell2012", "guess-and-test",
                       "pursuit", "softmax_rl", "minerva2")
# out-of-fold predictions of the replaced fits, for the text's comparison
cvg_summed <- purrr::list_rbind(lapply(cv_group_fits[PERLEARNER_MODELS], `[[`, "testdf"))
local({
  e <- new.env(); load(here("fits/v06/perlearner/perlearner_fits.Rdata"), envir = e)
  stopifnot(setequal(names(e$prog), PERLEARNER_MODELS))
  cols <- names(gfd)
  same_items <- \(a, b) identical(a$condnum, b$condnum) && isTRUE(all.equal(a$HumanPerf, b$HumanPerf))
  for (m in PERLEARNER_MODELS) {
    p <- e$prog[[m]]
    new_g <- p$group$df[cols]
    i <- which(gfd$Model == m)
    new_cv <- purrr::list_rbind(lapply(p$folds, `[[`, "testdf"))[cols]
    # same items in the same order, and the same held-out conditions per fold
    stopifnot(same_items(gfd[i, ], new_g), same_items(cv_group_fits[[m]]$testdf, new_cv),
              identical(lapply(p$folds, `[[`, "test_conditions"),
                        lapply(cv_group_fits[[m]]$folds, `[[`, "test_conditions")))
    gfd$ModelPerf[i] <<- new_g$ModelPerf
    group_fits[[m]] <<- p$group$fit
    cv_group_fits[[m]] <<- list(folds = p$folds, pars = do.call(rbind, lapply(p$folds, `[[`, "par")),
                                testdf = new_cv)
  }
})
cvg <- purrr::list_rbind(lapply(cv_group_fits, `[[`, "testdf"))

# Two conditions are both named "1x3": 215 and 222 (Kachergis & Yu, 2013) share
# the design but have different random trial orders, and 215 was tested 4AFC
# although xsl_datasets scores it as 18AFC (XSLmodels issue #44). The paper
# calls them v215 and v222.
cond_label <- function(condition, condnum)
  ifelse(condition == "1x3" & condnum %in% c("215", "222"), paste0("1x3 v", condnum), condition)
gfd <- dplyr::mutate(gfd, Condition = cond_label(Condition, condnum))
cvg <- dplyr::mutate(cvg, Condition = cond_label(Condition, condnum))

FITS_META <- .group_meta
FITS_SOURCE <- c(
  group = sprintf("v05 (XSLmodels %s; tilles %s; stochastic models: v06 per-learner refit), 47 conditions",
                  substr(.group_meta$xslmodels_commit, 1, 7),
                  sub(".*XSLmodels ([0-9a-f]{7}).*", "\\1", .group_meta$tilles_refit)),
  cv = "v05 (stochastic models: v06 per-learner refit), 5-fold CV over the 47 conditions"
)
FITS_PRELIMINARY <- FALSE
