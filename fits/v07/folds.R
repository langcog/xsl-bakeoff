# The 8 cross-validation folds of the v07 refit: leave one experiment out
# (decision D8, REVISION_PLAN R4.8; confirmed by George, 2026-12-29).
# Conditions are together if they share participants, share a training
# sequence, or belong to one design. Participants were traced by matching
# answer sheets across XSLmodels' raw files (data-raw/raw_responses.R); they
# are unknown for 205, 211-220, 225 and 301, which are grouped by design.
#
# Defines EXPERIMENTS (fold name -> condition labels) and make_folds(data),
# which returns the folds as indices into `data` after checking that every
# condition is in exactly one fold and that conditions with the same training
# sequence are never split across folds.

EXPERIMENTS <- list(
  word_object_probability = c("201", "202", "203", "204"),
  extra_words_one_word_trials = c("206", "207", "221", "222"),
  unequal_words_objects = c("205", as.character(211:220)),
  frequency_diversity = c("223", "224", "freq369-3x3loCD", "freq369-3x3hiCD",
                          "freq369_36mx", "freq369_39mx", "cont_div6-12"),
  frequency_contiguity_4x4 = c("2_x8_39_4x4", "3_x8_369_4x4",
                               "1_max_temp_spat_cont_orig", "4_no_spat_orig_max_tc"),
  temporal_overlap = c("1olap3tr_contr", "temp_cont_1olap2tr_contr", "temp_cont_2olap2tr_contr"),
  filtering = as.vector(outer(c(0, 3, 6, 9), c(3, 6, 9), \(e, l) sprintf("filt%dE_%dL", e, l))),
  two_by_two = c("225", "301")
)

make_folds <- function(data) {
  labels <- vapply(data, \(d) as.character(d$label), character(1))
  assigned <- unlist(EXPERIMENTS, use.names = FALSE)
  stopifnot(!anyDuplicated(labels), !anyDuplicated(assigned), setequal(assigned, labels))
  folds <- lapply(EXPERIMENTS, \(x) sort(match(x, labels)))
  fold_of <- rep(NA_character_, length(data))
  for (f in names(folds)) fold_of[folds[[f]]] <- f
  training <- vapply(data, \(d) rlang::hash(lapply(d$train, \(x) lapply(x, as.numeric))), character(1))
  split_up <- tapply(fold_of, training, \(x) length(unique(x))) > 1
  if (any(split_up)) {
    stop("same training sequence in different folds: ",
         paste(labels[training %in% names(which(split_up))], collapse = ", "))
  }
  folds
}
