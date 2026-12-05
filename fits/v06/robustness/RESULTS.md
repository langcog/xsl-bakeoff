# Robustness of the v05 ranking (2026-12-05)

Three checks on Table 1 of `paper/journal-paper.Rmd`, prompted by the
2026-12-05 critical review. Nothing is refit. Every model is re-simulated at
its stored v05 parameters: each CV fold's, and the group fit's for stochastic
models. Each model uses the XSLmodels library its fit used, as
`paper/load_fits.R` reads them: `fits/v05/Rlib`, `fits/v05/tilles/Rlib` or
`fits/v05/rwkf/Rlib`.

- **Metric.** As in Table 1: each condition's SSE, summed over its items, then
  averaged over conditions weighted by n_subj. CV SSE scores each condition
  once, out of fold. The baseline's CV SSE uses its group predictions.
- **Reproduction.** For every deterministic model, the rerun at the fold
  parameters reproduces `cv_fits.Rdata`'s held-out predictions exactly (max
  |diff| = 0). For stochastic models it matches to within simulation noise
  (CV SSE within .015 of Table 1; `rerun_preds.R` prints the check, and the log is gitignored).

| file | what |
|---|---|
| `run_robustness.sh` | runs everything (about 2 minutes) |
| `rerun_preds.R` | reruns at the stored parameters, run once per library; writes `preds/<model>.rds` |
| `analyse.R` | the three checks; writes `tables.md` (the tables below) and `robustness.rds` |
| `diag_stochastic.R`, `diag_stochastic.txt` | why per-learner scoring matters (check 3) |

Abbreviations follow the paper. HT = the hypothesis-testing models PbV and
GnT. 24 entries are ranked: 23 models plus the baseline.

## Summary: does anything change the paper's conclusions?

- **The top tier is robust.** PA is first in every variant except the two
  that drop the filtering conditions *and* reweight. FUs and FU-G are in the
  top 4 in every variant, and KF-F is fourth in most. PA, FU-G and FUs stay
  the top three in Table 1 with a lapse added (check 2), and with per-learner
  scoring (check 3). Per-learner scoring moves FUs to second (.497 vs FU-G
  .524).
- **"Hypothesis testing is worst" is not robust.** It depends on two things:
  - how stochastic models are scored. Most of the HT models' error comes from
    a scoring artifact of `xsl_run()`, Luce choice on the matrix summed over
    simulated learners (check 3).
  - the filtering conditions, where that artifact is concentrated (check 1).

  With the HT models scored per learner, their CV SSE falls from 2.07/2.09 to
  .84/.89 (ranks 16 and 18 of 24). That beats strength, pursuit, softmax_rl,
  and the baseline-like Base, KF and R-W (1.63). This holds even without
  refitting them under per-learner scoring, which could only improve them
  further. A lapse alone (check 2) also lifts them, to 19 and 21. Dropping
  the filtering conditions lifts them to 16 and 19.

  What does hold is narrower. The HT models remain in the bottom half and
  are far behind every associative model with a competitive or
  uncertainty-driven learning rule (FU family, PA, TF, R-W-S/D, KF-F). The
  worst models become the ones that reduce to counting co-occurrences (Base,
  KF, R-W) and softmax_rl.

  The paper's text should therefore not rank the HT models last. Before
  writing it up, the authors should either:
  - change the scoring of stochastic models to a per-learner average and refit
    them (only six models, cheap: about 30 s per evaluation set), or
  - state the scoring rule and its consequence explicitly.
- **The filtering conditions dominate model discrimination.** They are 21% of
  the n_subj weight and 31% of the items, but carry most of the spread. The SD
  across models of the filt* block's contribution to CV SSE is .475, against
  .105 for the other 35 conditions.
  - Without them, the rank correlation with Table 1 is .75.
  - The top 3 (PA, FUs, FU-G) survive, but softmax_rl jumps from 18th to 2nd,
    and BD from 15th to 8th.
  - Much of what separates models on filt* is the per-learner scoring issue
    above: summed-matrix Luce predicts 1.000 for PbV and GnT on every filt*
    item, and .88 for softmax_rl.
- **Condition weighting barely matters.** Equal condition weights give rho =
  .994 with Table 1, with the same top 5 (FUs and FU-G swap).
- **A common lapse rate barely changes the order.** rho = .977. It helps the
  top tier little:
  - PA eps ~ .02, CV SSE unchanged; FU-G and FUs gain .006-.008.
  - It mostly helps models that are overconfident at test: HT (eps ~ .39),
    pursuit, softmax_rl and Base/KF/R-W (eps ~ .27-.31).

## Check 1: without the 12 filtering conditions; equal condition weights

The filtering conditions are `filt{0,3,6,9}E_{3,6,9}L`. They are 12 of 47
conditions, 21% of participants (n_subj weight) and 288 of 924 items.

Caveat: this re-scores the existing out-of-fold predictions. The CV
parameters were still fit with filt* conditions in the training folds, so this
asks how the models rank on the other conditions, not how they would rank if
fit without filt*.

| Ranking | Spearman rho vs Table 1 | top 5 | HT ranks (PbV, GnT) |
|:---|:---|:---|:---|
| Table 1 (n_subj-weighted, 47 conditions) | 1.000 | PA, FU-G, FUs, KF-F, FU-A | 23, 24 |
| no filt* (35 conditions) | 0.746 | PA, RL, FUs, FU-G, FU | 16, 19 |
| filt* only (12 conditions) | 0.962 | PA, FU-G, Nov, KF-F, FUs | 24, 23 |
| equal condition weights | 0.994 | PA, FUs, FU-G, KF-F, FU-A | 23, 24 |
| equal weights, no filt* | 0.690 | RL, FUs, PA, FU-G, BD | 16, 17 |

| Model | CV SSE (Table 1) | rank | no filt* | rank  | filt* only | rank   | equal wt | rank    | equal wt, no filt* | rank     |
|:---|:---|---:|:---|---:|:---|---:|:---|---:|:---|---:|
| PA | .483 | 1 | .493 | 1 | .446 | 1 | .528 | 1 | .554 | 3 |
| FU-G | .524 | 2 | .529 | 4 | .504 | 2 | .567 | 3 | .584 | 4 |
| FUs | .530 | 3 | .513 | 3 | .595 | 5 | .563 | 2 | .548 | 2 |
| KF-F | .571 | 4 | .574 | 7 | .562 | 4 | .595 | 4 | .610 | 6 |
| FU-A | .585 | 5 | .576 | 9 | .622 | 6 | .626 | 5 | .623 | 9 |
| FU-E | .587 | 6 | .570 | 6 | .649 | 7 | .631 | 6 | .619 | 7 |
| FU | .587 | 7 | .570 | 5 | .649 | 8 | .631 | 7 | .619 | 8 |
| R-W-S | .608 | 8 | .581 | 10 | .711 | 9 | .643 | 9 | .624 | 10 |
| TF | .632 | 9 | .601 | 12 | .746 | 10 | .716 | 11 | .707 | 18 |
| Nov | .638 | 10 | .670 | 18 | .518 | 3 | .634 | 8 | .672 | 14 |
| R-W-D | .653 | 11 | .603 | 13 | .840 | 11 | .692 | 10 | .647 | 13 |
| FU-P | .702 | 12 | .617 | 14 | 1.021 | 13 | .735 | 12 | .647 | 12 |
| Unc | .730 | 13 | .660 | 17 | .991 | 12 | .803 | 13 | .741 | 20 |
| M2 | .802 | 14 | .584 | 11 | 1.620 | 14 | .878 | 14 | .630 | 11 |
| BD | .830 | 15 | .574 | 8 | 1.791 | 16 | .891 | 15 | .598 | 5 |
| Base-S | .889 | 16 | .643 | 15 | 1.815 | 17 | .949 | 16 | .673 | 15 |
| Str | .957 | 17 | .766 | 23 | 1.672 | 15 | .972 | 17 | .735 | 19 |
| RL | 1.469 | 18 | .495 | 2 | 5.131 | 22 | 1.701 | 19 | .530 | 1 |
| Pur | 1.490 | 19 | 1.142 | 24 | 2.802 | 18 | 1.563 | 18 | 1.140 | 24 |
| Base | 1.628 | 20 | .736 | 20 | 4.981 | 19 | 1.848 | 20 | .781 | 21 |
| KF | 1.628 | 21 | .737 | 21 | 4.982 | 20 | 1.849 | 21 | .781 | 22 |
| R-W | 1.633 | 22 | .742 | 22 | 4.984 | 21 | 1.854 | 22 | .788 | 23 |
| PbV | 2.065 | 23 | .645 | 16 | 7.403 | 24 | 2.392 | 23 | .685 | 16 |
| GnT | 2.088 | 24 | .674 | 19 | 7.403 | 23 | 2.399 | 24 | .694 | 17 |

## Check 2: one common lapse rate per model

Each prediction becomes (1 - eps) p + eps/k, where k is the number of
response alternatives: the test display's size (4) in the 16 conditions with
one, otherwise every training referent, as `get_perf()` uses. eps is the
least-squares value under the n_subj weighting, clamped to [0, 1].

- **(a)** eps is fit to the scored out-of-fold predictions themselves. This is
  optimistic: one parameter is fit on the data it is scored on.
- **(b)** eps is fit within each CV training fold, on that fold's training
  conditions at that fold's parameters, then applied to its held-out
  conditions. This is a proper CV estimate. The fold parameters were not
  re-optimised jointly with eps, so it is a lower bound on what a lapse could
  buy.

(a) and (b) agree closely, so the caveat on (a) does not matter here.

| Ranking | Spearman rho vs Table 1 | top 5 | HT ranks (PbV, GnT) |
|:---|:---|:---|:---|
| Table 1 | 1.000 | PA, FU-G, FUs, KF-F, FU-A | 23, 24 |
| (a) eps fit on scored out-of-fold predictions | 0.977 | PA, FU-G, FUs, KF-F, FU | 19, 21 |
| (b) eps fit within each training fold | 0.977 | PA, FU-G, FUs, KF-F, FU | 19, 21 |

| Model | CV SSE | rank | eps (a) | CV SSE (a) | rank (a) | eps (b), folds | CV SSE (b) | rank (b) | change (b) |
|:---|:---|---:|:---|:---|---:|:---|:---|---:|:---|
| PA | .483 | 1 | 0.023 | .481 | 1 | 0.016-0.027 | .483 | 1 | .000 |
| FU-G | .524 | 2 | 0.054 | .514 | 2 | 0.032-0.060 | .517 | 2 | -.006 |
| FUs | .530 | 3 | 0.048 | .522 | 3 | 0.027-0.060 | .522 | 3 | -.008 |
| KF-F | .571 | 4 | 0.031 | .568 | 4 | 0.013-0.035 | .572 | 4 | .001 |
| FU-A | .585 | 5 | 0.054 | .575 | 7 | 0.038-0.063 | .580 | 7 | -.005 |
| FU-E | .587 | 6 | 0.060 | .575 | 6 | 0.047-0.057 | .575 | 6 | -.012 |
| FU | .587 | 7 | 0.060 | .574 | 5 | 0.047-0.057 | .575 | 5 | -.012 |
| R-W-S | .608 | 8 | 0.033 | .605 | 8 | 0.020-0.034 | .606 | 8 | -.003 |
| TF | .632 | 9 | 0.049 | .624 | 10 | 0.035-0.049 | .625 | 10 | -.007 |
| Nov | .638 | 10 | 0.073 | .620 | 9 | 0.062-0.073 | .621 | 9 | -.017 |
| R-W-D | .653 | 11 | 0.035 | .649 | 11 | 0.019-0.033 | .650 | 11 | -.003 |
| FU-P | .702 | 12 | 0.033 | .699 | 12 | 0.000-0.045 | .695 | 12 | -.007 |
| Unc | .730 | 13 | 0.092 | .700 | 13 | 0.010-0.131 | .700 | 13 | -.030 |
| M2 | .802 | 14 | 0.047 | .795 | 15 | 0.008-0.053 | .789 | 15 | -.013 |
| BD | .830 | 15 | 0.113 | .784 | 14 | 0.087-0.117 | .782 | 14 | -.048 |
| Base-S | .889 | 16 | 0.095 | .859 | 16 | 0.083-0.103 | .859 | 16 | -.030 |
| Str | .957 | 17 | 0.081 | .936 | 18 | 0.053-0.078 | .935 | 18 | -.022 |
| RL | 1.469 | 18 | 0.311 | .926 | 17 | 0.295-0.327 | .933 | 17 | -.537 |
| Pur | 1.490 | 19 | 0.289 | 1.071 | 20 | 0.263-0.294 | 1.080 | 20 | -.410 |
| Base | 1.628 | 20 | 0.271 | 1.312 | 22 | 0.245-0.291 | 1.323 | 22 | -.305 |
| KF | 1.628 | 21 | 0.271 | 1.312 | 23 | 0.245-0.291 | 1.323 | 23 | -.305 |
| R-W | 1.633 | 22 | 0.271 | 1.318 | 24 | 0.239-0.291 | 1.331 | 24 | -.302 |
| PbV | 2.065 | 23 | 0.386 | 1.060 | 19 | 0.374-0.402 | 1.067 | 19 | -.998 |
| GnT | 2.088 | 24 | 0.387 | 1.083 | 21 | 0.373-0.403 | 1.090 | 21 | -.998 |

## Check 3: stochastic models scored per learner

`xsl_run()` (XSLmodels e70c10c, unchanged since) scores a stochastic model by
Luce choice on the association matrix summed over its 200 simulated learners.
Here the six stochastic models are rerun at their v05 parameters with
`keep_sims = TRUE`. Each simulated learner is scored by the same rule
(`get_perf()`, or `mafc_test()` for test displays), and the learners are
averaged. "Summed" and "per learner" come from the same simulated learners, so
their difference is free of simulation noise. The rankings shift each
stochastic model's Table 1 CV SSE by that paired difference.

**Why it matters.** Summed-matrix Luce is a strength-weighted average over
learners (`diag_stochastic.R`, `diag_stochastic.txt`), and it fails in two
ways:

1. **Stronger learners count for more.** A learner whose row has more total
   strength gets more weight. In PbV, confirmed hypotheses have more strength
   and are more often correct. On conditions without a test display, PbV's
   per-learner accuracy is .34 but its strength-weighted accuracy is .44.
2. **Learners with no displayed hypothesis drop out.** In a 4AFC test, a
   learner whose hypothesis is not among the four displayed objects adds
   nothing to the summed rows. Scored per learner, that learner would guess
   at 1/4. The filt* foils never co-occurred with the word, so the only
   displayed object any PbV/GnT learner can hold is the target. Summed-matrix
   Luce therefore predicts exactly 1.000 on every filt* item (humans .50),
   against .55/.52 per learner. That single artifact is most of the HT
   models' Table 1 error: filt*-only SSE 7.40.

Mean predictions by condition set, at the group parameters (human: filt* .504,
211-214 .668, conditions without a test display .409):

| model | filt*: summed / per learner | 211-214 4AFC: summed / per learner | no test display: summed / per learner |
|---|---|---|---|
| PbV | 1.000 / .545 | .860 / .482 | .429 / .342 |
| GnT | 1.000 / .521 | .848 / .518 | .408 / .380 |
| RL | .880 / .412 | .784 / .421 | .376 / .223 |
| Pur | .560 / .482 | .841 / .756 | .436 / .535 |
| FUs | .531 / .473 | .783 / .737 | .361 / .362 |
| M2 | .634 / .577 | .741 / .702 | .322 / .312 |

| Ranking | Spearman rho vs Table 1 | top 5 | HT ranks (PbV, GnT) | bottom 5 (worst last) |
|:---|:---|:---|:---|:---|
| Table 1 | 1.000 | PA, FU-G, FUs, KF-F, FU-A | 23, 24 | Base, KF, R-W, PbV, GnT |
| stochastic models per learner | 0.950 | PA, FUs, FU-G, KF-F, FU-A | 16, 18 | Pur, RL, Base, KF, R-W |
| all models lapse (b); stochastic per learner | 0.942 | PA, FUs, FU-G, KF-F, FU | 17, 19 | Str, RL, Base, KF, R-W |

| Model | group SSE (gfd) | group SSE, summed (rerun) | group SSE, per learner | change | mean pred summed / per learner | r(summed, per learner) | CV SSE (Table 1) | CV SSE, summed (rerun) | CV SSE, per learner | Table 1 rank | rank, per learner | eps (b), per learner | CV SSE, per learner + lapse (b) | rank, all lapse (b) + per learner |
|:---|:---|:---|:---|:---|:---|:---|:---|:---|:---|---:|---:|:---|:---|---:|
| FUs | .518 | .512 | .492 | -.021 | 0.447 / 0.426 | 0.971 | .530 | .527 | .494 | 3 | 2 | 0.000-0.009 | .494 | 2 |
| PbV | 2.049 | 2.056 | .828 | -1.228 | 0.641 / 0.416 | 0.908 | 2.065 | 2.053 | .838 | 23 | 16 | 0.000-0.000 | .838 | 17 |
| GnT | 2.086 | 2.090 | .773 | -1.317 | 0.627 / 0.435 | 0.820 | 2.088 | 2.080 | .887 | 24 | 18 | 0.000-0.000 | .887 | 19 |
| Pur | 1.468 | 1.468 | 1.093 | -.375 | 0.506 / 0.535 | 0.856 | 1.490 | 1.497 | 1.095 | 19 | 20 | 0.248-0.287 | .720 | 14 |
| RL | 1.467 | 1.470 | 1.223 | -.247 | 0.565 / 0.298 | 0.838 | 1.469 | 1.456 | 1.211 | 18 | 21 | 0.000-0.000 | 1.211 | 21 |
| M2 | .795 | .793 | .726 | -.066 | 0.452 / 0.425 | 0.995 | .802 | .809 | .732 | 14 | 13 | 0.000-0.000 | .732 | 15 |

Notes:

- **Per-learner scoring makes every stochastic model fit better** at its
  existing parameters. Group SSE falls by between .02 (FUs) and 1.3 (GnT).
  Fitting parameters under per-learner scoring can only lower these numbers
  further, so these figures are conservative for all six models.
- **Once scored per learner, the HT models need no lapse** (eps = 0 in every
  fold). Their apparent need for one in check 2 was the summed-matrix
  artifact.
  - Pursuit still wants a large lapse (eps ~ .27).
  - softmax_rl is scored here with Luce choice over its Q-values, as
    `xsl_run()` does. That is not its own softmax rule: beta shapes its
    learning, through proposal sampling, but not its test score. So its
    per-learner number may understate it. 28% of its
    learners' rows are empty at the group parameters.
- **The top tier is unchanged.** FUs moves from 3rd to 2nd (CV SSE .530 to
  .494); PA stays first.
