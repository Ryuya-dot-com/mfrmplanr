# ----------------------------------------------------------------------------
# Worked Example 1: Yamashita & Mizumoto (2026), RMAL 5, 100400
# https://doi.org/10.1016/j.rmal.2026.100400
# Empirical reference: Bond & Fox (2015, Ch. 8) spiral writing dataset
# (50 examinees, 4 raters, 3 writing tasks, double-marked = 300 ratings).
# ----------------------------------------------------------------------------
# Published point estimates (pp. 9, 11, 14, Tables 6-8 and 11):
# - Person SD (p. 9): Facets JMLE = 3.35 logits vs TAM MML (WLE) = 2.54 logits.
# - Rater severities (Table 6, p. 11):
#   Facets JMLE = c(0.58, -0.08, -1.11, 0.61); TAM MML = c(0.48, -0.07, -0.90, 0.50).
# - Task difficulties (p. 9 & Table 7, p. 11):
#   Facets JMLE = c(1.37, -0.33, -1.04); centered TAM MML = c(1.01, -0.23, -0.78).
# - Task 4 observed 1..6 thresholds (Table 8, p. 11; category 0 was unobserved):
#   Facets JMLE = c(-5.51, -1.64, 0.53, 1.78, 4.84).
# - Rater 2 x Task 6 local bias (Table 11, p. 14):
#   Facets bias size = 0.71 logits (SE = 0.32, |t| = 2.20, unadjusted p = .037,
#   non-significant across the 12 rater-by-task tests at P = 50).

facets_rater <- c(r1 = 0.58, r2 = -0.08, r3 = -1.11, r4 = 0.61)
tam_rater_printed <- c(r1 = 0.48, r2 = -0.07, r3 = -0.90, r4 = 0.50)
tam_rater <- tam_rater_printed - mean(tam_rater_printed)

facets_task <- c(Task4 = 1.37, Task5 = -0.33, Task6 = -1.04)
tam_task <- c(Task4 = 1.01, Task5 = -0.23, Task6 = -0.78)
tam_task <- tam_task - mean(tam_task)

dispersion_ratios <- data.frame(
  quantity = c("Person_SD", "Rater_range", "Task_range"),
  facets_jml = c(3.35, diff(range(facets_rater)), diff(range(facets_task))),
  tam_mml = c(2.54, diff(range(tam_rater_printed)), diff(range(tam_task)))
)
dispersion_ratios$jml_to_mml_ratio <- dispersion_ratios$facets_jml / dispersion_ratios$tam_mml
stopifnot(
  isTRUE(all.equal(sum(facets_rater), 0)),
  isTRUE(all.equal(sum(facets_task), 0)),
  all(dispersion_ratios$jml_to_mml_ratio > 1.20)
)
print(dispersion_ratios, digits = 3, row.names = FALSE)

# Planning simulation on the TAM/MML scale.
# Explicit planning assumptions not taken from the article:
# - Shared 1..6 RSM thresholds obtained by scaling Task 4's Table 8 steps by 2.54 / 3.35.
# - Candidate examinee counts P in {50, 200, 500} under spiral double-marking.
nsim_ex <- as.integer(getOption("mfrmplanr.example_nsim", 5L))
steps_mml <- c(-5.51, -1.64, 0.53, 1.78, 4.84) * (2.54 / 3.35)
steps_mml <- steps_mml - mean(steps_mml)

plan_ym <- mfrmplanr::create_candidate_grid(
  n_examinees = c(50L, 200L, 500L),
  n_raters = 4L,
  criteria = names(tam_task),
  topology = "spiral",
  raters_per_examinee = 2L
)
run_ym <- mfrmplanr::simulate_rating_designs(
  plan_ym,
  thresholds = steps_mml,
  rater_severity = tam_rater,
  criterion_difficulty = tam_task,
  ability_sd = 2.54,
  rating_min = 1L,
  model = "RSM",
  method = c("CML", "JML", "JML_jeffreys"),
  bias_target = list(rater = "r2", criterion = "Task6", shift = 0.71),
  nsim = nsim_ex,
  seed = 20261206L
)
print(run_ym$summary[c("Design", "Planned", "Usable", "MeanPersonRMSE",
                       "MeanRaterRMSE", "MeanScaleRatio")],
      digits = 3, row.names = FALSE)
print(summary(run_ym, type = "bias")[c("Design", "PlannedReplicates",
                                       "TargetEvaluable", "DetectionRate",
                                       "FamilywiseError")],
      digits = 3, row.names = FALSE)

# ----------------------------------------------------------------------------
# Worked Example 2: Xiao, Patz, & Wilson (2026), BMSP
# https://doi.org/10.1111/bmsp.70034
# Hybrid Human + ChatGPT-4o scoring & two-panel equivalence / cohort linking.
# ----------------------------------------------------------------------------
# Published inputs:
# - Section 2.2 (p. 4): 4 categories (0..3), thresholds = c(-1.5, 0.0, 1.5),
#   theta ~ N(0, 1), systematic ML bias levels in {-0.5, 0, +0.5} logits.
# - Table 5 (p. 15, Spring 2023 PSM item Word.04b_OE):
#   3 human raters = c(-0.35, -0.12, 0.05) (mean = -0.14 logits),
#   ChatGPT-4o ML rater = +0.10 logits -> ML minus Human contrast = +0.24 logits.

word04b_raw <- c(r1 = -0.35, r2 = -0.12, r3 = 0.05, r4 = 0.10)
word04b_centered <- word04b_raw - mean(word04b_raw)
ml_vs_human <- list(ML_minus_Human = c(r1 = -1/3, r2 = -1/3, r3 = -1/3, r4 = 1))
true_ml_gap <- sum(ml_vs_human$ML_minus_Human * word04b_centered)
stopifnot(isTRUE(all.equal(true_ml_gap, 0.24)))

# New planning example (explicit assumptions):
# - 4 PSM items with illustrative centered difficulties c(-0.30, -0.10, 0.10, 0.30).
# - Each item response is scored by 1 spiraled human rater (r1..r3) plus the ML rater (r4),
#   evaluated against a +-0.30 logit practical equivalence band.
make_hybrid_plan <- function(n_examinees) {
  items <- c("Cycle.04ab", "Wildlife.07", "Pest.02ab", "Word.04b_OE")
  persons <- paste0("p", seq_len(n_examinees))
  g <- expand.grid(Person = persons, Criterion = items, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  h <- paste0("r", ((match(g$Person, persons) + match(g$Criterion, items) - 2L) %% 3L) + 1L)
  rbind(
    data.frame(Person = g$Person, Rater = h,    Criterion = g$Criterion, stringsAsFactors = FALSE),
    data.frame(Person = g$Person, Rater = "r4", Criterion = g$Criterion, stringsAsFactors = FALSE)
  )
}

comp_hybrid <- mfrmplanr::compare_rating_designs(
  list(Hybrid_P60 = make_hybrid_plan(60L), Hybrid_P120 = make_hybrid_plan(120L)),
  allow_varying_people = TRUE,
  rater_panels = c(r1 = "Human", r2 = "Human", r3 = "Human", r4 = "ML")
)
run_hybrid <- mfrmplanr::simulate_rating_designs(
  comp_hybrid,
  thresholds = c(-1.5, 0.0, 1.5),
  rater_severity = word04b_centered,
  criterion_difficulty = c(Cycle.04ab = -0.30, Wildlife.07 = -0.10, Pest.02ab = 0.10, Word.04b_OE = 0.30),
  ability_sd = 1.0,
  rating_min = 0L,
  model = "RSM",
  method = c("MML", "CML"),
  mml_population = "estimate",
  rater_contrasts = ml_vs_human,
  allow_partial = TRUE,
  nsim = nsim_ex,
  seed = 20261208L
)
cz_hybrid <- summary(run_hybrid, type = "contrasts", tolerance = 0.30)
stopifnot(all(cz_hybrid$Provided == nsim_ex))
print(cz_hybrid[c("Design", "SharedPersons", "Bias", "RMSE",
                  "ConditionalCoverage", "MedianSE",
                  "Equivalent", "Hold", "SignalPositive")],
      digits = 3, row.names = FALSE)

# Export standardized ADEMP simulation report for reproducible archiving:
ademp_doc <- mfrmplanr::format_ademp_report(
  run_hybrid,
  panel_tolerance = 0.30,
  title = "ADEMP Report: Hybrid Human-ML Severity Audit (Xiao et al., 2026 Parameters)"
)
stopifnot(inherits(ademp_doc, "mfrmplanr_ademp"))
