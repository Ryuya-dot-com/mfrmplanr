# O'Grady (2023), L2 English speaking. https://doi.org/10.1016/j.rmal.2023.100048
# Table 1, p. 6, Measure column (logits); all three reported SEs are 0.08.
# The printed estimates sum to 0.01 because of rounding.
printed_difficulty <- c(Fluency = -.48, Accuracy = 0, Complexity = .49)
criterion_difficulty <- printed_difficulty - mean(printed_difficulty)
# In the RSM equation (p. 5), higher difficulty lowers the adjacent-category odds.
speaking_contrast <- unname(criterion_difficulty["Complexity"] - criterion_difficulty["Fluency"])
stopifnot(isTRUE(all.equal(speaking_contrast, .97)))
print(data.frame(difficulty_gap_logits = speaking_contrast,
  fluency_to_complexity_adjacent_odds_ratio = exp(speaking_contrast)), row.names = FALSE)

# New planning example. Only the criterion difficulties come from the article.
# Assume one recording per speaker, 60 speakers, six equally severe raters,
# two raters per recording, five categories with shared illustrative thresholds,
# and a standard-normal ability distribution. Fix the rounded estimates here.
plan <- mfrmplanr::create_candidate_grid(60L, 6L, names(criterion_difficulty),
  topology = "spiral", raters_per_examinee = 2L)
run <- mfrmplanr::simulate_rating_designs(plan,
  criterion_difficulty = criterion_difficulty, rater_severity = setNames(rep(0, 6), paste0("r", 1:6)),
  thresholds = c(-1.2, -.4, .4, 1.2), rating_min = 1L, ability_mean = 0, ability_sd = 1,
  model = "RSM", method = "MML", mml_population = "fixed_standard_normal",
  nsim = 2L, seed = 620201L)
print(run$summary[c("Design", "Planned", "Converged", "Usable")], row.names = FALSE)

# Separate empirical example: Eckes & Jin (2022), TestDaF WRITING, Study 2.
# https://ptam-journal.com/wp-content/uploads/2025/01/PTAM__1-2022_5_kor.pdf
# Eq. 2, p. 91; Table 5b, p. 101, MRFM-H column. In the criterion-specific
# class, the adjacent log odds are theta - alpha - (beta[i] + tau[i,k]).
writing <- data.frame(criterion = c("Syntactic elements", "Correctness"),
  beta = c(-.63, .59), step1 = c(-2.54, -2.47),
  step2 = c(.07, -.14), step3 = c(2.47, 2.61))
locations <- sweep(as.matrix(writing[c("step1","step2","step3")]), 1, writing$beta, "+")
# Compare syntactic elements to correctness for the same writer and rater.
# The halo class shares one criterion location and step vector, so these
# contrasts are zero at every transition, regardless of the shared values.
writing_contrast <- data.frame(transition = c("2 to 3","3 to 4","4 to 5"),
  criterion_specific_log_odds_difference = unname(locations[2, ] - locations[1, ]),
  common_criterion_log_odds_difference = rep(0, 3))
stopifnot(isTRUE(all.equal(writing_contrast$criterion_specific_log_odds_difference, c(1.29, 1.01, 1.36))))
print(writing_contrast, row.names = FALSE)
