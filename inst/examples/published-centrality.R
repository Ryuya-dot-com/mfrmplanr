# Jin & Eckes (2022), https://doi.org/10.1080/15366367.2021.1972654
# Study 1, 500 persons and four criteria. Table 3 (p. 235) gives fixed
# generating values for simulated raters. Alpha is severity in logits.
# Omega is a dimensionless multiplier of each centered step threshold.
raters <- read.table(header = TRUE, text = "
id  alpha omega
1   -0.57 0.53
2    0.06 2.06
3    0.46 1.00
4   -0.13 2.18
5   -0.72 0.27
6   -0.60 3.69
7   -1.21 0.76
8    0.78 0.33
9    0.69 3.21
10  -0.33 1.04
11  -0.09 2.30
12  -0.20 0.52
13   0.20 0.97
14   0.15 2.45
15   0.07 0.95
16   0.63 1.16
17  -0.34 0.90
18   0.00 1.65
19   0.16 2.21
20   0.10 0.33
21  -0.05 0.89
22  -0.05 0.17
23   1.09 0.97
24   0.38 0.58
25  -0.47 1.71")

# Tables 2 and 4 (pp. 234-235): each of 25 neighboring rater pairs
# scores 20 speakers on all criteria. The final pair links raters 25 and 1.
criterion_difficulty <- c(C1 = -.75, C2 = -.25, C3 = .25, C4 = .75)
common_steps <- c(-.75, -.25, .25, .75)
design <- mfrmplanr::create_candidate_grid(500L, 25L, names(criterion_difficulty),
  topology = "spiral", raters_per_examinee = 2L)
d <- design$designs[[1L]]
rater <- factor(d$Rater, levels = paste0("r", raters$id))
person <- match(d$Person, unique(d$Person))
stopifnot(!anyNA(rater), nrow(d) == 4000L, length(unique(person)) == 500L,
          all(table(rater) == 160L), all(table(person) == 8L))

# Equation 3 (p. 232): log[P(k)/P(k-1)] = theta - beta - alpha - omega*tau[k].
# Summing adjacent logits gives log weights relative to category zero.
location <- unname(criterion_difficulty[d$Criterion]) + raters$alpha[rater]
step_sums <- outer(raters$omega[rater], c(0, cumsum(common_steps)))
one_raw_sd_correlation <- function(seed) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  ability <- rnorm(500L)
  weights <- exp(outer(ability[person] - location, 0:4) - step_sums)
  u <- runif(nrow(d)) * rowSums(weights)
  cumulative <- numeric(nrow(d))
  score <- integer(nrow(d))
  for (k in 1:4) {
    cumulative <- cumulative + weights[, k]
    score <- score + (u >= cumulative)
  }
  raw_sd <- tapply(score, rater, sd)
  cor(raters$omega, as.numeric(raw_sd), method = "pearson")
}

# Table 5 (p. 236) reports the correlation across raters for each replicate,
# then its mean and SD across 100 replicates. These seeds are local choices.
correlations <- vapply(620001:620100, one_raw_sd_correlation, numeric(1))
stopifnot(length(correlations) == 100L, all(is.finite(correlations)))
comparison <- data.frame(replicates = length(correlations),
  published_mean = -.88, simulated_mean = mean(correlations),
  published_sd = .04, simulated_sd = sd(correlations),
  mcse_of_simulated_mean = sd(correlations) / sqrt(length(correlations)))
print(comparison, row.names = FALSE)
