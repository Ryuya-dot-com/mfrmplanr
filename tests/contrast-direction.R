library(mfrmplanr)
rows <- data.frame(Design = "plan", Contrast = "difference", Level = .95,
  Truth = c(-2, 3, 8, 0, 0), Estimate = c(-3, 5, 8.5, 12, 90),
  Lower = c(-4, 4, 8, 11, NA), Upper = c(-2.5, 6, 9, 13, NA),
  SE = c(.3, .6, .4, NA, 2), Provided = c(TRUE, TRUE, TRUE, TRUE, FALSE),
  Attempted = TRUE, Covered = c(FALSE, FALSE, TRUE, FALSE, NA))
report <- function(r) {
  sim <- structure(list(contrast_intervals = r), class = "mfrmplanr_simulation")
  summary(sim, type = "contrasts")
}
s <- report(rows)
errors <- c(-1, 2, .5)
rms <- sqrt(mean(c(.3, .6, .4)^2))
stopifnot(s$Covered == 1, s$AboveTruth == 2, s$BelowTruth == 1,
          s$DiagnosticReplicates == 3, s$DiagnosticBias == mean(errors),
          s$ErrorSD == sd(errors), s$RMSSE == rms, s$SEToErrorSD == rms / sd(errors))
s <- report(rows[5, ])
stopifnot(s$AboveTruth == 0, s$BelowTruth == 0, s$DiagnosticReplicates == 0,
          is.na(s$DiagnosticBias), is.na(s$RMSSE), is.na(s$SEToErrorSD))
s <- report(rows[1, ])
stopifnot(is.na(s$ErrorSD), is.na(s$SEToErrorSD), s$RMSSE == .3)
s <- report(rows[c(1, 1), ])
stopifnot(s$ErrorSD == 0, is.na(s$SEToErrorSD))
rows$Truth[1] <- rows$Covered[1] <- NA
s <- report(rows)
stopifnot(is.na(s$Covered), is.na(s$AboveTruth), is.na(s$BelowTruth), s$DiagnosticReplicates == 2)
rows$SE <- NULL
s <- report(rows)
stopifnot(s$DiagnosticReplicates == 0, is.na(s$RMSSE))
