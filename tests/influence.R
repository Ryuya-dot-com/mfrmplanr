library(mfrmplanr)

# A change can be confirmed with incomplete checks. Stability requires them all.
tab <- data.frame(Design = "panel A", Facet = "Rater", Contrast = "gap",
  Replicate = 1:6, Provided = c(rep(TRUE, 5), FALSE), Status = c(rep("provided", 5), "failed"),
  Lower = c(.5, .5, -.3, -.5, -.3, NA), Upper = c(.8, .8, .3, .5, .7, NA))
deleted <- data.frame(Design = "panel A", Facet = "Rater", Contrast = "gap",
  Replicate = c(1,1,2,2,3,4), Comparable = c(TRUE,FALSE,TRUE,FALSE,TRUE,TRUE),
  LostDirectOverlap = FALSE, Change = c(-1.2,NA,0,NA,0,.1),
  Lower = c(-.8, NA, .5, NA, -.3, -.4), Upper = c(-.5, NA, .8, NA, .3, .6))
saved <- structure(list(contrast_intervals = tab, settings = list(leave_one_out = "shared"),
                        influence = deleted), class = "mfrmplanr_simulation")
s <- summary(saved, "influence", tolerance = .30)
stopifnot(s$Planned == 6, s$BaselineProvided == 5, s$NoUnits == 1, s$Omissions == 6,
          s$Comparable == 4, s$Complete == 2, s$AnyChanged == 1, s$Unresolved == 3,
          s$StableConclusive == 1, s$StableHold == 1, s$AnyUnavailable == 2,
          s$StableRate == 2/6, s$AnyChangedRate == 1/6)
r <- summary(saved, "influence", tolerance = .30, by_replicate = TRUE)
stopifnot(identical(r$AnyChanged, c(TRUE, NA, FALSE, FALSE, NA, NA)),
          summary(saved, "influence", tolerance = c(-1, 1))$AnyChanged == 0)
saved$influence <- NULL
stopifnot(summary(saved, "influence", tolerance = .3)$Unresolved == 6)

if (requireNamespace("mfrmr", quietly = TRUE) &&
    "mfrm_contrasts" %in% getNamespaceExports("mfrmr") &&
    "leave_one_out" %in% names(formals(getExportedValue("mfrmr", "mfrm_contrasts")))) {
  d <- expand.grid(Person = sprintf("P%02d", 1:24), Rater = letters[1:4],
                   Criterion = c("A","B","C"), stringsAsFactors = FALSE)
  panel <- function(n) subset(d, Person %in% sprintf("P%02d", seq_len(n)) |
                               (Person <= "P12") == (Rater %in% c("a","b")))
  args <- list(comparison = compare_rating_designs(list(one = panel(1), four = panel(4))),
    thresholds = c(-1,0,1), rater_severity = c(a=-.2,b=-.4,c=.2,d=.4),
    criterion_difficulty = c(A=-.1,B=.1,C=0), method = c("JML","CML","MML"),
    rater_contrasts = list(gap = c(a=-.5,b=-.5,c=.5,d=.5)), seed = 284, nsim = 3L, batch_size = 2L)
  sim <- do.call(simulate_rating_designs, c(args, list(leave_one_out = "shared")))
  plain <- do.call(simulate_rating_designs, args)
  stopifnot(identical(sim$contrast_intervals, plain$contrast_intervals),
            is.null(plain$influence),
            inherits(try(summary(plain, "influence"), silent = TRUE), "try-error"))
  s <- summary(unserialize(serialize(sim, NULL)), "influence", tolerance = .30)
  stopifnot(nrow(s) == 6L, all(s$Planned == s$AnyChanged + s$Stable + s$Unresolved),
            all(s$Stable == s$StableHold + s$StableConclusive),
            all(s$Omissions == s$BaselineProvided * ifelse(startsWith(s$Design, "one"), 1, 4)),
            all(s$LostDirectOverlap[startsWith(s$Design, "one")] == 3L),
            s$Complete[s$Design == "one [MML]"] == 0L,
            s$Unresolved[s$Design == "one [MML]"] == 3L,
            s$Complete[s$Design == "four [MML]"] == 3L,
            s$Comparable[s$Design == "four [MML]"] == 12L,
            all(grepl("population_assumption_linked", sim$influence$Status[sim$influence$Design == "one [MML]"])),
            s$Unresolved[s$Design == "one [CML]"] == 3L,
            all(is.finite(sim$influence$Change[sim$influence$Comparable])))
  args$method <- "CML"
  args$rater_contrasts <- NULL
  args$nsim <- 1L
  args$criterion_contrasts <- list(x = c(A = 1, C = -1))
  sim <- do.call(simulate_rating_designs, c(args, list(leave_one_out = "person")))
  s <- summary(sim, "influence")
  stopifnot(all(s$Facet == "Criterion"), any(s$Omissions > 0), all(s$Omissions == 24 * s$BaselineProvided))
  args$criterion_contrasts <- NULL
  stopifnot(inherits(try(do.call(simulate_rating_designs, c(args, list(leave_one_out = "shared"))),
                         silent = TRUE), "try-error"))
}
