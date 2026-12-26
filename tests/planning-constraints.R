library(mfrmplanr)
rejects <- function(x) inherits(try(x, silent = TRUE), "try-error")
g <- suppressWarnings(create_candidate_grid(30, 3))
stopifnot("P30_R3_spiral2" %in% names(g$designs), "panel_share" %in% g$excluded_grid$Topology,
          rejects(create_candidate_grid(10, 2, raters_per_examinee = 3, topology = "spiral")),
          rejects(create_candidate_grid(10, 2, connected = "TRUE")),
          rejects(create_candidate_grid(10, 4, anchor_examinees = 11, topology = "anchor")))
g <- suppressWarnings(create_candidate_grid(10, 4, anchor_examinees = c(2,11), topology = "anchor"))
stopifnot(g$grid_spec$AnchorExaminees == 2, g$excluded_grid$AnchorExaminees == 11)
d <- data.frame(Person = c(1,1,2,2,3), Rater = c("A","B","A","C","C"))
obs <- transform(d, Score = c(0,0,1,1,2))
z <- audit_scoring_progress(d, obs)
stopifnot(z$raters$MeanScore[1] == .5, z$raters$ComponentsAfterRemoval[1] == 2,
          z$raters$NewlyUnassigned[3] == 1,
          rejects(audit_scoring_progress(d, transform(obs, Score = factor(Score)))),
          rejects(audit_scoring_progress(d, transform(obs, Person = 4))),
          rejects(suggest_bridge_assignments(d, transform(obs, Rater = "unknown"))))
r <- rbind(transform(d, Criterion = "x"), transform(d, Criterion = "y"))
a <- audit_scoring_progress(r, transform(r[-1,], Score = 1))
stopifnot(a$overview$CompletedCells == 9, a$overview$CompletedAssignments == 5,
          a$overview$PlannedCells == 10, sum(!a$cells$.recorded) == 1)
for (caps in list(c(A=3,B=3,B=3), c(A=3,B=3,D=3), c(A=3,B=3), c(A=NA,B=3,C=3)))
  stopifnot(rejects(suggest_bridge_assignments(d, n_add = 1, rater_capacity = caps)))
m <- matrix(TRUE, 3, 3, dimnames = list(c("p1","p1","p3"),paste0("r",1:3)))
stopifnot(rejects(optimize_rating_design(3,3,2, allowed_raters = m)),
          rejects(optimize_rating_design(3,3,2, rater_capacity = c(r1=3,r2=3,bad=3))))
# Two fully separated components, each satisfying all margins, cannot be connected.
m <- outer(rep(1:2, each = 2), rep(1:2, each = 2), "==")
stopifnot(rejects(optimize_rating_design(4,4,2, allowed_raters = m, max_swaps = 0L)))
stopifnot(rejects(plan_intervention_power(12, design_type = "paired_pre_post", nsim = 1)))
run <- function() plan_intervention_power(12, n_raters = 3, raters_per_examinee = 2,
    panel_confounded = TRUE, bridge_examinees = c(0,24,28), nsim = 2L, seed = 207)
x <- run()
stopifnot(identical(run()$monte_carlo_runs, x$monte_carlo_runs),
          all(x$summary$Raters == 4), all(x$summary$RequestedRaters == 3),
          all(x$summary$BridgeExaminees == c(0,24,24)), x$summary$RequestedBridgeExaminees[3] == 28,
          nrow(x$monte_carlo_runs) == 18, nrow(x$monte_carlo_counts) == 9)
for (i in seq_len(nrow(x$monte_carlo_counts))) {
  s <- x$monte_carlo_counts[i, ]
  r <- subset(x$monte_carlo_runs, Condition == s$Condition & Method == s$Method)
  stopifnot(nrow(r) == s$Planned, s$Testable == sum(is.finite(r$PValue)),
            s$Rejected == sum(r$PValue < x$settings$alpha, na.rm=TRUE),
            s$RejectedPerPlanned == s$Rejected / 2)
  if (s$Condition == 1) stopifnot(!s$Attempted, all(r$Reason == "no_panel_link"))
}
