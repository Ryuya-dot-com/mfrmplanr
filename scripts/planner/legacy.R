# Only the old package is on the planner library path in this process.
check("create public 0.3.0 result", {
  sim <- fixture()
  rank <- summary(sim, type = "ranking", min_person_r2 = .75, max_rater_rmse = .2)
  stopifnot(nrow(rank) == 4L, nrow(sim$replicates) == 12L)
  saveRDS(list(sim = sim, rank = rank, overview = summary(sim)), "legacy.rds")
})
