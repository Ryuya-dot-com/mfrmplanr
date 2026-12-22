old <- readRDS("legacy.rds")
check("read and rank public 0.3.0 result", {
  rank <- summary(old$sim, type = "ranking", min_person_r2 = .75, max_rater_rmse = .2)
  stopifnot(as.character(old$sim$provenance$mfrmplanr) == "0.3.0",
            identical(summary(old$sim), old$overview),
            identical(rank[names(old$rank)], old$rank))
})
check("replay stored rating cells", {
  record <- old$sim$contrast_intervals[1L, ]
  fit <- fit_design_replicate(old$sim, design = record$Design, replicate = record$Replicate)
  b <- coef(fit, type = "facets")
  stopifnot(isTRUE(record$Provided), abs(b["Rater:r2"] - b["Rater:r1"] - record$Estimate) < 1e-9)
})
check("existing seeded calls", {
  current <- if (file.exists("current.rds")) readRDS("current.rds") else fixture()
  fields <- c("Design", "Replicate", "Attempted", "Status", "PersonRMSE", "RaterRMSE")
  before <- old$sim$replicates[fields]
  after <- current$replicates[fields]
  stopifnot(nrow(after) == 12L, isTRUE(all.equal(before, after, tolerance = 1e-8)))
})
