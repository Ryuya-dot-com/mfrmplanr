library(mfrmplanr)

if (requireNamespace("mfrmr", quietly = TRUE) && "mfrm_contrasts" %in% getNamespaceExports("mfrmr")) {
  weights <- list(between = c(r1 = -.5, r2 = -.5, r3 = .5, r4 = .5),
                  within = c(r1 = 1, r2 = -1, r4 = 0))
  args <- list(thresholds = c(-1, 0, 1), criterion_difficulty = c(A = -.3, B = 0, C = .3),
    rater_severity = c(r1 = -.6, r2 = -.2, r3 = .2, r4 = .6), rater_contrasts = weights,
    nsim = 3L, seed = 42, method = "JML", interval_level = .90)
  compare_replay <- function(sim, design, replicate) {
    fit <- fit_design_replicate(sim, design, replicate)
    direct <- getExportedValue("mfrmr", "mfrm_contrasts")(fit, weights, "Rater", level = .90)$estimates
    planned <- sim$contrast_intervals
    rows <- planned[planned$Design == design & planned$Replicate == replicate, ]
    cols <- c("Contrast", "Status", "Estimate", "SE", "Lower", "Upper",
              "SharedPersons", "JMLInformativeSharedPersons", "LinkBasis")
    cols <- intersect(cols, names(direct))
    stopifnot(isTRUE(all.equal(rows[cols], direct[cols], check.attributes = FALSE, tolerance = 1e-8)))
  }
  args$comparison <- compare_rating_designs(list(sparse = create_rating_design(40, 4, c("A", "B", "C"))))
  sparse <- do.call(simulate_rating_designs, args)
  for (i in 1:3) compare_replay(sparse, "sparse", i)
  boundary <- subset(sparse$contrast_intervals, Replicate == 2L)
  stopifnot(identical(boundary$Status, c("no_finite_contrast_mle", "contrast_invariant_covariance_unverified")),
            all(is.na(boundary[c("Estimate", "SE", "Lower", "Upper", "Covered")])),
            all(!boundary$Provided), all(summary(sparse, type = "contrasts")$Provided == 2L))

  panels <- expand.grid(Person = sprintf("p%02d", 1:40), Rater = names(args$rater_severity),
                        Criterion = c("A", "B", "C"), stringsAsFactors = FALSE)
  panels <- panels[(panels$Person <= "p20") == (panels$Rater %in% c("r1", "r2")), ]
  args$comparison <- compare_rating_designs(list(separate = panels))
  args$method <- c("JML", "MML", "CML")
  separate <- do.call(simulate_rating_designs, args)
  for (design in unique(separate$contrast_intervals$Design))
    for (i in 1:3) compare_replay(separate, design, i)
  rates <- summary(separate, type = "contrasts")
  between <- subset(rates, Design == "separate [JML]" & Contrast == "between")
  within <- subset(rates, Design == "separate [JML]" & Contrast == "within")
  stopifnot(between$Planned == 3L, between$Attempted == 3L, between$Provided == 0L,
            is.na(between$ConditionalCoverage), between$ProvidedAndCoveredRate == 0,
            within$Provided == 3L, all(rates$Attempted == 3L),
            all(rates$Provided[rates$Contrast == "within"] == 3L),
            all(rates$Provided[rates$Contrast == "between"] == 0L),
            all(!subset(separate$contrast_intervals, Design == "separate [MML]" & Contrast == "between")$WithinPersonSupport),
            all(is.na(separate$replicates$PersonRMSE)), all(is.na(separate$replicates$RaterRMSE)),
            all(subset(separate$contrast_intervals, Design == "separate [JML]" & Contrast == "between")$Status ==
                  "unidentified_contrast"))

  # Dropout removes a required rater in one replicate, then missing cells sever the bridge in another.
  bridge <- panels[panels$Person == "p20" & panels$Rater == "r2", ]
  bridge$Rater <- "r3"
  args$comparison <- compare_rating_designs(list(bridge = rbind(panels, bridge)))
  args$method <- "JML"
  args$cell_missing <- .55
  args$rater_dropout <- .16
  args$replicate_ids <- c(6L, 8L)
  args$nsim <- 2L
  missing <- do.call(simulate_rating_designs, args)
  stopifnot(identical(missing$contrast_intervals$Status,
    c("unobserved_contrast_level", "provided", "unidentified_contrast", "provided")),
    identical(subset(missing$contrast_intervals, Replicate == 8L)$SharedPersons, c(0L, 14L)))
  compare_replay(missing, "bridge", 8L)
  args$cell_missing <- 1
  empty <- do.call(simulate_rating_designs, args)
  stopifnot(all(!empty$contrast_intervals$Attempted), all(!empty$contrast_intervals$Provided),
            all(empty$contrast_intervals$Status == "no_observed_ratings"))

  args$cell_missing <- args$rater_dropout <- 0
  args$model <- "PCM"
  args$thresholds <- list(A = c(-1, 0, 1), B = c(-1, 0, 1), C = c(0, 1, 1000))
  args$criterion_contrasts <- list(A_B = c(A = 1, B = -1))
  unsupported <- do.call(simulate_rating_designs, args)
  stopifnot(all(unsupported$replicates$MissingStepCategories > 0),
            all(unsupported$contrast_intervals$Status == "missing_step_categories"),
            all(is.na(unsupported$contrast_intervals$Covered)))
}
