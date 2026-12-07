# Rscript pilot-halo-bias.R OUTPUT_DIRECTORY
library(mfrmplanr)

pilot_design <- function() {
  criteria <- sprintf("Cr%02d", 1:4)
  grid <- create_candidate_grid(c(120L, 240L), 6L, criteria, topology = "spiral", raters_per_examinee = 2L)
  p <- make_planning_parameters(grid, n_cat = 5L, seed = 20261203L)
  full <- grid$designs[[2L]]
  # Explicit row maps also identify the two raters scoring each person's four criteria.
  key <- function(d) paste(d$Person, d$Rater, d$Criterion, sep = "/")
  maps <- lapply(grid$designs, function(d) {
    rows <- match(key(d), key(full))
    ppl <- match(d$Person, unique(d$Person))
    slot <- as.integer(d$Rater != d$Rater[match(d$Person, d$Person)]) + 1L
    idx <- array(NA_integer_, c(max(ppl), 2L, length(criteria)))
    idx[cbind(ppl, slot, match(d$Criterion, criteria))] <- seq_len(nrow(d))
    stopifnot(!anyNA(rows), !anyNA(idx), length(idx) == nrow(d), !anyDuplicated(rows))
    list(design = d, rows = rows, idx = idx, persons = max(ppl), family = unique(d[c("Rater","Criterion")]))
  })
  target <- list(rater = "r3", criterion = "Cr02", shift = .75)
  edges <- data.frame(from = c("Ability","Cr01","Ability","Ability"), to = criteria, weight = 1)
  list(cells = full, maps = maps, parameters = p, people = unique(full$Person), raters = unique(full$Rater),
       severity = unname(p$rater_severity[full$Rater] + p$criterion_difficulty[full$Criterion]),
       target = target, target_rows = which(full$Rater == target$rater & full$Criterion == target$criterion),
       halo = bn_generating_model(halo_sd = .4),
       correlated = bn_generating_model(edges = edges, residual_sd = c(Cr01=.65, Cr02=.25, Cr03=0, Cr04=0)))
}

pilot_scores <- function(spec, seed, null_only) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  ability <- rnorm(length(spec$people))
  uniforms <- runif(nrow(spec$cells))
  base <- ability[match(spec$cells$Person, spec$people)] - spec$severity
  ordinal <- function(eta, u) mfrmplanr:::draw_rating_scale(eta, spec$parameters$thresholds, u) +
    spec$parameters$rating_min
  null <- ordinal(base, uniforms)
  if (null_only) return(cbind(null = null))
  offset <- function(model) mfrmplanr:::draw_bn_generating_offsets(model, spec$cells,
    spec$people, spec$raters, ability)$cell_offset
  halo_eta <- base + offset(spec$halo)
  halo <- ordinal(halo_eta, uniforms)
  shift <- function(scores, eta) {
    i <- spec$target_rows
    scores[i] <- ordinal(eta[i] - spec$target$shift, uniforms[i])
    scores
  }
  cbind(null = null, bias = shift(null, base), halo = halo, both = shift(halo, halo_eta),
        skills = ordinal(base + offset(spec$correlated), uniforms))
}

pilot_indicators <- function(fit, map, target) {
  result <- data.frame(Converged = FALSE, Ready = FALSE, Status = "fit_error",
    TargetP = NA_real_, TargetHolm = NA_real_, MinHolm = NA_real_, SameRater = NA_real_,
    OtherRater = NA_real_, Gap = NA_real_, TargetInfit = NA_real_, TargetOutfit = NA_real_,
    PanelFit = NA_real_, TargetFit = NA_real_)
  if (inherits(fit, "error")) {
    result$Status <- conditionMessage(fit)
    return(result)
  }
  result$Converged <- isTRUE(fit$converged)
  result$Ready <- isTRUE(fit$readiness$ready)
  if (!result$Ready) {
    result$Status <- "inference_not_ready"
    return(result)
  }
  # The batch engine may filter rows in general. This pilot requires complete paired panels.
  enc <- fit$encoding
  idx <- map$idx
  stopifnot(identical(enc$retained_data[c("Person","Rater","Criterion")], map$design),
            identical(as.integer(enc$retained_rows), seq_len(nrow(map$design))))
  steps_missing <- fit$rating_max - fit$rating_min + 1L - length(unique(enc$score0))
  cell <- mfrmplanr:::screen_bias_cells(fit, steps_missing, map$family, target)
  result$Status <- cell$status
  result$TargetP <- cell$target_p
  result$TargetHolm <- cell$target_holm
  result$MinHolm <- cell$min_holm
  z <- residuals(fit, type = "pearson")
  z1 <- matrix(z[idx[, 1L, ]], nrow = map$persons)
  z2 <- matrix(z[idx[, 2L, ]], nrow = map$persons)
  a <- rbind(z1, z2)
  same <- cor(a)
  other <- cor(a, rbind(z2, z1))
  pairs <- upper.tri(same)
  result$SameRater <- mean(same[pairs])
  result$OtherRater <- mean(other[pairs])
  result$Gap <- result$SameRater - result$OtherRater
  rs <- fit$facets[fit$facets$Facet == "Rater", ]
  row <- match(target$rater, rs$Level)
  result$TargetInfit <- rs$InfitMnSq[row]
  result$TargetOutfit <- rs$OutfitMnSq[row]
  values <- cbind(rs$InfitMnSq, rs$OutfitMnSq)
  if (all(is.finite(values) & values > 0)) result$PanelFit <- sqrt(mean(log(values)^2))
  if (all(is.finite(values[row, ]) & values[row, ] > 0)) result$TargetFit <- sqrt(mean(log(values[row, ])^2))
  result
}

pilot_batch <- function(spec, seeds, phase, threads = 2L) {
  generated <- lapply(seeds, function(seed) pilot_scores(spec, seed, phase != "test"))
  scenarios <- colnames(generated[[1L]])
  scores <- do.call(cbind, generated)
  ids <- data.frame(Phase = phase, Seed = rep(seeds, each = length(scenarios)),
                    Scenario = rep(scenarios, times = length(seeds)))
  results <- lapply(spec$maps, function(m) {
    calibrate <- function(columns) mfrmr::mfrm_batch_fit(m$design, person = "Person",
      facets = c("Rater","Criterion"), score = "Score", score_matrix = scores[m$rows,columns,drop=FALSE],
      method = "MML", population_formula = ~ 1, person_score = "EAP", rating_min = 1L, rating_max = 5L,
      bias_facets = c("Rater","Criterion"), threads = threads)
    fits <- tryCatch(calibrate(seq_len(ncol(scores))), error = identity)
    if (inherits(fits, "error")) fits <- lapply(seq_len(ncol(scores)), function(j)
      tryCatch(calibrate(j)[[1L]], error = identity))
    indicators <- lapply(fits, pilot_indicators, map = m, target = spec$target)
    cbind(Persons = m$persons, ids, do.call(rbind, indicators))
  })
  do.call(rbind, unname(results))
}

pilot_study <- function(out) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(out, "replicates.csv")
  saved <- if (file.exists(path)) read.csv(path) else NULL
  spec <- pilot_design()
  phases <- list(scale = 310000L + 1:40, calibration = 410000L + 1:79, test = 510000L + 1:40)
  for (phase in names(phases)) {
    seeds <- phases[[phase]]
    if (!is.null(saved)) {
      counts <- table(saved$Seed[saved$Phase == phase])
      stopifnot(all(counts == if (phase == "test") 10L else 2L),
                !anyDuplicated(saved[c("Phase","Seed","Scenario","Persons")]))
      seeds <- setdiff(seeds, as.integer(names(counts)))
    }
    # At most ten fit objects per design and batch, regardless of the full run length.
    chunk <- if (phase == "test") 2L else 10L
    for (ids in split(seeds, ceiling(seq_along(seeds) / chunk))) {
      saved <- rbind(saved, pilot_batch(spec, ids, phase))
      pending <- tempfile(tmpdir = out)
      write.csv(saved, pending, row.names = FALSE)
      stopifnot(file.rename(pending, path))
    }
  }
  saved
}

pilot_summary <- function(records, out) {
  rate <- function(flags, name) {
    ok <- is.finite(flags)
    events <- sum(flags[ok])
    n <- sum(ok)
    ci <- if (n) binom.test(events, n)$conf.int else c(NA_real_, NA_real_)
    setNames(list(n, events, if (n) events/n else NA_real_, ci[1L], ci[2L],
                  events/length(flags)), paste0(name, c("Available","Events","Rate","Lower","Upper","PerPlanned")))
  }
  change <- function(base, added, name) {
    ok <- !is.na(base) & !is.na(added)
    delta <- as.integer(added[ok]) - as.integer(base[ok])
    n <- length(delta)
    gain <- sum(delta > 0); loss <- sum(delta < 0)
    # Simultaneous exact bounds for the two discordant probabilities.
    ci <- function(k) if (n) binom.test(k, n, conf.level = .975)$conf.int else c(NA_real_, NA_real_)
    a <- ci(gain); b <- ci(loss)
    setNames(list(n, gain, loss, if (n) mean(delta) else NA_real_, sd(delta)/sqrt(n),
                  max(-1, a[1L]-b[2L]), min(1, a[2L]-b[1L])),
             paste0(name, c("Pairs","Gained","Lost","Difference","MCSE","Lower","Upper")))
  }
  thresholds <- list()
  by_size <- lapply(split(records, records$Persons), function(d) {
    d$TargetEvidence <- -log10(pmax(d$TargetP, .Machine$double.xmin))
    for (metric in c("TargetEvidence","TargetFit","Gap","PanelFit")) {
      u <- d[[metric]][d$Phase == "scale" & is.finite(d[[metric]])]
      stopifnot(length(u) > 1L, sd(u) > 0)
      d[[paste0("z", metric)]] <- (d[[metric]] - mean(u))/sd(u)
    }
    d$HaloResidual <- d$zGap
    d$HaloFit <- abs(d$zPanelFit)
    d$HaloCombined <- pmax(d$HaloResidual, d$HaloFit)
    d$CellOnly <- d$zTargetEvidence
    d$CellCombined <- pmax(d$CellOnly, abs(d$zTargetFit))
    scores <- c("HaloResidual","HaloFit","HaloCombined","CellOnly","CellCombined")
    for (name in scores) {
      values <- sort(d[[name]][d$Phase == "calibration" & is.finite(d[[name]])])
      n <- length(values)
      rank <- ceiling(.95 * (n + 1L))
      stopifnot(n >= rank)
      cutoff <- values[rank]
      thresholds[[length(thresholds)+1L]] <<- data.frame(Persons = d$Persons[1L],
        Rule = name, AvailableCalibration = n, Order = rank, Cutoff = cutoff)
      d[[name]] <- d[[name]] > cutoff
    }
    test <- d[d$Phase == "test", ]
    do.call(rbind, lapply(split(test, test$Scenario), function(z) {
      null_cell <- z$Scenario[1L] %in% c("null","halo","skills")
      both_flags <- ifelse(is.finite(z$TargetHolm) & !is.na(z$HaloResidual),
                           z$TargetHolm < .05 & z$HaloResidual, NA)
      estimates <- c(rate(z$TargetHolm < .05, "TargetHolm"),
        rate(if (null_cell) z$MinHolm < .05 else rep(NA, nrow(z)), "FWER"),
        rate(both_flags, "BothFlags"),
        unlist(lapply(scores, function(name) rate(z[[name]], name)), recursive = FALSE),
        change(z$HaloResidual, z$HaloCombined, "HaloAddedFit"),
        change(z$CellOnly, z$CellCombined, "CellAddedFit"))
      if (!null_cell) estimates[c("FWERAvailable","FWEREvents","FWERPerPlanned")] <- rep(list(NA_real_), 3L)
      data.frame(Persons = z$Persons[1L], Scenario = z$Scenario[1L], Planned = nrow(z),
        Converged = sum(z$Converged), Ready = sum(z$Ready), as.data.frame(estimates))
    }))
  })
  summary <- do.call(rbind, by_size)
  write.csv(summary, file.path(out, "design-comparison.csv"), row.names = FALSE, na = "")
  write.csv(do.call(rbind, thresholds), file.path(out, "thresholds.csv"), row.names = FALSE)
  invisible(summary)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  stopifnot(length(args) == 1L)
  pilot_summary(pilot_study(args[1L]), args[1L])
}
