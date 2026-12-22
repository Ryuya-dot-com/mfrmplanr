d <- data.frame(Person = c("p1", "p1", "p2", "p2"), Rater = c("A", "B", "A", "C"))
limits <- c(A = 2, B = 1, C = 2)
for (order in list(1:4, 4:1)) {
  check(paste("bridge, row order", paste(order, collapse = "")), {
    out <- suggest_bridge_assignments(d[order, ], n_add = 1, rater_capacity = limits)
    proposal <- out$augmented_design
    stopifnot(nrow(proposal) == 5L, !anyDuplicated(proposal[c("Person","Rater")]),
              all(proposal$Rater %in% names(limits)))
    counts <- table(factor(proposal$Rater, levels = names(limits)))
    plans <- compare_rating_designs(list(base = d, proposal = proposal))
    tab <- summary(plans, type = "budget", reference = "base", rater_capacity = limits)
    expect(all(counts <= limits) && all(tab$Feasible),
           paste(names(limits), counts, "/", limits, collapse = ", "), " ", tab$Reason[2])
  })
}
check("named capacities by rater ID", {
  cap <- c(r3 = 3, r2 = 2, r1 = 1)
  for (v in list(rev(cap), cap)) {
    x <- optimize_rating_design(3, 3, 2, rater_capacity = v, seed = 201)
    loads <- table(factor(x$Rater, levels = names(cap)))
    expect(all(loads == cap), "r3/r2/r1 expected 3/2/1, got ", paste(loads, collapse = "/"))
  }
})
allowed <- matrix(TRUE, 3, 3, dimnames = list(paste0("p", 1:3), paste0("r", 1:3)))
check("eligibility by person and rater ID", {
  a <- allowed
  a[1, 1] <- FALSE
  for (m in list(a, a[3:1, ], a[, 3:1])) {
    x <- optimize_rating_design(3, 3, 2, allowed_raters = m, seed = 2026)
    expect(all(a[as.matrix(x[c("Person", "Rater")])]), "forbidden p1-r1 selected")
  }
})

# Omit exactly one of three raters per person. Any two remaining pairs intersect.
# Requiring all three raters to participate therefore ensures connectivity.
check("all 512 eligibility matrices against 27 assignments", {
  omit <- expand.grid(rep(list(1:3), 3))
  assignments <- lapply(seq_len(nrow(omit)), function(i) outer(as.integer(omit[i, ]), 1:3, "!="))
  classify <- function(bits) {
    a <- allowed
    a[] <- as.logical(intToBits(bits)[1:9])
    ok <- Filter(function(x) all(!x | a) && all(colSums(x) > 0), assignments)
    balanced <- any(vapply(ok, function(x) all(colSums(x) == 2), logical(1)))
    x <- tryCatch(optimize_rating_design(3, 3, 2, rater_capacity = rep(3, 3),
                  allowed_raters = a, seed = 2026, max_swaps = 0), error = identity)
    if (inherits(x, "error")) {
      result <- if (grepl("infeasible|no feasible", conditionMessage(x), ignore.case = TRUE))
        "infeasible" else "unexpected_error"
    } else {
      used <- a
      used[] <- FALSE
      used[as.matrix(x[c("Person", "Rater")])] <- TRUE
      result <- if (nrow(x) == 6 && any(vapply(ok, identical, logical(1), unname(used))))
        "valid" else "invalid"
    }
    c(truth = if (balanced) "balanced" else if (length(ok)) "unequal" else "impossible", result = result)
  }
  cases <- t(vapply(0:511, classify, c(truth = "", result = "")))
  print(table(cases[, "truth"], cases[, "result"]))
  possible <- cases[, "truth"] != "impossible"
  stopifnot(sum(possible) == 61L, sum(cases[, "truth"] == "balanced") == 34L)
  wrong <- which(cases[, "result"] != ifelse(possible, "valid", "infeasible"))
  expect(!length(wrong), length(wrong), " mismatches, first mask ", wrong[1] - 1L)
})

for (linked in c(TRUE, FALSE)) {
  check(paste("contrast estimability, linked =", linked), {
    design <- if (linked) expand.grid(Person = 1:12, Rater = c("A","B"), stringsAsFactors = FALSE) else
      data.frame(Person = 1:12, Rater = rep(c("A","B"), each = 6))
    g <- compare_rating_designs(list(test = design))
    p <- make_planning_parameters(g)
    errors <- lapply(c(1, 1e-7), function(k) {
      w <- list(diff = k * c(A = -1, B = 1))
      audit <- audit_scoring_progress(design, design, contrast_weights = w)$contrasts
      screen <- summary(screen_candidate_designs(g, params = p, method = "CML", rater_contrasts = w))
      se <- c(audit$RelativeSE_Current, screen$AnalyticalContrastSE)
      expect(identical(audit$IdentifiedNow, linked) && identical(screen$ContrastIdentified, linked),
             "multiplier ", k, ", audit ", audit$IdentifiedNow, ", screen ", screen$ContrastIdentified)
      if (linked) stopifnot(all(is.finite(se) & se > 0)) else stopifnot(all(is.na(se)))
      se / k
    })
    stopifnot(isTRUE(all.equal(errors[[1]], errors[[2]], tolerance = 1e-9)))
  })
}
g <- create_candidate_grid(24, 4, criteria = sprintf("Cr%02d", 1:3), topology = "spiral")
p <- make_planning_parameters(g, n_cat = 4, facet_sds = c(Criterion = .3))
s <- do.call(simulate_rating_designs, c(list(comparison = g, nsim = 3L, seed = 2026L,
     keep_scores = TRUE, rater_anchors = p$rater_severity, reference_plan = "equal_common"), p))
ranked <- function(...) summary(s, type = "ranking", ...)
for (target in list(list(cut = -1, cut_scale = "person", min_cut_accuracy = 1),
                    list(min_fair_coverage = 1))) {
  check(paste("fixed raters retain", tail(names(target), 1)), {
    before <- do.call(ranked, target)
    after <- do.call(ranked, c(target, list(max_rater_rmse = .3)))
    stopifnot(identical(before$Tier, "Shortfall"))
    expect(identical(before$Tier, after$Tier), "Shortfall became ", after$Tier)
  })
}
check("multiple cut scores must not silently select the first", {
  stopifnot(nrow(summary(s, type = "decisions", cuts = c(-1, 0), scale = "person")) == 2L,
            rejects(ranked(cut = c(-1, 0), cut_scale = "person", min_cut_accuracy = 1)))
})
check("budget passed to overview cannot be ignored", {
  x <- create_candidate_grid(30, 3, topology = "spiral", budget = 500)
  stopifnot(isTRUE(summary(x)$WithinBudget))
  result <- tryCatch(summary(x, budget = 1), error = identity)
  expect(inherits(result, "error") || isFALSE(result$WithinBudget), "60 cells accepted with budget 1")
})
