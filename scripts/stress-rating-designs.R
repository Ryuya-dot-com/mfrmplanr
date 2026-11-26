# Run explicitly, outside package checks. Arguments: mode, output directory.
# Configure R_LIBS with the intended installed mfrmr and mfrmplanr versions.
args <- commandArgs(TRUE)
mode <- match.arg(args[1L], c("large", "facets"))
out <- args[2L]
dir.create(out, recursive = TRUE, showWarnings = FALSE)
stopifnot(utils::packageVersion("mfrmr") >= "0.3.2")
library(mfrmplanr)
writeLines(capture.output(sessionInfo()), file.path(out, paste0(mode, "-session.txt")))
set.seed(261126)
measure <- function(name, expr) {
  warnings <- character()
  start <- proc.time()[[3L]]
  value <- tryCatch(withCallingHandlers(force(expr), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
  }), error = function(e) e)
  result <- list(name = name, elapsed = proc.time()[[3L]] - start,
                 error = if (inherits(value, "error")) conditionMessage(value) else NULL,
                 warnings = unique(warnings), value = if (!inherits(value, "error")) value)
  saveRDS(result, file.path(out, paste0(name, ".rds")))
  cat(name, "seconds", result$elapsed, "error", result$error, "\n"); flush.console()
  result$value
}
if (mode == "large") {
  designs <- lapply(c(2L, 4L), function(k) {
    person <- rep(seq_len(5000L), each = k)
    rater <- ((person - 1L) + rep(seq_len(k) - 1L, 5000L)) %% 800L + 1L
    pairs <- data.frame(Person = sprintf("P%04d", person), Rater = sprintf("R%03d", rater))
    merge(pairs, data.frame(Criterion = paste0("C", 1:7)), by = NULL)
  })
  names(designs) <- c("double", "quadruple")
  saveRDS(designs, file.path(out, "large-designs.rds"))
  comparison <- measure("large-audit", compare_rating_designs(designs))
  stopifnot(identical(comparison$overview$RatingCells, c(70000L, 140000L)),
            all(comparison$overview$Components == 1L),
            all(comparison$overview$Raters == 800L))
  print(summary(comparison))
  # One replication is a capacity probe, not a Monte Carlo accuracy study.
  measure("large-simulation", simulate_rating_designs(comparison,
    thresholds = c(-1, 0, 1),
    rater_severity = setNames(seq(-.6, .6, length.out = 800), sprintf("R%03d", 1:800)),
    criterion_difficulty = setNames(seq(-.3, .3, length.out = 7), paste0("C", 1:7)), nsim = 1L))
} else {
  for (total_facets in c(10L, 60L, 255L)) {
    # Person counts as one facet; each remaining facet has two varying levels.
    # All vary within people, avoiding duplicated or person-confounded columns.
    n <- 4096L; p <- total_facets - 1L
    x <- matrix(sample(c(-1, 1), n * p, replace = TRUE), n, p)
    stopifnot(qr(cbind(1, x))$rank == p + 1L)
    dat <- data.frame(Person = rep(sprintf("P%03d", 1:512), each = 8))
    facets <- sprintf("F%03d", seq_len(p))
    dat[facets] <- lapply(seq_len(p), function(j) ifelse(x[, j] == -1, "a", "b"))
    theta <- rnorm(512)
    effect <- rep(.3 / sqrt(p), p)
    eta <- rep(theta, each = 8) - as.vector(x %*% effect)
    prob <- exp(outer(eta, 0:3) - rep(c(0, -1, -1, 0), each = n))
    prob <- prob / rowSums(prob)
    u <- runif(n)
    dat$Score <- rowSums(u > t(apply(prob, 1, cumsum))[, 1:3])
    saveRDS(list(data = dat, theta = theta, effects = effect),
            file.path(out, paste0("facets-", total_facets, "-data.rds")))
    measure(paste0("facets-", total_facets), {
      fit <- mfrmr::fit_mfrm(dat, "Person", facets, "Score", method = "MML",
                             rating_min = 0, rating_max = 3)
      list(summary = summary(fit), coefficients = coef(fit), fit_bytes = as.numeric(object.size(fit)))
    })
    gc()
  }
}
