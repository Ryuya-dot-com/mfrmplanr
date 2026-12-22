# The reviewed set includes method signatures, not a fixed maximum export count.
check("public functions and S3 registrations", {
  ns <- asNamespace("mfrmplanr")
  methods <- getNamespaceInfo(ns, "S3methods")
  functions <- sort(getNamespaceExports(ns))
  cat(length(functions), "exports,", nrow(methods), "S3 registrations\n")
  symbols <- c(functions, sort(methods[, 3]))
  signature <- vapply(symbols, function(nm) {
    f <- get(nm, envir = ns, inherits = FALSE)
    stopifnot(is.function(f))
    paste(names(formals(f)), collapse = ",")
  }, character(1))
  for (i in seq_len(nrow(methods))) {
    method <- getS3method(methods[i, 1], methods[i, 2], envir = ns)
    stopifnot(identical(method, get(methods[i, 3], ns)))
  }
  actual <- paste(ifelse(symbols %in% methods[, 3], "S3", "export"), symbols, signature, sep = "\t")
  expected <- readLines("api.tsv")
  delta <- c(setdiff(expected, actual), setdiff(actual, expected))
  expect(!length(delta) && length(actual) == length(expected),
         "Review changed signatures:\n", paste(delta, collapse = "\n"))
})
check("saved contrasts and score predictions", {
  sim <- fixture()
  saveRDS(sim, "current.rds")
  saved <- readRDS("current.rds")
  rows <- saved$contrast_intervals
  stopifnot(identical(summary(saved), summary(sim)), nrow(rows) == 12L, all(rows$Provided),
            !anyDuplicated(rows[c("Design", "Replicate")]),
            setequal(rows$Replicate, c(2L, 4L, 8L)), length(unique(rows$Design)) == 4L)
  for (i in seq_len(nrow(rows))) {
    fit <- fit_design_replicate(saved, design = rows$Design[i], replicate = rows$Replicate[i])
    b <- coef(fit, type = "facets")
    V <- vcov(fit, facet = "Rater", se_type = "model")
    se <- sqrt(V["r2","r2"] + V["r1","r1"] - 2 * V["r1","r2"])
    p <- predict(fit, type = "probs")
    y <- predict(fit, type = "response")
    stopifnot(ncol(p) == 4L, nrow(p) == nobs(fit), length(y) == nobs(fit),
              length(residuals(fit)) == nobs(fit), all(p >= 0 & p <= 1),
              isTRUE(all.equal(y, fitted(fit))), all(is.finite(confint(fit, component = "facets"))))
    error <- max(abs(c(b["Rater:r2"] - b["Rater:r1"] - rows$Estimate[i], se - rows$SE[i],
                       rowSums(p) - 1, drop(p %*% as.numeric(colnames(p))) - y)))
    expect(error < 1e-9, rows$Design[i], " replicate ", rows$Replicate[i], " error ", error)
  }
  cat("Verified", nrow(rows), "fits across MML and CML\n")
})
