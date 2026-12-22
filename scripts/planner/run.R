# The workspace launcher passes the exact libraries and versions for this process.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 5L)
scope <- args[1]
if (scope == "quick") .libPaths(args[2], include.site = FALSE)
verify <- function(pkg, lib, version) {
  path <- getNamespaceInfo(loadNamespace(pkg), "path")
  stopifnot(identical(normalizePath(path), normalizePath(file.path(lib, pkg))),
            as.character(getNamespaceVersion(pkg)) == version)
  cat(pkg, version, "\n")
}
cat(R.version.string, R.version$platform, "\n")
verify("mfrmplanr", args[2], args[3])
library(mfrmplanr)
if (scope != "quick") verify("mfrmr", args[4], args[5])
pdf(NULL)
passed <- failed <- 0L
check <- function(label, expr) {
  tryCatch({
    force(expr)
    passed <<- passed + 1L
    cat("PASS", label, "\n")
  }, error = function(e) {
    failed <<- failed + 1L
    cat("FAIL", label, "-", conditionMessage(e), "\n")
  })
}
expect <- function(ok, ...) if (!isTRUE(ok)) stop(..., call. = FALSE)
rejects <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
fixture <- function() {
  plans <- create_candidate_grid(c(20L, 40L), 4L, criteria = sprintf("Cr%02d", 1:3),
                                 topology = "spiral", raters_per_examinee = 2L)
  params <- make_planning_parameters(plans, n_cat = 4L, facet_sds = c(Criterion = .3),
                                     rater_sd = .4, seed = 2026L)
  do.call(simulate_rating_designs, c(list(comparison = plans, nsim = 3L, replicate_ids = c(2L, 4L, 8L),
    method = c("MML", "CML"), seed = 2026L, rater_contrasts = list(diff = c(r1 = -1, r2 = 1)),
    keep_scores = TRUE), params))
}
source(paste0(scope, ".R"), local = new.env(parent = globalenv()))
cat(sprintf("%s: %d passed, %d failed\n", scope, passed, failed))
if (failed || !passed) quit(status = 1L)
cat(sprintf("COMPLETE %s\n", scope))
