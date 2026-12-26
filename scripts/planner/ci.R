# Run from the workspace containing the two pinned checkouts.
sha256 <- function(path) digest::digest(file = path, algo = "sha256", serialize = FALSE)
revision <- function(path, ref) {
  x <- system2("git", c("-C", path, "rev-parse", ref), stdout = TRUE)
  stopifnot(length(x) == 1L, grepl("^[0-9a-f]{40}$", x))
  x
}
commit <- revision("planner", "HEAD")
engine <- revision("engine", "HEAD")
stopifnot(identical(commit, Sys.getenv("GITHUB_SHA")),
          identical(engine, Sys.getenv("MFRMR_SHA")))
desc <- read.dcf("planner/DESCRIPTION")
version <- unname(desc[1, "Version"])
cell <- Sys.getenv("CELL")
timed <- identical(cell, "windows-cran-timing")
stopifnot(nzchar(cell), dir.create("results"),
          Sys.getenv("NOT_CRAN") == if (cell == "ubuntu-release") "true" else "false")
out <- normalizePath("results", winslash = "/")
file <- function(...) file.path(out, ...)
deps <- trimws(gsub("\\([^)]*\\)", "", unlist(strsplit(
  desc[1, c("Imports", "Suggests", "Enhances")], ","))))
packages <- unique(c(deps, "codetools", "rcmdcheck", "pkgbuild", "digest", "testthat", "jsonlite", "RSpectra",
                     if (timed) "V8"))
versions <- vapply(packages, function(pkg) as.character(packageVersion(pkg)), "")
write.csv(data.frame(Package = packages, Version = unname(versions)),
          file("dependency-versions.csv"), row.names = FALSE)
stopifnot(all(vapply(deps, requireNamespace, logical(1), quietly = TRUE)),
          versions[["mfrmr"]] == read.dcf("engine/DESCRIPTION")[1, "Version"],
          normalizePath(getNamespaceInfo(asNamespace("mfrmr"), "path")) ==
            normalizePath("engine-library/mfrmr"),
          all(c("additional_plan", "calibration_reps") %in%
                names(formals(mfrmr::classification_table))))
writeLines(capture.output(sessionInfo()), file("session-info.txt"))

if (timed) {
  stopifnot(.Platform$OS.type == "windows")
  Sys.setenv("_R_CHECK_TIMINGS_" = "0", "_R_CHECK_DONTTEST_EXAMPLES_" = "true")
  tools <- Sys.which(c("pdflatex", "makeindex", "kpsewhich"))
  stopifnot(all(nzchar(tools)))
  styles <- paste0(c("inconsolata", "times", "helvet", "courier", "fancyvrb", "microtype"), ".sty")
  files <- system2(tools[["kpsewhich"]], styles, stdout = TRUE)
  stopifnot(length(files) == length(styles), all(file.exists(files)))
}

started <- proc.time()
tarball <- pkgbuild::build(path = "planner", dest_path = out, binary = FALSE,
  vignettes = TRUE, manual = FALSE, args = c("--no-manual", "--compact-vignettes=gs+qpdf"),
  quiet = FALSE)
build_time <- proc.time() - started
tests <- list.files("planner/tests", pattern = "[.]R$")
stopifnot(length(tests) > 0L, all(file.path("mfrmplanr", "tests", tests) %in%
                                   utils::untar(tarball, list = TRUE)))
args <- if (timed) c("--as-cran", "--timings") else c("--no-manual", "--run-donttest")
check <- rcmdcheck::rcmdcheck(path = tarball, args = args, build_args = character(),
                            check_dir = file("check"), error_on = "never")
root <- file("check", "mfrmplanr.Rcheck")
log <- file.path(root, "00check.log")
lines <- readLines(log, warn = FALSE)
status <- grep("^Status:", lines, value = TRUE)
outputs <- file.path(root, "tests", paste0(tests, "out"))
passed <- file.exists(outputs) & file.size(outputs) > 0
write.csv(data.frame(Test = tests, OutputPresent = passed), file("tests.csv"), row.names = FALSE)
# Check the output as well as the presence of the example in the source.
examples <- readLines(file.path(root, "mfrmplanr-Ex.Rout"), warn = FALSE)
ran_examples <- all(vapply(c("calibration_reps = 199L", "FractionNegative", "same_roster(300L",
                            "same_roster(60L", "TrajectoryRMSE_Drift", "maxit = 300L"),
                          function(token) any(grepl(token, examples, fixed = TRUE)), logical(1)))
complete <- "* DONE" %in% lines && length(status) == 1L && ran_examples && all(passed) &&
  !length(list.files(file.path(root, "tests"), pattern = "[.]Rout[.]fail$"))
receipt <- list(Contract = "mfrmplanr_check_v1", Cell = cell,
  CandidateGitCommit = commit, CandidateGitTree = revision("planner", "HEAD:"),
  PackageVersion = version, EngineGitCommit = engine, EngineGitTree = revision("engine", "HEAD:"),
  EngineVersion = versions[["mfrmr"]], SourceTarballSHA256 = sha256(tarball),
  CheckLogSHA256 = sha256(log), CheckComplete = complete, Status = status,
  CheckProfile = if (timed) "cran-timing" else "standard", Tests = tests,
  Errors = length(check$errors), Warnings = length(check$warnings), Notes = length(check$notes))
saveRDS(receipt, file("release-check-receipt.rds"))
print(receipt)
if (timed) {
  source("engine/inst/validation/release-readiness.R")
  timing <- mfrmr_release_readiness_check_timing(lines, check$duration)
  phases <- attr(timing, "phases")
  # The engine's default gate requires its vignettes. This package has none.
  required <- c("R code for possible problems", "examples", "examples with --run-donttest",
                "tests", "PDF version of manual", "HTML version of manual")
  if (dir.exists("planner/vignettes")) required <- c(required, "re-building of vignette outputs")
  install <- grep("^whether package .*mfrmplanr.* can be installed$", phases$Phase)
  timing$RequiredPhasesTimed <- !anyDuplicated(phases$Phase) &&
    "CRAN incoming feasibility" %in% phases$Phase &&
    all(required %in% phases$Phase[phases$Passed]) &&
    length(install) == 1L && phases$Passed[install]
  timing$UnderTenMinutes <- NULL
  timing$Under480Seconds <- timing$RequiredPhasesTimed &&
    is.finite(timing$CheckElapsedUpper) && timing$CheckElapsedUpper < 480
  write.csv(phases, file("check-phases.csv"), row.names = FALSE)
  write.csv(timing, file("check-timing.csv"), row.names = FALSE)
  saveRDS(list(Commit = commit, Tree = receipt$CandidateGitTree, EngineGitCommit = engine,
    TarballSHA256 = receipt$SourceTarballSHA256, Profile = receipt$CheckProfile,
    CheckArgs = args, BuildTime = build_time, CheckCommandElapsed = check$duration,
    Timing = timing, Errors = check$errors, Warnings = check$warnings, Notes = check$notes,
    Platform = Sys.info(), Versions = versions,
    Environment = Sys.getenv(c("NOT_CRAN", "_R_CHECK_TIMINGS_", "_R_CHECK_DONTTEST_EXAMPLES_",
      "_R_CHECK_FORCE_SUGGESTS_", "OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS",
      "VECLIB_MAXIMUM_THREADS"))), file("check-timing.rds"))
  print(phases)
  print(timing)
  stopifnot(isTRUE(timing$Under480Seconds))
}
stopifnot(complete, !length(check$errors), !length(check$warnings),
          grepl("^Status: (OK|[0-9]+ NOTEs?)$", status),
          identical(receipt$SourceTarballSHA256, sha256(tarball)),
          identical(receipt$CheckLogSHA256, sha256(log)))
