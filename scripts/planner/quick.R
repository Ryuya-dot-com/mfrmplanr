# These tests are shipped in the source archive and do not fit any models.
for (test in c("release-scope", "rating-choices", "group-overlap")) {
  check(test, {
    path <- system.file("tests", paste0(test, ".R"), package = "mfrmplanr", mustWork = TRUE)
    sys.source(path, envir = new.env(parent = globalenv()))
  })
}
check("roster counts and invalid inputs", {
  g <- create_candidate_grid(c(20L, 40L), 4L, topology = "spiral", budget = 60)
  audit <- summary(g)
  stopifnot(identical(audit$WithinBudget, c(TRUE, FALSE)),
            all(audit$RatingCells == 2L * c(20L, 40L)),
            rejects(create_rating_design(10, 2, raters_per_examinee = 3)),
            rejects(create_candidate_grid(10.5, 2)))
})
check("required engine", stopifnot(package_version(getNamespaceVersion("mfrmr")) >= "0.4.7"))
