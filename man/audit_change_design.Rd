\name{audit_change_design}
\alias{audit_change_design}
\title{Audit planned changes between two rating occasions}
\description{Evaluate the named targets from a shared two-occasion change definition under the planned assignment or selected subsets.}
\usage{
audit_change_design(design, rows = NULL)
}
\arguments{
\item{design}{A design from \code{mfrmr::mfrm_change_design()}, available in development builds exporting that function.}
\item{rows}{Optional logical vector aligned with the design rows or a named list of such vectors. Use them to model an absent rater or a missed session.}
}
\value{One row per scenario and contrast with the number of retained rating rows and unique links, structural estimability and a status. Missing target levels have status \code{unobserved_contrast_level}; a contrast spanning unrelated components has status \code{unidentified_contrast} when the weights do not cancel within each component.}
\details{The audit is for the two prepared facets with freely estimated locations and no external fixed anchors. It uses the existing bipartite component and contrast audit. Additional facets, imposed constraints, category extremes or a finite-sample confidence interval are not evaluated. Rows are selected without redefining target membership or weights. When fitting criteria separately, audit each criterion's roster.}
\examples{
if (requireNamespace("mfrmr", quietly = TRUE) &&
    "mfrm_change_design" \%in\% getNamespaceExports("mfrmr")) {
  d <- expand.grid(tape = letters[1:3], judge = 1:2, visit = c("T1","T2"))
  plan <- mfrmr::mfrm_change_design(d, "judge", "tape", "visit", c("T1","T2"))
  audit_change_design(plan, list(full = rep(TRUE,nrow(d)), absent = d$judge != 1))
}
}
