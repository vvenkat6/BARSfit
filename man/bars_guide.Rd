\name{bars_guide}
\alias{bars_guide}
\alias{bars_example}
\title{Walk through fitting and scoring at the console}
\description{Select columns and adjustment rules at an interactive R prompt.
Use a small synthetic dataset to try the workflow.}
\usage{
bars_example()
bars_guide(data, recipe = NULL)
}
\arguments{
\item{data}{Long data frame. Outcomes must use 0, 1 or missing.
Provide complete numeric or logical eligibility flags for optional row filters.}
\item{recipe}{A saved recipe from an earlier run. Omit for console prompts.}
}
\details{
Enter column names or numbers, using commas for lists. The guide supports
additive predictors. For interactions use \code{\link{bars_adjustment}}.
Blank eligibility prompts select all rows for that stage. Enter coefficients
on the requested scale, choose estimate to fit a log-binomial model, or
choose none for raw scores. A blank coefficient cancels entry.
For a saved recipe, the priors are re-estimated on the supplied data while
the saved risk coefficients stay fixed, including previously learned ones.
Use \code{\link{bars_score}} to keep both the priors and the coefficients fixed.
A recipe includes column names, levels, reference values and model settings.
Review these before sharing.
}
\value{bars_example gives 120 synthetic rows. bars_guide returns a
\code{\link{bars_run}} result with an additional recipe element.}
\examples{
d <- bars_example()
result <- bars_run(d, "person", "occasion", "event")
result$audit
if (interactive()) {
  guided <- bars_guide(d)
  repeated <- bars_guide(d, guided$recipe)
}
}
