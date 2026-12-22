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
Blank optional eligibility prompts select all rows for that stage. Enter coefficients
on the requested scale, choose estimate to fit a log-binomial model, or
choose none for raw scores. A blank coefficient cancels entry.

At the first reference prompt for each adjusted outcome, enter a fixed
value for that predictor or choose one of two search methods. Both select
a whole observed profile and skip the remaining reference value prompts.

\code{:minimum} selects the profile with the lowest model risk across
eligible complete rows. With \code{estimate}, these are the rows used
by the log-binomial fit. With \code{rr} or \code{log_rr}, an optional
eligibility flag selects rows with complete predictors.

\code{:restricted_minimum} first asks for the optional model or base
adjustment eligibility flag, then requires a separate 0/1 reference pool
column. Only eligible complete rows flagged 1 can supply the reference.
The second flag leaves model fitting, prior estimation and scoring unchanged.
Prepare this column before starting the guide. Leaving it blank cancels entry.

Scoring may include lower-risk
rows outside that pool, so choose the rule for risk ratios below one
explicitly. Inspect \code{result$recipe$adjustment[[1]]$reference} and
\code{result$recipe$adjustment[[1]]$reference_info} for the first outcome.

For a saved recipe, the priors are re-estimated on the supplied data.
The risk coefficients and resolved reference profile remain fixed. Replay
only needs the original prior and scoring flags, if specified. The adjustment
and reference pool flags are retained as column names for documentation.
Use \code{\link{bars_score}} to keep both the priors and the coefficients fixed.
A recipe includes column names, levels, reference values and model settings.
An observed reference can be a unique combination of covariates.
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
