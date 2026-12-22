\name{bars_history}
\alias{bars_history}
\title{Build lagged affected and unaffected counts}
\description{Construct prior counts after explicit eligibility and selection rules.}
\usage{
bars_history(data, id, occasion, outcome, eligible = NULL,
             selection = c("first_observed", "original_slots", "all"),
             k = 2L)
}
\arguments{
\item{data}{Long data frame with one row per person and occasion.}
\item{id}{Name of an identifier column.}
\item{occasion}{Name of a numeric occasion column. Ties within a person are rejected.}
\item{outcome}{A single column name. Selected observations must be binary.}
\item{eligible}{Logical mask with no missing values, one entry per row.}
\item{selection}{After eligibility, first_observed skips missing outcomes then
takes the first k. original_slots keeps positive integer slots at most k then
skips missing outcomes. all keeps all observed outcomes.}
\item{k}{Positive integer cutoff. Ignored for all records.}
}
\value{Data frame containing original row index, outcome y, prior affected
count n1 and prior unaffected count n0. Rows are grouped by identifier in order
of first appearance, then sorted by occasion. Missing outcomes contribute nothing.
The current outcome never contributes to its own prior counts.}
\examples{
d <- data.frame(id = c(3,3,3), slot = 1:3, event = c(NA,1,0))
bars_history(d, "id", "slot", "event")
bars_history(d, "id", "slot", "event", selection = "original_slots")
}
