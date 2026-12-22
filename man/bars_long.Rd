\name{bars_long}
\alias{bars_long}
\title{Reshape one row per person into ordered occasion records}
\description{Stack matching columns across repeated slots without dropping
missing observations or changing the original slot numbers.}
\usage{
bars_long(data, id, measures, keep = NULL)
}
\arguments{
\item{data}{Wide data frame with a unique, nonmissing identifier per person.}
\item{id}{Name of the identifier column.}
\item{measures}{Named list of equal-length character vectors. Each name
identifies an output measure. Supply its source columns in slot order.
Use consistent vector types and attributes within each measure, including
factor levels. Plain integers and doubles may be combined.}
\item{keep}{Optional names of person-level columns to repeat unchanged.}
}
\value{A data frame containing the ID, integer \code{occasion} from one
through the number of slots, retained fields and measures. Rows follow
input person order and then slot order.}
\details{Every slot is preserved, including all-missing gaps. A missing report
does not establish that an occasion never occurred. If a reliable count
identifies unused trailing slots, filter by that count. Resolve missing
counts explicitly. Mark excluded people using their IDs across every row.
The column name \code{occasion} is reserved.}
\examples{
wide <- data.frame(person = c("B", "A"), total = c(3L, 2L),
                   y1 = c(1, 0), y2 = c(NA, 1), y3 = c(0, NA))
long <- bars_long(wide, "person", list(y = c("y1", "y2", "y3")), keep = "total")
stopifnot(!anyNA(long$total))
actual <- long[long$occasion <= long$total, ]
excluded_ids <- "A"
actual$eligible <- !is.element(actual$person, excluded_ids)
bars_history(actual, "person", "occasion", "y", eligible = actual$eligible)
}
\seealso{\code{\link{bars_history}}, \code{\link{bars_fit}}}
