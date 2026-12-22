\name{bars_fit}
\alias{bars_fit}
\alias{coef.bars_fit}
\alias{print.bars_fit}
\title{Estimate beta priors for one or more binary outcomes}
\description{Create lagged counts for each outcome separately and fit a beta prior
using the Beta Approach for Risk Summarization (BARS). Each outcome has its
own marginal likelihood. There is no assumption of independence between
outcomes for the purpose of producing separate point estimates.}
\usage{
bars_fit(data, id, occasion, outcomes, eligible = NULL,
         selection = c("first_observed", "original_slots", "all"),
         k = 2L, on_error = c("stop", "record"), ...)
\method{print}{bars_fit}(x, ...)
\method{coef}{bars_fit}(object, ...)
}
\arguments{
\item{data}{Long data frame with one row per person and occasion.}
\item{id}{Name of the person identifier column.}
\item{occasion}{Name of a numeric column giving within-person order.}
\item{outcomes}{Character vector of binary outcome column names. Recode other
values to zero, one or missing before fitting.}
\item{eligible}{Optional complete logical vector for all outcomes, or a named list
with a logical vector of length nrow(data) for each outcome.}
\item{selection}{See \code{\link{bars_history}} for selection order.}
\item{k}{Number of slots or observed records to retain. Ignored for all records.}
\item{on_error}{Stop by default. With \code{"record"}, a failed outcome gets
missing estimates and an explanatory status while other outcomes continue.}
\item{...}{Controls for \code{\link{bars_adaptive_grid}} in the fitter,
printing options for the print method, or unused in the coefficient method.}
\item{x, object}{A fitted bars_fit object.}
}
\details{The model assumes independent subjects with beta-distributed latent
probabilities and conditionally independent Bernoulli trials at a constant
subject-specific probability. Selection, missing observations and informative
continuation can change the distribution estimated. Use an explicit study
protocol. Create any composite outcome before calling this function.}
\value{A bars_fit object with a summary data frame, named fits, selection rule
and k. The patterns table groups subjects by their selected trial and event counts. The coefficient method returns a matrix. Printing returns x invisibly.}
\references{Diaz-Santana MV, Rogers M, Weinberg CR (2025).
Beta Approach for Risk Summarization. \doi{10.1097/EDE.0000000000001880}.}
\examples{
d <- data.frame(id = rep(1:60, each = 2), slot = rep(1:2, 60),
                a = rep(c(0,0,0,0,0,0,0,1,1,0,1,1), 10))
d$b <- 1 - d$a
fit <- bars_fit(d, "id", "slot", c("a","b"))
coef(fit)
fit$fits$a$trace
}
