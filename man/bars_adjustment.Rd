\name{bars_adjustment}
\alias{bars_adjustment}
\alias{bars_learn}
\title{Specify or estimate log risk ratios for event weighting}
\description{Use a reference profile and log-link coefficients to define a
reusable event adjustment. Supply values directly, enter them at the console,
or estimate a log-binomial model on a specified training sample.}
\usage{
bars_adjustment(data, formula, reference, coefficients = NULL,
                scale = c("log_rr", "rr"),
                below_one = c("error", "cap", "allow"))

bars_learn(data, formula, reference, eligible = NULL,
           below_one = c("error", "cap", "allow"))
}
\arguments{
\item{data}{Long data frame containing the covariates and, for estimation,
a binary response.}
\item{formula}{One-sided for entry, for example \code{~ age + group}.
For learning, use a two-sided formula such as \code{event ~ age + group}.
Use plain numeric, logical or unordered categorical columns and the operators
+, * and colon. Prepare other transformations as columns first.}
\item{reference}{Named list giving one value for every covariate. The risk
at this profile is used as the denominator of the risk ratio.}
\item{coefficients}{Named numeric vector matching the design columns. Omit to
enter each coefficient in an interactive R session. A blank cancels. A supplied
intercept is ignored because it cancels from the risk ratio.}
\item{scale}{Use log_rr for log risk ratios and rr for positive risk ratios.
Use values matching the coding and units of the design.}
\item{below_one}{For affected observations with risk ratios below one, error
stops, cap sets the contribution to one, and allow retains the reciprocal,
which exceeds one. Allow requires the weighted denominator.}
\item{eligible}{Complete logical vector identifying the training rows for the
log-binomial fit. Rows with missing predictors or response are excluded from
that fit. Default uses all complete rows.}
}
\details{
The relative risk is \eqn{\exp((X-X_0)b)}, with design row X, reference
row X0 and log risk coefficients b. Treatment coding uses the first factor
level as the coding baseline even if the scoring reference differs. Character
columns are converted to factors. New levels are rejected. Convert logical
predictors to 0 or 1 when supplying external coefficients. Use log-risk effects,
not logistic or Cox coefficients. The implementation cannot infer the model
from a numeric coefficient vector.
\code{bars_learn} fits a working log-binomial model. Review convergence,
sample selection, reference and model assumptions before reusing it.
It does not estimate uncertainty for clustered data.
}
\value{A bars_adjustment object containing the predictor specification,
levels, reference, coefficients and policy. Learned objects also contain
training counts and the fitted intercept.}
\examples{
d <- data.frame(group = rep(0:1, each = 10),
                event = c(rep(1,2), rep(0,8), rep(1,4), rep(0,6)))
manual <- bars_adjustment(d, ~ group, list(group=0), c(group=2), scale="rr")
learned <- bars_learn(d, event ~ group, list(group=0))
learned$log_rr
if (interactive()) {
  prompted <- bars_adjustment(d, ~ group, list(group=0), scale="rr")
}
}
\seealso{\code{\link{bars_run}}, \code{\link{bars_score}}}
