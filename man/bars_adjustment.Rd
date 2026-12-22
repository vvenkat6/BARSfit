\name{bars_adjustment}
\alias{bars_adjustment}
\alias{bars_learn}
\title{Specify or estimate log risk ratios for event weighting}
\description{Define a reusable adjustment with a fixed reference profile
or the observed profile having the lowest model risk. Supply log-link effects
directly, enter them at the console, or estimate a log-binomial model.}
\usage{
bars_adjustment(data, formula, reference, coefficients = NULL,
                scale = c("log_rr", "rr"),
                below_one = c("error", "cap", "allow"),
                eligible = NULL, min_cell = 5L, reference_eligible = NULL)

bars_learn(data, formula, reference, eligible = NULL,
           below_one = c("error", "cap", "allow"), min_cell = 5L,
           reference_eligible = NULL)
}
\arguments{
\item{data}{Long data frame containing the covariates and, for estimation,
a binary response.}
\item{formula}{One-sided for entry, for example \code{~ age + group}.
For learning, use a two-sided formula such as \code{event ~ age + group}.
Use plain numeric, logical or unordered categorical columns and the operators
+, * and colon. Prepare other transformations as columns first.}
\item{reference}{A named list with one nonmissing value per predictor for a
fixed profile, \code{"minimum"} for the lowest risk among complete eligible
profiles, or \code{"restricted_minimum"} for the lowest risk in an additional
user-defined subset. The reference risk is the denominator of the risk ratio.}
\item{coefficients}{Named numeric vector matching the design columns. Omit to
enter each coefficient in an interactive R session. A blank cancels. A supplied
intercept is ignored because it cancels from the risk ratio.}
\item{scale}{Use log_rr for log risk ratios and rr for positive risk ratios.
Use values matching the coding and units of the design.}
\item{below_one}{For events with risk ratios below one, error stops,
cap sets the contribution to one, and allow retains the reciprocal,
which exceeds one. Allow requires the weighted denominator.}
\item{eligible}{Logical vector without missing values, one per row. Defaults
to all rows. For \code{bars_learn}, the fitting sample consists of
eligible rows with observed response and complete predictors. For
\code{bars_adjustment}, only complete predictors are required. The mask
determines the base sample for reference selection, independently of the masks
for fitting priors and scoring.}
\item{reference_eligible}{Required with \code{reference="restricted_minimum"}
and otherwise must be NULL. Supply a logical vector of length \code{nrow(data)}
without missing values. Only complete eligible rows flagged TRUE can supply
the reference. This argument has no effect on estimation of the coefficients,
prior fitting or scoring eligibility. Empty candidate pools cause an error.}
\item{min_cell}{Positive integer diagnostic threshold. With a fitted model,
the exact profile is sparse if it contains fewer than this many events or
fewer than this many nonevents. With supplied coefficients, only the total
number of matching rows is checked. The default is five.}
}
\details{
The relative risk is \eqn{\exp((X-X_0)b)}, with design row X, reference
row X0 and log risk coefficients b. The first level of each factor defines
treatment coding, even if the scoring reference differs. Character columns
are converted to factors. New levels are rejected. Logical predictors are
encoded as 0 or 1. Supply coefficients on a log-risk or risk ratio scale.
Logistic and Cox coefficients are incompatible.

For both minimum methods, the model ranks entire observed profiles by the
linear predictor, including interaction terms. Both events and nonevents
participate in a fitted model. The first row in input order wins an exact
tie. The selection is frozen in the adjustment object. Rows outside the
original pool may have a lower risk, in which case \code{below_one} applies
to affected rows. A sparse minimum generates a warning and remains selected.
Fixed profiles can be absent from the data. Their support is recorded without
a sparsity warning. With learned effects, either minimum method emits a
\code{bars_zero_event_reference} warning when a selected factor or binary level
has zero events among the complete fitting rows. A small candidate pool alone
does not trigger this warning. A fitted reference risk outside the open interval
from zero to one generates a warning and is shown as missing. Relative
effects are retained. With continuous covariates, even a well-supported category
may have few exact profile matches. Review marginal counts as well.

\code{bars_learn} uses a working log-binomial model. It stops for a singular,
boundary or unconverged fit. Review the model and sample selection before
reusing it. It does not estimate uncertainty for clustered data.
}
\value{A bars_adjustment object with coefficients, predictor specification,
levels, policy, \code{reference_method} and the resolved \code{reference} list.
\code{reference_info} records the number of complete eligible rows
\code{base_n}, the candidate count \code{pool_n}, exact matches \code{n}, events,
nonevents, \code{min_cell}, \code{sparse}, and marginal \code{level_counts}
for factors, character and binary predictors in the candidate pool.
\code{base_level_counts} shows support in the full eligible complete sample.
\code{zero_event_level} and \code{zero_event_levels} flag and list selected
levels with no events in the fitted sample. The flag is missing for supplied
coefficients. \code{tied_n} counts rows at
the minimum and is missing for fixed profiles. \code{risk} is the fitted
reference risk. With supplied effects, absolute risk and event counts are
unknown and reported as missing. Learned objects also include \code{training}
with counts, intercept, fit diagnostics and model warnings. Review exact
profiles and small cells before sharing adjustment objects.}
\examples{
d <- bars_example()
manual <- bars_adjustment(d, ~ exposed, list(exposed=0),
                          c(exposed=2), scale="rr")
learned <- bars_learn(d, event ~ exposed, reference="minimum")
learned$reference
learned$reference_info
learned$training
restricted <- bars_learn(d, event ~ exposed, "restricted_minimum",
                         reference_eligible=d$exposed==1, below_one="cap")
stopifnot(restricted$reference_info$pool_n==60,
          restricted$training$observed==120)
alternate <- bars_adjustment(d, ~ exposed, "minimum", c(exposed=0.5),
                             scale="rr")
stopifnot(alternate$reference$exposed == 1)
if (interactive()) {
  prompted <- bars_adjustment(d, ~ exposed, "minimum", scale="rr")
}
}
\seealso{\code{\link{bars_run}}, \code{\link{bars_score}}}
