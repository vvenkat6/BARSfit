\name{bars_score}
\alias{bars_score}
\alias{bars_run}
\alias{print.bars_scores}
\title{Estimate priors and return complete and prior-only history scores}
\description{Use bars_run for fitting and scoring in a single call.
Use bars_score to apply fitted or supplied priors without re-estimation.}
\usage{
bars_run(data, id, occasion, outcomes, adjustment = NULL,
         fit_eligible = NULL, score_eligible = NULL,
         selection = c("first_observed", "original_slots", "all"),
         k = 2L, denominator = c("weighted", "fixed"),
         empty = c("prior", "missing"),
         missing_covariate = c("error", "propagate"), ...)

bars_score(data, fit, id, occasion, outcomes = NULL, adjustment = NULL,
           eligible = NULL, denominator = c("weighted", "fixed"),
           empty = c("prior", "missing"),
           missing_covariate = c("error", "propagate"))

\method{print}{bars_scores}(x, ...)
}
\arguments{
\item{data}{One row per subject and occasion. ID and numeric occasion
must be nonmissing and unique together.}
\item{id, occasion}{Names of the identifier and order columns.}
\item{outcomes}{Names of binary outcome columns. By default bars_score uses
all row names of the supplied prior matrix or all fitted outcome names.}
\item{fit}{A bars_fit object or a numeric matrix with outcome row names
and columns named alpha and beta. Use positive finite values.}
\item{adjustment}{NULL for no adjustment, a single bars_adjustment for a
single outcome, or a named list covering every outcome. Each element is a
specification from \code{\link{bars_adjustment}} or \code{\link{bars_learn}},
or NULL for an unadjusted outcome.}
\item{fit_eligible, score_eligible, eligible}{Logical vector per row, or a
named list of vectors for all outcomes. No missing mask values. fit_eligible
affects only estimation. score_eligible in bars_run and eligible in bars_score
affect only scoring. Each defaults independently to all rows.}
\item{selection, k}{Prior estimation rules described in \code{\link{bars_history}}.
All eligible observed trials are used for scoring, including later trials.}
\item{denominator}{Weighted adds the event weight to affected counts alone.
Fixed also adds the remainder of one to unaffected counts.}
\item{empty}{Final score for subjects without informative trials. Return
the prior mean or missing. Intermediate states start at the prior mean.}
\item{missing_covariate}{For affected observations lacking required predictors,
error stops or propagate sets the adjusted score to missing from that event
onward. The raw score is unaffected.}
\item{x}{A bars_scores result.}
\item{...}{Additional grid controls for bars_run or options for printing.}
}
\details{
Compute \eqn{(a+n_1)/(a+b+n_1+n_0)}. Each observed affected trial adds
one to the raw affected count or the reciprocal risk ratio to the adjusted
affected count. Unaffected trials add one to the unaffected count. Missing
or excluded outcomes add nothing. A subject with only skipped observations
remains in the result. Filter the input or result if such subjects should
be removed. Adjustment uses fractional updates, with no guarantee of
calibration or propagation of uncertainty in the prior or risk coefficients.
Before scores exclude the current trial, but population parameters may have
been estimated from the same dataset. Use separate training data when validating.
}
\value{A bars_scores object. wide holds one row per original ID with a
propensity column per outcome. subjects holds long-form final score, raw_score,
ever, cases, proportion and contribution totals. history gives the original row,
standardized id, occasion, before and after scores, increments and indicators.
audit gives per-outcome counts and summaries. \code{reference_method} is
fixed, minimum, restricted_minimum or none. \code{reference_pool_n}
counts the candidate rows and \code{reference_zero_event_level} indicates a
selected level with zero events in the model sample. Unavailable diagnostics
are missing for older recipes or supplied effects. \code{reference_n} counts exact profile matches
in the adjustment pool. For legacy adjustments, support details are missing.
\code{events_below_one} counts risk ratios below one, and
\code{events_capped} counts those actually capped. \code{pct_capped} uses
all observed events with a usable contribution as the denominator and is
missing when none are usable. \code{events_full_weight} includes both
unchanged unit contributions and those capped at one. Together with
\code{events_downweighted} and \code{events_upweighted}, these counts sum
to \code{usable_events}. settings records the priors, adjustments and
scoring options. bars_run also returns fit. Printing returns
the object invisibly. Subject-level tables contain the supplied identifiers.}
\examples{
d <- data.frame(id=rep(1:60, each=2), slot=rep(1:2,60),
                event=rep(c(0,0,0,0,0,0,0,1,1,0,1,1),10))
d$exposed <- as.numeric(d$slot==2)
a <- bars_adjustment(d, ~ exposed, list(exposed=0), c(exposed=2), scale="rr")
result <- bars_run(d,"id","slot","event",adjustment=a)
head(result$wide)
result$audit
same <- bars_score(d,result$fit,"id","slot",adjustment=a)
stopifnot(identical(result$wide,same$wide))
}
