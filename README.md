# BARSfit

**Beta Approach for Risk Summarization** · Vaishnavi Venkat

Fit beta priors, turn repeated binary observations into scores and inspect
the contribution of each occasion. Version 0.4.0 is a development snapshot.
See [what changed](NEWS.md) and the release checklist in the repository.

## Try it in RStudio

Open BARSfit.Rproj and run START_HERE.R one section at a time. The example
uses synthetic data and runs directly from the source folder. To run the
source tests from the project root, use `source("tools/preflight.R")`.

For an installed copy, build a source archive with `R CMD build BARSfit`
from the parent folder or use a release tarball when available. Run these
lines in R and select the .tar.gz archive in the file picker.

```r
install.packages(file.choose(), repos = NULL, type = "source")
library(BARSfit)
d <- bars_example()
out <- bars_run(d, "person", "occasion", "event")
out
head(out$wide)
```

The synthetic example has a known answer of alpha 1 and beta 2.
For a guided run, execute the next line alone in the console.

```r
guided <- bars_guide(d)
```

Try column 1 for ID, 2 for occasion and 3 for the outcome. Press Enter for
first_observed and two trials. Leave both eligibility flags blank to use
all rows. Choose rr, predictor 4 and reference 0. Use the default policy for
risk ratios below one, then type 2 as the illustrative risk ratio. Accept
weighted and prior. These numbers are examples for the synthetic data only.
To try a minimum-risk option, enter `:minimum` or `:restricted_minimum` at the first reference
prompt for an outcome. With supplied coefficients the next eligibility
prompt selects the base sample. Leave it blank for all complete profiles.
The restricted option then asks for a separate, required 0/1 column to
define which of those rows can supply the reference.

```r
guided$fit$summary
guided$fit$patterns
guided$audit
head(guided$history)
head(guided$subjects)
head(guided$wide)
saveRDS(guided$recipe, "bars_recipe.rds")
repeat_run <- bars_guide(d, readRDS("bars_recipe.rds"))
```

A saved recipe re-estimates the priors but reuses the saved adjustment
coefficients and selected reference. To freeze both steps, use bars_score with the original fit and
adjustment, specifying the scoring mask for the new rows.

## Bring your own data

Use one row per person and occasion. Sort order is determined by the numeric
occasion variable. Supply outcomes coded 1 for affected, 0 for unaffected and
NA for unknown. For source datasets with repeated columns use bars_long.
Replace the example field names with your own. Always check that the columns
in each list are in the same occasion order.

```r
wide <- data.frame(id=c("A","B"), total=c(3,2),
                   y1=c(1,0),y2=c(NA,1),y3=c(0,NA))
long <- bars_long(wide,"id",list(event=c("y1","y2","y3")),keep="total")
long <- long[long$occasion <= long$total,]
```

A missing outcome does not tell you whether the occasion happened. When
reliable counts are available, remove unused slots using the original order.
Use the full data for fitting. This tiny reshape example alone is too small.

## Adjust for covariates

Choose one route. Risk ratios refer to a unit change or a factor contrast.
Enter values from a log-risk model using exactly the same units and coding.
Odds ratios and hazard ratios are incompatible. For a factor, the first level
defines treatment coding. Select the scoring reference separately.

```r
# A. Prompt for each coefficient in the R console.
if (interactive()) manual <- bars_adjustment(d, ~ exposed, list(exposed=0), scale="rr")

# B. Supply named values for a reproducible script.
spec <- bars_adjustment(d, ~ exposed, list(exposed=0),
                        coefficients=c(exposed=2), scale="rr")

# C. Estimate log risk ratios on the designated training records.
learned <- bars_learn(d, event ~ exposed, list(exposed=0))
learned$training
learned$log_rr

# Use one specification. The other steps stay the same.
result <- bars_run(d,"person","occasion","event",adjustment=spec)
result$audit
head(result$wide)
```

Use separate masks for prior estimation, fitting adjustment coefficients and
scoring. All three default to all rows. The prior uses at most two observed
occasions by default. The score uses the complete eligible history. For
validation, estimate both prior and covariate effects on training subjects only.
Scoring new data with an existing model uses this pattern.

```r
scores <- bars_score(d, result$fit, "person", "occasion",
                     adjustment=result$settings$adjustment)
stopifnot(identical(scores$wide,result$wide))
```

## Choose a scoring reference

A factor's first level determines the regression coding. The scoring
reference determines which event receives weight one. You can choose
these independently for every outcome.

- A named list, such as `list(exposed = 0)`, keeps a prespecified profile.
  This is the same interface as in 0.2.0.
- `reference = "minimum"` uses the observed predictor combination with the
  lowest model risk. The package compares the full linear predictors,
  including any interactions. A tie selects the first matching row in input
  order. The reference stays fixed when you apply the model to other data.
- `reference = "restricted_minimum"` limits the search to observed profiles
  satisfying a separate rule that you supply via `reference_eligible`.
  The log-binomial model still uses the full eligible fitting sample.

Try the first two options with the same synthetic outcome, fitted coefficients and
priors. Here the first group has higher risk, so choosing that group as a
fixed reference illustrates the effect of capping.

```r
d <- bars_example()
d$group <- factor(ifelse(d$exposed == 1, "first", "second"),
                  levels = c("first", "second"))
fixed <- bars_learn(d, event ~ group, reference = list(group = "first"),
                    below_one = "cap")
lowest <- bars_learn(d, event ~ group, reference = "minimum")
lowest$reference
lowest$reference_info
lowest$training

prior <- bars_fit(d, "person", "occasion", "event")
compare <- function(adj) {
  z <- bars_score(d, prior, "person", "occasion", adjustment = adj)
  z$audit[c("reference_method", "reference_risk", "events_capped",
            "pct_capped", "events_full_weight", "events_downweighted")]
}
rbind(compare(fixed), compare(lowest))
```

The two groups have 30 and 10 events in 60 observations each. The fixed
profile gives 30 full contributions and caps another 10 at one. Selecting
the second group as the minimum gives 10 full contributions and reduces
the other 30 to one third each. A cap only affects events with a risk
ratio below one. `pct_capped` uses all events with usable weights.

For an estimated model, the candidate pool is the complete eligible
fitting sample, including events and nonevents. With supplied coefficients
the package needs only the predictors. To restrict it to observed outcomes,
provide a mask as in this example.

```r
external <- bars_adjustment(d, ~ group, reference = "minimum",
                            coefficients = c(groupsecond = 1/3), scale = "rr",
                            eligible = !is.na(d$event))
external$reference
```

Supplied relative effects suffice to rank profiles. Absolute risk and
event counts are unavailable in this mode. A new event outside the
original pool can have lower risk than the saved profile. In that case
the default stops so you can review the reference and scoring policy.

### Restrict which rows can supply the reference

Here a prespecified flag restricts the reference to the first group.
Both groups still inform the fitted coefficients and both are scored.
The first group has higher risk in these synthetic data, so this example
explicitly caps lower-risk event contributions at one.

```r
d <- bars_example()
d$pool <- d$exposed == 1
restricted <- bars_learn(
  d, event ~ exposed,
  reference = "restricted_minimum",
  reference_eligible = d$pool,
  below_one = "cap"
)
restricted$reference
restricted$reference_info[c("base_n", "pool_n", "n", "events")]
prior <- bars_fit(d, "person", "occasion", "event")
check <- bars_score(d, prior, "person", "occasion", adjustment = restricted)
check$audit[c("usable_events", "events_capped", "reference_zero_event_level")]
stopifnot(restricted$training$observed == 120,
          restricted$reference_info$pool_n == 60,
          check$audit$events_capped == 10)
```

For external coefficients use the same `reference` and `reference_eligible`
arguments with `bars_adjustment()`. Each user-defined mask must contain one
TRUE or FALSE per row. Handle unknown eligibility explicitly. The package
stops if the intersection with complete eligible records is empty. A
stored adjustment reuses its resolved reference when scoring future data.

| Argument | Which rows does it control? |
|---|---|
| `bars_fit(eligible = ...)` | Reports that can enter the beta prior |
| `bars_learn(eligible = ...)` | Records that can enter the risk model |
| `reference_eligible` | Candidates for the restricted minimum within the eligible complete records |
| `bars_score(eligible = ...)` | Trials used to update each subject's score |

Choose the reference population from the scientific question and document
the rule. Include any needed interactions in the model. A restricted minimum
can still produce sparse profiles or cap many events. The default
`below_one = "error"` requires an explicit policy for events below the
reference risk.

### Check the selected profile

Inspect `lowest$reference_info` before using the model. It shows the
pool size, number tied at the minimum, exact matches, event counts and
fitted risk. With `min_cell = 5L`, a minimum triggers a warning if fewer
than five events or five nonevents match the profile. With supplied
coefficients, the warning checks for fewer than five matching rows.
This configurable threshold is a diagnostic. It never removes levels,
refits the model or changes the chosen profile.

A continuous predictor can make an exact profile unique. Check
`lowest$reference_info$level_counts` for marginal counts by factor and
binary level, including levels with no events. Review
`lowest$training$warnings` and the fitted risk range before interpreting
a very low minimum. An extreme reference can reduce almost every event
weight. Compare against a prespecified profile if the minimum is unstable.
Keep unique profiles and small counts private.

For either minimum method, a selected factor or binary level with zero
events in the **full fitted sample** triggers a separate
`bars_zero_event_reference` warning. Inspect
`restricted$reference_info$zero_event_levels` for the affected levels.
`base_level_counts` describes the full sample and `level_counts` describes
the candidate pool. A predictor category with no events in the pool alone
does not trigger this model warning. Supplied coefficients have no observed
response in this interface, so their zero-event flag is missing. Warnings
leave the selected profile and the model unchanged.

## Which results do I use?

| Output | Use |
|---|---|
| fit$summary and fit$patterns | Report the priors, estimation sample and recurrence counts |
| wide | One row per ID with a final propensity for each outcome, ready for a join |
| subjects | Compare ever, count, proportion, raw and adjusted scores |
| history$before | Information available immediately before the current trial |
| history$after | Includes the current trial. The last value supplies the final score |
| audit | Check skipped trials, empty histories, missing scores and distributions |
| settings | Inspect the actual coefficients, reference and denominator |

Keep participant-level outputs private. The history, wide and subjects
tables retain identifiers. Review small cells before sharing summaries.

## Scoring choices

An affected trial contributes 1/RR to the adjusted affected count. The
default weighted formula leaves the unaffected count unchanged. The fixed
alternative adds the remainder to the unaffected count. Both leave missing
outcomes out of the update. The default stops for an affected RR below one.
Check the reference, or explicitly choose cap or allow. Allow is compatible
only with weighted. For missing predictors on affected trials the default
stops. Propagation makes the adjusted score missing from then on.

With no informative trials a person keeps the prior by default. Set
empty="missing" for missing final scores. Remove people outside the cohort
explicitly. Masking every row retains that person. Covariate weighting is
a fractional-count extension. Its calibration needs evaluation for the
intended population. No uncertainty intervals or survival models are fitted.

## Reproduce a known result

For 60 synthetic subjects, the two-observation histories 00, 01, 10 and 11
occur 30, 10, 10 and 10 times. The beta prior fitting those proportions has
alpha 1 and beta 2. Reversing the binary outcome exchanges the two parameters.

```r
d <- data.frame(id = rep(1:60, each = 2), slot = rep(1:2, 60),
                event = rep(c(0,0,0,0,0,0,0,1,1,0,1,1), 10))
d$reverse <- 1 - d$event
fit <- bars_fit(d, "id", "slot", c("event", "reverse"))
print(fit)
coef(fit)
fit$fits$event$summary
fit$fits$event$trace
```

## Set the rules before fitting

Use one row per person and occasion. Supply a unique order within each person.
Recode responses explicitly as 0, 1 or NA. If an outcome was never observable,
use NA. Retain original slot numbers if they define eligibility.

| Rule | Slots 1, 2, 3 have outcomes NA, 1, 0 |
|---|---|
| first_observed, k = 2 (default) | Slots 2 and 3 |
| original_slots, k = 2 | Slot 2 only |
| all | Slots 2 and 3, plus any later observed outcomes |

An eligibility vector selects rows before constructing counts. Its length must
equal the number of input rows. To exclude a subject, mark all their rows FALSE.
A named list can supply different rules for each endpoint.

```r
masks <- list(event = d$id <= 48, reverse = d$id > 12)
by_endpoint <- bars_fit(d, "id", "slot", names(masks), eligible = masks,
                        selection = "original_slots", k = 2)
h <- bars_history(d, "id", "slot", "event", eligible = masks$event,
                  selection = "original_slots")
head(h)
```

Use separate calls if endpoints require different ordering rules, selection modes
or k values. Create composites explicitly and document whether a record with
partial reporting can be called negative. Never inadvertently count a skipped
record as an unaffected trial. Copy the example in inst/examples/eight.R
for a complete synthetic eight-outcome analysis. After installation, run it with

```r
source(system.file("examples", "eight.R", package = "BARSfit", mustWork = TRUE))
```

## Keep existing counts

If the data already contain correctly lagged counts, skip history creation.

```r
direct <- bars_adaptive_grid(h$y, h$n1, h$n0)
direct$alpha
direct$beta
```

Only earlier retained observations contribute to n1 and n0. The present response
is y. This differs from calculating a final subject-level posterior after observing
the entire history. The direct function cannot check person or time ordering.

## Diagnostics

The model assumes independent subjects, beta-distributed underlying
probabilities and conditionally independent binary trials within each person
given a constant underlying probability. Each outcome is fitted separately.
The likelihood uses (alpha + n1) / (alpha + beta + n1 + n0) at each trial.
The grid expands at an edge and refines an interior maximum in log coordinates.
A second optimizer checks the solution and an offset logistic model checks
the log likelihood. Look at both the iteration trace and the fitted summary.
A maximum on a numerical boundary, no recurrence information or failed checks
can prevent estimation. The default stops. For a batch audit, bars_fit with on_error = "record"
keeps other results and records each failure in the status column.

First observations alone identify only the mean. Repeated observations with
little evidence for heterogeneity can imply an unbounded concentration.
Small samples and rare outcomes can give imprecise estimates even when the
numerical checks pass. Report selection rules, population sizes, outcome counts,
recurrence patterns and sensitivity to missingness and informative stopping.
No intervals are estimated. Compare likelihoods only for the same records.

## Method and application

Díaz-Santana MV, Rogers M, Weinberg CR (2025).
[Beta Approach for Risk Summarization](https://doi.org/10.1097/EDE.0000000000001880).
*Epidemiology* 36, 591–598.

Venkat V, Goldblatt D, Rogers M, et al. (2026).
[History of miscarriage and type 2 diabetes](https://doi.org/10.1038/s41598-026-71644-6).
*Scientific Reports* 16, 35043. See Supplemental Methods S1 for an
application of covariate adjustment.

Report the package version, reference rule, adjustment sample, denominator
and any cap policy alongside the study-specific eligibility rules.
