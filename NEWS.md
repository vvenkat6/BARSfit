# BARSfit 0.4.0

- Added `reference = "restricted_minimum"` to learned and supplied adjustments.
  The required `reference_eligible` mask only narrows reference selection.
  The console guide accepts `:restricted_minimum`.
- Separated the count of complete adjustment rows from the number of
  reference candidates. Both sets have their own marginal support counts.
- Both minimum methods warn when a selected category has no events in the
  full model sample. The `bars_zero_event_reference` warning is distinct
  from the existing sparse-profile warning. No profile is silently changed.
- Added candidate counts and the zero-event flag to scoring audits.
  Previous saved adjustments continue to use their stored profiles.
  The beta prior, denominator and below-reference scoring rules are unchanged.

# BARSfit 0.3.0

## Choosing a scoring reference

- Both `bars_learn()` and `bars_adjustment()` accept `reference = "minimum"`.
  The selected row has the lowest model risk among complete eligible profiles.
  The console guide offers this choice as `:minimum`.
- A named reference list continues to specify a fixed profile. Saved 0.2.0
  adjustments still use their original profiles and coefficients.
- Adjustment objects retain the selected predictor values and support counts.
  For a sparse minimum, the package warns and keeps the requested profile.
  The default `min_cell = 5L` is a configurable diagnostic threshold.

## Inspecting adjustments

- `bars_learn()` records convergence, rank, iterations, fitted risk range,
  fitting warnings and large coefficients. Warnings distinguish the intercept
  from log risk ratios.
- `bars_score()` reports the reference method and support, usable event
  count, number and percentage capped, and counts of contributions equal
  to, below and above one.
- Prior estimation, trial selection, denominator rules and the default
  policy for risk ratios below one remain unchanged.
