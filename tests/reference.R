library(BARSfit)

local({
  fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
  same <- function(x, y) stopifnot(isTRUE(all.equal(as.numeric(x), as.numeric(y),
                                                    tolerance = 1e-6)))
  prior <- rbind(event = c(alpha = 1, beta = 2))
  score <- function(dat, adj) {
    bars_score(dat, prior, "id", "slot", adjustment = adj,
               missing_covariate = "propagate")
  }

  # In the fitting sample, risk is 12/20 at x=1 and 6/20 at x=2.
  # Lower predicted risks at x=3 and 4 fall outside the complete fit.
  d <- data.frame(id = 1:43, slot = 1, x = c(rep(1:2, each = 20), 3, 4, NA),
                  event = c(rep(1,12), rep(0,8), rep(1,6), rep(0,14), NA, 1, 1))
  keep <- d$id != 42
  learned <- bars_learn(d, event ~ x, "minimum", eligible = keep)
  info <- learned$reference_info
  stopifnot(learned$reference_method == "minimum", learned$reference$x == 2,
            info$pool_n == 40, info$n == 20, info$tied_n == 20,
            info$events == 6, info$nonevents == 14, !info$sparse)
  same(info$risk, 0.3)
  fixed <- bars_learn(d, event ~ x, list(x = 2), eligible = keep)
  training <- d[1:40, ]
  from_min <- score(training, learned)
  from_fixed <- score(training, fixed)
  same(from_min$subjects$score, from_fixed$subjects$score)
  stopifnot(from_min$audit$events_capped == 0, from_min$audit$pct_capped == 0,
            from_min$audit$reference_method == "minimum",
            from_fixed$audit$reference_method == "fixed",
            fails(score(d[42, ], learned)))
  # A recipe from before reference metadata was added remains usable.
  fixed$reference_info <- fixed$reference_method <- NULL
  legacy <- score(training, fixed)
  same(legacy$subjects$score, from_fixed$subjects$score)
  stopifnot(legacy$audit$reference_method == "fixed")

  warnings_seen <- character()
  capture <- function(expr) withCallingHandlers(expr, warning = function(w) {
    warnings_seen <<- c(warnings_seen, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  sparse <- capture(bars_learn(d, event ~ x, "minimum", keep, min_cell = 7L))
  stopifnot(sparse$reference_info$sparse, sparse$reference_info$min_cell == 7L,
            length(warnings_seen) > 0L, sparse$reference$x == 2,
            all(warnings_seen %in% sparse$training$warnings),
            sparse$training$converged, !sparse$training$boundary, sparse$training$rank==2L)
  # A fixed reference can extrapolate beyond the fitted probability range.
  warnings_seen <- character()
  extrapolated <- capture(bars_learn(d, event ~ x, list(x = 0), keep))
  stopifnot(is.na(extrapolated$reference_info$risk),
            length(extrapolated$reference_info$warnings)==1L,
            all(warnings_seen %in% extrapolated$training$warnings))

  # Distinguish capped events from events already at the reference.
  groups <- training
  groups$arm <- factor(groups$x, labels = c("A","B"))
  a <- bars_learn(groups, event ~ arm, list(arm = "A"), below_one = "cap")
  b <- bars_learn(groups, event ~ arm, "minimum")
  counts <- b$reference_info$level_counts
  stopifnot(identical(b$reference$arm,"B"), counts$events[counts$selected]==6,
            counts$nonevents[counts$selected]==14,
            !any(counts$sparse), b$reference_info$n==20)
  ac <- score(groups,a)$audit
  bc <- score(groups,b)$audit
  stopifnot(ac$events_capped==6, ac$events_full_weight==18,
            bc$events_capped==0, bc$events_downweighted==12,
            bc$events_full_weight==6, bc$events_upweighted==0,
            bc$usable_events==18, is.na(score(groups[13:20,],b)$audit$pct_capped))
  same(ac$pct_capped,100/3)
  same(bc$reference_risk,0.3)
  same(score(groups,b)$subjects$score,from_min$subjects$score)

  # Joint risk multipliers for the three complete eligible profiles are
  # 1, 1/2 and 3/4. The minimum is a nonevent. (0, B) is unobserved.
  m <- data.frame(id = 1:5, slot = 1, event = c(1,0,1,1,1),
                  x = c(0,1,2,3,NA), arm = factor(c("A","B","B","A","A")))
  rr <- c(armB = 1/3, "x:armB" = 3, x = 1/2)
  manual <- function(policy, mask = m$id != 4, min_cell = 1L) {
    bars_adjustment(m, ~ x * arm, "minimum", rr, scale = "rr",
                    below_one = policy, eligible = mask, min_cell = min_cell)
  }
  adj <- manual("cap")
  stopifnot(adj$reference$x == 1, adj$reference$arm == "B",
            adj$reference_info$pool_n == 3, adj$reference_info$n == 1,
            is.na(adj$reference_info$risk), is.na(adj$reference_info$events))
  frozen <- unserialize(serialize(adj, NULL))
  same(score(m[3, ], frozen)$history$increment1, 2/3)
  capped <- score(m, frozen)
  same(capped$history$increment1, c(1/2,0,2/3,1,NA))
  stopifnot(capped$audit$events_capped == 1, capped$audit$missing_adjustment == 1)
  same(capped$audit$pct_capped, 100/3)
  uncapped <- score(m, manual("allow"))
  stopifnot(uncapped$audit$events_below_one == 1,
            uncapped$audit$events_capped == 0, uncapped$audit$pct_capped == 0)
  same(uncapped$history$increment1[4], 4)
  warnings_seen <- character()
  scarce <- capture(manual("cap", min_cell = 2L))
  stopifnot(scarce$reference_info$sparse, length(warnings_seen) > 0L,
            identical(warnings_seen,scarce$reference_info$warnings),
            fails(manual("cap", m$id == 5)), fails(manual("cap", m$id < 0)),
            fails(manual("cap", TRUE)), fails(manual("cap", min_cell = 1.5)))

  # Distinct profiles may tie. Support is counted for the first profile.
  tied <- bars_adjustment(m, ~ x, "minimum", c(x = 0), min_cell = 1L)
  stopifnot(tied$reference$x == 0, tied$reference_info$tied_n == 4,
            tied$reference_info$n == 1)

  # Supplied effects use all complete eligible profiles, even if a separate
  # outcome column is missing. A manual eligibility flag can restrict them.
  supplied <- bars_adjustment(d, ~ x, "minimum", c(x = -1), eligible = keep, min_cell = 1)
  stopifnot(supplied$reference$x == 3, supplied$reference_info$pool_n == 41)
})
