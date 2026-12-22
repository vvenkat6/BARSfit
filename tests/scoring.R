library(BARSfit)

local({
  same <- function(actual, expected) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected),
                               tolerance = 1e-10)))
  }
  fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
  prior <- rbind(event = c(alpha = 1, beta = 2))
  # Interleaved, out-of-order rows. Missing ages on unaffected, unobserved,
  # or ineligible rows must not invalidate another observation.
  d <- data.frame(person = c("A","C","A","B","A","C","B","A"),
                  time = c(3,1,1,2,2,2,1,4),
                  event = c(1,NA,0,1,NA,NA,1,1),
                  age = c(21,NA,NA,NA,NA,NA,20,NA),
                  arm = factor(c("C","C","C","D","C","C","D","D"),
                               levels = c("C","D")))
  keep <- !(seq_len(nrow(d)) %in% c(4,8))
  ref <- list(age = 20, arm = "C")
  adj <- bars_adjustment(d, ~ age + arm, ref,
                         coefficients = c(age = log(2), armD = log(3)))
  run <- function(data = d, spec = adj, ...) {
    bars_score(data, prior, "person", "time", outcomes = "event",
               adjustment = spec, eligible = keep, ...)
  }
  fit <- run()
  h <- fit$history
  stopifnot(all(h$row == c(3,5,1,8,2,6,7,4)), nrow(h) == nrow(d),
            all(h$outcome == "event"))
  # Subject A contributes 0, skip, 1/2, skip. B contributes 1/3, skip.
  same(h$increment1, c(0,0,1/2,0,0,0,1/3,0))
  same(h$increment0, c(1,0,0,0,0,0,0,0))
  same(h$before, c(1/3,1/4,1/4,1/3,1/3,1/3,1/3,2/5))
  same(h$after, c(1/4,1/4,1/3,1/3,1/3,1/3,2/5,2/5))
  # Inspect the final score after all retained trials, including a last event.
  subjects <- function(result, label = "event") {
    x <- result$subjects
    x <- x[x$outcome == label, , drop = FALSE]
    stopifnot(nrow(x) == 3L, setequal(x$id, c("A","B","C")))
    x[match(c("A","B","C"), x$id), , drop = FALSE]
  }
  q <- subjects(fit)
  same(q$n_observed, c(2,1,0))
  same(q$prior_only, c(FALSE,FALSE,TRUE))
  same(q$score, c(1/3,2/5,1/3))
  same(q$raw_score, c(2/5,1/2,1/3))
  stopifnot(is.na(subjects(run(empty = "missing"))$score[3]))
  fixed <- run(denominator = "fixed")
  same(subjects(fixed)$score, c(3/10,1/3,1/3))
  same(subjects(fixed)$raw_score, q$raw_score)
  same(fixed$history$increment0, c(1,0,1/2,0,0,0,2/3,0))

  # Risk ratios supplied out of order must be matched by design-column name.
  adj_rr <- bars_adjustment(d, ~ age + arm, ref,
                            coefficients = c(armD = 3, age = 2), scale = "rr")
  same(run(spec = adj_rr)$history$after, h$after)
  # A non-baseline factor reference must be subtracted in the design space.
  # Relative to (age 21, arm D), event A has RR 3 and event B has RR 2.
  swapped <- bars_adjustment(d, ~ age + arm, list(age = 21, arm = "D"),
                             coefficients = c(age = -log(2), armD = -log(3)))
  same(subjects(run(spec = swapped))$score, c(4/13,3/7,1/3))
  stopifnot(fails(bars_adjustment(d, ~ age + arm, ref,
                                  coefficients = c(armD = 3, age = 0), scale = "rr")),
            fails(bars_adjustment(d, ~ age + arm, ref,
                                  coefficients = c(age = 1, typo = 2))))
  # Unknown exposure on a retained event must never be treated as no event.
  damaged <- d
  damaged$age[1] <- NA
  stopifnot(fails(run(damaged)))
  missing_fit <- run(damaged, missing_covariate = "propagate")
  stopifnot(is.na(subjects(missing_fit)$score[1]))
  same(subjects(missing_fit)$score[2:3], c(2/5,1/3))

  # Check explicit handling of RR < 1. Under a weighted denominator,
  # two affected units and one unaffected unit give (1+2)/(3+2+1).
  protective <- function(rule) {
    bars_adjustment(d, ~ age, list(age = 20), coefficients = c(age = 0.5),
                    scale = "rr", below_one = rule)
  }
  stopifnot(fails(run(spec = protective("error"))),
            fails(run(spec = protective("allow"), denominator = "fixed")))
  same(subjects(run(spec = protective("cap")))$score[1], 2/5)
  same(subjects(run(spec = protective("allow")))$score[1], 1/2)

  # Outcome-specific priors, masks, and an explicitly unadjusted outcome.
  d$second <- rep(0, nrow(d))
  priors <- rbind(prior, second = c(alpha = 3, beta = 1))
  multi <- bars_score(d, priors, "person", "time", outcomes = c("event","second"),
                      adjustment = list(second = NULL, event = adj),
                      eligible = list(event = keep, second = d$time == 1))
  same(subjects(multi)$score, q$score)
  same(subjects(multi, "second")$score, rep(3/5, 3))
  same(subjects(multi, "second")$n_observed, rep(1, 3))

  # A fitted prior may use just two observations per person. Scoring should
  # still include the third observation when it is in the scoring dataset.
  paired <- data.frame(person = rep(1:60, each = 2), time = rep(1:2,60),
                       event = rep(c(0,0,0,0,0,0,0,1,1,0,1,1),10))
  training <- bars_fit(paired, "person", "time", "event")
  newdata <- data.frame(person = rep(1,3), time = 1:3, event = c(0,0,1))
  actual <- bars_score(newdata, training, "person", "time")
  shape <- coef(training)["event", ]
  same(actual$subjects$score, (shape["alpha"] + 1) / (sum(shape) + 3))
  same(actual$history$before[3], shape["alpha"] / (sum(shape) + 2))
  same(actual$history$after[3], actual$subjects$score)
})
