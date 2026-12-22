# Entirely synthetic data. These rules illustrate the interface only.
library(BARSfit)
set.seed(174)
n <- 2000L
d <- data.frame(person=rep(seq_len(n), each=3), slot=rep(1:3,n))
events <- c("miscarriage", "preterm_or_lbw", "hypertension", "high_weight",
            "post_term", "stillbirth", "gdm")
for (nm in events) {
  p <- rbeta(n, 0.6, 3)
  d[[nm]] <- rbinom(nrow(d), 1, p[d$person])
}
# Simulated binary endpoints are independent examples, not an obstetric model.
d$gdm[seq(1,nrow(d),by=11)] <- NA_integer_
# A known positive determines the composite. A negative requires all reports.
n_positive <- rowSums(d[events],na.rm=TRUE)
d$any_event <- ifelse(n_positive>0, 1L,
                       ifelse(complete.cases(d[events]),0L,NA_integer_))
outcomes <- c(events,"any_event")
masks <- setNames(lapply(outcomes,function(x) rep(TRUE,nrow(d))), outcomes)
# Illustrative endpoint-specific eligibility, defined independently of response.
masks$gdm <- d$person %% 5 != 0
fit <- bars_fit(d, "person", "slot", outcomes, eligible=masks,
                selection="first_observed", k=2, on_error="record")
print(fit)
print(coef(fit))
if (all(fit$summary$status=="ok")) print(fit$fits$gdm$trace)
stopifnot(all(fit$summary$status=="ok"))
# Illustrative covariates and coefficients. No human data or fitted study values.
d$exposed <- as.integer(d$person %% 3==0)
d$age_step <- d$slot-1
adjustments <- setNames(vector("list",length(outcomes)),outcomes)
adjustments$gdm <- bars_adjustment(d, ~ exposed, list(exposed=0),
                                   coefficients=c(exposed=1.5),scale="rr")
adjustments$miscarriage <- bars_adjustment(d, ~ age_step + exposed,
    reference="minimum", coefficients=c(age_step=log(1.05),exposed=log(1.3)),
    eligible=masks$miscarriage)
# The other endpoints, including the composite, are explicitly unadjusted.
result <- bars_score(d,fit,"person","slot",adjustment=adjustments,eligible=masks)
print(result)
print(result$audit[c("outcome","reference_method","usable_events","events_capped")])
print(head(result$wide))
stopifnot(nrow(result$wide)==n,ncol(result$wide)==9,
          result$audit$reference_method[result$audit$outcome=="gdm"]=="fixed",
          result$audit$reference_method[result$audit$outcome=="miscarriage"]=="minimum",
          sum(result$audit$events_capped)==0,
          nrow(result$history)==nrow(d)*length(outcomes))
