library(BARSfit)

local({
  # The low-risk group has zero events in the whole training sample.
  # Its effect can become extremely negative in a log-binomial fit.
  d <- data.frame(id=1:120,slot=1,
                  group=factor(rep(c("usual","rare"),c(100,20)),
                               levels=c("usual","rare")),
                  event=c(rep(1,20),rep(0,100)))
  messages <- character()
  check_fit <- function(method,mask=NULL) {
    withCallingHandlers(
      bars_learn(d,event ~ group,reference=method,reference_eligible=mask,
                 below_one="cap"),
      warning=function(w) {
        if (inherits(w,"bars_zero_event_reference"))
          messages <<- c(messages,conditionMessage(w))
        invokeRestart("muffleWarning")
      })
  }
  all_rows <- check_fit("minimum")
  subset_rows <- check_fit("restricted_minimum",d$id>20L)
  supported <- check_fit("restricted_minimum",d$group=="usual")
  stopifnot(length(messages)==2L,all(grepl("zero events",messages,fixed=TRUE)),
            all(grepl("group=rare",messages,fixed=TRUE)),
            all_rows$reference$group=="rare",
            subset_rows$reference$group=="rare",
            all_rows$reference_info$zero_event_level,
            subset_rows$reference_info$zero_event_level,
            messages[1L] %in% all_rows$reference_info$warnings,
            messages[2L] %in% subset_rows$training$warnings,
            all_rows$reference_info$zero_event_levels$n==20L,
            all_rows$reference_info$zero_event_levels$events==0L,
            supported$reference$group=="usual",
            !supported$reference_info$zero_event_level,
            supported$reference_info$pool_n==100L,
            supported$training$observed==120L,
            isTRUE(all.equal(supported$log_rr,all_rows$log_rr)))
  prior <- rbind(event=c(alpha=1,beta=2))
  score <- function(a) bars_score(d,prior,"id","slot",adjustment=a)
  stopifnot(score(all_rows)$audit$reference_zero_event_level,
            !score(supported)$audit$reference_zero_event_level,
            score(supported)$audit$events_full_weight==20L)
  # A serialized 0.3.0 recipe may lack this diagnostic.
  legacy <- all_rows
  legacy$reference_info$zero_event_level <- NULL
  legacy$reference_info$zero_event_levels <- NULL
  stopifnot(is.na(score(legacy)$audit$reference_zero_event_level),
            identical(score(legacy)$wide,score(all_rows)$wide))
})
