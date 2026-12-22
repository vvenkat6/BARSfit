library(BARSfit)

local({
  fails <- function(expr) inherits(try(force(expr), silent=TRUE), "try-error")
  same <- function(x,y) stopifnot(isTRUE(all.equal(as.numeric(x),as.numeric(y),
                                                   tolerance=1e-6)))
  prior <- rbind(event=c(alpha=1,beta=2))
  score <- function(dat,spec) bars_score(dat,prior,"id","slot",adjustment=spec)

  # Complete training rows give risks of 1/4, 1/2 and 3/4 for A, B and C.
  # The last three rows are ineligible, missing the response or missing arm.
  d <- data.frame(id=1:63,slot=1,
    arm=factor(c(rep(c("A","B","C"),each=20),"A","A",NA)),
    event=c(rep(c(1,0),c(5,15)),rep(c(1,0),c(10,10)),rep(c(1,0),c(15,5)),1,NA,1))
  train <- d$id!=61
  pool <- d$id>=31
  fit <- function(ref,mask=NULL,policy="cap") {
    bars_learn(d,event ~ arm,reference=ref,eligible=train,
               reference_eligible=mask,below_one=policy)
  }
  fixed <- fit(list(arm="B"))
  lowest <- fit("minimum")
  # Only B nonevents and all C rows can be selected. Refitting here would
  # drop arm A and incorrectly treat B as a level without training events.
  notes <- character()
  restricted <- withCallingHandlers(fit("restricted_minimum",pool),warning=function(w) {
    notes <<- c(notes,conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  info <- restricted$reference_info
  selected <- info$level_counts[info$level_counts$selected,,drop=FALSE]
  stopifnot(lowest$reference$arm=="A",restricted$reference$arm=="B",
            restricted$training$observed==60,restricted$training$events==30,
            info$pool_n==30,info$tied_n==10,info$n==10,
            info$events==0,info$nonevents==10,info$sparse,
            nrow(selected)==1,selected$level=="B",selected$events==0,
            selected$n==10,isFALSE(info$zero_event_level),
            is.data.frame(info$zero_event_levels),nrow(info$zero_event_levels)==0,
            !any(grepl("zero[- ]event (category|level)",notes,ignore.case=TRUE)))
  same(info$risk,0.5)
  same(restricted$log_rr,fixed$log_rr)
  same(restricted$training$intercept,lowest$training$intercept)
  same(restricted$log_rr,lowest$log_rr)

  # All training rows are still scored. The five A events have RR below 1.
  rows <- d[1:60,]
  out <- score(rows,restricted)
  ref <- score(rows,fixed)
  same(out$subjects$score,ref$subjects$score)
  same(out$history$increment1,ref$history$increment1)
  stopifnot(out$audit$reference_method=="restricted_minimum",
            out$audit$reference_pool_n==30,isFALSE(out$audit$reference_zero_event_level),
            out$audit$events_capped==5,out$audit$events_downweighted==15,
            out$audit$observed==60)
  frozen <- unserialize(serialize(restricted,NULL))
  same(score(rows[41,],frozen)$history$increment1,2/3)
  strict <- suppressWarnings(fit("restricted_minimum",pool,"error"))
  uncapped <- suppressWarnings(fit("restricted_minimum",pool,"allow"))
  stopifnot(fails(score(rows,strict)))
  same(score(rows[1,],uncapped)$history$increment1,2)

  # With supplied effects, missing outcomes are irrelevant. Eligible rows
  # 3, 4 and 5 have complete predictors and only the first two share x=2.
  m <- data.frame(id=1:7,slot=1,x=c(0,1,2,2,3,NA,-1),event=c(1,1,1,0,NA,1,1))
  manual <- function(mask,rr=2,ref="restricted_minimum") {
    bars_adjustment(m,~x,reference=ref,coefficients=c(x=rr),scale="rr",
                    eligible=m$id!=7,reference_eligible=mask,min_cell=1L)
  }
  adj <- manual(m$id>=3)
  stopifnot(adj$reference$x==2,adj$reference_info$pool_n==3,
            adj$reference_info$n==2,adj$reference_info$tied_n==2,
            is.na(adj$reference_info$zero_event_level),
            is.na(score(m[3,],adj)$audit$reference_zero_event_level))
  tied <- manual(m$id>=3,rr=1)
  stopifnot(tied$reference$x==2,tied$reference_info$tied_n==3)

  # Invalid or empty restrictions must never fall back to a broader pool.
  stopifnot(fails(fit("restricted_minimum")),fails(fit("minimum",pool)),
            fails(fit(list(arm="B"),pool)),fails(fit("restricted_minimum",d$id>60)),
            fails(manual(NULL)),fails(manual(m$id>5)),
            fails(manual(m$id>=3,ref="minimum")))
  for (bad in list(TRUE,rep(1,7),rep(FALSE,7),matrix(TRUE,7,1),
                   c(NA,rep(TRUE,6)),rep(TRUE,6))) stopifnot(fails(manual(bad)))
})
