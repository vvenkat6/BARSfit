library(BARSfit)

# Compare the package against a separate log-binomial GLM and direct
# predictions. All four profiles occur 100 times. The lowest-risk profile
# differs from the treatment-coding baseline.
local({
  d <- data.frame(person=rep(1:100, each=4), occasion=rep(1:4,100))
  d$band <- factor(c("A","A","B","B")[d$occasion],levels=c("A","B"))
  d$flag <- rep(0:1,200)
  d$event <- as.integer(d$person <= c(20,30,10,15)[d$occasion])
  prior <- rbind(event=c(alpha=1,beta=2))
  direct <- stats::glm(event ~ band + flag, data=d,
                       family=stats::binomial(link="log"),
                       start=c(log(mean(d$event)),0,0),
                       contrasts=list(band="contr.treatment"))
  p <- stats::predict(direct,type="response")
  increment <- ifelse(d$event==1, min(p)/p, 0)
  fitted <- bars_learn(d, event ~ band + flag, reference="minimum")
  supplied <- bars_adjustment(d, ~ band + flag, "minimum", stats::coef(direct))
  stopifnot(fitted$reference$band=="B", fitted$reference$flag==0,
            abs(fitted$reference_info$risk-min(p)) < 1e-7,
            fitted$reference_info$n==100, fitted$reference_info$events==10,
            identical(fitted$reference,supplied$reference))

  for (spec in list(fitted,supplied)) {
    for (rule in c("weighted","fixed")) {
      s <- bars_score(d,prior,"person","occasion",adjustment=spec,denominator=rule)
      failures <- if (rule=="fixed") 1-increment else 1-d$event
      total1 <- stats::ave(increment,d$person,FUN=cumsum)
      total0 <- stats::ave(failures,d$person,FUN=cumsum)
      after <- (1+total1)/(3+total1+total0)
      before <- stats::ave(after,d$person,FUN=function(x) c(1/3,x[-length(x)]))
      stopifnot(max(abs(s$history$increment1-increment)) < 1e-7,
                max(abs(s$history$increment0-failures)) < 1e-7,
                max(abs(s$history$after-after)) < 1e-7,
                max(abs(s$history$before-before)) < 1e-7,
                max(abs(s$subjects$score-after[d$occasion==4])) < 1e-7,
                s$audit$events_capped==0, s$audit$events_full_weight==10,
                s$audit$events_downweighted==65, s$audit$usable_events==75)
    }
  }
})
