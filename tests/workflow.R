library(BARSfit)
local({
  # Same sample with a twofold risk ratio by group (2/10 vs 4/10).
  dat <- data.frame(id=1:20, slot=1, group=rep(0:1,each=10),
                    event=c(rep(1,2),rep(0,8),rep(1,4),rep(0,6)))
  learned <- bars_learn(dat, event ~ group, list(group=0))
  stopifnot(abs(learned$log_rr[["group"]]-log(2)) < 1e-5,
            learned$training$observed==20)
  prior <- rbind(event=c(alpha=1,beta=2))
  learned_scores <- bars_score(dat,prior,"id","slot",adjustment=learned)
  stopifnot(abs(learned_scores$wide$event_propensity[11]-1.5/3.5)<1e-5)
  # A later event has to update the final score, but not the fitting history.
  base <- data.frame(id=rep(1:60,each=2),slot=rep(1:2,60),
                     y=rep(c(0,0,0,0,0,0,0,1,1,0,1,1),10), x=0)
  d <- rbind(base,data.frame(id=1:60,slot=3,y=1,x=1))
  spec <- bars_adjustment(d, ~ x, list(x=0), c(x=2), scale="rr")
  res <- bars_run(d,"id","slot","y",adjustment=spec)
  ab <- coef(res$fit)[1,]
  pat <- res$fit$patterns
  stopifnot(all(pat$trials==2),all(pat$subjects[order(pat$events)]==c(30,20,10)))
  stopifnot(res$fit$summary$observations==120,res$audit$observed==180,
    res$subjects$cases[1]==1, res$subjects$ever[1],
    res$subjects$proportion[1]==1/3,
    abs(res$wide$y_propensity[1]-(ab[1]+0.5)/(sum(ab)+2.5))<1e-10)
  # Same model and covariates applied without re-estimating the prior.
  again <- bars_score(d,res$settings$priors,"id","slot",
                      adjustment=res$settings$adjustment)
  stopifnot(identical(again$wide,res$wide))
  # Interactive input path, using a mock console even in non-interactive R.
  ask <- local({
    answers <- c("oops","0","2","1.1")
    function(prompt) {
      answer <- answers[1L]
      answers <<- answers[-1L]
      answer
    }
  })
  reader <- if (exists("read_bars_values",inherits=TRUE)) read_bars_values else
    getFromNamespace("read_bars_values","BARSfit")
  entered <- suppressMessages(reader(c("group","age"),"rr",ask))
  stopifnot(identical(entered,c(group=2,age=1.1)))
})

local({
  guide <- if (exists("guide_inputs",inherits=TRUE)) guide_inputs else
    getFromNamespace("guide_inputs","BARSfit")
  answers <- c("1","2","3","","","","","","")
  ask <- function(prompt) {
    stopifnot(length(answers)>0L)
    tmp <- answers[1L]
    answers <<- answers[-1L]
    tmp
  }
  d <- bars_example()
  recipe <- suppressMessages(guide(d,ask))
  result <- bars_guide(d,recipe)
  stopifnot(!length(answers),identical(result$wide,bars_run(d,"person","occasion","event")$wide))
  answers <- c("person","occasion","event","original_slots","2","","","estimate",
               "exposed","0","cap","","weighted","prior")
  # Both groups must contain a mix of observed outcomes.
  d$exposed <- as.integer(d$person %% 6L %in% c(1,4,5))
  recipe <- suppressMessages(guide(d,ask))
  stopifnot(!length(answers),bars_guide(d,recipe)$audit$adjusted)
})
