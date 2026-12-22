library(BARSfit)
fails <- function(expr) inherits(try(force(expr), silent=TRUE), "try-error")
# Synthetic paired histories 00, 01, 10, 11 in proportions 3:1:1:1.
# P(Y1=1)=1/3, P(Y2=1 | Y1=1)=1/2, giving alpha=1, beta=2.
d <- data.frame(person=rep(1:60,each=2), visit=rep(1:2,60),
                a=rep(c(0,0,0,0,0,0,0,1,1,0,1,1),10))
d$b <- 1-d$a
x <- bars_fit(d,"person","visit",c("a","b"))
stopifnot(max(abs(coef(x)-rbind(c(1,2),c(2,1)))) < 1e-4,
          all(x$summary$subjects==60), all(x$summary$status=="ok"),
          !x$fits$a$summary$final_grid_edge,
          abs(x$fits$a$summary$glm_minus_grid)<1e-6)
independent <- sum(lbeta(1+rowSums(matrix(d$a,ncol=2,byrow=TRUE)),
                        4-rowSums(matrix(d$a,ncol=2,byrow=TRUE)))-lbeta(1,2))
stopifnot(abs(independent-x$fits$a$logLik)<1e-6)
f <- bars_history(d,"person","visit","a")
far <- bars_adaptive_grid(f$y,f$n1,f$n0,start=c(.01,.02))
stopifnot(far$summary$expansions>0,abs(far$alpha-1)<1e-4)
# Rare outcome with exact finite prior (1, 99), for which large concentration
# makes ordinary two-dimensional gradient searches sensitive to the start.
first <- rep(c(0,0,1,1), c(9900,99,99,2))
second <- rep(c(0,1,0,1), c(9900,99,99,2))
zero <- numeric(length(first))
rare <- bars_adaptive_grid(c(first,second), c(zero,first), c(zero,1-first))
stopifnot(abs(rare$alpha-1)<1e-4, abs(rare$beta-99)<1e-2,
          abs(rare$summary$optimizer_alpha-1)<1e-4,
          abs(rare$summary$optimizer_beta-99)<1e-2,
          abs(rare$summary$optimizer_minus_grid)<1e-6)
# An exactly independent paired sample has no finite positive concentration.
stopifnot(fails(bars_adaptive_grid(c(0,0,1,1,0,1,0,1), c(0,0,0,0,0,0,1,1),
                                  c(0,0,0,0,1,1,0,0))))
# Timing, missing observations, original slots and non-contiguous IDs.
z <- data.frame(key=c("q","b","q","q","b","q"),
                order=c(3,2,1,2,1,4), y=c(1,1,NA,0,1,0))
histories <- function(method) bars_history(z,"key","order","y",selection=method)
o <- histories("first_observed")
s <- histories("original_slots")
u <- histories("all")
stopifnot(all(o$row==c(4,1,5,2)),all(o$n1==c(0,0,0,1)),all(o$n0==c(0,1,0,0)),
          all(s$row==c(4,5,2)),all(s$n1==c(0,0,1)),
          all(u$row==c(4,1,6,5,2)),all(u$n1==c(0,0,1,0,1)),
          all(u$n0==c(0,1,1,0,0)))
d$bad <- 0
m <- bars_fit(d,"person","visit",c("a","b","bad"),
              eligible=list(a=d$person<=30,b=d$person>12,bad=d$person>0),
              on_error="record")
stopifnot(all(m$summary$subjects==c(30,48,60)),is.null(m$fits$bad),
          is.na(coef(m)["bad","alpha"]),all(m$summary$status[1:2]=="ok"))
stopifnot(fails(bars_fit(rbind(d,d[1,]),"person","visit","a")),
          fails(bars_fit(d,"person","visit","a",k=1)),
          fails(bars_fit(d,"person","visit","a",eligible=TRUE)),
          fails(bars_adaptive_grid(f$y,f$n1,f$n0,max_iter=1)),
          fails(bars_adaptive_grid(c(0,1,2),c(0,0,1),c(0,1,0))),
          fails(bars_adaptive_grid(c(0,0,1,1),c(0,0,0,1),c(0,1,0,0))),
          fails(bars_adaptive_grid(c(1,0,1),c(0,0,1),c(0,NA,0))))
