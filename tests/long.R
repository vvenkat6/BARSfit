library(BARSfit)

local({
  fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
  d <- data.frame(key = factor(c("Z","A")), total = c(3L,2L),
                  date = as.Date(c("2020-01-01","2020-02-01")),
                  y3 = c(1,NA), y1 = c(0L,1L), y2 = c(NA_integer_,0L))
  d$g1 <- factor(c("a","b"))
  d$g2 <- factor(c(NA,"b"), levels = levels(d$g1))
  d$g3 <- factor(c("b",NA), levels = levels(d$g1))
  spec <- list(y = c("y1","y2","y3"), group = c("g1","g2","g3"))
  x <- bars_long(d, "key", spec, keep = c("total","date"))
  stopifnot(identical(names(x), c("key","occasion","total","date","y","group")),
            identical(x$key, rep(d$key, each = 3L)),
            identical(x$occasion, rep(1:3, 2L)),
            identical(x$total, rep(d$total, each = 3L)),
            identical(x$date, rep(d$date, each = 3L)),
            identical(x$y, c(0,NA,1,1,0,NA)),
            identical(x$group, factor(c("a",NA,"b","b","b",NA))),
            identical(bars_long(d, "key", list(y = "y1"))$y, d$y1))
  stopifnot(fails(bars_long(rbind(d,d), "key", spec)),
            fails(bars_long(d, "key", list("y1"))),
            fails(bars_long(d, "key", list(y = "y1", z = c("g1","g2")))),
            fails(bars_long(d, "key", list(y = c("y1","g2")))),
            fails(bars_long(d, "key", list(occasion = "y1"))),
            fails(bars_long(d, "key", list(y = "unknown"))))
  d$g3 <- factor(d$g3, levels = c("b","a"))
  stopifnot(fails(bars_long(d, "key", spec)))
  d$key[1] <- NA
  stopifnot(fails(bars_long(d, "key", list(y = "y1"))))
})
