bars_adaptive_grid <- function(y, n1, n0, start = NULL, max_iter = 50L,
                               log_tol = 1e-6, ll_tol = 1e-6) {
  inputs <- list(y, n1, n0)
  if (!length(y) || length(n1) != length(y) || length(n0) != length(y))
    stop("Provide three nonempty vectors of the same length.")
  for (x in inputs) {
    if (!(is.numeric(x) || is.logical(x)) || !is.null(dim(x)) || any(!is.finite(x)))
      stop("Use numeric vectors with no missing values. Check eligibility and missingness.")
  }
  if (!all(y %in% 0:1) || length(unique(y)) < 2L)
    stop("The binary response must include both 0 and 1.")
  if (any(n1 < 0 | n0 < 0 | n1 != floor(n1) | n0 != floor(n0)))
    stop("n1 and n0 must be nonnegative integer counts before each observation.")
  if (all(n1 + n0 == 0))
    stop("Only first observations. The two beta parameters are not identifiable.")
  if (!any((y == 1 & n0 > 0) | (y == 0 & n1 > 0)))
    stop("No mixed histories. The likelihood favors concentration approaching zero.")
  if (!any((y == 1 & n1 > 0) | (y == 0 & n0 > 0)))
    stop("No repeated outcomes. No finite positive concentration estimate.")
  if (length(unique(paste(n1, n0))) == 1L)
    stop("A single history pattern cannot identify two parameters.")
  for (v in list(max_iter, log_tol, ll_tol))
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v <= 0)
      stop("Controls must be positive finite numeric scalars.")
  if (max_iter != floor(max_iter)) stop("max_iter must be an integer.")
  # Group identical offsets. This is the Bernoulli log likelihood of
  # glm(y ~ -1 + offset(log((a+n1)/(b+n0))), family=binomial("logit")).
  # Grouping avoids fitting thousands of zero-coefficient GLMs.
  dat <- data.frame(y=as.numeric(y), n1=as.numeric(n1), n0=as.numeric(n0))
  h <- stats::aggregate(data.frame(yes=dat$y, no=1-dat$y),
                        by=dat[c("n1","n0")], FUN=sum)
  stopifnot(sum(h$yes + h$no) == length(y))
  loglik <- function(a, b) {
    ll <- numeric(max(length(a), length(b)))
    for (j in seq_len(nrow(h))) {
      eta <- log(a + h$n1[j]) - log(b + h$n0[j])
      ll <- ll - h$yes[j]*log1p(exp(-eta)) - h$no[j]*log1p(exp(eta))
    }
    ll
  }

  # Initial center only. The grid can move in either direction.
  p <- mean(dat$y)
  if (is.null(start)) start <- 2*c(p, 1-p)
  if (!is.numeric(start) || length(start)!=2L || any(!is.finite(start) | start<=0))
    stop("start must be a positive finite pair c(alpha, beta).")
  center <- log(as.numeric(start))
  half <- 20L                    # 41 x 41 points including the center
  radius <- log(10)              # one order of magnitude in each direction
  limit <- 30                    # numerical guard, never accept a search limit
  history <- list()
  converged <- FALSE
  for (i in seq_len(max_iter)) {
    if (any(abs(center) + radius > limit))
      stop("Search is moving toward a limiting solution. Check recurrence and identifiability.")
    step <- radius / half
    offsets <- (-half):half
    grid <- expand.grid(da=offsets, db=offsets)
    aa <- exp(center[1] + step*grid$da)
    bb <- exp(center[2] + step*grid$db)
    ll <- loglik(aa, bb)
    best <- which.max(ll)
    move <- c(grid$da[best], grid$db[best])
    edge <- any(abs(move) == half)
    center <- center + step*move
    history[[i]] <- data.frame(iteration=i, alpha=aa[best], beta=bb[best],
      logLik=ll[best], log_step=step, grid_edge=edge,
      action=if (edge) "expand" else if (step <= log_tol) "finish" else "refine")
    if (edge) {
      # Recenter and expand instead of accepting a boundary estimate.
      radius <- radius * 1.5
    } else if (step <= log_tol) {
      converged <- TRUE
      break
    } else {
      radius <- step * 4
    }
  }
  if (!converged) stop("Adaptive grid did not converge. No estimates returned.")
  trace <- do.call(rbind, history)
  a <- exp(center[1])
  b <- exp(center[2])
  ll_grid <- loglik(a,b)

  # At infinite concentration the risk is constant. Reject a numerical
  # plateau there rather than reporting an arbitrary large finite pair.
  ll_constant <- sum(stats::dbinom(dat$y, 1, p, log=TRUE))
  if (ll_grid <= ll_constant + ll_tol)
    stop("No discernible likelihood improvement over the infinite-concentration limit.")

  # Independently check the final likelihood against the original GLM.
  dat$off <- log((a + dat$n1)/(b + dat$n0))
  glm_fit <- stats::glm(y ~ -1 + offset(off), data=dat,
                        family=stats::binomial(link="logit"))
  ll_glm <- as.numeric(stats::logLik(glm_fit))
  if (!is.finite(ll_glm) || abs(ll_glm-ll_grid) > ll_tol)
    stop("Grouped likelihood disagrees with the offset GLM.")

  # Check the grid without reusing its starting point or its search path.
  # At fixed s = alpha + beta, the likelihood is concave in mu = alpha/s.
  # A one-dimensional profile avoids flat gradients at very large s.
  profile_at <- function(log_s, details=FALSE) {
    s <- exp(log_s)
    score <- function(mu) sum(h$yes/(mu+h$n1/s) - h$no/(1-mu+h$n0/s))
    lo <- .Machine$double.eps
    hi <- 1-lo
    left <- score(lo)
    right <- score(hi)
    if (left <= 0) {
      mu <- lo
    } else if (right >= 0) {
      mu <- hi
    } else {
      mu <- stats::uniroot(score, c(lo,hi), f.lower=left, f.upper=right,
                           tol=1e-14, check.conv=TRUE)$root
    }
    theta <- c(mu,1-mu)*s
    total <- s+h$n1+h$n0
    value <- sum(h$yes*log((theta[1]+h$n1)/total) +
                 h$no*log((theta[2]+h$n0)/total))
    if (details) return(list(par=theta, value=value, boundary=mu<=lo || mu>=hi))
    value
  }
  # Scan the full log-concentration range first. Refine each candidate peak
  # by bounded scalar optimization, retaining the scan points as a safeguard.
  scan_s <- seq(-limit, limit+1, by=1)
  scan_ll <- vapply(scan_s, profile_at, numeric(1))
  inner <- 2:(length(scan_s)-1L)
  peaks <- inner[scan_ll[inner] >= scan_ll[inner-1L] &
                 scan_ll[inner] >= scan_ll[inner+1L] &
                (scan_ll[inner] > scan_ll[inner-1L] |
                 scan_ll[inner] > scan_ll[inner+1L])]
  candidates <- vapply(peaks, function(i)
    stats::optimize(profile_at, scan_s[c(i-1L,i+1L)], maximum=TRUE,
                    tol=1e-10)$maximum, numeric(1))
  points <- c(scan_s, candidates)
  values <- c(scan_ll, vapply(candidates, profile_at, numeric(1)))
  check <- profile_at(points[which.max(values)], details=TRUE)
  gap <- check$value - ll_grid
  if (check$boundary || any(abs(log(check$par)) >= limit-1e-5) ||
      !is.finite(gap) || abs(gap) > ll_tol || max(abs(log(check$par)-center)) > 1e-3)
    stop(sprintf(paste0("Verify the fit before use. Grid (%.9g, %.9g), ",
      "profile (%.9g, %.9g), log likelihood difference %.6g."),
      a,b,check$par[1],check$par[2],gap))
  summary <- data.frame(observations=length(y), cases=sum(y), alpha=a, beta=b,
    logLik=ll_grid, optimizer_alpha=check$par[1], optimizer_beta=check$par[2],
    optimizer_minus_grid=gap, glm_minus_grid=ll_glm-ll_grid,
    expansions=sum(trace$grid_edge), final_grid_edge=trace$grid_edge[nrow(trace)])
  list(alpha=a, beta=b, logLik=ll_grid, summary=summary, trace=trace)
}
