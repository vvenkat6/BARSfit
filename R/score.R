# Convert a fitted object or named parameter matrix to a common representation.
prior_table <- function(fit) {
  if (inherits(fit, "bars_fit")) fit <- stats::coef(fit)
  if (!is.matrix(fit) || !is.numeric(fit) || !nrow(fit) ||
      is.null(rownames(fit)) || anyDuplicated(rownames(fit)) ||
      anyDuplicated(colnames(fit)) || !all(c("alpha","beta") %in% colnames(fit)))
    stop("Use a bars_fit or a numeric matrix with outcome row names and alpha, beta columns.")
  fit[,c("alpha","beta"),drop=FALSE]
}

# Each outcome must be explicit, including any intentionally left unadjusted.
as_specs <- function(adjustment, outcomes) {
  if (is.null(adjustment)) return(stats::setNames(vector("list",length(outcomes)),outcomes))
  if (inherits(adjustment,"bars_adjustment")) {
    if (length(outcomes)!=1L) stop("Name an adjustment or NULL for each outcome.")
    adjustment <- stats::setNames(list(adjustment),outcomes)
  }
  if (!is.list(adjustment) || anyDuplicated(names(adjustment)) ||
      !setequal(names(adjustment),outcomes) ||
      any(!vapply(adjustment,function(x) is.null(x) || inherits(x,"bars_adjustment"),logical(1))))
    stop("Use an adjustment list named for every outcome, with NULL for an unadjusted outcome.")
  adjustment[outcomes]
}

# Local cumulative sums prevent a missing increment from crossing an ID boundary.
local_totals <- function(values,groups) {
  unlist(lapply(split(values,groups),cumsum),use.names=FALSE)
}

bars_score <- function(data, fit, id, occasion, outcomes=NULL, adjustment=NULL,
                       eligible=NULL, denominator=c("weighted","fixed"),
                       empty=c("prior","missing"),
                       missing_covariate=c("error","propagate")) {
  params <- prior_table(fit)
  if (is.null(outcomes)) outcomes <- rownames(params)
  check_columns(data,id,occasion,outcomes)
  outcomes <- unname(outcomes)
  if (!all(outcomes %in% rownames(params))) stop("No prior for at least one requested outcome.")
  params <- params[outcomes,,drop=FALSE]
  if (any(!is.finite(params) | params<=0) || any(!is.finite(rowSums(params))))
    stop("Check fit status. Each selected prior must have two finite positive shapes.")
  specs <- as_specs(adjustment,outcomes)
  denominator <- match.arg(denominator)
  empty <- match.arg(empty)
  missing_covariate <- match.arg(missing_covariate)
  if (is.list(eligible) && (is.data.frame(eligible) || anyDuplicated(names(eligible)) ||
      !setequal(names(eligible),outcomes) || any(vapply(eligible,is.null,logical(1)))))
    stop("Provide exactly one scoring eligibility mask per outcome.")
  z <- data[[id]]
  t <- data[[occasion]]
  if (!is.atomic(z) || !is.null(dim(z)) || anyNA(z) || !is.numeric(t) ||
      !is.null(dim(t)) || any(!is.finite(t)) || anyDuplicated(data.frame(id=z,occasion=t)))
    stop("Use nonmissing IDs with finite numeric occasions unique within each subject.")
  ids <- unique(z)
  groups <- match(z,ids)
  ord <- order(groups,t)
  g <- factor(groups[ord],levels=seq_along(ids))
  first <- !duplicated(g)
  last <- !duplicated(g,fromLast=TRUE)
  n <- nrow(data)
  wide <- data.frame(ids,check.names=FALSE)
  names(wide) <- id
  if (id %in% paste0(outcomes,"_propensity")) stop("ID conflicts with a propensity column name.")
  subjects <- histories <- audits <- vector("list",length(outcomes))
  for (i in seq_along(outcomes)) {
    nm <- outcomes[i]
    mask <- if (is.list(eligible)) eligible[[nm]] else eligible
    if (is.null(mask)) mask <- rep(TRUE,n)
    if (!is.logical(mask) || !is.null(dim(mask)) || length(mask)!=n || anyNA(mask))
      stop(nm, ": scoring eligibility must supply one TRUE or FALSE per row.")
    y <- data[[nm]]
    if (!(is.numeric(y) || is.logical(y)) || !is.null(dim(y)) ||
        any(mask & !is.na(y) & !(y %in% 0:1)))
      stop(nm, ": use 0, 1 or missing for eligible outcomes.")
    observed <- mask & !is.na(y)
    event <- observed & y==1
    spec <- specs[[nm]]
    if (is.null(spec)) {
      w <- list(weight=as.numeric(event),below=rep(FALSE,n))
    } else {
      if (!is.null(spec$training) && !identical(nm,spec$training$outcome))
        stop("The fitted adjustment belongs to ",spec$training$outcome,", not ",nm,".")
      if (nm %in% names(spec$reference)) stop("The current outcome cannot adjust itself.")
      w <- tryCatch(adjustment_weights(data,spec,event,denominator,missing_covariate),
                    error=function(e) stop(nm,": ",conditionMessage(e),call.=FALSE))
    }
    inc1 <- w$weight[ord]
    inc0 <- if (denominator=="fixed") as.numeric(observed[ord])-inc1 else
      as.numeric(observed[ord] & !event[ord])
    a <- params[nm,"alpha"]
    b <- params[nm,"beta"]
    cum1 <- local_totals(inc1,g)
    cum0 <- local_totals(inc0,g)
    if (any(is.infinite(cum1+cum0))) stop("Overflow in cumulative trial contributions.")
    after <- (a+cum1)/(a+b+cum1+cum0)
    before <- c(a/(a+b),after[-n])
    before[first] <- a/(a+b)
    count <- local_totals(as.numeric(observed[ord]),g)
    cases <- local_totals(as.numeric(event[ord]),g)
    raw <- (a+cases)/(a+b+count)
    histories[[i]] <- data.frame(row=ord,id=z[ord],occasion=t[ord],outcome=nm,
      eligible=mask[ord],observed=observed[ord],y=y[ord],
      increment1=inc1,increment0=inc0,below_one=w$below[ord],
      before=before,after=after,raw_after=raw)
    score <- after[last]
    raw_score <- raw[last]
    num <- count[last]
    none <- num==0
    if (empty=="missing") {
      score[none] <- NA_real_
      raw_score[none] <- NA_real_
    }
    subjects[[i]] <- data.frame(id=ids,outcome=nm,
      n_observed=num,cases=cases[last],prior_only=none,
      ever=ifelse(none,NA,cases[last]>0),
      proportion=ifelse(none,NA_real_,cases[last]/pmax(1,num)),
      total1=cum1[last],total0=cum0[last],raw_score=raw_score,score=score)
    wide[[paste0(nm,"_propensity")]] <- score
    good <- score[is.finite(score)]
    # Version 0.2 recipes used explicit profiles without reference metadata.
    method <- if (is.null(spec)) "none" else if (is.null(spec$reference_method)) "fixed" else
      spec$reference_method
    info <- spec$reference_info
    usable <- event & !is.na(w$weight)
    capped <- if (identical(spec$below_one,"cap")) sum(w$below) else 0L
    audits[[i]] <- data.frame(outcome=nm,alpha=a,beta=b,adjusted=!is.null(spec),
      subjects=length(ids),observed=sum(observed),events=sum(event),
      ineligible=sum(!mask),missing_outcome=sum(mask & is.na(y)),
      prior_only=sum(none),missing_adjustment=sum(event & is.na(w$weight)),
      events_below_one=sum(w$below),missing_score=sum(is.na(score)),
      mean=if(length(good)) mean(good) else NA_real_,sd=stats::sd(good),
      min=if(length(good)) min(good) else NA_real_,max=if(length(good)) max(good) else NA_real_,
      reference_method=method,reference_risk=if (is.null(info)) NA_real_ else info$risk,
      reference_n=if (is.null(info)) NA_integer_ else info$n,
      reference_sparse=if (is.null(info)) NA else info$sparse,
      usable_events=sum(usable),events_capped=capped,
      pct_capped=if (any(usable)) 100*capped/sum(usable) else NA_real_,
      events_full_weight=sum(w$weight[usable]==1),
      events_downweighted=sum(w$weight[usable]<1),
      events_upweighted=sum(w$weight[usable]>1),
      reference_pool_n=if (is.null(info$pool_n)) NA_integer_ else info$pool_n,
      reference_zero_event_level=if (is.null(info$zero_event_level)) NA else info$zero_event_level)
  }
  structure(list(wide=wide, subjects=do.call(rbind,subjects),
    history=do.call(rbind,histories), audit=do.call(rbind,audits),
    settings=list(priors=params,adjustment=specs,denominator=denominator,
                  empty=empty,missing_covariate=missing_covariate)),
    class="bars_scores")
}

print.bars_scores <- function(x, ...) {
  cat("BARS scores for", nrow(x$wide), "subjects. Review $audit for missingness.\n")
  print(x$audit[,c("outcome","alpha","beta","observed","prior_only","missing_score","mean","sd")],
        row.names=FALSE,...)
  invisible(x)
}

bars_run <- function(data, id, occasion, outcomes, adjustment=NULL,
                     fit_eligible=NULL, score_eligible=NULL,
                     selection=c("first_observed","original_slots","all"),
                     k=2L, denominator=c("weighted","fixed"),
                     empty=c("prior","missing"), missing_covariate=c("error","propagate"), ...) {
  selection <- match.arg(selection)
  fit <- bars_fit(data,id,occasion,outcomes,eligible=fit_eligible,
                  selection=selection,k=k,...)
  if (any(fit$summary$status!="ok"))
    stop("Use bars_fit(on_error='record') to inspect failures, then bars_score() on successful outcomes.")
  result <- bars_score(data,fit,id,occasion,outcomes,adjustment,
                       eligible=score_eligible,denominator=match.arg(denominator),
                       empty=match.arg(empty),missing_covariate=match.arg(missing_covariate))
  result$fit <- fit
  result
}
