bars_fit <- function(data, id, occasion, outcomes, eligible = NULL,
                     selection = c("first_observed", "original_slots", "all"),
                     k = 2L, on_error = c("stop", "record"), ...) {
  check_columns(data, id, occasion, outcomes)
  outcomes <- unname(outcomes)
  selection <- match.arg(selection)
  on_error <- match.arg(on_error)
  if (is.list(eligible) && (is.data.frame(eligible) || anyDuplicated(names(eligible)) ||
      !setequal(names(eligible), outcomes) || any(vapply(eligible, is.null, logical(1)))))
    stop("Use a named list with one logical eligibility vector per outcome.")
  fits <- rows <- patterns <- vector("list",length(outcomes))
  names(fits) <- outcomes
  for (i in seq_along(outcomes)) {
    nm <- outcomes[i]
    use <- if (is.list(eligible)) eligible[[nm]] else eligible
    h <- NULL
    result <- tryCatch({
      h <- bars_history(data, id, occasion, nm, use, selection, k)
      bars_adaptive_grid(h$y, h$n1, h$n0, ...)
    }, error=function(e) e)
    failed <- inherits(result, "error")
    if (failed && on_error == "stop")
      stop(nm, ": ", conditionMessage(result), call.=FALSE)
    if (!failed) fits[[i]] <- result
    # The distribution of final trial and event counts determines the
    # likelihood for complete, unweighted histories.
    if (!is.null(h)) {
      final <- !duplicated(data[[id]][h$row],fromLast=TRUE)
      tab <- stats::aggregate(list(subjects=rep(1L,sum(final))),
        list(trials=h$n1[final]+h$n0[final]+1,events=h$n1[final]+h$y[final]),sum)
      patterns[[i]] <- data.frame(outcome=nm,tab)
    }
    rows[[i]] <- data.frame(outcome=nm,
      subjects=if (is.null(h)) NA_integer_ else sum(h$n1+h$n0==0),
      observations=if (is.null(h)) NA_integer_ else nrow(h),
      cases=if (is.null(h)) NA_integer_ else sum(h$y),
      alpha=if (failed) NA_real_ else result$alpha,
      beta=if (failed) NA_real_ else result$beta,
      logLik=if (failed) NA_real_ else result$logLik,
      status=if (failed) conditionMessage(result) else "ok")
  }
  structure(list(summary=do.call(rbind,rows), fits=fits,
                 patterns=do.call(rbind,patterns),
                 selection=selection, k=if (selection=="all") NULL else k),
            class="bars_fit")
}

print.bars_fit <- function(x, ...) {
  cat("BARS prior estimates |", x$selection)
  if (!is.null(x$k)) cat(" | k =", x$k)
  cat("\n")
  print(x$summary, row.names=FALSE, ...)
  invisible(x)
}

coef.bars_fit <- function(object, ...) {
  ans <- as.matrix(object$summary[c("alpha","beta")])
  rownames(ans) <- object$summary$outcome
  ans
}
