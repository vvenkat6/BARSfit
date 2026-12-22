# Keep a design specification, not the input data or the caller's environment.
check_rhs <- function(expr) {
  if (is.name(expr)) return(as.character(expr) != ".")
  is.call(expr) && as.character(expr[[1L]])[1L] %in% c("+", ":", "*", "(") &&
    all(vapply(as.list(expr)[-1L], check_rhs, logical(1)))
}

adjustment_design <- function(data, spec) {
  vars <- names(spec$reference)
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)) ||
      !all(vars %in% names(data))) stop("Check the adjustment columns.")
  # Append the reference row to keep its encoding identical to that of the data.
  x <- list()
  contrasts <- list()
  for (nm in vars) {
    v <- data[[nm]]
    r <- spec$reference[[nm]]
    lv <- spec$levels[[nm]]
    if (!is.null(dim(v))) stop("Use a vector for ", nm)
    if (is.null(lv)) {
      if (!(is.numeric(v) || is.logical(v)) || !(is.numeric(r) || is.logical(r)) ||
          !is.finite(r) || any(is.infinite(v))) stop("Invalid numeric covariate or reference for ", nm)
      x[[nm]] <- c(as.numeric(v), as.numeric(r))
    } else {
      if (!(is.factor(v) || is.character(v))) stop("Expected a categorical variable for ", nm)
      vals <- c(as.character(v),as.character(r))
      if (any(!is.na(vals) & !vals %in% lv)) stop("Unknown factor level for ", nm)
      x[[nm]] <- factor(vals, levels=lv)
      contrasts[[nm]] <- stats::contr.treatment(lv)
    }
  }
  f <- stats::as.formula(spec$formula, env=baseenv())
  frame <- stats::model.frame(f, as.data.frame(x, check.names=FALSE),
                              na.action=stats::na.pass, drop.unused.levels=FALSE)
  mm <- stats::model.matrix(f, frame,
    contrasts.arg=if (length(contrasts)) contrasts else NULL)
  if (nrow(mm) != nrow(data)+1L || anyDuplicated(colnames(mm)))
    stop("Ambiguous adjustment design. Check factor levels and predictor names.")
  mm <- mm[,colnames(mm)!="(Intercept)",drop=FALSE]
  if (any(is.infinite(mm))) stop("Nonfinite design values. Check predictor units.")
  list(x=mm[seq_len(nrow(data)),,drop=FALSE], ref=mm[nrow(mm),,drop=TRUE])
}

read_bars_values <- function(terms, scale, ask=readline) {
  value <- numeric(length(terms))
  names(value) <- terms
  for (nm in terms) {
    repeat {
      raw <- trimws(ask(paste0(nm, if (scale=="rr") " RR" else " log(RR)", " = ")))
      if (!nzchar(raw) || raw==":quit") stop("Coefficient entry cancelled.", call.=FALSE)
      number <- suppressWarnings(as.numeric(raw))
      if (is.finite(number) && (scale!="rr" || number>0)) break
      message(if (scale=="rr") "Enter a positive risk ratio." else "Enter a finite number.")
    }
    value[nm] <- number
  }
  value
}

make_bars_design <- function(data,formula,reference,below_one,scale) {
  if (!inherits(formula,"formula") || length(formula)!=2L || !check_rhs(formula[[2L]]))
    stop("Use a one-sided formula of column names, +, * and : only. Prepare transformations first.")
  vars <- all.vars(formula)
  if (!length(vars) || !is.data.frame(data) || !all(vars %in% names(data)))
    stop("All specified predictors must be columns in data.")
  if (!is.list(reference) || anyDuplicated(names(reference)) ||
      !setequal(names(reference),vars) ||
      any(!vapply(reference, function(r) is.atomic(r) && length(r)==1L &&
                     is.null(dim(r)) && !is.na(r), logical(1))))
    stop("Supply one named, nonmissing reference value per predictor in a list.")
  lv <- list()
  for (nm in vars) {
    v <- data[[nm]]
    if (is.character(v) || is.factor(v)) {
      if (is.ordered(v)) stop("Convert ordered factors to unordered factors for treatment coding.")
      levels_nm <- if (is.factor(v)) levels(v) else levels(factor(v))
      if (length(levels_nm)<2L || anyNA(levels_nm))
        stop("Specify at least two nonmissing levels for ", nm)
      lv[[nm]] <- levels_nm
    }
  }
  spec <- list(formula=paste(deparse(formula), collapse=" "),reference=reference[vars],
               levels=lv,below_one=below_one,scale=scale)
  design <- adjustment_design(data,spec)
  list(spec=spec,x=design$x)
}

bars_adjustment <- function(data, formula, reference, coefficients=NULL,
                            scale=c("log_rr","rr"),
                            below_one=c("error","cap","allow")) {
  scale <- match.arg(scale)
  below_one <- match.arg(below_one)
  design <- make_bars_design(data,formula,reference,below_one,scale)
  spec <- design$spec
  lv <- spec$levels
  vars <- names(spec$reference)
  terms <- colnames(design$x)
  if (is.null(coefficients)) {
    if (!interactive()) stop("Supply named coefficients in a script or knitted report.")
    message("Enter one value per term. Blank input cancels. Use log-link effects, not odds ratios.")
    for (nm in names(lv)) message(nm, " coding baseline = ", lv[[nm]][1L])
    message("Scoring reference: ",paste(vars,unlist(lapply(spec$reference,as.character)),
                                        sep="=",collapse=", "))
    coefficients <- read_bars_values(terms,scale)
  }
  if (!is.numeric(coefficients) || !is.null(dim(coefficients)) ||
      any(!is.finite(coefficients)) || anyDuplicated(names(coefficients)))
    stop("Provide a finite named coefficient vector.")
  # A common intercept cancels out of the risk ratio.
  if ("(Intercept)" %in% names(coefficients))
    coefficients <- coefficients[names(coefficients)!="(Intercept)"]
  if (!setequal(names(coefficients),terms))
    stop("Expected exactly these coefficient names: ",paste(terms, collapse=", "))
  if (scale=="rr" && any(coefficients<=0)) stop("Each RR must be positive.")
  spec$coefficients <- coefficients[terms]
  spec$log_rr <- if (scale=="rr") log(spec$coefficients) else spec$coefficients
  structure(spec,class="bars_adjustment")
}

adjustment_weights <- function(data, spec, event, denominator, missing_covariate) {
  if (!inherits(spec,"bars_adjustment")) stop("Use bars_adjustment() to define the adjustment.")
  if (denominator=="fixed" && spec$below_one=="allow")
    stop("Uncapped weights are incompatible with the fixed denominator. Choose error or cap.")
  design <- adjustment_design(data,spec)
  if (!identical(colnames(design$x),names(spec$log_rr)))
    stop("Adjustment terms changed since the coefficients were entered.")
  centered <- sweep(design$x,2L,design$ref,"-")
  lp <- as.vector(centered %*% spec$log_rr)
  if (any(is.infinite(lp))) stop("Nonfinite linear predictor. Check covariate units.")
  if (missing_covariate=="error" && any(event & is.na(lp)))
    stop("An affected row lacks adjustment data. Review it or set missing_covariate='propagate'.")
  low <- event & !is.na(lp) & lp < -1e-12
  if (any(low) && spec$below_one=="error")
    stop(sum(low)," affected rows have RR below one. Check the reference or explicitly choose cap or allow.")
  lp[!is.na(lp) & abs(lp)<1e-12] <- 0
  weight <- numeric(nrow(data))
  active <- lp[event]
  if (spec$below_one=="cap") active <- pmax(0,active)
  weight[event] <- exp(-active)
  if (any(event & !is.na(weight) & (!is.finite(weight) | weight<=0)))
    stop("Unrepresentable weights. Check coefficients and covariate units.")
  list(weight=weight,below=low)
}

# A separate log-binomial fit uses observed eligible records in its own sample.
bars_learn <- function(data, formula, reference, eligible=NULL,
                       below_one=c("error","cap","allow")) {
  below_one <- match.arg(below_one)
  if (!inherits(formula,"formula") || length(formula)!=3L || !is.name(formula[[2L]]))
    stop("Use a single binary response and predictors, e.g. event ~ age + group.")
  outcome <- as.character(formula[[2L]])
  if (!is.data.frame(data) || !outcome %in% names(data)) stop("Unknown outcome.")
  rhs <- stats::as.formula(call("~",formula[[3L]]),env=baseenv())
  if (outcome %in% all.vars(rhs)) stop("The response cannot be a predictor.")
  if (is.null(eligible)) eligible <- rep(TRUE,nrow(data))
  if (!is.logical(eligible) || !is.null(dim(eligible)) ||
      length(eligible)!=nrow(data) || anyNA(eligible))
    stop("Supply one TRUE or FALSE per adjustment row.")
  y <- data[[outcome]]
  if (!(is.numeric(y) || is.logical(y)) || !is.null(dim(y)) ||
      any(eligible & !is.na(y) & !(y %in% 0:1)))
    stop("Use a binary adjustment response with missing values coded NA.")
  design <- make_bars_design(data,rhs,reference,below_one,"log_rr")
  keep <- eligible & !is.na(y) & stats::complete.cases(design$x)
  use_y <- as.numeric(y[keep])
  if (length(unique(use_y)) != 2L) stop("Need events and nonevents in the adjustment sample.")
  X <- cbind("(Intercept)"=1,design$x[keep,,drop=FALSE])
  fit <- stats::glm.fit(X,use_y,family=stats::binomial(link="log"),
    start=c(log(mean(use_y)),rep(0,ncol(X)-1L)),control=stats::glm.control(maxit=150))
  if (!isTRUE(fit$converged) || isTRUE(fit$boundary) ||
      any(!is.finite(fit$coefficients)) || fit$rank<ncol(X) ||
      any(!is.finite(fit$fitted.values) | fit$fitted.values<=0 | fit$fitted.values>=1))
    stop("The log-binomial model is singular, on the boundary or failed to converge.")
  if (any(abs(fit$coefficients)>10)) warning("Large log-risk coefficient. Review sparse cells.")
  spec <- design$spec
  spec$coefficients <- spec$log_rr <- fit$coefficients[-1L]
  spec$training <- list(outcome=outcome,eligible=sum(eligible),observed=sum(keep),
                        events=sum(use_y),intercept=unname(fit$coefficients[1L]))
  structure(spec,class="bars_adjustment")
}
