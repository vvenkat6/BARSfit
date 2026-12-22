# Reference selection is confined to adjustment construction. Scoring never
# estimates a new reference from the rows being scored.
adjustment_pool <- function(data,eligible) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)))
    stop("Use a nonempty adjustment data frame with unique column names.")
  if (is.null(eligible)) return(rep(TRUE,nrow(data)))
  if (!is.logical(eligible) || !is.null(dim(eligible)) ||
      length(eligible)!=nrow(data) || anyNA(eligible))
    stop("Supply one TRUE or FALSE per adjustment row.")
  eligible
}

# Strip row names, attributes and factor codes. Only predictor values are
# needed to recreate the reference design on another dataset.
observed_profile <- function(data,vars,row) {
  stats::setNames(lapply(vars,function(nm) {
    v <- data[[nm]]
    if (is.factor(v) || is.character(v)) as.character(v[row]) else as.numeric(v[row])
  }),vars)
}

# Compare the exact joint profile and also report marginal support by
# category. An exact match may be a singleton with continuous predictors.
reference_support <- function(data,rows,spec,y,min_cell,base_rows=rows) {
  learned <- !is.null(y)
  matches <- rep(TRUE,length(rows))
  levels_table <- list()
  for (nm in names(spec$reference)) {
    v <- data[[nm]][rows]
    ref <- spec$reference[[nm]]
    lv <- spec$levels[[nm]]
    if (!is.null(lv)) {
      v <- as.character(v)
      ref <- as.character(ref)
    } else {
      v <- as.numeric(v)
      ref <- as.numeric(ref)
      # A numeric variable may look binary only inside the reference pool.
      if (length(v) && all(v %in% 0:1) &&
          all(as.numeric(data[[nm]][base_rows]) %in% 0:1)) lv <- 0:1
    }
    matches <- matches & v==ref
    if (is.null(lv)) next
    code <- match(v,lv)
    n <- tabulate(code,nbins=length(lv))
    events <- if (learned) tabulate(code[y==1],nbins=length(lv)) else rep(NA_integer_,length(lv))
    levels_table[[nm]] <- data.frame(predictor=nm,level=as.character(lv),
      selected=lv==ref,n=n,events=events,nonevents=n-events,
      sparse=if (learned) (events<min_cell | n-events<min_cell) else n<min_cell)
  }
  n <- sum(matches)
  events <- if (learned) sum(y[matches]) else NA_integer_
  level_counts <- if (length(levels_table)) do.call(rbind,unname(levels_table)) else
    data.frame(predictor=character(),level=character(),selected=logical(),n=integer(),
               events=integer(),nonevents=integer(),sparse=logical())
  list(n=n,events=events,nonevents=n-events,
       sparse=if (learned) (events<min_cell || n-events<min_cell) else n<min_cell,
       min_cell=min_cell,level_counts=level_counts)
}

resolve_reference <- function(data,design,spec,min_cell,y=NULL) {
  base_rows <- which(design$keep)
  in_pool <- design$reference_keep[base_rows]
  rows <- base_rows[in_pool]
  pool_y <- if (is.null(y)) NULL else y[in_pool]
  minimum <- spec$reference_method!="fixed"
  tied_n <- NA_integer_
  if (minimum) {
    if (!length(rows)) stop("No complete eligible rows for the minimum reference.")
    # The intercept is constant. Ranking on the log scale also works when
    # the user supplies relative effects without an intercept.
    eta <- as.vector(design$x[rows,,drop=FALSE] %*% spec$log_rr)
    if (any(!is.finite(eta))) stop("Nonfinite log risk in the reference pool.")
    i <- which.min(eta)
    log_ref <- eta[i]
    tied_n <- sum(eta==log_ref)
    spec$reference <- observed_profile(data,names(spec$reference),rows[i])
  } else {
    log_ref <- sum(design$ref * spec$log_rr)
  }
  support <- reference_support(data,rows,spec,pool_y,min_cell,base_rows)
  # A risk estimate may approach zero for an entire model category. Distinguish
  # that from a small reference pool or a singleton continuous profile.
  training_cells <- if (all(in_pool)) support$level_counts else
    reference_support(data,base_rows,spec,y,min_cell)$level_counts
  empty <- training_cells[training_cells$selected & training_cells$n>0 &
                          !is.na(training_cells$events) & training_cells$events==0,,drop=FALSE]
  zero <- if (is.null(y)) NA else nrow(empty)>0L
  risk <- if (is.null(y)) NA_real_ else exp(spec$training$intercept + log_ref)
  notes <- character()
  zero_note <- NULL
  if (!is.null(y) && (!is.finite(risk) || risk<=0 || risk>=1)) {
    notes <- paste0(spec$training$outcome,
      " has a reference risk outside (0, 1). Review extrapolation before scoring.",
      " The risk is reported as NA and the specified relative effects are retained.")
    risk <- NA_real_
  }
  if (minimum && isTRUE(zero)) {
    label <- paste(empty$predictor,empty$level,sep="=",collapse=", ")
    zero_note <- paste0(spec$training$outcome,": ",spec$reference_method,
      " selected a category with zero events in the full adjustment sample (",label,"). ",
      "This can drive event weights close to zero. Review the model and reference pool.")
    notes <- c(notes,zero_note)
  }
  if (minimum && support$sparse) {
    counts <- if (is.null(y)) paste(support$n,"rows") else
      paste(support$events,"events and",support$nonevents,"nonevents")
    cells <- support$level_counts
    small <- cells[cells$selected & cells$sparse,,drop=FALSE]
    detail <- if (nrow(small)) paste0(" Sparse levels include ",
      paste(small$predictor,small$level,sep="=",collapse=", "),".") else ""
    label <- if (is.null(y)) "" else paste0(spec$training$outcome,": ")
    notes <- c(notes,paste0(label,"Sparse minimum reference with ",counts," at the exact profile",
               " (min_cell=",min_cell,").",detail,
               " Review reference_info before scoring. The minimum was retained."))
  }
  spec$reference_info <- c(list(method=spec$reference_method,pool_n=length(rows),
                                base_n=length(base_rows),zero_event_level=zero,
                                zero_event_levels=empty,base_level_counts=training_cells,
                                tied_n=tied_n,risk=risk,warnings=notes),support)
  if (!is.null(y)) spec$training$warnings <- unique(c(spec$training$warnings,notes))
  for (note in notes) {
    if (identical(note,zero_note)) {
      w <- simpleWarning(note,call=NULL)
      class(w) <- c("bars_zero_event_reference",class(w))
      warning(w)
    } else warning(note,call.=FALSE)
  }
  structure(spec,class="bars_adjustment")
}
