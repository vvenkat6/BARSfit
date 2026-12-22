# A small deterministic example. The two trial patterns have a finite solution.
bars_example <- function() {
  d <- data.frame(person=rep(seq_len(60L),each=2L), occasion=rep(1:2,60),
                  event=rep(c(0,0,0,0,0,0,0,1,1,0,1,1),10))
  d$exposed <- as.integer(d$person %% 2L==0L)
  d
}

# Never evaluate console text as code.
guide_inputs <- function(data, ask=readline, manual_adjustment=bars_adjustment) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)))
    stop("Use a nonempty data frame with unique column names.")
  answer <- function(prompt,default=NULL) {
    text <- trimws(ask(prompt))
    if (text==":quit") stop("Guide cancelled.",call.=FALSE)
    if (text=="") {
      if (is.null(default)) stop("Guide cancelled.",call.=FALSE)
      return(default)
    }
    text
  }
  choice <- function(label,options) {
    repeat {
      v <- answer(paste0(label," [",paste(options,collapse="/"),"] default ",options[1L],": "),
                  options[1L])
      if (v %in% options) return(v)
      message("Enter one of the displayed options.")
    }
  }
  columns <- function(label,many=FALSE,optional=FALSE) {
    repeat {
      v <- answer(paste0(label,": "),if (optional) "" else NULL)
      if (!nzchar(v)) return(NULL)
      pieces <- trimws(strsplit(v,",",fixed=TRUE)[[1L]])
      numbers <- match(pieces,as.character(seq_along(data)))
      if (all(!is.na(numbers))) pieces <- names(data)[numbers]
      if (length(pieces)>0 && (many || length(pieces)==1L) &&
          !anyDuplicated(pieces) && all(pieces %in% names(data))) return(unname(pieces))
      message("Use column names or numbers from the list.")
    }
  }
  reference_modes <- c(":minimum",":restricted_minimum")
  reference_value <- function(nm, first=FALSE) {
    v <- data[[nm]]
    if (is.factor(v) || is.character(v)) {
      opts <- if (is.factor(v)) levels(v) else levels(factor(v))
      if (!length(opts)) stop("No factor levels for ",nm)
      if (first && any(reference_modes %in% opts))
        stop("The guide reserves :minimum and :restricted_minimum. Supply the reference in code.")
      if (first) opts <- c(opts,reference_modes)
      return(choice(paste("Reference for",nm),opts))
    }
    repeat {
      raw <- answer(paste0("Reference value for ",nm,": "))
      if (first && raw %in% reference_modes) return(raw)
      val <- suppressWarnings(as.numeric(raw))
      if (is.finite(val)) return(val)
      message("Enter a finite number.")
    }
  }
  message("BARSfit | One row per person and occasion. Code outcomes 0, 1 or NA.")
  message("Type :quit at any prompt to cancel. Column names and numbers follow.")
  message(paste(seq_along(data),names(data),sep=" = ",collapse="   "))
  id <- columns("ID column")
  occasion <- columns("Numeric occasion column")
  outcomes <- columns("Outcome columns, separated by commas",many=TRUE)
  check_columns(data,id,occasion,outcomes)
  selection <- choice("Prior estimation",c("first_observed","original_slots","all"))
  k <- 2L
  if (selection!="all") {
    repeat {
      k <- suppressWarnings(as.numeric(answer("How many occasions for estimation? [2] ","2")))
      if (is.finite(k) && k>=2 && k==floor(k)) break
      message("Use a whole number of at least two.")
    }
  }
  specs <- stats::setNames(vector("list",length(outcomes)),outcomes)
  masks <- list()
  # Each optional flag defaults to all rows.
  pick <- function(label) {
    nm <- columns(paste0(label," eligibility column (0/1, blank for all)"),optional=TRUE)
    if (is.null(nm)) return("")
    mask_column(data,nm)
    nm
  }
  for (nm in outcomes) {
    message("Outcome: ",nm)
    masks[[nm]] <- c(fit=pick("Prior"), score=pick("Full history"))
    mode <- choice("Covariate adjustment",c("none","log_rr","rr","estimate"))
    if (mode=="none") next
    vars <- columns("Additive predictor columns, separated by commas",many=TRUE)
    if (any(vars %in% c(id,nm)) || any(make.names(vars)!=vars) || any(vars=="."))
      stop("Use ordinary predictor names. Exclude the identifier and response.")
    message("Enter fixed reference values, or type :minimum at the first prompt ",
            "to select the observed profile with the lowest model risk across all predictors. ",
            "Use :restricted_minimum to limit this search with a separate 0/1 column.")
    first <- reference_value(vars[1L],first=TRUE)
    select_profile <- first %in% reference_modes
    ref <- if (select_profile) substring(first,2L) else
      stats::setNames(c(list(first),lapply(vars[-1L],reference_value)),vars)
    policy <- choice("Affected rows with RR below 1",c("error","cap","allow"))
    eligible <- reference_eligible <- NULL
    if (mode=="estimate" || select_profile) {
      label <- if (mode=="estimate") "Log-binomial model" else
        if (identical(ref,"minimum")) "Reference selection" else "Base adjustment"
      masks[[nm]] <- c(masks[[nm]],adjust=pick(label))
      eligible <- mask_column(data,masks[[nm]][["adjust"]])
    }
    if (identical(ref,"restricted_minimum")) {
      flag <- columns("Reference pool column (0/1, required, limits selection only)")
      reference_eligible <- mask_column(data,flag)
      masks[[nm]] <- c(masks[[nm]],reference=flag)
    }
    if (mode=="estimate") {
      if (make.names(nm)!=nm) stop("Rename the response to a syntactic R name for the guide.")
      specs[[nm]] <- bars_learn(data,stats::reformulate(vars,response=nm),ref,
          eligible=eligible,below_one=policy,reference_eligible=reference_eligible)
    } else {
      specs[[nm]] <- manual_adjustment(data,stats::reformulate(vars),ref,
          scale=mode,below_one=policy,eligible=eligible,reference_eligible=reference_eligible)
    }
    if (select_profile) {
      profile <- specs[[nm]]$reference
      message("Selected scoring reference: ",
              paste(names(profile),vapply(profile,as.character,character(1)),sep="=",collapse=", "))
    }
  }
  denominator <- if (all(vapply(specs,is.null,logical(1)))) "weighted" else
    choice("Adjusted denominator",c("weighted","fixed"))
  empty <- choice("No informative trials",c("prior","missing"))
  list(id=id,occasion=occasion,outcomes=outcomes,selection=selection,k=k,
       adjustment=specs,masks=masks,denominator=denominator,empty=empty)
}

mask_column <- function(data,nm) {
  if (identical(nm,"")) return(rep(TRUE,nrow(data)))
  v <- data[[nm]]
  if (!nm %in% names(data) || !(is.logical(v) || is.numeric(v)) ||
      !is.null(dim(v)) || anyNA(v) || any(!v %in% 0:1))
    stop("Use a complete 0/1 or logical flag column for ",nm)
  as.logical(v)
}

bars_guide <- function(data, recipe=NULL) {
  if (is.null(recipe)) {
    if (!interactive()) stop("Start the guide at the R console or supply a saved recipe.")
    recipe <- guide_inputs(data)
  }
  if (!is.list(recipe) || !all(c("id","occasion","outcomes","selection","k",
      "adjustment","masks","denominator","empty") %in% names(recipe)) ||
      !setequal(names(recipe$masks),recipe$outcomes))
    stop("Provide a recipe saved by bars_guide().")
  masks <- function(stage) lapply(recipe$masks,function(v) mask_column(data,v[[stage]]))
  result <- bars_run(data,recipe$id,recipe$occasion,recipe$outcomes,
    adjustment=recipe$adjustment,fit_eligible=masks("fit"),score_eligible=masks("score"),
    selection=recipe$selection,k=recipe$k,denominator=recipe$denominator,empty=recipe$empty)
  result$recipe <- recipe
  result
}
