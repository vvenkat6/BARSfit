bars_long <- function(data, id, measures, keep = NULL) {
  valid_names <- function(x) {
    is.character(x) && is.null(dim(x)) && !anyNA(x) && all(nzchar(x))
  }
  if (!is.data.frame(data) || anyDuplicated(names(data)))
    stop("Use a data frame with unique column names.")
  if (!valid_names(id) || length(id) != 1L ||
      (!is.null(keep) && !valid_names(keep)))
    stop("Use one ID column name and optional names for keep.")
  if (!is.list(measures) || is.data.frame(measures) || !length(measures) ||
      !valid_names(names(measures)) || !all(vapply(measures, valid_names, logical(1))) ||
      !length(measures[[1L]]) || length(unique(lengths(measures))) != 1L)
    stop("measures must be a named list of equal-length nonempty column-name vectors.")
  output <- c(id, "occasion", keep, names(measures))
  if (anyDuplicated(output)) stop("Output names must be unique. Reserve 'occasion'.")
  fields <- c(id, keep, unlist(measures, use.names = FALSE))
  if (!all(fields %in% names(data))) stop("Unknown input column name.")
  for (nm in fields)
    if (!is.atomic(data[[nm]]) || !is.null(dim(data[[nm]])))
      stop("Expected a vector column for ", nm, ".")
  if (anyNA(data[[id]]) || anyDuplicated(data[[id]]))
    stop("The source ID must be unique and nonmissing.")

  n <- nrow(data)
  k <- length(measures[[1L]])
  person <- rep(seq_len(n), each = k)
  out <- data.frame(occasion = rep(seq_len(k), times = n))
  for (nm in c(id, keep)) out[[nm]] <- data[[nm]][person]
  # Concatenating the source columns gives slot-major order.
  index <- person + (out$occasion - 1) * n
  meta <- function(z) attributes(unname(z))
  for (nm in names(measures)) {
    cols <- lapply(unname(measures[[nm]]), function(x) data[[x]])
    types <- unique(vapply(cols, typeof, character(1)))
    attrs <- meta(cols[[1L]])
    promote <- is.null(attrs) && all(types %in% c("integer", "double"))
    if ((!promote && length(types) > 1L) ||
        !all(vapply(cols, function(z) identical(meta(z), attrs), logical(1))))
      stop("Incompatible types or attributes for ", nm, ". Harmonize the source columns.")
    values <- do.call(c, cols)[index]
    if (!identical(meta(values), attrs) || (!promote && typeof(values) != types[1L]))
      stop("Cannot safely combine the source columns for ", nm, ".")
    out[[nm]] <- values
  }
  out[output]
}
