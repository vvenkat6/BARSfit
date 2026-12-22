# Only the input row index is retained. Counts exclude the current row.
check_columns <- function(data, id, occasion, outcomes) {
  if (!is.data.frame(data) || !nrow(data) || anyDuplicated(names(data)))
    stop("Use a nonempty data frame with unique column names.")
  if (!is.character(id) || length(id) != 1L ||
      !is.character(occasion) || length(occasion) != 1L ||
      !is.character(outcomes) || !length(outcomes))
    stop("Supply one ID column, one occasion column and outcome column names.")
  cols <- c(id, occasion, outcomes)
  if (anyNA(cols) || any(!nzchar(cols)) || anyDuplicated(cols) ||
      !all(cols %in% names(data)))
    stop("Specify distinct existing column names.")
}

bars_history <- function(data, id, occasion, outcome, eligible = NULL,
                         selection = c("first_observed", "original_slots", "all"),
                         k = 2L) {
  if (length(outcome) != 1L) stop("Choose a single outcome for bars_history().")
  check_columns(data, id, occasion, outcome)
  selection <- match.arg(selection)
  if (selection != "all" && (!is.numeric(k) || length(k) != 1L ||
      !is.finite(k) || k < 1 || k != floor(k))) stop("k must be a positive integer.")
  if (is.null(eligible)) eligible <- rep(TRUE, nrow(data))
  if (!is.logical(eligible) || !is.null(dim(eligible)) ||
      length(eligible) != nrow(data) || anyNA(eligible))
    stop("eligible must have one TRUE or FALSE per input row, with no NA.")
  z <- data[[id]]
  t <- data[[occasion]]
  y <- data[[outcome]]
  if (!is.atomic(z) || !is.null(dim(z)) || !is.numeric(t) || !is.null(dim(t)))
    stop("Supply a vector of IDs and a numeric occasion column.")
  if (!(is.numeric(y) || is.logical(y)) || !is.null(dim(y)))
    stop("The outcome must be numeric or logical.")
  rows <- which(eligible)
  if (anyNA(z[rows]) || any(!is.finite(t[rows])))
    stop("Missing ID or invalid occasion on eligible rows.")
  if (anyDuplicated(data.frame(id=z[rows], occasion=t[rows])))
    stop("Duplicate ID and occasion. Resolve ties before fitting.")
  if (selection == "original_slots") {
    if (any(t[rows] != floor(t[rows]) | t[rows] < 1))
      stop("Original slots require positive integer occasion values.")
    rows <- rows[t[rows] <= k]
  }
  rows <- rows[!is.na(y[rows])]
  if (!length(rows)) stop("No observed outcomes after selection.")
  if (!all(y[rows] %in% 0:1)) stop("Recode selected outcomes to 0, 1 or NA.")
  group <- match(z, unique(z))
  rows <- rows[order(group[rows], t[rows])]
  if (selection == "first_observed")
    rows <- rows[sequence(rle(group[rows])$lengths) <= k]
  sizes <- rle(group[rows])$lengths
  prior <- sequence(sizes) - 1L
  obs <- as.numeric(y[rows])
  # Subtract totals preceding the start of each group.
  running <- c(0, cumsum(obs))
  starts <- which(prior == 0L)
  n1 <- running[seq_along(obs)] - rep(running[starts], sizes)
  data.frame(row=rows, y=obs, n1=n1, n0=prior-n1)
}
