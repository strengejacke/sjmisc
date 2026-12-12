#' Format a data frame with repeated labels suppressed
#'
#' Replace consecutive repeated cells with empty strings for display. A cell
#' repeats only when it and every cell to its left match the previous row.
#' The first row is always shown in full. Sort the rows and place grouping
#' columns first to control which labels repeat.
#'
#' @param x A data frame with atomic vector columns.
#' @return A data frame with character columns and the same rows and column
#'   names as `x`.
#' @examples
#' x <- data.frame(
#'   site = c("North", "North", "North", "South"),
#'   visit = c(1, 1, 2, 2),
#'   score = c(10, 12, 12, 12)
#' )
#' format_ragged(x)
#' @export
format_ragged <- function(x) {
  if (!is.data.frame(x)) {
    stop("`x` must be a data frame.", call. = FALSE)
  }

  vector_columns <- vapply(
    x,
    function(column) is.atomic(column) && is.null(dim(column)),
    logical(1)
  )
  if (!all(vector_columns)) {
    stop("`x` must contain only atomic vector columns.", call. = FALSE)
  }

  output <- as.data.frame(x)
  output[] <- lapply(x, as.character)
  n <- nrow(x)
  if (n < 2L) {
    return(output)
  }

  repeated <- rep(TRUE, n - 1L)
  for (i in seq_along(x)) {
    # Compare the input values before converting them to display strings.
    codes <- match(x[[i]], x[[i]])
    repeated <- repeated & (codes[-1L] == codes[-n])
    output[[i]][which(repeated) + 1L] <- ""
  }
  output
}
