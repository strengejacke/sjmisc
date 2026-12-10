get_dot_data <- function(x, qs) {
  if (sjmisc::is_empty(qs))
    x
  else
    # In case dots are not empty, get subdataframe of dots selection in function build_dot_data
    build_dot_data(x, qs)
}


get_recode_data <- function(x, qs, suffix, append, groupwise = FALSE) {
  if (
    append && !is.null(suffix) && sjmisc::is_empty(suffix) &&
      inherits(x, "grouped_df") && length(qs) && !any(nzchar(names(qs))) &&
      all(vapply(qs, function(q) check_qs(rlang::get_expr(q)), logical(1)))
  ) {
    # Select once so each grouping column occurs at most once.
    if (!groupwise) {
      x <- dplyr::ungroup(x)
    }
    suppressMessages(dplyr::select(x, !!!qs))
  } else {
    get_dot_data(x, qs)
  }
}


build_dot_data <- function(x, qs) {
  # below lapply goes through each of the expressions in dots data
  # and the corresponding subdataframes got with build_col are saved in list out
  out <- lapply(qs, function(dot_expr) build_col(x, dot_expr))

  if (inherits(x, "grouped_df") && length(out) > 1L) {
    groups <- dplyr::group_vars(x)
    # Select and transmute each keep the grouping columns. Bind them once
    # so dplyr can retain the original groups.
    out <- lapply(out, function(part) {
      part <- dplyr::ungroup(part)
      part[setdiff(names(part), groups)]
    })
    out <- c(list(x[groups]), out)
  }

  out <- dplyr::bind_cols(out)
  attr(out, "row.names") <- attr(x, "row.names")
  out
}

# depending on the dots expressions, old variables are selected or new ones are computed with transmute
build_col <- function(x, qs_expr) {
  if (check_qs(rlang::get_expr(qs_expr))) {
    suppressMessages(dplyr::select(x, !!qs_expr))
  } else {
    suppressMessages(dplyr::transmute(x, !!qs_expr))
  }
}

# name or numeric expressions, regular sequences or those looked for with select helpers are selected
# otherwise, they are transmuted
check_qs <- function(is_expr) {
  if (!inherits(is_expr, "call")) {
    TRUE
  } else if (as.character(is_expr)[1] == ":") {
    TRUE
  } else if (is_negated_selection(is_expr)) {
    TRUE
  } else if (as.character(is_expr)[1] %in% paste0(c(rep("",length(tidyselect::vars_select_helpers)),rep("dplyr::",length(tidyselect::vars_select_helpers)),rep("tidyselect::",length(tidyselect::vars_select_helpers))),names(tidyselect::vars_select_helpers))) {
    TRUE
  } else {
    FALSE
  }
}

# unary minus in front of a selection helper, a range, or c() of selections
# removes columns, as in dplyr::select(). `-x` with a plain column name stays
# a transformation.
is_negated_selection <- function(is_expr) {
  if (!identical(as.character(is_expr)[1], "-") || length(is_expr) != 2L) {
    return(FALSE)
  }
  operand <- is_expr[[2L]]
  if (!is.call(operand)) {
    return(FALSE)
  }
  fun <- as.character(operand)[1]
  if (fun == "(") {
    is_negated_selection(call("-", operand[[2L]]))
  } else if (fun == "c") {
    args <- as.list(operand)[-1L]
    length(args) > 0L && all(vapply(args, function(a) {
      is.character(a) || is.symbol(a) || check_qs(a)
    }, logical(1)))
  } else {
    check_qs(operand)
  }
}


data_frame <- function(...) {
  x <- data.frame(..., stringsAsFactors = FALSE)
  rownames(x) <- NULL
  x
}



n_unique <- function(x, na.rm = TRUE) {
  x <- as.vector(x)
  if (na.rm) x <- stats::na.omit(x)
  length(unique(x))
}
