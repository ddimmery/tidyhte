#' Resolve column selections to column names
#'
#' The user-facing functions of `tidyhte` accept columns as
#' [tidy selections][dplyr::dplyr_tidy_select]. These helpers turn such a
#' selection into the names of the selected columns, so that the rest of the
#' package can work with plain column names.
#' @param data Dataframe in which to look up the columns.
#' @param quos A list of quosures (for `resolve_cols`) or a single quosure (for
#' `resolve_col`) holding the selection.
#' @param arg Name of the argument being resolved, used in error messages.
#' @param missing_msg Optional message for the error raised when a selected
#' column does not exist. By default the error from `tidyselect` is raised.
#' @param call Environment of the user-facing function, used in error messages.
#' @return `resolve_cols` returns a character vector of column names (in the
#' order selected) and `resolve_col` a single column name.
#' @keywords internal
resolve_cols <- function(data, quos, call = rlang::caller_env()) {
  if (length(quos) == 0) return(character())
  pos <- tidyselect::eval_select(
    rlang::expr(c(!!!quos)),
    data = dplyr::ungroup(data),
    allow_rename = FALSE,
    error_call = call
  )
  names(data)[pos]
}

#' @rdname resolve_cols
#' @keywords internal
resolve_col <- function(data, quo, arg, missing_msg = NULL, call = rlang::caller_env()) {
  name <- tryCatch(
    resolve_cols(data, list(quo), call = call),
    vctrs_error_subscript_oob = function(e) {
      if (is.null(missing_msg)) rlang::cnd_signal(e)
      abort_data(missing_msg, parent = e, call = call)
    }
  )
  if (length(name) != 1) {
    abort_data(
      paste0("`", arg, "` must select exactly one column, not ", length(name), "."),
      call = call
    )
  }
  name
}
