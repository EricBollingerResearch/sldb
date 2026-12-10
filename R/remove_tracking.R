#' Remove tracking columns
#'
#' Removes columns whose names start with `timestamp` or `uploaded_by`.
#' Lists are processed recursively while non-data-frame list elements are
#' retained unchanged.
#'
#' @param x A data frame, or a list containing data frames.
#'
#' @return An object of the same general structure as `x`, with tracking
#'   columns removed from data frames.
#' @export
remove_tracking <- function(x) {
  if (!(is.list(x) || is.data.frame(x))) {
    warning("Inputs that are not of class `data.frame` were returned unchanged")
    return(x)
  }

  if (is.list(x) && !is.data.frame(x)) {
    purrr::map(x, function(.x) {
      if (!is.data.frame(.x)) {
        return(.x)
      }

      remove_tracking(.x)
    })
  } else {
    x |>
      dplyr::select(
        -dplyr::starts_with("timestamp"),
        -dplyr::starts_with("uploaded_by")
      )
  }
}
