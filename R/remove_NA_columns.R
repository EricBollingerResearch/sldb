#' Remove columns containing only missing values
#'
#' Removes columns that contain only `NA` values. Lists are processed
#' recursively while non-data-frame list elements are retained unchanged.
#'
#' @param x A data frame, or a list containing data frames.
#'
#' @return An object of the same general structure as `x`, with all-`NA`
#'   columns removed from data frames.
#' @export
remove_NA_columns <- function(x) {
  if (!(is.list(x) || is.data.frame(x))) {
    warning("Inputs that are not of class `data.frame` were returned unchanged")
    return(x)
  }

  if (is.list(x) && !is.data.frame(x)) {
    purrr::map(x, function(.x) {
      if (!is.data.frame(.x)) {
        return(.x)
      }

      remove_NA_columns(.x)
    })
  } else {
    x |> dplyr::select(-dplyr::where(~ all(is.na(.x))))
  }
}
