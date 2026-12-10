#' Read a SystemLink data download
#'
#' Reads CSV data from a single CSV file, a ZIP archive, or a directory
#' containing CSV files. ZIP archives and directories return a named list of
#' data frames, with names derived from the CSV filenames.
#'
#' @param path Path to a CSV file, ZIP archive, or directory of CSV files.
#'
#' @return A data frame for a CSV file, or a named list of data frames for a
#'   ZIP archive or directory.
#' @export
read_sldb_download <- function(path) {
  ext <- tolower(tools::file_ext(path))

  if (ext == "csv") {
    return(readr::read_csv(path))
  } else if (ext == "zip") {
    files <- unzip(path, list = TRUE)$Name
    files <- files[grepl("\\.csv$", files, ignore.case = TRUE)]
    out <- purrr::map(files, function(f) {
      readr::read_csv(unz(path, f), show_col_types = FALSE)
    })
  } else if (dir.exists(path)) {
    files <- list.files(path, pattern = "\\.csv$", full.names = TRUE)
    out <- purrr::map(files, function(f) {
      readr::read_csv(f, show_col_types = FALSE)
    })
  }

  names(out) <- stringr::str_remove(basename(files), "\\.csv$")
  return(out)
}
