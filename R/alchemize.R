#' Join SystemLink data tables
#'
#' Joins selected SystemLink entity tables onto the `values` table using their
#' standard identifier columns. Duplicate columns are coalesced, preferring
#' values already present in the `values` table.
#'
#' @param x A named list of data frames containing a data frame named `values`.
#' @param elements Character vector of entity names to join. Supported values
#'   are `samples`, `processing`, `measurements`, `taxonomy`, `compounds`,
#'   `metabarcoding`, `sites`, and `variables`.
#'
#' @return A data frame containing the joined values.
#' @export
alchemize <-
  function(
    x,
    elements = c(
      "samples",
      "processing",
      "measurements",
      "taxonomy",
      "compounds",
      "metabarcoding",
      "sites",
      "variables"
    )
  ) {
    if (!is.list(x) || is.data.frame(x)) {
      stop("`x` must be a named list of data frames.", call. = FALSE)
    }

    if (!"values" %in% names(x) || !is.data.frame(x$values)) {
      stop("`x` must contain a data frame named `values`.", call. = FALSE)
    }

    if (!is.character(elements)) {
      stop("`elements` must be a character vector.", call. = FALSE)
    }

    join_by_terms <- list(
      samples = dplyr::join_by(sample_id == id),
      processing = dplyr::join_by(processing_id == id),
      measurements = dplyr::join_by(measurement_id == id),
      taxonomy = dplyr::join_by(tax_id),
      compounds = dplyr::join_by(compound_id == CID),
      metabarcoding = dplyr::join_by(metabarcoding_id == id),
      sites = dplyr::join_by(site_id == id),
      variables = dplyr::join_by(variable_id == id)
    )

    elements <- unique(elements)
    elements <- elements[elements != "values"]

    unsupported_elements <- setdiff(elements, names(join_by_terms))
    if (length(unsupported_elements) > 0) {
      stop(
        "Unsupported elements: ",
        paste(unsupported_elements, collapse = ", "),
        call. = FALSE
      )
    }

    skipped_elements <- list()
    missing_elements <- setdiff(elements, names(x))
    if (length(missing_elements) > 0) {
      for (element in missing_elements) {
        skipped_elements[[element]] <- "element is missing from `x`"
      }
      elements <- setdiff(elements, missing_elements)
    }

    invalid_data_frames <- elements[!purrr::map_lgl(x[elements], is.data.frame)]
    if (length(invalid_data_frames) > 0) {
      stop(
        "Joined elements must be data frames: ",
        paste(invalid_data_frames, collapse = ", "),
        call. = FALSE
      )
    }

    left_join_coalesced <- function(data, element) {
      join_term <- join_by_terms[[element]]
      join_columns <- list(
        left = join_term$x,
        right = join_term$y
      )
      join_data <- list(
        left = data,
        right = x[[element]]
      )

      missing_columns <- purrr::imap(
        join_columns,
        ~ setdiff(.x, names(join_data[[.y]]))
      ) |>
        purrr::keep(~ length(.x) > 0) |>
        unlist(use.names = FALSE)

      if (length(missing_columns) > 0) {
        skipped_elements[[element]] <<- paste(
          "missing join column(s)",
          paste(unique(missing_columns), collapse = ", ")
        )
        return(data)
      }

      all_na_columns <- purrr::imap(
        join_columns,
        function(columns, side) {
          columns[
            purrr::map_lgl(
              columns,
              ~ all(is.na(join_data[[side]][[.x]]))
            )
          ]
        }
      ) |>
        unlist(use.names = FALSE)

      if (length(all_na_columns) > 0) {
        skipped_elements[[element]] <<- paste(
          "join column(s) contain only NA",
          paste(unique(all_na_columns), collapse = ", ")
        )
        return(data)
      }

      non_integer_columns <- purrr::imap(
        join_columns,
        function(columns, side) {
          columns[
            !purrr::map_lgl(
              columns,
              function(column) {
                values <- join_data[[side]][[column]]
                is.integer(values) ||
                  (is.numeric(values) &&
                    all(is.na(values) | is.finite(values)) &&
                    all(is.na(values) | values == floor(values)))
              }
            )
          ]
        }
      ) |>
        unlist(use.names = FALSE)

      if (length(non_integer_columns) > 0) {
        skipped_elements[[element]] <<- paste(
          "join column(s) are not integer-valued",
          paste(unique(non_integer_columns), collapse = ", ")
        )
        return(data)
      }

      joined <- dplyr::left_join(
        data,
        x[[element]],
        by = join_term,
        suffix = c("", ".joined")
      )

      duplicate_columns <- names(joined)[
        endsWith(names(joined), ".joined")
      ]

      for (joined_column in duplicate_columns) {
        original_column <- sub("\\.joined$", "", joined_column)

        joined[[original_column]] <- dplyr::coalesce(
          joined[[original_column]],
          joined[[joined_column]]
        )
        joined[[joined_column]] <- NULL
      }

      joined
    }

    result <- purrr::reduce(
      elements,
      left_join_coalesced,
      .init = x$values
    )

    if (length(skipped_elements) > 0) {
      warning(
        "The following elements were not alchemized:\n",
        paste(
          paste0(names(skipped_elements), " (", unlist(skipped_elements), ")"),
          collapse = ";\n"
        ),
        call. = FALSE
      )
    }

    result
  }
