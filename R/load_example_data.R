#' Load relevant example data for card generation into R
#'
#' Reads the example Excel file attached to FiestaR package and
#' returns only the columns needed for participant card generation:
#' \code{Name}, location and the five aggregated trait score columns.
#'
#' @details The data frame contains a set of hypothetical participants, their locations
#' of residence and aggregated trait scores.
#' Together, these five columns provide a summarized "personality profile"
#' for each individual.
#' The full data set, including the question responses and intermediate trait assignments,
#' is included in the package under \code{inst/extdata/example_data.xlsx}
#' and can be downloaded using the [download_example_data()] function.
#'
#' @return A data frame (tibble) with the \code{Name}, location and the five
#'   aggregated trait score columns.
#'
#' @seealso [download_example_data()]
#'
#' @examples
#' \dontrun{
#' df <- load_example_data()
#' }
#'
#' @export

load_example_data <- function() {

  path = system.file("extdata", "example_data.xlsx", package = "FiestaR")

  if (path == "" || !file.exists(path)) {
    stop("Could not find the Excel file in the FiestaR package.")
  }

  data <- readxl::read_excel(path)

  # Assumes the five aggregated trait score columns are the last five columns
  n_col <- ncol(data)
  trait_cols <- names(data)[(n_col - 4):n_col]

  example_data <- data[, c("Name", "location", trait_cols)]

  example_data
}
