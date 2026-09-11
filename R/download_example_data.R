#' Download the example dataset as an Excel file
#'
#' Downloads the example data set - in form of an Excel file - to a location of your choosing.
#'
#' @param dest Destination file path. Defaults to
#'   \code{"example_data.xlsx"} in the current working directory.
#' @param overwrite Logical. Overwrite \code{dest} if it already exists?
#'   Defaults to \code{FALSE}.
#'
#' @details The Excel file contains a set of hypothetical participants, their locations
#' of residence and their responses to 25 either-or questions. Each question requires the participant to
#' choose between two possible answers. For every question, an additional column
#' records the personality trait associated with the selected answer. These trait
#' columns indicate which of the five predefined traits is derived from each response.
#' The final five columns of the dataset contain the aggregated trait scores for each participant.
#' Each score represents the total number of times a particular trait was assigned across the
#' participant’s 25 responses. Together, these five columns provide a summarized "personality profile"
#' for each individual.
#' For the card-generation process, only the participant’s Name, location and the five aggregated
#' trait score columns are required. These values are used to create participant cards and to identify both:
#' the match (the participant whose trait profile is most similar) and the anti-match
#' (the participant whose trait profile is most dissimilar). These can be loaded into R
#' directly using the function [load_example_data()].
#' The question responses and intermediate trait assignments are included for transparency and
#' illustration of how the final trait scores are calculated but are not used directly in the
#' matching/ card generation process.
#' The example data is included in the package under \code{inst/extdata/example_data.xlsx}.
#'
#' @return Invisibly returns the destination path.
#'
#' @seealso [load_example_data()]
#'
#' @examples
#' \dontrun{
#' download_example_data("my_folder/example_data.xlsx")
#' }
#' @export

download_example_data <- function(dest = "example_data.xlsx", overwrite = FALSE) {

  src <- system.file("extdata", "example_data.xlsx", package = "FiestaR")

  if (src == "") {
    stop("Could not find example_data.xlsx in the installed package.")
  }

  if (file.exists(dest) && !overwrite) {
    stop(
      "File already exists at '", dest, "'. ",
      "Use overwrite = TRUE to replace it."
    )
  }

  success <- file.copy(src, dest, overwrite = overwrite)

  if (!success) {
    stop("Failed to copy file to '", dest, "'.")
  }

  message("Example data downloaded to: ", dest)
  invisible(dest)

}
