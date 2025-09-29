#' Long-format World Bank helper
#'
#' Converts a World Bank-style wide CSV (columns named like \code{X2000}, \code{X2001}, …)
#' into a long tibble with \code{iso}, \code{year}, and a single value column.
#'
#' @param file String filename inside \code{dir_original}, e.g., "maternal_mortality.csv".
#' @param value_name Name for the resulting value column (e.g., "maternal_mortality").
#' @param years Integer vector of years to keep (default \code{2000:2019}).
#' @param dir_original Folder containing the CSVs. Defaults to the package's \code{inst/extdata}.
#'
#' @return A tibble with columns \code{iso}, \code{year}, and \code{value_name}.
#' @examples
#' # Use the CSV shipped with the installed package:
#' mm <- wb_long(file = "maternal_mortality.csv",
#'               value_name = "maternal_mortality",
#'               years = 2000:2019)
#'
#' head(mm)
#'
#' @export
wb_long <- function(file,
                    value_name,
                    years = 2000:2019,
                    dir_original = system.file("extdata", package = utils::packageName())) {

  readr::read_csv(file.path(dir_original, file), show_col_types = FALSE) |>
    dplyr::select(iso, tidyselect::num_range("X", years)) |>
    tidyr::pivot_longer(
      cols = -iso,
      names_to = "Year",
      names_prefix = "X",
      values_to = value_name,
      values_drop_na = FALSE
    ) |>
    dplyr::mutate(Year = as.integer(Year)) |>
    dplyr::arrange(iso, Year) |>
    dplyr::rename(year = Year)
}
