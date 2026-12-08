#' Title create_table_descriptive_stats
#'
#' @param data
#'
#' @returns “A data.frame/tibble.”
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarize(dplyr::across(value, list(mean = mean, sd = sd)))
}
