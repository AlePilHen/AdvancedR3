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

create_table_descriptive_stats_pretty <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::summarize(
      .by = "name",
      Mean = round(mean(value), 2),
      SD = round(sd(value), 2)
    ) |>
    dplyr::rename(
      Variable = name
    )
}
