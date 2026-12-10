#' Title create_table_descriptive_stats
#'
#' @param data
#'
#' @returns “A data.frame/tibble.”
create_table_descriptive_stats <- function(data) {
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


#' create_boolean_stat_figure
#'
#' @param data
#'
#' @returns "A ggplot object"
create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything(), names_to = "Variable") |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar(width = 0.8) +
    ggplot2::scale_fill_brewer() +
    ggplot2::theme_minimal() +
    ggplot2::facet_wrap(~Variable, nrow = 2, ncol = 4) +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      legend.title = ggplot2::element_blank(),
      legend.position = "bottom"
    )
}

#' Title
#'
#' @param data
#' @param model
#'
#' @returns "Tidy tibble with model results"
fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      dplyr::across(tidyselect::where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200),
      .before = tidyselect::everything()
    )
}


#' fit_all_models
#'
#' @param data
#'
#' @returns "A tibble with results from all eight models"
fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1, 1),
      predictor = stringr::word(model, 3, 3),
      covariates = stringr::str_detect(model, "age"),
      .before = tidyselect::everything()
    ) |>
    dplyr::mutate(
      dplyr::across(tidyselect::where(is.numeric), \(num) round(num, 3))
    ) |>
    dplyr::filter(
      term %in% c("score2_10y", "ascvd_pce_10y")
    ) |>
    dplyr::select(outcome, predictor, covariates, term, estimate, std.error, p.value)
}
