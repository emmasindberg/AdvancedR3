#' Title:Create table function
#' @param data
#' @returns "A data.frame/tibble."

create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Title Generate a table
#'
#' @param data
#'
#' @returns A plot object
create_plot_counts <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}

" Fit the model to the data and get the results.
#"
#' @param data The data to fit.
#' @param model The formula.
#'
#' @returns A tibble of the results.
#'
fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), \(x) as.vector(scale(x))))

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(expontentiate = T) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = tidyselect::everything()
    )
}

#' Fit all models to a given data frame.
#'
#' @param data The data frame to fit the models to.
#'
#' @returns A data frame with results from all models.
#'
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
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )
}

#' Plot the estimates and standard errors of the model results.
#'
#' @param results The model results.
#'
#' @return A ggplot2 figure

create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(stringr::str_detect(term, predictor)) |>
    dplyr::mutate(model = dplyr::case_when(
      stringr::str_count(model, "\\w+") > 3 ~ "Adjusted",
      .default = "Unadjusted"
    )) |>
    ggplot2::ggplot(ggplot2::aes(
      y = predictor,
      x = estimate,
      xmin = estimate - std.error,
      xmax = estimate + std.error,
      colour = model
    )) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(width = 0.2)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = ggplot2::vars(outcome)) +
    ggplot2::theme_minimal() + ggplot2::labs(xlab = "estimated value", ylab = "Influencers of the predicted value" )
}
