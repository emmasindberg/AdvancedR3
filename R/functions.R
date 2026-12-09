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
    ggplot2::ggplot(aes(x = value)) +
    ggplot2::geom_bar() +
    facet_wrap(vars(name))
}
