#' Title function for small data overview
#'
#' @param data
#'
#' @returns A data.frame/tibble
#'
#' @examples
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

create_table_descriptive_stats(targets::tar_read(cv_risk))

# Function for plot on counts on logical vars
#' Title
#'
#' @param data
#'
#' @returns A plot object
#'
create_plot_counts <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}

create_plot_counts(targets::tar_read(cv_risk))

