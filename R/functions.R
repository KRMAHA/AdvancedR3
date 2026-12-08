## Making the code above into a function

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
