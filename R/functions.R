#' Summarised_Table
#'
#' @param data
#'
#' @returns "A data.frame/tibble
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(dplyr::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}


#' Barplot of logical data
#'
#' @param logical data
#'
#' @returns A plot object
create_plot_counts <- function(data) {
  data |>
    dplyr::select(dplyr::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}
