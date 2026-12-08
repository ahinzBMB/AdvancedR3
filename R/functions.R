#' Summarised_Table
#'
#' @param data
#'
#' @returns "A data.frame/tibble
create_table_descriptive_stats <- function(data) {
  data |>
    select(dplyr::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}
