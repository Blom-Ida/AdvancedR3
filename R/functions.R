#' Title: Create table with mean and sd
#' @param data
#' @returns A data.frame/tibble.
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(mean = mean, sd = sd)))
}
