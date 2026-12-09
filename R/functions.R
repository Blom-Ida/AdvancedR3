#' Calculate descriptive statistics of each variable.
#'
#' @param data The CV risk dataset.
#'
#' @return A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd))) |>
    dplyr::mutate(
      name = name |>
        stringr::str_replace_all("_", " ")
    ) |>
    # Round all number columns to one digit.
    dplyr::mutate(dplyr::across(
      tidyselect::where(is.numeric),
      \(x) round(x, digits = 1)
    )) |>
    # Join the mean and SD columns into one so it looks like, e.g. `2.3 (0.2)`.
    dplyr::mutate(MeanSD = glue::glue("{value_mean} ({value_sd})")) |>
    # Rename the columns so that they will look how you want them to look in
    # the table.
    dplyr::select(Variable = name, `Mean SD` = MeanSD)
}
