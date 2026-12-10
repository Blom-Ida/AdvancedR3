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
      \(x) round(x, digits = 2)
    )) |>
    # Join the mean and SD columns into one so it looks like, e.g. `2.3 (0.2)`.
    dplyr::mutate(MeanSD = glue::glue("{value_mean} ({value_sd})")) |>
    # Rename the columns so that they will look how you want them to look in
    # the table.
    dplyr::select(Variable = name, `Mean SD` = MeanSD)
}


create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::mutate(
      name = snakecase::to_sentence_case(name)
    ) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::scale_fill_manual(
      values = c(
        "FALSE" = "lightblue",
        "TRUE" = "lightgreen"
      )
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::labs(
      x = "Binary value",
      y = "Count"
    )
}


#' Titel: Models
#'
#' @param data
#' @param model
#'
#' @returns model outputs
fit_model <- function(data, model) {
  subsetted_data <- data |> dplyr::select(all.vars(model)) # assign varibales

  transformed_data <- subsetted_data |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), \(x) as.vector(scale(x)))) # select numeric columns, scale , make it a vector

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(model = deparse(model, width.cutoff = 200), .before = tidyselect::everything())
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
    purrr::map(\(model) fit_model(data, model = model)) |>
    purrr::list_rbind() |>
    dplyr::mutate( # make a new column
      outcome = stringr::word(model, 1), # extract first word (the outcome) of the model
      predictor = stringr::word(model, 3), # extract third word of the model (here we only want the first predictor - predictor of intrest)
      .before = tidyselect::everything() # place the new column before everything
    )
}

# for another function to tidy up the results
#' Title: create_model_results_table
#'
#' @param model_results  in a tidy rable
#'
#' @returns model_results  in a tidy rable
 create_model_results_table <- function(model_results) {
  model_results |>
  dplyr::filter(stringr::str_detect(predictor, term)) |> # keep only when predictor name is in term
  dplyr::select(-term, -statistic, -p.value) |>
  dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), \(x) round(x, digits = 2))) |>
  dplyr::mutate(estimate_se = glue::glue("{estimate} ({std.error})"))
 }


#' Title: Figure of model results
#'
#' @param results
#'
#' @returns: Figure of model results
create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(stringr::str_detect(predictor, term)) |> # like in the table
    dplyr::mutate(model = dplyr::case_when(stringr::str_count(model, "\\W+") > 3 ~ "Adjusted", .default = "Undajusted")) |>
    ggplot2::ggplot(ggplot2::aes(
      y = predictor,
      x = estimate,
      xmin = estimate - std.error,
      xmax = estimate + std.error,
      color = model
    )) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(0.2)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = ggplot2::vars(outcome))
}
