#' create descriptive table
#'
#' @param data
#'
#' @returns A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Making the plot
#'
#' @param data
#'
#' @returns "a plot object"
#'

create_plot_counts <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}

create_plot_counts(targets::tar_read(cv_risk))


#' linear model function
#'
#' @param data
#'
#' @returns linear models
#'

fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      dplyr::across(where(is.numeric), \(x) as.vector(scale(x)))
    )
  fitted_model <- glm(
    formula = model,
    data = transformed_data,
    family = binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}


#' fit all models to a given data frame
#'
#' @param data the data fram to fit the models to
#'
#' @returns A data frame with results from all models
fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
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
    # dplyr::filter(stringr::str_detect(term, predictor)) |>
    # dplyr::select(-c(statistic, p.value)) |>
    # dplyr::mutate(
    #   dplyr::across(tidyselect::where(is.numeric), \(x) round(x, 2))
    # ) |>
    # dplyr::mutate(
    #   estimate_se = glue::glue("{estimate} ({std.error})")
    # ) |>
    # dplyr::relocate(estimate_se, .after = model)
}
