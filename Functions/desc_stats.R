#' Descriptive statistics with skewness, kurtosis and the Jarque-Bera test
#'
#' Skewness and (excess) kurtosis follow `psych::skew()` and `psych::kurtosi()`
#' (type = 2, the standard moment-based definition). The Jarque-Bera test jointly
#' tests the null of normality (skewness = 0, excess kurtosis = 0). Stars on the
#' Jarque-Bera statistic mark the significance of that test, with *** for p < 0.01,
#' ** for p < 0.05 and * for p < 0.1.
#'
#' @param data A long data frame with one row per observation.
#' @param group Name of the column that identifies the series (a string).
#' @param value Name of the column that holds the values (a string).
#'
#' @return A tibble with one row per series.
desc_stats <- function(data, group = "Goods category", value = "inflation_rate") {
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group))) |>
    dplyr::summarise(
      "Mean" = mean(.data[[value]], na.rm = TRUE),
      "Median" = median(.data[[value]], na.rm = TRUE),
      "SD" = sd(.data[[value]], na.rm = TRUE),
      "Min" = min(.data[[value]], na.rm = TRUE),
      "Max" = max(.data[[value]], na.rm = TRUE),
      "Skewness" = psych::skew(.data[[value]], na.rm = TRUE, type = 2),
      "Kurtosis" = psych::kurtosi(.data[[value]], na.rm = TRUE, type = 2),
      "Jarque-Bera" = tseries::jarque.bera.test(na.omit(.data[[value]]))$statistic,
      "Jarque-Bera (p-value)" = tseries::jarque.bera.test(na.omit(.data[[value]]))$p.value,
      "Observations" = dplyr::n()
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      stars = dplyr::case_when(
        `Jarque-Bera (p-value)` < 0.01 ~ "***",
        `Jarque-Bera (p-value)` < 0.05 ~ "**",
        `Jarque-Bera (p-value)` < 0.1 ~ "*",
        TRUE ~ " "
      ),
      `Jarque-Bera` = paste0(round(`Jarque-Bera`, 0), stars)
    ) |>
    dplyr::select(-stars, -`Jarque-Bera (p-value)`)
}
