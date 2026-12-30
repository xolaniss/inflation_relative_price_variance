base_regression_table_beamer <- function(regressions) {
  term_labels <- c(
    "(Intercept)" = "$C$",
    "headline_inflation" = "$\\pi_t$",
    "squared_headline_inflation" = "$\\pi_t^2$",
    "lag(log_rpd, 1)" = "$RPD_{t-1}$",
    "lag(log_rpd, 2)" = "$RPD_{t-2}$",
    "lag(log_rpd, 3)" = "$RPD_{t-3}$",
    "dum_2011m121" = "$D_{2011m12}$",
    "dum_2014m71" = "$D_{2014m7}$",
    "dum_2017m71" = "$D_{2017m7}$",
    "dum_2020m21" = "$D_{2020m2}$",
    "dum_2022m81" = "$D_{2022m8}$"
  )

  tbl <- regressions |>
    purrr::pluck(2) |>
    dplyr::mutate(
      term = dplyr::recode(term, !!!term_labels),
      dplyr::across(-term, ~ kableExtra::linebreak(ifelse(is.na(.x), "", .x), align = "c"))
    )

  # Linear specifications first, then the quadratic ones
  names(tbl) <- c(
    " ", "Full", "Pre-2017", "Post-2017",
    "Full", "Pre-2017", "Post-2017"
  )

  tbl |>
    kableExtra::kbl(
      format = "latex", booktabs = TRUE, escape = FALSE,
      align = "lcccccc", linesep = ""
    ) |>
    kableExtra::add_header_above(c(" " = 1, "Linear" = 3, "Quadratic" = 3)) |>
    kableExtra::kable_styling(font_size = 6) |>
    kableExtra::column_spec(2:7, width = "1.6cm") |>
    kableExtra::footnote(
      general = "*** p < 0.01, ** p < 0.05, * p < 0.1. Standard errors in parentheses.",
      general_title = "Note ",
      title_format = "italic",
      threeparttable = TRUE,
      footnote_as_chunk = TRUE
    )
}
