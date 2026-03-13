library(dplyr)

data_dir <- "/Users/mikeytabak/data/falklands"
setwd("~/workspace/falkland_birds")

# read data
df_survey <- readxl::read_excel(
    file.path(data_dir, "Mikey_CobbsWren_SurveyData.xls")
)
df_eradicated <- readxl::read_excel(
    file.path(data_dir, "Mikey_CobbsWren_EradicatedIslands.xls")
)
length(unique(df_eradicated$island))
length(unique(df_survey$island))

# extract eradicated date
df_eradicated <- df_eradicated |>
  dplyr::mutate(
    date_eradicated = dplyr::if_else(
      # select where 8 digits
      stringr::str_detect(`date rats eradicated`, "^\\d{8}$"), 
      lubridate::ymd(`date rats eradicated`),
      as.Date(NA)
    )
  ) |>
  dplyr::group_by(island) |>
  dplyr::summarise(
    date_rats_eradicated = max(date_eradicated, na.rm = TRUE),
    .groups = "drop"
  ) |>
  dplyr::filter(!is.infinite(date_rats_eradicated))

# I think I want to focus on survey
df <- df_survey |>
    mutate(
        rats = `norway_rats present`,
        year = lubridate::year(survey_date)
        )  |>
        dplyr::filter(!rats %in% c("N (tbc)", "U")) |>
        dplyr::left_join(
            df_eradicated, by = "island"
        ) |>
  dplyr::mutate(
    survey_date = as.Date(survey_date),
    date_rats_eradicated = as.Date(date_rats_eradicated),
    years_since_eradication =
      dplyr::if_else(
        !is.na(survey_date) & !is.na(date_rats_eradicated),
        as.numeric(survey_date - date_rats_eradicated) / 365.25,
        NA_real_
      )
  )

island_rat_year <- df |>
  group_by(island, rats,  year, years_since_eradication) |>
  summarise(
    n_survey = n(),
    n_cw = sum(feature == "CW", na.rm = TRUE),
    total_transect_length = sum(transect_length),
    prop_cw = n_cw / n_survey, # Number of CW seen per survey
    cw_per_km = n_cw / total_transect_length,
    .groups = "drop",
  ) |>
  # only look at islands where eradications are in the past
  dplyr::filter(years_since_eradication > 0 | is.na(years_since_eradication))

island_rat_year_erad <- island_rat_year |>
    dplyr::filter(rats == "E")

# plots
ggplot2::ggplot(
  island_rat_year,
  ggplot2::aes(x = rats, y = prop_cw)
) +
  ggplot2::geom_boxplot() +
  ggplot2::labs(
    x = "rat status",
    y = "proportion cw",
    title = "distribution of cw proportion by rat status"
  ) +
  ggplot2::theme_minimal()

ggplot2::ggplot(
  island_rat_year,
  ggplot2::aes(x = rats, y = cw_per_km)
) +
  ggplot2::stat_summary(
    fun = mean,
    geom = "bar"
  ) +
#   ggplot2::stat_summary(
#     fun.data = mean_se,
#     geom = "errorbar",
#     width = 0.2
#   ) +
  ggplot2::labs(
    x = "Rat Status",
    y = "Number Cobb's Wren Detected Per km",
    title = "Cobb's Wren Detected by Rat Status"
  ) +
  ggplot2::theme_minimal()
  ggplot2::ggsave(
    filename = "./plots/num_cw_detected_per_km.pdf",
    width = 7,
    height = 7
  )

# cobbs wren over time since eradiacions
ggplot2::ggplot(
  island_rat_year_erad |>
    dplyr::filter(n_cw > 0)
    ,
  ggplot2::aes(
    x = years_since_eradication,
    y = cw_per_km
  )
) +
  ggplot2::geom_point() +
  ggplot2::geom_smooth(
    method = "lm",
    se = TRUE
  ) +
  ggplot2::labs(
    x = "Time Since Eradication (years)",
    y = "Number of CW Detected per km transect",
    title =
    "For Islands with CW, how time since eradication affects number detected"
  ) +
  ggplot2::theme_minimal()
  ggplot2::ggsave(
    filename = "./plots/cw_detected_per_km_over_time_since_erad.pdf",
    width = 7,
    height = 7
  )

ggplot2::ggplot(
  island_rat_year_erad |>
    dplyr::filter(n_cw > 0),
  ggplot2::aes(
    x = years_since_eradication,
    y = n_cw
  )
) +
  ggplot2::geom_point() +
  ggplot2::labs(
    x = "Time Since Eradication (years)",
    y = "Number of CW Detected",
    title =
    "For Islands with CW, how time since eradication affects number detected"
  ) +
  ggplot2::theme_minimal()
  ggplot2::ggsave(
    filename = "./plots/total_cw_detected_over_time_since_erad.pdf",
    width = 7,
    height = 7
  )


most_recent_cw_summary <- island_rat_year |>
  dplyr::group_by(island) |>
  dplyr::slice_max(
    order_by = year,
    n = 1,
    with_ties = FALSE
  ) |>
  dplyr::ungroup() |>
  dplyr::group_by(rats) |>
  dplyr::summarise(
    numerator = sum(n_cw > 0, na.rm = TRUE),
    denominator = dplyr::n(),
    prop_islands_with_cw = numerator / denominator,
    .groups = "drop"
  )

ggplot2::ggplot(
  most_recent_cw_summary,
  ggplot2::aes(
    x = rats,
    y = prop_islands_with_cw
  )
) +
  ggplot2::geom_col() +
  ggplot2::geom_text(
    ggplot2::aes(
      label = paste0(numerator, "/", denominator)
    ),
    vjust = -0.3
  ) +
  ggplot2::labs(
    x = "Rat status",
    y = "Proportion of islands with Cobb's Wren detected",
    title =
    "Proportion of islands with Cobb's Wren in the most recent survey year"
  ) +
  ggplot2::ylim(0, 1) +
  ggplot2::theme_minimal()
  ggplot2::ggsave(
    filename = "./plots/prop_islands_with_cw_most_recent_survey.pdf",
    width = 7,
    height = 7
  )