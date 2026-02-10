library(dplyr)

data_dir <- "/Users/mikeytabak/data/falklands"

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
  group_by(island, rats,  year) |>
  summarise(
    n_survey = n(),
    n_cw = sum(feature == "CW", na.rm = TRUE),
    prop_cw = n_cw / n_survey,
    .groups = "drop"
  )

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
  ggplot2::aes(x = rats, y = prop_cw)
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
    x = "rat status",
    y = "mean proportion cw",
    title = "mean cw proportion by rat status"
  ) +
  ggplot2::theme_minimal()
