library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(plotly)

frav_raw <- read_excel("Datasets/Fravaer_Afdeling_Uddannelse.xlsx")
res_raw  <- read_excel("Datasets/Eksamensresultat_Afdeling_Uddannelse.xlsx")

year_lookup <- tibble::tibble(
  school_year = c("2021/2022", "2022/2023", "2023/2024", "2024/2025"),
  grad_year   = c(2022L, 2023L, 2024L, 2025L)
)

frav_long <- frav_raw |>
  mutate(
    Afdeling_key = str_squish(as.character(Afdeling)),
    Udd_key      = str_squish(as.character(Uddannelsesymbol))
  ) |>
  pivot_longer(
    cols = c("2021/2022", "2022/2023", "2023/2024", "2024/2025"),
    names_to = "school_year",
    values_to = "absence_raw"
  ) |>
  mutate(absence_pct = suppressWarnings(as.numeric(absence_raw)) * 100) |>
  inner_join(year_lookup, by = "school_year")

res_long <- res_raw |>
  mutate(
    Afdeling_key = str_squish(as.character(Afdeling)),
    Udd_key      = str_squish(as.character(Uddannelsesymbol))
  ) |>
  pivot_longer(
    cols = any_of(c("2022", "2023", "2024", "2025")),
    names_to = "grad_year_str",
    values_to = "grade_raw"
  ) |>
  mutate(
    grad_year = as.integer(grad_year_str),
    avg_grade = suppressWarnings(as.numeric(grade_raw))
  )

absence_grades_df <- inner_join(
  frav_long,
  res_long,
  by = c("Afdeling_key", "Udd_key", "grad_year"),
  suffix = c("_frav", "_res")
) |>
  filter(!is.na(absence_pct), !is.na(avg_grade))

fit <- lm(avg_grade ~ absence_pct, data = absence_grades_df)
r_val <- cor(absence_grades_df$absence_pct, absence_grades_df$avg_grade)
x_grid <- seq(min(absence_grades_df$absence_pct), max(absence_grades_df$absence_pct), length.out = 100)
trend_df <- tibble::tibble(
  x = x_grid,
  y = predict(fit, newdata = tibble::tibble(absence_pct = x_grid))
)

absence_grades_plot <- plot_ly(height = 520) |>
  add_markers(
    data = absence_grades_df,
    x = ~absence_pct,
    y = ~avg_grade,
    color = ~Udd_key,
    colors = c("#281159", "#7c2381", "#ca3e72", "#f9795c", "#febc82"),
    marker = list(size = 7, opacity = 0.65, line = list(color = "#FFFFFF", width = 0.5)),
    text = ~paste0(
      "<b>", Afdeling_key, "</b> (", Udd_key, ", ", school_year, ")<br>",
      "Absence: ", sprintf("%.1f%%", absence_pct), "<br>",
      "Avg. grade: ", sprintf("%.2f", avg_grade)
    ),
    hoverinfo = "text"
  ) |>
  add_lines(
    data = trend_df,
    x = ~x,
    y = ~y,
    name = sprintf("Trendline (r = %.2f)", r_val),
    line = list(color = "#0F2038", width = 2.2),
    hoverinfo = "skip",
    inherit = FALSE
  ) |>
  layout(
    title = list(
      text = "Absence % vs. Average Exam Grade (2022–2025)",
      x = 0.5,
      xanchor = "center",
      y = 0.96
    ),
    xaxis = list(title = "Average student absence (%)"),
    yaxis = list(title = "Average exam grade (with bonus A)", range = c(3.2, 9.5)),
    legend = list(orientation = "h", x = 0.5, y = -0.18, xanchor = "center", yanchor = "top"),
    margin = list(l = 65, r = 40, t = 80, b = 105)
  ) |>
  config(displayModeBar = FALSE)