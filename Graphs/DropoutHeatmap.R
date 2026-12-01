# Dropout heatmap: number of dropouts per month and education, one school year at a time.
# Needs dropout_raw (read in Dashboard.Rmd) and the libraries loaded there.

dropout_months <- c("August", "September", "Oktober", "November", "December",
                    "Januar", "Februar", "Marts", "April", "Maj", "Juni", "Juli")

dropout_data <- dropout_raw |>
  rename(uddannelse = 1, maaned = 2) |>
  fill(uddannelse) |>
  filter(!is.na(maaned)) |>
  pivot_longer(cols = -c(uddannelse, maaned),
               names_to = "skoleaar", values_to = "afbrud") |>
  mutate(afbrud = replace_na(afbrud, 0)) |>
  complete(uddannelse, maaned = dropout_months, skoleaar,
           fill = list(afbrud = 0)) |>
  mutate(
    afbrud = if_else(maaned == "Juli", NA_real_, afbrud),
    maaned = factor(maaned, levels = dropout_months)
  ) |>
  mutate(uddannelse = fct_reorder(uddannelse, afbrud,
                                  .fun = function(x) sum(x, na.rm = TRUE),
                                  .na_rm = TRUE))

dropout_educations <- levels(dropout_data$uddannelse)
dropout_labels <- gsub("\n", "<br>", str_wrap(dropout_educations, 22))
dropout_years <- sort(unique(dropout_data$skoleaar))
dropout_max <- max(dropout_data$afbrud, na.rm = TRUE)

# Turns one school year into a 12 x 12 table (educations x months)
dropout_matrix <- function(year) {
  dropout_data |>
    filter(skoleaar == year) |>
    arrange(uddannelse, maaned) |>
    pull(afbrud) |>
    matrix(nrow = length(dropout_educations), byrow = TRUE)
}

dropout_colours <- substr(viridisLite::magma(9, direction = -1), 1, 7)
dropout_colourscale <- lapply(seq_along(dropout_colours), function(i) {
  list((i - 1) / (length(dropout_colours) - 1), dropout_colours[i])
})
dropout_ticks <- c(0, 50, 250, 500, 1000, 1500)

dropout_plot <- plot_ly(height = 740)

# One heatmap per school year, only the first one visible at the start
for (dropout_yr in dropout_years) {
  dropout_counts <- dropout_matrix(dropout_yr)
  dropout_plot <- dropout_plot |>
    add_heatmap(
      x = dropout_months,
      y = dropout_labels,
      z = sqrt(dropout_counts),
      text = dropout_counts,
      hovertemplate = "%{y}<br>%{x}: %{text} dropouts<extra></extra>",
      colorscale = dropout_colourscale,
      zmin = 0, zmax = sqrt(dropout_max),
      xgap = 1, ygap = 1,
      hoverongaps = FALSE,
      colorbar = list(title = "Number of<br>dropouts",
                      tickvals = sqrt(dropout_ticks),
                      ticktext = dropout_ticks,
                      len = 0.6, lenmode = "fraction", thickness = 20,
                      x = 1.02, xanchor = "left", y = 0.5, yanchor = "middle"),
      name = dropout_yr,
      visible = (dropout_yr == dropout_years[1])
    )
}

# Dropdown: shows one year's heatmap and hides the others
dropout_buttons <- lapply(seq_along(dropout_years), function(i) {
  visibility <- rep(FALSE, length(dropout_years))
  visibility[i] <- TRUE
  list(
    method = "update",
    args = list(
      list(visible = visibility),
      list(title = paste("Dropouts per month, school year", dropout_years[i]))
    ),
    label = dropout_years[i]
  )
})

dropout_final <- dropout_plot |>
  layout(
    title = paste("Dropouts per month, school year", dropout_years[1]),
    xaxis = list(title = "", categoryorder = "array", categoryarray = dropout_months,
                 showgrid = FALSE, tickangle = -45),
    yaxis = list(title = "", categoryorder = "array",
                 categoryarray = dropout_labels, showgrid = FALSE),
    plot_bgcolor = "#d9d9d9",
    annotations = list(list(x = "Juli", y = 5.5, text = "Summer break",
                            textangle = -90, showarrow = FALSE)),
    updatemenus = list(list(type = "dropdown", buttons = dropout_buttons,
                            x = 1, xanchor = "right", y = 1.02, yanchor = "bottom")),
    margin = list(l = 200, r = 120, t = 130, b = 80)
  ) |>
  config(displayModeBar = FALSE)