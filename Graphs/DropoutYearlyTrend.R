library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tidyverse)
library(plotly)
library(htmlwidgets)
library(jsonlite)

# Yearly dropout totals per education across school years.
# Reuses dropout_data from the heatmap section; uses prefix `trend_`.

trend_yearly_data <- dropout_data |>
  group_by(uddannelse, skoleaar) |>
  summarise(
    total_afbrud = sum(afbrud, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    skoleaar_num = as.numeric(substr(skoleaar, 1, 4))
  ) |>
  arrange(uddannelse, skoleaar_num)

trend_educations <- levels(trend_yearly_data$uddannelse)
trend_n_edu <- length(trend_educations)
trend_last_year <- tail(sort(unique(trend_yearly_data$skoleaar)), 1)

# Single cohesive colour family (no multi-coloured dots)
trend_base_col      <- "#334155"  # Muted slate for all lines in default view
trend_highlight_col <- "#0B2545"  # Deep navy for highlighted line
trend_faded_col     <- "#CBD5E1"  # Light slate-grey for non-highlighted lines

# Direct labels at the final school year for the 4 largest programs so they are readable at a glance
trend_top_labels <- trend_yearly_data |>
  filter(skoleaar == trend_last_year, total_afbrud >= 500)

trend_default_annotations <- lapply(seq_len(nrow(trend_top_labels)), function(r) {
  list(
    x = trend_top_labels$skoleaar[r],
    y = trend_top_labels$total_afbrud[r],
    text = paste0(" ", trend_top_labels$uddannelse[r], " (", trend_top_labels$total_afbrud[r], ")"),
    xanchor = "left",
    yanchor = "middle",
    showarrow = FALSE,
    font = list(size = 11, color = trend_base_col)
  )
})

trend_plot <- plot_ly(height = 560)

for (i in seq_along(trend_educations)) {
  edu_name <- trend_educations[i]
  edu_df <- trend_yearly_data |>
    filter(uddannelse == edu_name)
  
  trend_plot <- trend_plot |>
    add_trace(
      data = edu_df,
      x = ~skoleaar,
      y = ~total_afbrud,
      type = "scatter",
      mode = "lines+markers",
      name = edu_name,
      line = list(color = trend_base_col, width = 2.2),
      marker = list(color = trend_base_col, size = 5),
      hovertemplate = paste0(
        "<b>", edu_name, "</b><br>",
        "School year: %{x}<br>",
        "Total dropouts: %{y:,.0f}<extra></extra>"
      )
    )
}

trend_buttons <- list(
  list(
    method = "update",
    args = list(
      list(
        "line.color" = as.list(rep(trend_base_col, trend_n_edu)),
        "line.width" = as.list(rep(2.2, trend_n_edu)),
        "marker.color" = as.list(rep(trend_base_col, trend_n_edu))
      ),
      list(
        title = "Annual dropouts per education (full scale)",
        yaxis = list(title = "Total dropouts", range = c(0, 5200)),
        annotations = trend_default_annotations
      )
    ),
    label = "All (full scale)"
  ),
  list(
    method = "update",
    args = list(
      list(
        "line.color" = as.list(rep(trend_base_col, trend_n_edu)),
        "line.width" = as.list(rep(2.2, trend_n_edu)),
        "marker.color" = as.list(rep(trend_base_col, trend_n_edu))
      ),
      list(
        title = "Annual dropouts — zoomed to ≤ 500 dropouts",
        yaxis = list(title = "Total dropouts", range = c(0, 500)),
        annotations = list()
      )
    ),
    label = "Zoom: ≤ 500 dropouts"
  )
)

for (i in seq_along(trend_educations)) {
  edu_name <- trend_educations[i]
  cols_line <- rep(trend_faded_col, trend_n_edu)
  cols_line[i] <- trend_highlight_col
  
  widths_line <- rep(1.5, trend_n_edu)
  widths_line[i] <- 4
  
  last_pt <- trend_yearly_data |>
    filter(uddannelse == edu_name, skoleaar == trend_last_year)
  
  callout_ann <- list(
    list(
      x = last_pt$skoleaar[1],
      y = last_pt$total_afbrud[1],
      text = paste0(" ", edu_name, ": ", last_pt$total_afbrud[1]),
      xanchor = "left",
      yanchor = "middle",
      showarrow = TRUE,
      arrowhead = 2,
      ax = 18,
      ay = 0,
      font = list(size = 12, color = trend_highlight_col)
    )
  )
  
  trend_buttons[[length(trend_buttons) + 1]] <- list(
    method = "update",
    args = list(
      list(
        "line.color" = as.list(cols_line),
        "line.width" = as.list(widths_line),
        "marker.color" = as.list(cols_line)
      ),
      list(
        title = paste("Annual dropouts — highlighted:", edu_name),
        yaxis = list(title = "Total dropouts", range = c(0, 5200)),
        annotations = callout_ann
      )
    ),
    label = paste("Highlight:", edu_name)
  )
}

trend_final <- trend_plot |>
  layout(
    title = list(
      text = "Annual dropouts per education",
      x = 0.5,
      xanchor = "center",
      y = 0.96
    ),
    xaxis = list(title = "School year", tickangle = -35),
    yaxis = list(title = "Total dropouts", range = c(0, 5200)),
    annotations = trend_default_annotations,
    hovermode = "closest",
    showlegend = FALSE,
    updatemenus = list(
      list(
        type = "dropdown",
        buttons = trend_buttons,
        x = 0,
        xanchor = "left",
        y = 1.15,
        yanchor = "top"
      )
    ),
    margin = list(l = 65, r = 115, t = 110, b = 85)
  ) |>
  config(displayModeBar = FALSE)