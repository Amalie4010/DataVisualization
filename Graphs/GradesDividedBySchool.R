GradeDividedByScool_long <- df_GradesDevidedBySchool |> 
  filter(Education == "Stx") |>
  select(-2) |>
  pivot_longer(
    cols = -School,
    names_to = "Year",
    values_to = "Grade"
  )

head(GradeDividedByScool_long)

GradeDividedByScool_long |>
  highlight_key(~School) |>
  plot_ly(x = ~Year, y = ~Grade, split = ~School,
          type = "scatter", mode = "lines",
          color = I("grey70"), line = list(width = 1),
          hoverinfo = "text", text = ~School) |>
  highlight(
    selectize  = TRUE,          # adds the search box
    on         = "plotly_hover",  # hovering also highlights
    off        = "plotly_doubleclick",
    color      = "red",
    opacityDim = 0.1
  ) |>
  layout(showlegend = FALSE)
