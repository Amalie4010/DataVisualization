# Convert the table, so that ggplot can read it properly

names(gradesDividedByEducation)[1] <- "Education"
gradesDividedByEducation_long <- gradesDividedByEducation %>% 
  pivot_longer(
    cols = -Education,
    names_to = "Year",
    values_to = "Grade"
  )

GradeDividedByEducation_LinePlot <- gradesDividedByEducation_long |>
  highlight_key(~Education) |>
  plot_ly(x = ~Year, y = ~Grade, split = ~Education,
          type = "scatter", mode = "lines",
          color = I("grey20"), line = list(width = 1),
          hoverinfo = "text", text = ~Education) |>
  highlight(
    selectize  = TRUE,
    on         = "plotly_click",
    off        = "plotly_doubleclick",
    persistent = TRUE,
    color      = "red",
    opacityDim = 0.1
  ) |>
  layout(
    showlegend = FALSE,
    title = "Grade avarage by school type"
  )