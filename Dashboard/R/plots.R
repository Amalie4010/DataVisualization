library(ggplot2)
library(plotly)

# Grades over time
plot_grades_by_school <- function(data, educations, school_ids = NULL) {
  d <- filter(data, Education %in% educations)
  
  p <- d |>
    group_by(id) |>
    plot_ly(x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
            color = I("grey70"), line = list(width = 1),
            hoverinfo = "text", text = ~id)
  
  red <- filter(d, id %in% school_ids)
  if (nrow(red) > 0) {
    p <- p |>
      add_trace(data = group_by(red, id),
                x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
                color = I("red"), line = list(width = 3),
                hoverinfo = "text", text = ~id, inherit = FALSE)
  }
  
  p |> layout(showlegend = FALSE, title = "Grade average by school")
}

plot_grades_by_education <- function(data, highlight_educations = NULL) {
  d <- filter(data, Education %in% c("Stx", "Htx", "Hhx", "Hf"))
  
  p <- d |>
    group_by(Education) |>
    plot_ly(x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
            color = I("grey70"), line = list(width = 1),
            hoverinfo = "text", text = ~Education)
  
  red <- filter(data, Education %in% highlight_educations)
  if (nrow(red) > 0) {
    p <- p |>
      add_trace(data = group_by(red, Education),
                x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
                color = I("red"), line = list(width = 3),
                hoverinfo = "text", text = ~Education, inherit = FALSE)
  }
  
  p |> layout(showlegend = FALSE, title = "Grade average by education")
}

# Study course

