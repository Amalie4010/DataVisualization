library(ggplot2)
library(plotly)
library(htmlwidgets)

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
plot_students_by_course <- function(data, educations, percent = FALSE, year = 2026) {
  d <- data |>
    #Den har del gør bare dataen sej hvis man vil have procent
    filter(Year == year, Education %in% educations) |>
    group_by(Education) |>
    mutate(Percent = Students / sum(Students) * 100) |>
    ungroup() |>
    mutate(
      Value  = if (percent) Percent else Students,
      Course = factor(Course, levels = Course)
    )
  
  plot_ly(
    d,
    x = ~Value, y = ~Course,
    type = "bar", orientation = "h",
    marker = list(color = "#B3B3B3"),
    hoverinfo = "text",
    hovertext = ~paste0(Course, ": ", round(Percent, 1), "% (", Students, " students)"),
    hoverlabel = list(bgcolor = "red", bordercolor = "red",
                      font = list(color = "black"))
  ) |>
    layout(
      showlegend = FALSE,
      title = paste(if (percent) "Share of students" else "Number of students",
                    "in", year, "by study course"),
      xaxis = list(title = if (percent) "Share of students within the education" else "Number of students",
                   ticksuffix = if (percent) "%" else ""),
      yaxis = list(title = "", ticksuffix = "   ")
    ) |>
    #Den her dimmer er til at gøre det smukt når man hover
    onRender("
      function(el) {
        function bar(d) {
          return el.querySelectorAll('.barlayer .point path')[d.points[0].pointNumber];
        }
        el.on('plotly_hover', function(d) {
          var b = bar(d);
          if (b) b.style.fill = 'red';
        });
        el.on('plotly_unhover', function(d) {
          var b = bar(d);
          if (b) b.style.fill = '#B3B3B3';
        });
      }
    ")
}
