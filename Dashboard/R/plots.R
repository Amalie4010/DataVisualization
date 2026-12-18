library(ggplot2)
library(plotly)
library(htmlwidgets)
library(viridisLite)

# Grades over time
plot_grades_by_school <- function(data, educations, school_ids = NULL, region_ids = NULL) {
  d <- filter(data, Education %in% educations)
  d <- filter(d, id %in% region_ids)
  
  # Grey background lines (all schools), hidden from the legend
  p <- d |>
    group_by(id) |>
    plot_ly(x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
            color = I("grey80"), line = list(width = 1),
            hoverinfo = "text", text = ~id,
            showlegend = FALSE)
  
  chosen <- filter(d, id %in% school_ids)
  n <- n_distinct(chosen$id)
  
  if (n > 0) {
    p <- p |>
      add_trace(data = chosen, x = ~Year, y = ~Grade,
                type = "scatter", mode = "lines",
                color = ~factor(id),
                colors = viridisLite::magma(n, begin = 0.15, end = 0.85),
                line = list(width = 3),
                hoverinfo = "text", text = ~id,
                showlegend = TRUE, inherit = FALSE)
  }
  
  p |> layout(
    title = "Grade average by school",
    showlegend = n > 0,
    legend = list(orientation = "h",
                  x = 0.5, xanchor = "center",
                  y = -0.2, yanchor = "top"),
    margin = list(b = 90)
  )
}

plot_grades_by_education <- function(data, highlight_educations = NULL) {
  d <- filter(data, Education %in% c("Stx", "Htx", "Hhx", "Hf"))
  
  p <- d |>
    group_by(Education) |>
    plot_ly(x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
            color = I("grey80"), line = list(width = 1),
            hoverinfo = "text", text = ~Education, 
            showlegend = FALSE)
  
  chosen <- filter(d, Education %in% highlight_educations)
  n <- n_distinct(chosen$Education)
  
  if (n > 0) {
    p <- p |>
      add_trace(data = chosen, x = ~Year, y = ~Grade,
                type = "scatter", mode = "lines",
                color = ~factor(Education),
                colors = viridisLite::magma(n, begin = 0.15, end = 0.85),
                line = list(width = 3),
                hoverinfo = "text", text = ~Education,
                showlegend = TRUE, inherit = FALSE)
  }
  
  p |> layout(
    title = "Grade average by education",
    showlegend = n > 0, 
    legend = list(orientation = "h",
                  x = 0.5, xanchor = "center",
                  y = -0.2, yanchor = "top"),
    margin = list(b = 90)
    )
}

plot_grades_combined <- function(school_data, education_data, educations, highlight_educations = NULL, school_ids = NULL, region_ids = NULL) {
  schools <- filter(school_data, Education %in% educations)
  schools <- filter(schools, id %in% region_ids)
  edu     <- filter(education_data, Education %in% educations)

  p <- schools |>
    group_by(id) |>
    plot_ly(x = ~Year, y = ~Grade, type = "scatter", mode = "lines",
            color = I("grey80"), line = list(width = 1),
            hoverinfo = "text", text = ~id,
            showlegend = FALSE)
  
  picked <- filter(schools, id %in% school_ids)
  if (nrow(picked) > 0) {
    p <- p |>
      add_trace(data = group_by(picked, id),
                x = ~Year, y = ~Grade,
                type = "scatter", mode = "lines",
                color = I("grey25"), line = list(width = 2.5),
                name = ~id,
                hoverinfo = "text", text = ~id,
                showlegend = TRUE, inherit = FALSE)
  }
  
  chosen <- filter(edu, Education %in% highlight_educations)
  n <- n_distinct(chosen$Education)
  
  if (n > 0) {
    p <- p |>
      add_trace(data = chosen, x = ~Year, y = ~Grade,
                type = "scatter", mode = "lines",
                color = ~factor(Education),
                colors = magma(n, begin = 0.15, end = 0.85),
                line = list(width = 4),
                hoverinfo = "text", text = ~Education,
                showlegend = TRUE, inherit = FALSE)
  }
  
  p |> layout(
    title = "Grade average by school and education",
    showlegend = n > 0 || nrow(picked) > 0,
    legend = list(orientation = "h",
                  x = 0.5, xanchor = "center",
                  y = -0.2, yanchor = "top"),
    margin = list(b = 90)
  )
}

# Study course
plot_students_by_course <- function(data, educations, courses, percent = FALSE, year = 2026) {
  d <- data |>
    # Procent men sejt
    filter(Year == year, Education %in% educations) |> 
    group_by(Education) |>
    mutate(Percent = Students / sum(Students) * 100) |> 
    ungroup() |>
    filter(is.null(courses) | StudyCourse %in% courses) |> # if the text box is empty, i want this graph to display them all. I have tried, but it still shows none.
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

# Gender
plot_gender_by_education <- function(data, educations, year = max(data$Year)) {
  d <- data |>
    filter(Year == year, Education %in% educations) |>
    mutate(Education = factor(Education, levels = rev(intersect(education_choices, educations))))
  
  ticks <- seq(-100, 100, 50)
  
  plot_ly(
    d,
    x = ~Plot_value, y = ~Education, color = ~Gender,
    colors = c(Women = "#FF7F0E", Men = "#1F77B4"),
    type = "bar", orientation = "h",
    text = ~paste0(round(Percent), "%"), textposition = "outside",
    hoverinfo = "text",
    hovertext = ~paste0(Gender, " – ", Education, ": ", round(Percent, 1), "% (", Students, " students)")
  ) |>
    layout(
      barmode = "relative",
      title = paste("Gender distribution by education in", year),
      xaxis = list(title = "Share of students", range = c(-110, 110),
                   tickvals = ticks, ticktext = paste0(abs(ticks), "%")),
      yaxis = list(title = "", ticksuffix = "   "),
      legend = list(orientation = "h", x = 0.5, xanchor = "center",
                    y = -0.2, yanchor = "top"),
      margin = list(b = 80)
    )
}

# Gender 2
plot_gender_development <- function(data, educations, year = NULL) {
  d <- data |>
    filter(Education %in% educations, Gender == "Women")
  
  lines <- list(
    list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 50, y1 = 50,
         line = list(dash = "dash", color = "#B3B3B3", width = 1))
  )
  if (!is.null(year)) {
    lines <- c(lines, list(
      list(type = "line", yref = "paper", x0 = year, x1 = year, y0 = 0, y1 = 1,
           line = list(color = "#B3B3B3", width = 1))
    ))
  }
  
  plot_ly(
    d,
    x = ~Year, y = ~Percent, color = ~Education,
    type = "scatter", mode = "lines+markers",
    hoverinfo = "text",
    hovertext = ~paste0(Education, " ", Year, ": ", round(Percent, 1), "% women")
  ) |>
    layout(
      title = "Share of women over time",
      xaxis = list(title = "", tickangle = -45),
      yaxis = list(title = "Share of women", range = c(0, 100), ticksuffix = "%"),
      shapes = lines,
      legend = list(orientation = "h", x = 0.5, xanchor = "center",
                    y = -0.35, yanchor = "top"),
      margin = list(b = 120)
    )
}


# dropout
plot_dropout_heatmap <- function(data, school_year, educations) {
  
  pct_data <- data |>
    group_by(SchoolYear, Education) |>
    mutate(
      Total   = sum(Dropouts, na.rm = TRUE),
      Percent = ifelse(Total > 0, 100 * Dropouts / Total, NA_real_)
    ) |>
    ungroup()
  
  # Color scale is capped here; values above it get the darkest color
  max_color <- 40
  
  d <- pct_data |>
    filter(SchoolYear == school_year, Education %in% educations) |>
    droplevels()
  
  magma_rev <- substr(viridisLite::magma(9, direction = -1), 1, 7)
  magma_scale <- lapply(seq_along(magma_rev), function(i) {
    list((i - 1) / (length(magma_rev) - 1), magma_rev[i])
  })
  
  d |>
    plot_ly(
      x = ~Month, y = ~Education,
      z = ~Percent,
      customdata = ~Dropouts,
      type = "heatmap",
      colorscale = magma_scale,
      zmin = 0, zmax = max_color,
      xgap = 1, ygap = 1,
      hovertemplate = paste0(
        "%{y}<br>%{x}: %{z:.1f}% of the year's dropouts",
        " (%{customdata} students)<extra></extra>"
      ),
      colorbar = list(
        title = "Share of<br>yearly dropouts",
        ticksuffix = "%",
        tickvals = seq(0, max_color, by = 10),
        ticktext = c(seq(0, max_color - 10, by = 10), paste0(max_color, "+")),
        len = 0.9,
        lenmode = "fraction",
        thickness = 18,
        y = 0.5,
        yanchor = "middle"
      )
    ) |>
    layout(
      title = paste("Share of yearly dropouts per month, school year", school_year),
      xaxis = list(title = "", tickangle = -45),
      yaxis = list(title = ""),
      margin = list(l = 30, r = 70)
    )
}

plot_dropout_development <- function(data, educations, year = NULL, percent = FALSE) {
  d <- data |>
    filter(Education %in% educations) |>
    mutate(Value = if (percent) Percent else Dropouts) |>
    filter(!is.na(Value))
  
  lines <- list()
  if (!is.null(year)) {
    lines <- list(
      list(type = "line", yref = "paper", x0 = year, x1 = year, y0 = 0, y1 = 1,
           line = list(color = "#B3B3B3", width = 1))
    )
  }
  
  plot_ly(
    d,
    x = ~SchoolYear, y = ~Value, color = ~Education,
    type = "scatter", mode = "lines+markers",
    hoverinfo = "text",
    hovertext = ~paste0(Education, " ", SchoolYear, ": ",
                        if (percent) paste0(round(Percent, 2), "% (", Dropouts, " of ", Students, " students)")
                        else Dropouts)
  ) |>
    layout(
      title = if (percent) "Share of students who dropped out" else "Dropouts per school year",
      xaxis = list(title = "", tickangle = -45),
      yaxis = list(title = "", ticksuffix = if (percent) "%" else ""),
      shapes = lines,
      legend = list(orientation = "h", x = 0.5, xanchor = "center",
                    y = -0.35, yanchor = "top"),
      margin = list(b = 120)
    )
}


# Animation
plot_wellbeing_absence <- function(data, educations, school_ids = NULL, region_ids = NULL) {
  
  d <- data |>
    filter(Education %in% educations) |>
    mutate(
      Hover = paste0(id,
                     "<br>Wellbeing: ", round(Wellbeing, 2),
                     "<br>Absence: ", round(Absence, 1), "%",
                     "<br>Students: ", Students),
      Highlight = id %in% school_ids,
      LineColor = ifelse(Highlight, "red", "black"),
      LineWidth = ifelse(Highlight, 3, 1)
    )
  d <- filter(d, id %in% region_ids)
  
  x_range <- range(d$Wellbeing, na.rm = TRUE)
  xs <- seq(x_range[1], x_range[2], length.out = 50)
  
  trend <- d |>
    group_by(Year) |>
    filter(n() >= 2, n_distinct(Wellbeing) >= 2) |>
    group_modify(~ {
      fit <- lm(Absence ~ Wellbeing, data = .x, weights = Students)
      tibble(Wellbeing = xs,
             Absence   = predict(fit, newdata = tibble(Wellbeing = xs)))
    }) |>
    ungroup()
  
  plot_ly() |>
    add_trace(
      data = d,
      x = ~Wellbeing,
      y = ~Absence,
      size = ~Students,
      color = ~Education,
      text = ~Hover,
      frame = ~Year,
      ids = ~id,
      hoverinfo = "text",
      type = "scatter",
      mode = "markers",
      sizes = c(10, 1200),
      marker = list(opacity = 0.6, sizemode = "area",
                    line = list(color = ~LineColor, width = ~LineWidth))
    ) |>
    add_trace(
      data = trend,
      x = ~Wellbeing,
      y = ~Absence,
      frame = ~Year,
      type = "scatter",
      mode = "lines",
      name = "Trend",
      line = list(color = "black", width = 2),
      hoverinfo = "none",
      inherit = FALSE
    ) |>
    layout(
      title = "Wellbeing and absence",
      xaxis = list(title = "I enjoy going to school (1-5)", range = x_range),
      yaxis = list(title = "Absence (%)", range = range(d$Absence, na.rm = TRUE))
    ) |>
    animation_opts(frame = 800, transition = 400, redraw = FALSE) |>
    animation_slider(currentvalue = list(prefix = "Year: "))
}

# Scatterplot Absence Grades

absence_grades_df <- readxl::read_excel("data/Absence_and_Grades_Combined.xlsx", sheet = "Combined_Data")
edu_levels <- c("Stx", "Htx", "Hhx", "Hf")
edu_colors <- c(
  "Stx" = "#331067",
  "Htx" = "#942c80",
  "Hhx" = "#ed5a5f",
  "Hf"  = "#fea973"
)

plot_absence_vs_grades <- function(data, educations, school_ids = NULL, year = NULL, region_ids = NULL) {
  d <- filter(data, Education %in% educations)
  d <- filter(d, id %in% region_ids)
  if (!is.null(year)) {
    d <- filter(d, Year == year)
  }
  d <- mutate(d, Education = factor(Education, levels = edu_levels))
  
  
  if (nrow(d) < 2) {
    return(plot_ly() |> layout(title = paste("Absence % vs. Average Grade", if (!is.null(year)) paste0("(", year, ")"))))
  }
  
  fit <- lm(AvgGrade ~ AbsencePct, data = d)
  r_val <- cor(d$AbsencePct, d$AvgGrade)
  x_seq <- seq(min(d$AbsencePct), max(d$AbsencePct), length.out = 50)
  yr_label <- if (!is.null(year)) as.character(year) else paste0(min(d$Year), "–", max(d$Year))
  
  p <- d |>
    plot_ly(x = ~AbsencePct, y = ~AvgGrade, color = ~Education,
            colors = edu_colors,
            type = "scatter", mode = "markers",
            hoverinfo = "text",
            text = ~paste0(School, " (", Education, ", ", Year, ")<br>Absence: ",
                           round(AbsencePct, 1), "%<br>Grade: ", round(AvgGrade, 2))) |>
    add_lines(x = x_seq, y = predict(fit, newdata = data.frame(AbsencePct = x_seq)),
              name = paste0("r = ", round(r_val, 2)),
              color = I("#111111"), line = list(color = "#111111", width = 2),
              inherit = FALSE)
  
  red <- filter(d, id %in% school_ids)
  if (nrow(red) > 0) {
    p <- p |>
      add_trace(data = red, x = ~AbsencePct, y = ~AvgGrade,
                type = "scatter", mode = "markers",
                marker = list(size = 12, color = "red", symbol = "circle-open"),
                hoverinfo = "text", text = ~id, inherit = FALSE)
  }
  
  p |> layout(title = paste0("Absence % vs. Average Grade (", yr_label, ")"),
              xaxis = list(title = "Absence (%)"),
              yaxis = list(title = "Average Grade"))
}


# Completion rate dumbbell

completion_df <- readxl::read_excel("data/CompletionCombined.xlsx", sheet = "Combined") |>
  dplyr::mutate(
    rate      = completed / started,
    programme = factor(programme, levels = c("Stx (3 years)", "Hhx (3 years)",
                                             "Htx (3 years)", "Hf (2 years)")),
    edu_short = sub(" \\(.*\\)", "", as.character(programme))
  )

plot_completion <- function(data, educations) {
  d <- data |>
    dplyr::filter(edu_short %in% educations) |>
    dplyr::group_by(programme) |>
    dplyr::mutate(label_x = started + (max(started) - min(completed)) * 0.045) |>
    dplyr::ungroup()
  
  d_long <- d |>
    tidyr::pivot_longer(c(started, completed), names_to = "stage", values_to = "students") |>
    dplyr::mutate(stage = factor(stage, levels = c("started", "completed"),
                                 labels = c("Started", "Completed")))
  
  g <- ggplot() +
    geom_segment(data = d,
                 aes(x = completed, xend = started, y = started_in, yend = started_in),
                 colour = "grey70", linewidth = 1.2) +
    geom_point(data = d_long,
               aes(x = students, y = started_in, colour = stage,
                   text = paste0(stage, ": ", scales::comma(students), " (", started_in, ")")),
               size = 3.5) +
    geom_text(data = d,
              aes(x = label_x, y = started_in, label = scales::percent(rate, accuracy = 1)),
              size = 3.3) +
    facet_wrap(~ programme, scales = "free", ncol = 2) +
    scale_y_discrete(limits = rev) +
    scale_x_continuous(labels = scales::comma,
                       expand = expansion(mult = c(0.05, 0.22))) +
    scale_colour_manual(values = c("Started" = "#FB8861", "Completed" = "#51127C")) +
    labs(
      title = "Students who started vs. students who completed",
      subtitle = "Percentage = share of the students who started that finished in the expected year",
      x = "Number of students", y = "School year they started", colour = NULL,
      caption = "Completions are counted in the school year the students would normally finish.\nLate finishers and transfers cause small mismatches. Blank cells counted as 0."
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      panel.spacing.y = grid::unit(2.5, "lines")
    )
}



#Well being
plot_wellbeing_by_school <- function(data, educations, school_ids = NULL,
                                     year = max(data$Year)) {
  # Plain-language labels. In the data, a higher score is always better (1 = worst, 5 = best)
  labels <- c(
    "Academic well-being"  = "I do well academically",
    "Social well-being"    = "I have good friends at school",
    "Learning environment" = "Good teaching and classes",
    "Pressure and worries" = "Little pressure and worry",
    "Bullying"             = "No bullying"
  )
  row_y <- setNames(rev(seq_along(labels)), names(labels))   # first label at the top
  
  d <- data |>
    filter(Education %in% educations, Year == year) |>
    mutate(Indicator = as.character(Indicator),
           Label = labels[Indicator],
           y = row_y[Indicator])
  
  # Average and "middle half of schools" for each indicator
  summary <- d |>
    group_by(Indicator, Label, y) |>
    summarise(Average = mean(Score),
              Low  = quantile(Score, 0.25),
              High = quantile(Score, 0.75),
              .groups = "drop")
  
  p <- plot_ly() |>
    add_trace(data = summary, type = "bar", orientation = "h",
              x = ~High - Low, base = ~Low, y = ~y, width = 0.45,
              marker = list(color = "rgba(179,179,179,0.45)"),
              hoverinfo = "text",
              text = ~paste0(Label, "<br>Most schools score between ",
                             round(Low, 1), " and ", round(High, 1)),
              textposition = "none", showlegend = FALSE) |>
    add_trace(data = summary, type = "scatter", mode = "markers",
              x = ~Average, y = ~y,
              marker = list(symbol = "line-ns", size = 26,
                            line = list(color = "grey30", width = 2)),
              hoverinfo = "text",
              text = ~paste0(Label, "<br>Average: ", round(Average, 2)),
              showlegend = FALSE)
  
  # The selected schools, each in its own colour
  school_colours <- c("#D62728", "#1F77B4", "#2CA02C", "#9467BD",
                      "#FF7F0E", "#8C564B", "#E377C2", "#17BECF")
  selected <- intersect(school_ids, unique(d$id))
  
  for (i in seq_along(selected)) {
    offset <- (i - (length(selected) + 1) / 2) * 0.18   # so schools with the same score don't hide each other
    s <- d |>
      filter(id == selected[i]) |>
      mutate(y_pos = y + offset)
    p <- p |>
      add_trace(data = s, type = "scatter", mode = "markers",
                x = ~Score, y = ~y_pos, name = selected[i],
                marker = list(color = school_colours[(i - 1) %% length(school_colours) + 1],
                              size = 13, line = list(color = "white", width = 1)),
                hoverinfo = "text",
                text = ~paste0(id, "<br>", Label, ": ", Score))
  }
  
  notes <- list(
    list(text = "Grey band: where most schools score  \u00b7  Line: average  \u00b7  Differences under 0.2 are small",
         xref = "paper", yref = "paper", x = 0.5, y = -0.2,
         xanchor = "center", yanchor = "top",
         showarrow = FALSE, font = list(size = 12, color = "grey40"))
  )
  if (length(selected) == 0) {
    notes <- c(notes, list(
      list(text = "Pick one or more schools in the sidebar to compare them",
           xref = "paper", yref = "paper", x = 0.02, y = 0.5, xanchor = "left",
           showarrow = FALSE, font = list(size = 15, color = "#D62728"))
    ))
  }
  
  p |> layout(
    title = paste0("How do students feel at their school? (", year, ")"),
    barmode = "overlay",
    xaxis = list(title = "\u2190 Worse          Better \u2192",
                 range = c(1, 5.05), dtick = 1, zeroline = FALSE),
    yaxis = list(title = "", tickvals = unname(row_y), ticktext = unname(labels),
                 range = c(0.4, length(labels) + 0.6), ticksuffix = "   "),
    legend = list(orientation = "h", x = 0.5, xanchor = "center",
                  y = -0.29, yanchor = "top"),
    annotations = notes,
    margin = list(b = 150)
  )
}