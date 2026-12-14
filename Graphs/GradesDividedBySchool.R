library(tidyverse)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tidyverse)
library(plotly)
library(htmlwidgets)
library(jsonlite)
library(ggiraph)

df_GradesDevidedBySchool <- read_excel(
  "Datasets/GradesDevidedBySchool.xlsx"
)

GradeDividedByScool_long <- df_GradesDevidedBySchool |> 
  filter(Education %in% c("Stx", "Htx", "Hhx", "Hf")) |>
  pivot_longer(
    cols = -c(School, Education),
    names_to = "Year",
    values_to = "Grade"
  )|>
  mutate(id = paste(School, Education, sep = " – "))

head(GradeDividedByScool_long)

GradeDividedByScool_plot <- GradeDividedByScool_long |>
  highlight_key(~id) |>
  plot_ly(x = ~Year, y = ~Grade, split = ~id,
          type = "scatter", mode = "lines",
          color = I("grey70"), line = list(width = 1),
          hoverinfo = "text", text = ~id) |>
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