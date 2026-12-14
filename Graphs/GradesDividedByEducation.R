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

gradesDividedByEducation <- read_excel("../Datasets/GradesDividedByEducation.xlsx", skip = 1)


names(gradesDividedByEducation)[1] <- "Education"
data_long <- gradesDividedByEducation %>% 
  pivot_longer(
    cols = -Education,
    names_to = "Year",
    values_to = "Grade"
  )

head(data_long)

# print(data_long)

# Making the graph
data_2026 <- data_long %>%
  filter(Year == "2026")

chart_2026 <- ggplot(data_2026, aes(x = education, y = grade))

chart_2026
