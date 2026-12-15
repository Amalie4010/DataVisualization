library(tidyverse)
library(readxl)

# Grades over time
grades_education <- read_excel("data/GradesDividedByEducation.xlsx", skip = 1) |>
  rename(Education = 1) |>
  pivot_longer(-Education, names_to = "Year", values_to = "Grade") |>
  mutate(Year = as.integer(Year))

grades_school <- read_excel("data/GradesDevidedBySchool.xlsx") |>
  pivot_longer(-c(School, Education), names_to = "Year", values_to = "Grade") |>
  mutate(Year = as.integer(Year),
         id = paste(School, Education, sep = " – "))

education_choices <- sort(c("Stx", "Htx", "Hhx", "Hf"))

# study course
#Den fjerne lige alle de grimme/overflødige ting
students_course <- read_excel("data/Studieretninger_EN.xlsx", skip = 1) |>
  pivot_longer(-c(Education, StudyCourse, Institution, Region),
               names_to = "Year", values_to = "Students") |>
  filter(!is.na(Students), Education %in% education_choices) |>
  mutate(Year = as.integer(Year)) |>
  group_by(Education, StudyCourse, Year) |>
  summarise(Students = sum(Students), .groups = "drop") |>
  mutate(Course = paste(Education, StudyCourse, sep = " – ")) |>
  arrange(Year, desc(factor(Education, levels = education_choices)), Students)