library(tidyverse)
library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

# Region
school_regions <- read_excel("data/School_regions.xlsx") |>
  mutate(id = paste(School, Education, sep = " – "))

region_choices <- sort(unique(school_regions$Region))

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

study_courses <- sort(unique(students_course$StudyCourse))

# Gender
gender_education <- read_excel("data/Genders_and_Education.xlsx", skip = 1) |>
  rename(Education = 1, Gender = 2) |>
  fill(Education) |>
  filter(Education %in% education_choices, Gender %in% c("Kvinde", "Mand")) |>
  pivot_longer(-c(Education, Gender), names_to = "Year", values_to = "Students") |>
  filter(!is.na(Students)) |>
  mutate(Gender = recode(Gender, Kvinde = "Women", Mand = "Men")) |>
  group_by(Year, Education) |>
  mutate(Percent = Students / sum(Students) * 100) |>
  ungroup() |>
  mutate(
    Gender = factor(Gender, levels = c("Women", "Men")),
    Plot_value = ifelse(Gender == "Women", -Percent, Percent)
  )


# Animation
# Bubble size: students per school, education and year
population_school <- read_excel("data/PopulationDevidedBySchool.xlsx", skip = 1) |>
  rename(School = 1, Education = 2, GradeLevel = 3) |>
  fill(School, Education) |>
  pivot_longer(-c(School, Education, GradeLevel),
               names_to = "Year", values_to = "Students") |>
  mutate(Year = as.integer(Year),
         id = paste(School, Education, sep = " – "))|>
  group_by(School, Education, id, Year) |>
  summarise(Students = sum(Students, na.rm = TRUE), .groups = "drop") |>
  filter(Students > 0)

# Wellbeing (x-axis)
IEnjoyGoingToSchool <- read_excel("data/IEnjoyGoingToSchool.xlsx", skip = 1) |>
  rename(School = 1, Education = 2) |>
  pivot_longer(-c(School, Education), names_to = "Year", values_to = "Wellbeing",
               values_drop_na = TRUE) |>
  mutate(Year = as.integer(Year),
         id = paste(School, Education, sep = " – "))

# Absence (y-axis); "2021/2022" becomes 2021
absence_school <- read_excel("data/AbsenceDevidedBySchool.xlsx", skip = 1) |>
  rename(School = 1, Education = 2) |>
  pivot_longer(-c(School, Education), names_to = "SchoolYear", values_to = "Absence",
               values_drop_na = TRUE) |>
  mutate(Year = as.integer(str_sub(SchoolYear, 1, 4)),
         Absence = Absence * 100,
         id = paste(School, Education, sep = " – "))

bubble_data <- IEnjoyGoingToSchool |>
  inner_join(absence_school,    by = c("id", "Year")) |>
  inner_join(population_school, by = c("id", "Year"))

# Dropout
month_levels <- c("August", "September", "October", "November", "December","January", "February", "March", "April", "May", "June")

dropout_education <- read_excel("data/DropoutsDividedByEducation.xlsx", skip = 1) |>
  rename(Education = 1, Month = 2) |>
  fill(Education) |>                        # education is only written on the first row of each group
  filter(Month %in% month_levels) |>        # drops empty rows (and July, if it exists)
  pivot_longer(-c(Education, Month), names_to = "SchoolYear", values_to = "Dropouts") |>
  mutate(Dropouts = replace_na(Dropouts, 0)) |>   # empty cells mean no dropouts
  complete(Education, Month = month_levels, SchoolYear,
           fill = list(Dropouts = 0)) |>    # makes sure every cell exists, so there are no holes
  mutate(Month = factor(Month, levels = month_levels),
         Education = fct_reorder(Education, Dropouts, sum))   # most dropouts at the top

dropout_years <- sort(unique(dropout_education$SchoolYear))

population_education <- population_school |>
  group_by(Education, Year) |>
  summarise(Students = sum(Students), .groups = "drop")

dropout_yearly <- dropout_education |>
  group_by(Education, SchoolYear) |>
  summarise(Dropouts = sum(Dropouts), .groups = "drop") |>
  mutate(Education = as.character(Education),
         Year = as.integer(str_sub(SchoolYear, 1, 4))) |>   # "2023/2024" becomes 2023
  inner_join(population_education, by = c("Education", "Year")) |>
  mutate(Percent = Dropouts / Students * 100)


#Wellbeing
wellbeing_school <- read_excel("data/Elevtrivsel.xlsx", skip = 1) |>
  rename(School = 1, Education = 2, Year = 3, Region = 4,
         `Academic well-being`  = 5,
         `Social well-being`    = 6,
         `Learning environment` = 7,
         `Pressure and worries` = 8,
         `Bullying`             = 9) |>
  filter(!is.na(Year)) |>
  select(-Region) |>
  pivot_longer(-c(School, Education, Year), names_to = "Indicator", values_to = "Score") |>
  filter(!is.na(Score)) |>
  mutate(Year = as.integer(Year),
         Indicator = factor(Indicator, levels = rev(c(
           "Academic well-being", "Social well-being", "Learning environment",
           "Pressure and worries", "Bullying"))),
         id = paste(School, Education, sep = " – "))

wellbeing_years <- sort(unique(wellbeing_school$Year))

# Absence Grades
absence_grades_df <- read_excel(
  "data/Absence_and_Grades_Combined.xlsx",
  sheet = "Combined_Data"
)

# Completion
completion_df <- read_excel("data/CompletionCombined.xlsx", sheet = "Combined") |>
  mutate(
    rate      = completed / started,
    programme = factor(programme, levels = c("Stx (3 years)", "Hhx (3 years)",
                                             "Htx (3 years)", "Hf (2 years)")),
    edu_short = sub(" \\(.*\\)", "", as.character(programme))
  )

