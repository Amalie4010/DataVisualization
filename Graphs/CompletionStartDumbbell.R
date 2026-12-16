# Completion rate: students who started vs. completed (Stx, Hhx, Htx, Hf)

# If dashboard already has these libraries, just delete
library(tidyverse)
library(readxl)

# Saved data in legacy directory
completion_data <- read_excel("Datasets/CompletionCombined.xlsx", sheet = "Combined") |>
  mutate(
    rate      = completed / started,
    programme = factor(programme, levels = c("Stx (3 years)", "Hhx (3 years)",
                                             "Htx (3 years)", "Hf (2 years)"))
  )

completion_long <- completion_data |>
  pivot_longer(c(started, completed), names_to = "stage", values_to = "students") |>
  mutate(stage = factor(stage, levels = c("started", "completed"),
                        labels = c("Started", "Completed")))

completion_plot <- ggplot() +
  geom_segment(data = completion_data,
               aes(x = completed, xend = started, y = started_in, yend = started_in),
               colour = "grey70", linewidth = 1.2) +
  geom_point(data = completion_long,
             aes(x = students, y = started_in, colour = stage), size = 3.5) +
  geom_text(data = completion_data,
            aes(x = started, y = started_in, label = scales::percent(rate, accuracy = 1)),
            hjust = -0.35, size = 3.3) +
  facet_wrap(~ programme, scales = "free", ncol = 2) +
  scale_y_discrete(limits = rev) +
  scale_x_continuous(labels = scales::comma,
                     expand = expansion(mult = c(0.05, 0.2))) +
  scale_colour_manual(values = c("Started" = "#FB8861", "Completed" = "#51127C")) +
  labs(
    title = "Students who started vs. students who completed",
    subtitle = "Percentage = share of the students who started that finished in the expected year",
    x = "Number of students", y = "School year they started", colour = NULL,
    caption = "Completions are counted in the school year the students would normally finish.\nLate finishers and transfers cause small mismatches. Blank cells counted as 0."
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

completion_plot