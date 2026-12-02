pyramid_data <- gendersXeducation %>%
  pivot_longer(
    cols = -c(Education, Gender),
    names_to = "Year",
    values_to = "Students"
  ) %>%
  filter(!is.na(Students)) %>%
  group_by(Year, Education) %>%
  mutate(Percent = Students / sum(Students) * 100) %>%   # share within each education
  ungroup() %>%
  mutate(
    Education  = fct_rev(factor(Education, levels = unique(Education))),
    Gender     = factor(Gender, levels = c("Women", "Men")),
    Plot_value = ifelse(Gender == "Women", -Percent, Percent)
  )

pyramid_plot <- ggplot(pyramid_data, aes(x = Education, y = Plot_value, fill = Gender)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = paste0(round(Percent), "%")),
    hjust = ifelse(pyramid_data$Gender == "Women", 1.15, -0.15),
    size = 3.5
  ) +
  coord_flip() +
  facet_wrap(~Year) +
  scale_y_continuous(
    limits = c(-110, 110),
    breaks = seq(-100, 100, 50),
    labels = function(x) paste0(abs(x), "%"),
    expand = expansion(mult = 0.02)
  ) +
  scale_fill_manual(values = c(Women = "#FF7F0E", Men = "#1F77B4")) +
  labs(
    title = "Gender distribution by education",
    x = NULL,
    y = "Share of students",
    fill = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

print(pyramid_plot)
