library(readxl)
library(ggplot2)
library(dplyr)

data <- read_excel(file.choose())

# 2. Data preparation and mean stem diameter calculation
data <- data %>%
  mutate(
    Dates = as.Date(Dates),
    Mean_diameter = (`Diamètre x` + `Diamètre y`) / 2,
    Group = ifelse(substr(Type, 1, 1) == "C",
                   "Control", "Treatment")
  )

# 3. Calculate the mean stem diameter for each plant
data <- data %>%
  mutate(
    Dates = as.Date(Dates),
    `Diamètre x` = as.numeric(`Diamètre x`),
    `Diamètre y` = as.numeric(`Diamètre y`),
    Mean_diameter = (`Diamètre x` + `Diamètre y`) / 2,
    Group = ifelse(substr(Type, 1, 1) == "C",
                   "Control", "Treatment")
  )
View(data)

# 4. Calculate group means and standard deviations

summary_data <- data %>%
  filter(!is.na(Mean_diameter)) %>%
  group_by(Dates, Group) %>%
  summarise(
    Mean = mean(Mean_diameter),
    SD = sd(Mean_diameter),
    .groups = "drop"
  )

View(summary_data)

# 5. Plot the evolution of stem diameter

ggplot(summary_data, aes(x = Dates, y = Mean,
                         color = Group, group = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = Mean - SD, ymax = Mean + SD),
    width = 1
  ) +
  scale_color_manual(values = c("Control" = "orange3",
                                "Treatment" = "olivedrab4")) +
  labs(
    title = "Evolution of mean stem diameter",
    x = "Date",
    y = "Mean stem diameter [cm]",
    color = "Group"
  ) +
  theme_minimal()

# 7. Normalize stem diameter for each plant

reference_date <- as.Date("2026-09-29")

data_normalized <- data %>%
  filter(Dates >= reference_date) %>%
  group_by(Type) %>%
  arrange(Dates) %>%
  mutate(
    diameter_relative = Mean_diameter /
      first(Mean_diameter) * 100
  ) %>%
  ungroup()

View(data_normalized)

# 8. Calculate means and standard errors of normalized stem diameters

data_normalized_mean <- data_normalized %>%
  group_by(Dates, Group) %>%
  summarise(
    mean_value = mean(diameter_relative, na.rm = TRUE),
    se = sd(diameter_relative, na.rm = TRUE) /
      sqrt(sum(!is.na(diameter_relative))),
    .groups = "drop"
  )

View(data_normalized_mean)

# 9. Plot normalized stem diameter

graph2 <- ggplot(data_normalized_mean, aes(x = Dates,
                                           y = mean_value,
                                           colour = Group)) +
  geom_hline(yintercept = 100,
             linetype = "dashed",
             colour = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_value - se,
        ymax = mean_value + se),
    width = 0.03 * diff(
      range(as.numeric(data_normalized_mean$Dates))
    )
  ) +
  scale_color_manual(values = c("Control" = "orange3",
                                "Treatment" = "olivedrab4")) +
  labs(x = "Date",
       y = "Relative stem diameter (%)",
       colour = "Group",
       caption = "Mean ± SE") +
  theme_minimal()

print(graph2)