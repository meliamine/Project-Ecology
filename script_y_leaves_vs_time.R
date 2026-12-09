# 1. Charger les bibliothèques
library(readxl)
library(ggplot2)
library(dplyr)


# 2. Importer les données
data <- read_excel(file.choose())
View(data)


# 3. Visualiser les données brutes pour chaque plante
graph0 <- ggplot(data, aes(x = Dates,
                           y = `yellow leaves`,
                           colour = Type)) +
  geom_point() +
  geom_line() +
  labs(x = "Date",
       y = "Number of yellow leaves",
       colour = "Plant") +
  theme_light()

print(graph0)


# 4. Créer une colonne Control / Treatment
data$Group <- ifelse(substr(data$Type, 1, 1) == "C",
                     "Control", "Treatment")

View(data)


# 5. Calculer les moyennes et les erreurs standards
data_mean_yellow <- data %>%
  group_by(Dates, Group) %>%
  summarise(
    mean_value = mean(`yellow leaves`, na.rm = TRUE),
    se = sd(`yellow leaves`, na.rm = TRUE) /
      sqrt(sum(!is.na(`yellow leaves`))),
    .groups = "drop"
  )

View(data_mean_yellow)


# 6. Tracer les courbes avec les barres d'erreur
graph1 <- ggplot(data_mean_yellow, aes(x = Dates,
                                       y = mean_value,
                                       colour = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_value - se,
        ymax = mean_value + se)
  ) +
  scale_color_manual(values = c("Control" = "orange3",
                                "Treatment" = "olivedrab4")) +
  labs(x = "Date",
       y = "Mean number of yellow leaves",
       colour = "Group",
       caption = "Mean ± SE") +
  theme_classic()

print(graph1)


# 7. Calculer la variation par rapport à la valeur initiale
data_variation <- data %>%
  group_by(Type) %>%
  arrange(Dates) %>%
  mutate(
    yellow_variation = `yellow leaves` -
      first(`yellow leaves`)
  ) %>%
  ungroup()

View(data_variation)


# 8. Calculer les moyennes et les erreurs standards
# des variations
data_variation_mean <- data_variation %>%
  group_by(Dates, Group) %>%
  summarise(
    mean_value = mean(yellow_variation, na.rm = TRUE),
    se = sd(yellow_variation, na.rm = TRUE) /
      sqrt(sum(!is.na(yellow_variation))),
    .groups = "drop"
  )

View(data_variation_mean)


# 9. Tracer le graphique des variations
graph2 <- ggplot(data_variation_mean, aes(x = Dates,
                                          y = mean_value,
                                          colour = Group)) +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             colour = "grey50") +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_value - se,
        ymax = mean_value + se),
    width = 0.03 * diff(
      range(as.numeric(data_variation_mean$Dates),
            na.rm = TRUE)
    )
  ) +
  scale_color_manual(values = c("Control" = "orange3",
                                "Treatment" = "olivedrab4")) +
  labs(x = "Date",
       y = "Change in number of yellow leaves",
       colour = "Group",
       caption = "Mean ± SE") +
  theme_classic()

print(graph2)


# 10. Test statistique :  Test de Student

# Sélectionner les données du dernier jour
data_final <- data_variation %>%
  filter(Dates == max(Dates, na.rm = TRUE))

View(data_final)

# Comparer les deux groupes
resultat <- t.test(yellow_variation ~ Group,
                   data = data_final)

print(resultat)

# Extraire la p-value
p_value <- resultat$p.value
print(p_value)

# Interpréter le résultat
if (p_value < 0.05) {
  print("Différence statistiquement significative")
} else {
  print("Différence statistiquement non significative")
}