# 1. Charger les bibliothèques
library(readxl)
library(ggplot2)
library(dplyr)


# 2. Importer les données
data <- read_excel(file.choose())
View(data)


# 3. Visualiser les données brutes pour chaque plante
graph0 <- ggplot(data, aes(x = Dates,
                           y = `green leaves`,
                           colour = Type)) +
  geom_point() +
  geom_line() +
  labs(x = "Date",
       y = "Number of green leaves",
       colour = "Plant") +
  theme_light()

print(graph0)


# 4. Créer une colonne Control / Treatment
data$Group <- ifelse(substr(data$Type, 1, 1) == "C",
                     "Control", "Treatment")

View(data)


# 5. Calculer les moyennes et les erreurs standards
data_mean_green <- data %>%
  group_by(Dates, Group) %>%
  summarise(
    mean_value = mean(`green leaves`, na.rm = TRUE),
    se = sd(`green leaves`, na.rm = TRUE) /
      sqrt(sum(!is.na(`green leaves`))),
    .groups = "drop"
  )

View(data_mean_green)


# 6. Tracer les courbes avec les barres d'erreur
graph1 <- ggplot(data_mean_green, aes(x = Dates,
                                      y = mean_value,
                                      colour = Group)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(ymin = mean_value - se,
        ymax = mean_value + se)
  ) +
  labs(x = "Date",
       y = "Mean number of green leaves",
       colour = "Group") +
  theme_light()

print(graph1)


# 7. Normaliser les données pour chaque plante
data_normalized <- data %>%
  group_by(Type) %>%
  arrange(Dates) %>%
  mutate(
    green_relative = `green leaves` /
      first(`green leaves`) * 100
  ) %>%
  ungroup()

View(data_normalized)


# 8. Calculer les moyennes et les erreurs standards
# des valeurs normalisées
data_normalized_mean <- data_normalized %>%
  group_by(Dates, Group) %>%
  summarise(
    mean_value = mean(green_relative, na.rm = TRUE),
    se = sd(green_relative, na.rm = TRUE) /
      sqrt(sum(!is.na(green_relative))),
    .groups = "drop"
  )

View(data_normalized_mean)


# 9. Tracer le graphique normalisé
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
       y = "Relative number of green leaves (%)",
       colour = "Group",
       caption = "Mean ± SE") +
  theme_minimal()

print(graph2)

# 10. Test statistique : Test de Student 

# Sélectionner les données normalisées du dernier jour
data_final <- data_normalized %>%
  filter(Dates == max(Dates, na.rm = TRUE))

View(data_final)

# Comparer les groupes Control et Treatment
resultat <- t.test(green_relative ~ Group,   # variable_dependante ~ variable_explicative
                   data = data_final)

# Afficher les résultats du test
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



