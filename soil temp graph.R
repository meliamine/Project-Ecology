#### data ####
getwd()
setwd("/Users/melia/Downloads")

soil_temp <- read.csv("~/Downloads/Data ecology poster.csv")

print(soil_temp)

soil_temp$Week <- as.Date(soil_temp$Week, format = "%d.%m.%Y")

soil_temp_clean <- subset(soil_temp,
                          !is.na(Mean.CC.gr) & !is.na(Week) & !is.na(Soil.temp)) #permet de créer des lignes parce que sinon il arrive pas s'il y a des NA au milieu
library(ggplot2)
library(dplyr)

#### soil temperature graph ####
graph_soil_temp <- ggplot(soil_temp_clean, aes(y=Soil.temp, x=Week, colour=Plant))+
  geom_point()+
  geom_line()+
  theme_minimal() # fond blanc et pas gris
print(graph_soil_temp)

#### Chlorophyll content graph #### 
par_plante <- soil_temp %>%
  group_by(Plant, Group, Week) %>%
  summarise(mean_plante = mean(Chlorophyll.content, na.rm = TRUE), .groups = "drop")

soil_temp_clean_math <- par_plante %>% 
  group_by(Group, Week) %>% #grouping by species this is saying individual mean for each species
  summarise( #summaries making new columns for this new dataframe
    mean_value = mean(mean_plante, na.rm = TRUE), 
    se = sd(mean_plante, na.rm = TRUE) / sqrt(n()), .groups = "drop")

graph_chlorophyll_content <- ggplot(soil_temp_clean_math, aes(y= mean_value, x=Week, colour=Group, group=Group))+
  geom_errorbar(aes(ymin = mean_value - se, ymax = mean_value + se), width = 0.8, linewidth = 0.5) +
  geom_point(size = 4)+
  geom_line(linewidth=1)+
  theme_minimal()+
  theme(
    legend.position = c(0.98, 0.995),   # x=85% largeur, y=90% hauteur
    legend.justification = c("right", "top"),
    legend.background = element_rect(fill = alpha("white", 0.7), colour = NA),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )+
  scale_color_manual(values = c("Control"= "darkgreen", "Treatment"= "chocolate"))+
  labs(x = "Time", y = "Chlorophyll content (μmol m^-2)")

print(graph_chlorophyll_content)
#modif
