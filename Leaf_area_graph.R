#### Leaf area graph ####
getwd()
setwd("/Users/melia/Downloads")

leaf_area <- read.csv("~/Downloads/Leaf area.csv")

print(leaf_area)

leaf_area$Date <- as.Date(leaf_area$Date, format = "%d.%m.%Y")

library(ggplot2)
library(dplyr)

#### mean values ####
par_plante <- leaf_area %>%
  group_by(Plant, Group, Date) %>%
  summarise(mean_plante = mean(Leaf.area, na.rm = TRUE), .groups = "drop")

leaf_area_math <- par_plante %>% 
  group_by(Group, Date) %>% #grouping by species this is saying individual mean for each species
  summarise( #summaries making new columns for this new dataframe
    mean_value = mean(mean_plante, na.rm = TRUE), 
    se = sd(mean_plante, na.rm = TRUE) / sqrt(n()), .groups = "drop")

#### plot graph ####
graph_leaf_area <- ggplot(leaf_area_math, aes(y= mean_value, x=Date, colour=Group, group=Group))+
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
  scale_color_manual(values = c("Non fertilizer"= "darkgreen", "Fertilizer"= "chocolate"))+
  labs(x = "Time", y = "Leaf area (cm^2)")

print(graph_leaf_area)

