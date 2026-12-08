#### data ####
getwd()
setwd("/Users/melia/Downloads")

soil_temp <- read.csv("~/Downloads/Data ecology poster.csv")

print(soil_temp)

soil_temp$Week <- as.Date(soil_temp$Week, format = "%d.%m.%Y")

soil_temp_clean <- subset(soil_temp,
                          !is.na(Mean.CC.gr) & !is.na(Week) & !is.na(Soil.temp)) #permet de créer des lignes parce que sinon il arrive pas s'il y a des NA au milieu
library(ggplot2)

#### soil temperature graph ####
graph_soil_temp <- ggplot(soil_temp_clean, aes(y=Soil.temp, x=Week, colour=Plant))+
  geom_point()+
  geom_line()+
  theme_minimal() # fond blanc et pas gris
print(graph_soil_temp)

#### Chlorophyll content graph #### 
graph_chlorophyll_content <- ggplot(soil_temp_clean, aes(y= Mean.CC.gr, x=Week, colour=Group, group=Group))+
  geom_point()+
  geom_line(linewidth=1)+
  theme_minimal()+
  labs(x = "Time", y = "Chlorophyll content (μmol m^-2)")

print(graph_chlorophyll_content)

