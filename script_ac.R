############################################################################
# Auteur : Anthony Carmichael                                               
# UQTR Méthodologie ECL1017-00                                              
# Projet: Liens entre la présence de grenouillette et mauvaise qualité d'eau                      
# Github: https://github.com/AnthonyCarmichael/projet_metho_grenouillette 
############################################################################

library(ggmap)
library(tidyverse)
library(dplyr)

# Set current dir relative to script as working dir
dir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(dir)

# Step to put API KEY :
# 1. You need to put your API_KEY in .env.temp
# 2. You need to rename file .env.temp to .env
# Else script won't work : "Error : API KEY not found" 
readRenviron(".env")

API_KEY <- Sys.getenv("API_KEY")
if (API_KEY == FALSE || API_KEY == "") {
  stop("API KEY not found, check README.md")
} else if (API_KEY == "put_key_here") {
  stop("You need to put your API KEY in .env file, read README.md")
}
# Activation API KEY
#register_stadiamaps("test")
register_stadiamaps(API_KEY)
has_stadiamaps_key()
stadiamaps_key()

# load data
don_grenouillette <- read.csv("./data/Hydrocharide_grenouillette_fixed.csv",
                              sep = ";")
don_stations <- read.csv("./data/stations_p.csv",
                         sep = ";")

# Visualisation data
################################################################################
# station map                                                                  #
################################################################################
# bounding box
polygone <- c(left =min(don_stations$LONGITUDE),
              bottom = min(don_stations$LATITUDE),
              right = max(don_stations$LONGITUDE),
              top = max(don_stations$LATITUDE))

# get backgroud map from stadiamap
fond <- get_stadiamap(bbox=polygone, zoom=6,
                      maptype="stamen_toner_lite")
ggmap(fond)

sum_quality_mean_station <- don_stations |>
  filter(ANNEE >= 2000 & ANNEE <= 2025) |>
  #filter(ANNEE <= 2010) |>
  summarise(.by = c(NO_BQMA, LONGITUDE, LATITUDE),
            nb = n(),
            quality_mean = mean(IQBP_MOY,na.rm = TRUE))

carte_quality <-ggmap(fond) +
  geom_point(data = sum_quality_mean_station,
             alpha=0.5,
             aes(LONGITUDE,LATITUDE,
                 color = quality_mean)) +
  theme_classic()+
  labs(color = "Qualité de l'eau")
carte_quality

ggsave('./output/qualite_eau.pdf',
       carte_quality,width=6,height=3)


################################################################################
# observations Hydrocharis morsus-ranae L.                                     #
################################################################################

#sum_grenouillette_filter <- don_grenouillette |>
  #filter(year >= 2000 & year <= 2025)
  #filter(year <= 2020)
  
carte_grenouillette <-ggmap(fond) +
  geom_point(data = sum_grenouillette_filter,
             aes(decimalLongitude,decimalLatitude),
             color = "aquamarine3", size=3,alpha=0.5)+
  theme_classic()

carte_grenouillette
ggsave('./output/repartition_grenouillette.pdf',
       carte_grenouillette,width=6,height=3)

################################################################################
# Présense de grenouillette proximité des stations                             #
################################################################################
#don_grenouillette$localisation_id_lat_lon <- paste(round(don_grenouillette$decimalLatitude,3),round(don_grenouillette$decimalLongitude,3))
#don_stations$localisation_id_lat_lon <- paste(round(don_stations$LATITUDE,3),round(don_stations$LONGITUDE,3))

#don_plant_detected <- don_grenouillette |>
#  filter(occurrenceStatus == "DETECTED")

#water_quality_with_plant_merge <- merge(don_stations,don_grenouillette, by ="localisation_id_lat_lon")
#water_quality_with_plant_inner <- inner_join(don_stations,don_grenouillette, by ="localisation_id_lat_lon")
#water_quality_with_plant_left <- left_join(don_stations,don_grenouillette, by ="localisation_id_lat_lon")

# Vérification si plante détecté pour chaque mesure de qualité d'eau
# Ajout d'une nouvelle col pour présence de la plante
stations <- don_stations |> 
  mutate(plant_observed = FALSE) |>
  filter(IQBP_QUALI_STAT == "Bonne")


# https://www.dataquest.io/blog/for-loop-in-r/
buffer = 5 # buffer in years after/before water check, obs plant
decimal = 1 # precision lat and lon for linking obs plant with water check
for (row in 1:nrow(stations)) {
  temp = filter(
    don_grenouillette,
    round(don_grenouillette$decimalLatitude,decimal) == round(stations$LATITUDE[row],decimal) &
    round(don_grenouillette$decimalLongitude,decimal) == round(stations$LONGITUDE[row],decimal) &
    don_grenouillette$year >= as.numeric(substr(stations$DATE_DEBUT[row], 0,4))-buffer &
    don_grenouillette$year <= as.numeric(substr(stations$DATE_FIN[row], 0,4))+buffer
  )
  stations$plant_observed[row] = nrow(temp)!=0
}


print(sum(stations$plant_observed))
print(sum(!stations$plant_observed))


graph <- ggplot(data = stations) +
  geom_boxplot(mapping = aes(x = plant_observed, y = IQBP_MOY))+
  theme_bw()
graph

test_anova <- aov(IQBP_MOY ~ plant_observed, data = stations)
summary(test_anova) # p-value = 1.42e-05  

ggsave('./output/graph_IQBP.pdf',
       graph,width=6,height=5)


citation("ggmap")
citation("tidyverse")
citation("dplyr")


