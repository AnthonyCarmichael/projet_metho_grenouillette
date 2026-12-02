############################################################################
# Auteur : Anthony Carmichael                                               
# UQTR Méthodologie ECL1017-00                                              
# Projet: Liens entre la présence de grenouillette et mauvaise qualité d'eau                      
# Github: https://github.com/AnthonyCarmichael/projet_metho_grenouillette 
############################################################################

library(ggmap)
library(tidyverse)
library(dplyr)
library(geosphere)

# Set current dir relative to script as working dir
dir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(dir)

# API KEY ######################################################################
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

# load data ####################################################################
don_grenouillette <- read.csv("./data/Hydrocharide_grenouillette_fixed.csv",
                              sep = ";")
don_stations <- read.csv("./data/stations_p.csv",
                         sep = ";")

# filter data ##################################################################
don_stations <- don_stations |>
  filter(IQBP_QUALI_STAT == "Bonne")

don_grenouillette <- don_grenouillette |>
  filter(countryCode == "CA") |>
  drop_na(decimalLongitude, decimalLatitude)

# Map ##########################################################################
# bounding box
polygone <- c(left =min(don_stations$LONGITUDE),
              bottom = min(don_stations$LATITUDE),
              right = max(don_stations$LONGITUDE),
              top = max(don_stations$LATITUDE))

# get backgroud map from stadiamap
fond <- get_stadiamap(bbox=polygone, zoom=6,
                      maptype="stamen_toner_lite")
ggmap(fond)

# prepare new df for result ###################################################
stations <- don_stations |> 
  mutate(plant_observed = FALSE, plant_lat =NA ,plant_lon= NA)

# params to associate plant to water analyse data 
buffer = 2 # buffer years 
max_distance = 2000 # max distance from station to plant (m)

# Two for loop: 
# loop 1 : iterate all stations. For each station... =>,
# loop 2 : check if plant is close by calculation of distance with distm()
# if found one close plant : remember lat lon of plant and break loop 2
for (i in 1:nrow(stations)) {
  # filter by years close to water check up
  temp_grenouillette = filter(
    don_grenouillette,
    don_grenouillette$year >= as.numeric(substr(stations$DATE_DEBUT[i], 0,4))-buffer &
      don_grenouillette$year <= as.numeric(substr(stations$DATE_FIN[i], 0,4))+buffer)
  
  # if after the filter temp_df not empty start loop no2 
  if (nrow(temp_grenouillette)>0) {
    # check for each plant if location less than max_distance
    for (j in 1:nrow(temp_grenouillette)) {
      if (distm(
        c(temp_grenouillette$decimalLongitude[j], temp_grenouillette$decimalLatitude[j]),
        c(stations$LONGITUDE[i], stations$LATITUDE[i]), fun = distHaversine
      ) <= max_distance) {
        # found plant location <= max_distance : keep data and break loop no2
        stations$plant_observed[i] = TRUE
        stations$plant_lat[i] =  temp_grenouillette$decimalLatitude[j]
        stations$plant_lon[i] = temp_grenouillette$decimalLongitude[j]
        break
      }
    }
  }
}

# Visualisation ################################################################
carte_quality <-ggmap(fond) +
  geom_point(data = stations,
             alpha=0.5,
             aes(LONGITUDE,LATITUDE),
             color = "cadetblue1")+
  geom_point(data = stations,
             alpha=0.5,
             aes(plant_lon,plant_lat),
             color = "darkolivegreen3")
carte_quality
ggsave('./output/qualite_eau_2km_2ans_buffer.pdf',
       carte_quality,width=6,height=3)

checkup_plant_station_proxi <- stations |> drop_na(plant_lat, plant_lon)
carte_quality <-ggmap(fond) +
  geom_point(data = checkup_plant_station_proxi,
             alpha=0.5,
             aes(LONGITUDE,LATITUDE),
             color = "cadetblue1")+
  geom_point(data = stations,
             alpha=0.5,
             aes(plant_lon,plant_lat),
             color = "darkolivegreen3")

carte_quality
ggsave('./output/visualisation_distance_plant_station.pdf',
       carte_quality,width=6,height=3)

print(sum(stations$plant_observed))
print(sum(!stations$plant_observed))

graph <- ggplot(data = stations) +
  geom_boxplot(mapping = aes(x = plant_observed, y = IQBP_MOY))+
  theme_bw()
graph

test_anova <- aov(IQBP_MOY ~ plant_observed, data = stations)
summary(test_anova) # p-value = 1.17e-08  

ggsave('./output/graph_IQBP.pdf',
       graph,width=6,height=5)


citation("ggmap")
citation("tidyverse")
citation("dplyr")






################################################################################
# Vestige veille méthode à retirer                                             #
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

# # https://www.dataquest.io/blog/for-loop-in-r/
# buffer = 5 # buffer in years after/before water check, obs plant
# decimal = 1 # precision lat and lon for linking obs plant with water check
# buf_lat <- 0.0045
# buf_lon <- 0.0065
# for (row in 1:nrow(stations)) {
#   temp = filter(
#     don_grenouillette,
#     round(don_grenouillette$decimalLatitude,decimal) == round(stations$LATITUDE[row],decimal) &
#     round(don_grenouillette$decimalLongitude,decimal) == round(stations$LONGITUDE[row],decimal) &
#     don_grenouillette$year >= as.numeric(substr(stations$DATE_DEBUT[row], 0,4))-buffer &
#     don_grenouillette$year <= as.numeric(substr(stations$DATE_FIN[row], 0,4))+buffer
#   )
#   stations$plant_observed[row] = nrow(temp)!=0
# }

# 


