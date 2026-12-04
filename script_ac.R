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

# Chemin relatif pour le wdir
dir <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(dir)

# API KEY ######################################################################
# 1. Mettre une clé API (stadiamap) dans .env.temp
# 2. Renommer le fichier .env.temp pour .env
# Sinon : "Erreur : API KEY non trouvée!"
# Ceci est pour ne pas exposer la clé API sur Github
readRenviron(".env")

API_KEY <- Sys.getenv("API_KEY")
if (API_KEY == FALSE || API_KEY == "") {
  stop("Erreur : API KEY non trouvée! Lire README.md")
} else if (API_KEY == "put_key_here") {
  stop("Mettre une clé API (stadiamap) dans .env.temp, lire README.md")
}
# Activation API KEY
# register_stadiamaps("test")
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
  filter(countryCode == "CA",
         decimalLongitude >= min(don_stations$LONGITUDE) & decimalLongitude <= max(don_stations$LONGITUDE),
         decimalLatitude >= min(don_stations$LATITUDE) & decimalLatitude <= max(don_stations$LATITUDE)) |>
  drop_na(decimalLongitude, decimalLatitude)

# Map ##########################################################################
# bounding box
polygone <- c(left =min(don_stations$LONGITUDE)-1,
              bottom = min(don_stations$LATITUDE)-1,
              right = max(don_stations$LONGITUDE)+1,
              top = max(don_stations$LATITUDE)+1)

# get backgroud map from stadiamap
fond <- get_stadiamap(bbox=polygone, zoom=6,
                      maptype="stamen_toner_lite")
ggmap(fond)

carte_all_data_station <-ggmap(fond) +
  geom_point(data = don_stations,
             alpha=0.5,
             aes(LONGITUDE,LATITUDE,
                 color = "Station d'évaluation du IQBP")) +
  labs(
    x = "Longitude",
    y = "Latitude",
  ) +
  scale_color_manual(
    name = "Légende",
    values = c(
      "Station d'évaluation du IQBP" = "cadetblue1"))
carte_all_data_station
ggsave('./output/carte_ensemble_station_eau.pdf',
       carte_all_data_station,width=6,height=3)

carte_all_data_grenouillette <-ggmap(fond) +
  geom_point(data = don_grenouillette,
             alpha=0.5,
             aes(decimalLongitude,decimalLatitude,
                 color = "Grenouillette"))+
  labs(
    x = "Longitude",
    y = "Latitude",
  ) +
  scale_color_manual(
    name = "Légende",
    values = c(
      "Station d'évaluation du IQBP" = "cadetblue1",
      "Grenouillette" = "darkolivegreen3"))
carte_all_data_grenouillette

ggsave('./output/carte_ensemble_grenouillette.pdf',
       carte_all_data_grenouillette,width=6,height=3)



# prepare new df for result ####################################################
stations <- don_stations |> 
  mutate(plant_observed = FALSE, plant_lat =NA ,plant_lon= NA,plant_dist= 0)

# params pour associer la station d'eau a une signalisation de grenouillette 
buffer = 2 # buffer années 
max_distance = 2000 # dist max entre station et signalement grenouillette (m)

# 2 for loop: 
# loop 1 : itération toute station.
# loop 2 : check si plante est sufisament proche avec distm() et param max dist 
# if == true : keep lat lon de la plante et break loop 2 continue loop 1
for (i in 1:nrow(stations)) {
  # filter année et retire valeur trop loin
  temp_grenouillette = filter(
    don_grenouillette,
    don_grenouillette$year >= as.numeric(substr(stations$DATE_DEBUT[i], 0,4))-buffer &
    don_grenouillette$year <= as.numeric(substr(stations$DATE_FIN[i], 0,4))+buffer &
    don_grenouillette$decimalLatitude >= stations$LATITUDE[i]-1 & # grosse optimisation pour retirer la plupart des
    don_grenouillette$decimalLatitude <= stations$LATITUDE[i]+1 & # points beaucoup trop loin, diminue le nombre itérations
    don_grenouillette$decimalLongitude >= stations$LONGITUDE[i]-1 & # 6 min => 10-15 sec
    don_grenouillette$decimalLongitude <= stations$LONGITUDE[i]+1)
  
  # Si y'a des données malgré le filter, check les positions de chaque signalement
  if (nrow(temp_grenouillette)>0) {
    # check chaque plante if location moins que max_distance
    for (j in 1:nrow(temp_grenouillette)) {
      dist = distm(
        c(temp_grenouillette$decimalLongitude[j], temp_grenouillette$decimalLatitude[j]), # x,y 1
        c(stations$LONGITUDE[i], stations$LATITUDE[i]), # x,y 2
        fun = distHaversine) 
      if (dist <= max_distance) {
        # Plante a proxi de la station donc : keep data et break loop 2
        stations$plant_observed[i] = TRUE
        stations$plant_lat[i] =  temp_grenouillette$decimalLatitude[j]
        stations$plant_lon[i] = temp_grenouillette$decimalLongitude[j]
        stations$plant_dist[i] = dist
        break
      }
    }
  }
}

# Visualisation ################################################################
# get backgroud map from stadiamap
carte1 <-ggmap(fond) +
  geom_point(data = stations,
             alpha=0.5,
      aes(LONGITUDE,LATITUDE,
          color = "Station d'évaluation du IQBP"))+
  geom_point(data = stations,
             alpha=0.5,
             aes(plant_lon,plant_lat,
                 color = "Grenouillette")) +
  labs(
    x = "Longitude",
    y = "Latitude",
  ) +
  scale_color_manual(
    name = "Légende",
    values = c(
      "Station d'évaluation du IQBP" = "cadetblue1",
      "Grenouillette" = "darkolivegreen3"))
carte1
ggsave('./output/qualite_eau_2km_2ans_buffer.pdf',
       carte1,width=6,height=3)

checkup_plant_station_proxi <- stations |> drop_na(plant_lat, plant_lon)
polygone <- c(left =min(checkup_plant_station_proxi$LONGITUDE)-1,
              bottom = min(checkup_plant_station_proxi$LATITUDE)-1,
              right = max(checkup_plant_station_proxi$LONGITUDE)+1,
              top = max(checkup_plant_station_proxi$LATITUDE)+1)

fond <- get_stadiamap(bbox=polygone, zoom=6,
                      maptype="stamen_toner_lite")

carte2 <-ggmap(fond) +
  geom_point(data = checkup_plant_station_proxi,
             alpha=0.5,
             size = 3,
             aes(LONGITUDE,LATITUDE,
                 color = "Station d'évaluation du IQBP"))+
  geom_point(data = checkup_plant_station_proxi,
             alpha=0.5,
             size = 1,
             aes(plant_lon,plant_lat,
                 color = "Grenouillette"))+
  labs(
    x = "Longitude",
    y = "Latitude",
  ) +
  scale_color_manual(
    name = "Légende",
    values = c(
      "Station d'évaluation du IQBP" = "cadetblue1",
      "Grenouillette" = "darkolivegreen3"))
carte2

ggsave('./output/visualisation_distance_plant_station.pdf',
       carte2,width=6,height=3)

print(sum(stations$plant_observed))
print(sum(!stations$plant_observed))

graph1 <- ggplot(data = stations) +
  geom_boxplot(mapping = aes(x = plant_observed, y = IQBP_MOY))+
  theme_bw() + 
  labs(x = "Signalement de grenouillette dans un rayon de moins de 2 km",
       y = "Moyenne IQBP par évaluation") +
  scale_x_discrete(labels = c("TRUE" = "Présence de grenouillette", "FALSE" = "Absence de grenouillette"))
graph1

test_anova <- aov(IQBP_MOY ~ plant_observed, data = stations)
summary(test_anova) # p-value = 1.17e-08  

ggsave('./output/graph_IQBP.pdf',
       graph1,width=6,height=5)

citation()
citation("ggmap")
citation("tidyverse")
citation("dplyr")
citation("geosphere")



