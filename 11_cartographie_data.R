#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 11_cartographie_data
# Mise en carto des données 
# Author : Mica Sanson
# Last update : 9 décembre 2026
#######################################################


source("01_package_mica.R")

####
#CARTOGRAPHIE DES DONNEES
####

#CARTO des points placettes par modalités et par réserves
xy.placettes <- d.placettes%>%
  select(ref_placette, modalite, reserve, x, y)
head(xy.placettes)


map.placettes <-mapview(xy.placettes, 
                        xcol="x", 
                        ycol="y", 
                        zcol = "reserve",
                        label="ref_placette",
                        crs="epsg:2154",
                        popup = TRUE,
                        map.types="Openstreetmap")
map.placettes


#CARTO habitats par placettes
xy.placettes_habitat <- d.placettes %>%
  left_join(
    d.placettes_habitat %>%
      select(ref_placette, Habitat),
    by = "ref_placette"
  )
xy.placettes_habitat

map.placettes <-mapview(xy.placettes_habitat, 
                        xcol="x", 
                        ycol="y", 
                        zcol = "Habitat",
                        label="ref_placette",
                        crs="epsg:2154",
                        popup = TRUE,
                        map.types="Openstreetmap")
map.placettes



#packageVersion("mapview")
mapviewOptions(
  basemaps = c("OpenStreetMap")
)

#Enregistrement de la CAAARTE ça marche pas...
mapshot(
  map.placettes,
  file = here::here("outputs mica", "carte_placettes.png")
)




