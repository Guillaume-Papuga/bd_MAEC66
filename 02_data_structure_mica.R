#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 02_data_structure.R
# Import, sort and assemble plot, fauna and flora data
# Author : Mica Sanson
# Last update : 7 décembre 2026
#######################################################

source("01_package_mica.R")

#####
# 0. Définir les caractéristiques des jeux de données
#####
# La matrice `d.plot` doit contenir une ligne par placette (40 lignes) et colonnes :
# ref.plot : code de la placette, clé commune à tous les jeux de données (PM_M3 réserve PM, modalité M, réplicat 3)
# reserve : code de la réserve (PM, PY, N, M, EY)
# modality : "mesure" ou "temoin"
# replicate : numéro du réplicat (1-4)
# maec : mesure MAEC (OUV2 ou PRA3)
# x : coordonnée sur l'axe x (Lambert 93)
# y : coordonnée sur l'axe y (Lambert 93)
# altitude : altitude de la placette (m)
# slope : pente (degrés)
# aspect : exposition
# grazing : type de pâturage (ovin ou bovin)


# La matrice `d.bird` doit contenir une ligne par contact d'oiseau et colonnes :
# ref.plot : code de la placette
# sp.name : nom de l'espèce
# count : nombre d'individus
# in.plot : TRUE si le contact est dans le rayon de 50 m, FALSE sinon
# date : date du relevé

#d.orth`, `d.rhop`, `d.flo_quad` et `d.flo_trans`


#####
# 1. PLACETTES --> en fait voir le point 7



#####
# 2. AVIFAUNE

#####
# La matrice `d.avifaune` doit contenir une ligne par contact d'oiseau et les colonnes :
# ref.placette : code de la placette
# Nom.espece : nom de l'espèce
# Nombre : nombre d'individus
# Localisation : Placette si le contact est dans le rayon de 50 m, Hors-placette sinon
# date : date du relevé

# Charger les données
raw.avifaune <- read.csv(here::here("data", "raw", "FRNC_MAEC_2025_AVIFAUNE.csv"),
  sep = ";", header = TRUE, dec = "."
)

# Identifier les colonnes utiles
str(raw.avifaune)

# Mettre en forme et corriger le jeu de données
d.avifaune <- raw.avifaune %>%
  
  # Identifier les lignes décalées à cause des points-virgules
  mutate(
    decalage = Nebulosite %in% c(
      "5 km/h SW", "10 km/h SE", "5 km/h N",
      "10 km/h S", "15-20 km/h N", "10-15 km/h N"
    ),
    
    # Reconstituer les commentaires
    Remarques_corr = if_else(
      decalage,
      if_else(
        is.na(Remarques),
        str_trim(Vent),
        paste0(Remarques, ";", str_trim(Vent))
      ),
      Remarques
    ),
    
    # Remettre les variables dans les bonnes colonnes
    Vent_corr = if_else(decalage, Nebulosite, Vent),
    Nebulosite_corr = if_else(decalage, Temperature, Nebulosite),
    Temperature_corr = if_else(decalage, as.character(X), as.character(Temperature))
  ) %>%
  
  # Remplacer les anciennes colonnes par les colonnes corrigées
  mutate(
    Remarques = Remarques_corr,
    Vent = Vent_corr,
    Nebulosite = Nebulosite_corr,
    Temperature = as.numeric(Temperature_corr)
  ) %>%
  
  # Nettoyer les colonnes intermédiaires
  select(-X, -decalage, -ends_with("_corr")) %>%
  
  # Renommer les variables
  rename(
    altoiseau = Altitude
  ) %>%
  
  # Harmoniser l'écriture de la nébulosité
  mutate(
    Nebulosite = str_replace(Nebulosite, "0-25%", "0-25 %")
  ) %>%
  
  arrange(ref_placette)

View(d.avifaune)





#####
# 3. Orthoptères
#####
# Charger les données
raw.orth = read.csv(here::here("data", "raw", "FRNC_MAEC_2025_ORTHOPTERES.csv"), # charger les données
                     sep = ",", header = T, dec = ".")
view(raw.orth)

# Identifier les colonnes utiles
str(raw.orth)

# Mettre en forme et corriger le jeu de données
d.orth <- raw.orth %>%
  select(-X) %>%
  mutate(
    Vent = if_else(
      ref_placette == "PY_M4" &
        Nom_scientifique == "Stenobothrus nigromaculatus",
      "Moyen",
      Vent
    ),
    Nebulosite = if_else(
      ref_placette == "PY_M4" &
        Nom_scientifique == "Stenobothrus nigromaculatus",
      "0%",
      Nebulosite
    )
  ) %>%
  arrange(ref_placette)

View(d.orth)






#####
# 4. Rhopalocères
#####
# Charger les données
raw.rhop = read.csv(here::here("data", "raw", "FRNC_MAEC_2025_RHOPALOCERES.csv"), # charger les données
                     sep = ";", header = T, dec = ".")
view(raw.rhop)

# Identifier les colonnes utiles
str(raw.rhop)

#il y a un probleme d'emoticone à voir dans la colonne X1. c'est les temperatures je crois

# Mettre en forme le jeu de données
d.rhop <- raw.rhop %>%
  mutate(
    Temperature = str_replace_all(Temperature, "�", "°")
  ) %>%
  arrange(ref_placette)

View(d.rhop)


#####
# 5. Bota : quadrats
#####
# Charger les données
raw.bota_quad = read.csv(here::here("data", "raw", "bota_quadrat.csv"), # charger les données
                         sep = ";", header = T, dec = ".", fileEncoding = "Windows-1252")
view(raw.bota_quad)

# Identifier les colonnes utiles
str(raw.bota_quad)

# Mettre en forme le jeu de données
d.bota_quad <- raw.bota_quad

View(d.bota_quad)

 
#####
# 6. Flore : transects (points de contact)
#####
# Charger les données
raw.bota_tran = read.csv(here::here("data", "raw", "bota_transect.csv"), # charger les données
                         sep = ";", header = T, dec = ".", fileEncoding = "Windows-1252")
view(raw.bota_tran)
 
# Identifier les colonnes utiles
str(raw.bota_tran)

# Mettre en forme le jeu de données
d.bota_tran <- raw.bota_tran

View(d.bota_tran)





#####
# 7. Tableau parcelles + caractéristiques environnementales
#####
# Charger les données
raw.placettes = read.csv(here::here("data", "raw", "descriptions_placettes.csv"), # charger les données
                         sep = ";", header = T, dec = ".", fileEncoding = "Windows-1252")
view(raw.placettes)

# Identifier les colonnes utiles
str(raw.placettes)

# Mettre en forme le jeu de données
d.placettes <- raw.placettes %>%
  rename(
    modalite = temoin
  ) %>%
  
  mutate(
    x = as.numeric(gsub(",", ".", x)),
    y = as.numeric(gsub(",", ".", y))
  )

View(d.placettes)

####
# Tableau parcelles + habitats
####
# Charger les données
raw.placettes_habitat = read.csv(here::here("data", "raw", "correlation_gestion_habitat.csv"), # charger les données
                         sep = ";", header = T, dec = ".", fileEncoding = "Windows-1252")
view(raw.placettes_habitat)

# Identifier les colonnes utiles
str(raw.placettes_habitat)

# Mettre en forme le jeu de données
d.placettes_habitat <- raw.placettes_habitat %>%
  mutate(
    Habitat = case_when(#permet de remplacer chaque ancienne valeur par sa valeur corrigée
      str_detect(Habitat, "basiphiles") ~ 
        "Pelouses subalpines basiphiles mésophiles à xéroclines",
      
      str_detect(Habitat, "Festuca airoides") ~ 
        "Pelouses subalpines à Festuca airoides",
      
      str_detect(Habitat, "Gispet et landes") ~ 
        "Pelouses thermophiles à Gispet et landes associées à Genêt purgatif",
      
      str_detect(Habitat, "Nardaies subalpines") ~ 
        "Nardaies subalpines à Pâturin violacé",
      
      TRUE ~ str_trim(Habitat) #permet de garder les autres valeurs inchangées
    )
  )

View(d.placettes_habitat)









# Conversion des tableaux from raw to processed --> envoyés dans le dossier processed

write.csv(d.avifaune, here::here("data", "processed", "d.avifaune.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.orth, here::here("data", "processed", "d.orth.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.rhop, here::here("data", "processed", "d.rhop.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.bota_quad, here::here("data", "processed", "d.bota_quad.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.bota_tran, here::here("data", "processed", "d.bota_tran.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.placettes, here::here("data", "processed", "d.placettes.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")

write.csv(d.placettes_habitat, here::here("data", "processed", "d.placettes_habitat.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")



