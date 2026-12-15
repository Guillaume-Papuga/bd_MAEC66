#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 13_Analyses_multivariees_ACP
# Analyses multivariées
# Author : Mica Sanson
# Last update : 14 décembre 2026
#######################################################

source("01_package_mica.R")

### 
#ACP Orthoptères
###

## Préparation des données
str(d.orth)

d.orth.na <- na.omit(d.orth) #supprime toutes les lignes qui contiennent au moins une valeur na
names(d.orth.na) # affiche les noms des colonnes

#Préparation tableau environnement
orth.env <- d.orth.na[,c(1,3,13,21,22)] #crée le tableau des variables environnementales

# Numérisation des variables environnementales
orth.env2 <- orth.env %>%
  mutate(
    Vent_num = case_when(
      Vent == "Nul" ~ 1,
      Vent == "Faible" ~ 2,
      Vent == "Moyen" ~ 3,
      Vent == "Fort" ~ 4
    ),
    Nebulosite_num = case_when(
      Nebulosite == "0%" ~ 0,
      Nebulosite == "0-25%" ~ 1,
      Nebulosite == "25-50%" ~ 2,
      Nebulosite == "50-75%" ~ 3,
      Nebulosite == "75-100%" ~ 4
    )
  )

str(orth.env2)

View(orth.env2)

#Préparation tableau espèces
orth.sp <- d.orth.na[,-c(2,4,5,6,7,8,9,10,11,12,13,14,16,17,18,19,20,21,22,23)] #crée le tableau des espèces


rownames(d.orth.na)= d.orth.na$ID #récupère les valeurs de la colonne ID pour la mettre en nom de lignes
rownames(orth.env)= orth.env$ID
rownames(orth.sp)= orth.sp$ID
orth.sp2 <- pivot_wider(orth.sp,  #transformation tableau long en tableau large                   
                               names_from = Nom_scientifique, #chaque nom scientifique devient une colonne
                               values_from = Nombre, #effectifs de chaque espèce dans les colonnes
                               values_fill = 0)
View(orth.sp2)

# ACP orthoptères
acp_orth <- dudi.pca(orth.env2, scannf = F, nf = 3)

# Éboulis des valeurs propres
acp_orth_scr <- fviz_screeplot(acp_orth, 
                               title = "Éboulis des valeurs propres de l'ACP", 
                               ylab = "% Inertie expliquée")

acp_orth_scr

# Il faut prendre les dimensions 1 (50%) et 2 (24%) et 3 (24%)

# Cercles de corrélation pour les 3 plans
acp_orthos_corcircle_1_2 <- fviz_pca_var(acp_orthos, axes = c(1, 2),
                                         title = "Variables - ACP sur variables environnementales (axes 1-2)",
                                         repel = TRUE)

acp_orthos_corcircle_1_3 <- fviz_pca_var(acp_orthos, axes = c(1, 3),
                                         title = "Variables - ACP sur variables environnementales (axes 1-3)",
                                         repel = TRUE)

acp_orthos_corcircle_2_3 <- fviz_pca_var(acp_orthos, axes = c(2, 3),
                                         title = "Variables - ACP sur variables environnementales (axes 2-3)",
                                         repel = TRUE)

acp_orthos_corcircle_1_2 # Oppose complètement élévation et température sur la dimension 1
# Oppose précipitation et SimpsonHabitat sur la dimlension 2

acp_orthos_corcircle_1_3 # Oppose complètement élévation et température sur la dimension 3
# Associe précipitation et SimpsonHabitat sur la dimension 3
acp_orthos_corcircle_2_3 # Rien de particulier

# Conclusion : c'est surtout l'élévation et la température qui sont opposés

### Bourdons
## Données
str(bourdons.env2)

# ACP bourdons
acp_bourdons <- dudi.pca(bourdons.env2, scannf = FALSE, nf = 3)

# Éboulis
acp_bourdons_scr <- fviz_screeplot(acp_bourdons,
                                   title = "Éboulis des valeurs propres de l'ACP (bourdons)",
                                   ylab = "% Inertie expliquée")
acp_bourdons_scr

# Cercles de corrélation pour les 3 plans
acp_bourdons_corcircle_1_2 <- fviz_pca_var(acp_bourdons, axes = c(1, 2),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 1-2)",
                                           repel = TRUE)

acp_bourdons_corcircle_1_3 <- fviz_pca_var(acp_bourdons, axes = c(1, 3),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 1-3)",
                                           repel = TRUE)

acp_bourdons_corcircle_2_3 <- fviz_pca_var(acp_bourdons, axes = c(2, 3),
                                           title = "Variables - ACP sur variables environnementales, bourdons (axes 2-3)",
                                           repel = TRUE)

acp_bourdons_corcircle_1_2
acp_bourdons_corcircle_1_3
acp_bourdons_corcircle_2_3

# même conclusion

### Oiseaux
## Données
str(oiseaux.env2)

# ACP oiseaux
acp_oiseaux <- dudi.pca(oiseaux.env2, scannf = FALSE, nf = 3)

# Éboulis
acp_oiseaux_scr <- fviz_screeplot(acp_oiseaux,
                                  title = "Éboulis des valeurs propres de l'ACP (oiseaux)",
                                  ylab = "% Inertie expliquée")
acp_oiseaux_scr

# Cercles de corrélation pour les 3 plans
acp_oiseaux_corcircle_1_2 <- fviz_pca_var(acp_oiseaux, axes = c(1, 2),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 1-2)",
                                          repel = TRUE)

acp_oiseaux_corcircle_1_3 <- fviz_pca_var(acp_oiseaux, axes = c(1, 3),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 1-3)",
                                          repel = TRUE)

acp_oiseaux_corcircle_2_3 <- fviz_pca_var(acp_oiseaux, axes = c(2, 3),
                                          title = "Variables - ACP sur variables environnementales, oiseaux (axes 2-3)",
                                          repel = TRUE)

acp_oiseaux_corcircle_1_2
acp_oiseaux_corcircle_1_3
acp_oiseaux_corcircle_2_3

# Même conclusion

#' Conclusion générale : pour les 3 communautés les conclusion sont les mêmes, soit l'élévation et la
#' température sont anti-corrélé. Plus l'élévation augmente plus la température diminue. Il n'y a pas
#' de lien claire entre precipitation et l'indice de Simpson des habitats, ces dernier ne sont absolument
#' pas corrélé aux température et élévation. Il faudra donc choisir entre température et élévation pour
#' les analyses pour éviter la colinéarité des variables. L'altitude étant un proxy de la température, et
#' la température étant le réel facteur abiotique influençant les conditions de vie des individus
#' c'est la température qui doit être utilisé.

fig1 <- acp_bourdons_corcircle_1_2 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_1_2.png",
       plot     = fig,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

fig2 <- acp_bourdons_corcircle_1_3 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_1_3.png",
       plot     = fig2,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")

fig3 <- acp_bourdons_corcircle_2_3 +
  labs(title = NULL)

ggsave(filename = "ACP_bourdons_cercle_2_3.png",
       plot     = fig3,
       width    = 16,
       height   = 12,
       units    = "cm",
       dpi      = 300,
       bg       = "white")
