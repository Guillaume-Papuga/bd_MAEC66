#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 10_Analyses_exploratoires
# Premières analyses d'exploration des données
# Author : Mica Sanson
# Last update : 7 décembre 2026
#######################################################


source("01_package_mica.R")

####
#GRAPHIQUES SIMPLES FLORE
####

###
#Flore Quadrats
###

# Richesse spécifique par quadrat
richesse_quadrat_flore <- d.bota_quad %>%
  group_by(ref_placette) %>%
  summarise(
    richesse = n_distinct(espece, na.rm = TRUE)#compte le nombre d'espèces différentes dans la colonne espece et na.rm c'est ignore les valeurs manquantes
  )

richesse_quadrat_flore


# jointure richesse spécifique aux modalités "mesure"/"témoin" et aux réserves
richesse_quadrat_flore_modalités <- richesse_quadrat_flore %>%
  left_join(d.placettes %>%
      select(ref_placette, modalite, reserve),
    by = "ref_placette"
  )

richesse_quadrat_flore_modalités


# richesse spécifique moyenne par modalité
richesse_quadrat_moy_flore_modalités <- richesse_quadrat_flore_modalités %>%
  group_by(modalite) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )

richesse_quadrat_moy_flore_modalités

# graphique richesse spé moyenne quadrat par modalité
graphe_richesse_quadrat_moy_flore_modalités<- ggplot(richesse_quadrat_moy_flore_modalités, aes(x = modalite, y = moyenne)) +
  geom_col(fill = "green", width = 0.6) +
  geom_errorbar(
    aes(ymin = moyenne - ecart_type, #barres d'erreur ecart type + et -
        ymax = moyenne + ecart_type),
    width = 0.2
  ) +
  labs(
    x = "Modalité",
    y = "Richesse spécifique moyenne",
    title = "Flore quadrat : richesse spécifique moyenne par modalité"
  ) +
  theme_classic()

graphe_richesse_quadrat_moy_flore_modalités

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_quadrat_moy_flore_modalités.png"),
  plot = graphe_richesse_quadrat_moy_flore_modalités,
  width = 8,
  height = 6,
  dpi = 300
)


# richesse spécifique moyenne par modalité par réserve
richesse_quadrat_moy_flore_modalites_reserves <- richesse_quadrat_flore_modalités %>%
  group_by(modalite, reserve) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )

richesse_quadrat_moy_flore_modalités_reserves

# graphique richesse spécifique moyenne par modalité par réserve
graphe_richesse_quadrat_moy_flore_modalites_reserve <- ggplot(
  richesse_quadrat_moy_flore_modalites_reserves,
  aes(x = reserve, y = moyenne, fill = modalite)
) +
  geom_col(
  position = "dodge",
  width = 0.7
) +
  geom_errorbar(
    aes(
      ymin = moyenne - ecart_type,
      ymax = moyenne + ecart_type
    ),
    position = position_dodge(width = 0.7),
    width = 0.2
  ) +
  labs(
    x = "Réserve",
    y = "Richesse spécifique moyenne",
    fill = "Modalité",
    title = "Flore quadrats : Richesse spécifique moyenne par réserve et par modalité"
  ) +
  theme_classic()

graphe_richesse_quadrat_moy_flore_modalites_reserve

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_quadrat_moy_flore_modalites_reserve.png"),
  plot = graphe_richesse_quadrat_moy_flore_modalites_reserve,
  width = 8,
  height = 6,
  dpi = 300
)

#test graphique "Diagramme de dispersion avec barres d'erreur" proposé par Guillaume pour mieux voir la comparaison entre les deux modalités

richesse_comparaison_modalite_quadrat_flore <- richesse_quadrat_moy_flore_modalites_reserves %>%
  select(reserve, modalite, moyenne, ecart_type) %>%
  pivot_wider(
    names_from = modalite,#d'où viennent les noms des colonnes
    values_from = c(moyenne, ecart_type) #d'où viennent les valeurs qui remplissent les colonnes
  )

richesse_comparaison_modalite_quadrat_flore


graphe_comparaison_modalite_quadrat_flore <- ggplot(
  richesse_comparaison_modalite_quadrat_flore,
  aes(x = moyenne_temoin, y = moyenne_mesure)
) +
  geom_point(size = 3) +
  coord_fixed(
    ratio = 1,
    xlim = c(15, 40),
    ylim = c(15, 40),
    expand = FALSE)+
  geom_errorbar(
    aes(
      ymin = moyenne_mesure - ecart_type_mesure,
      ymax = moyenne_mesure + ecart_type_mesure
    ),
    width = 0
  ) +
  geom_errorbar(
    aes(
      xmin = moyenne_temoin - ecart_type_temoin,
      xmax = moyenne_temoin + ecart_type_temoin
    ),
    width = 0
  ) +
  geom_abline(#ici on met la ligne x=y pour bien voir la séparation
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_text(# on rajoute le nom des réserves pour chaque point
    aes(label = reserve),
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Richesse spécifique moyenne (témoin)",
    y = "Richesse spécifique moyenne (mesure)",
    title = "Flore quadrat : comparaison de la richesse spécifique entre les modalités témoin et mesure"
  ) +
  theme_classic()

graphe_comparaison_modalite_quadrat_flore

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_comparaison_modalite_quadrat_florep.png"),
  plot = graphe_comparaison_modalite_quadrat_flore,
  width = 8,
  height = 6,
  dpi = 300
)


###
#flore quadrat histogramme de fréquences des espèces pour le Top 20
###


#effectif = nombre de fois ou une espèce apparait dans une placette
effectif_especes <- d.bota_quad %>%
  distinct(ref_placette, espece) %>%
  count(espece, name = "effectif")

effectif_especes

effectif_especes_top20 <- effectif_especes %>%
  slice_max(effectif, n = 20)


graphe_effectif_flore_quadrat <-ggplot(effectif_especes_top20, aes(x = effectif, y = reorder(espece, effectif))) +
  geom_col() +
  labs(
    x = "Effectif (nombre de placettes où l'espèce est présente)",
    y = "Espèces",
    title = "Effectif des espèces observées dans les placettes"
  ) +
  theme_minimal()

graphe_effectif_flore_quadrat

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_effectif_flore_quadrat.png"),
  plot = graphe_effectif_flore_quadrat,
  width = 8,
  height = 6,
  dpi = 300
)










###
#Flore Transects
###

#on regroupe chaque point d'observation en une seule ligne, on ne comptant pas en double des strates présentes
d.bota_tran_fusion <- d.bota_tran %>%
  group_by(ref_placette, transect, numero_point) %>%
  summarise(
    across(
      strate_I:strate_VI,
      ~ if (all(is.na(.x))) NA_real_ 
      else max(.x, na.rm = TRUE) #on récupère le maximum pour une meme colonne = strate
    ),
    .groups = "drop"
  )

d.bota_tran_fusion

#je transforme les 1 dans les strates par les valeurs des médianes de fourchette de chaque strates (cf rapport MAEC)
d.bota_tran_mediane <- d.bota_tran_fusion %>%
  mutate(
    strate_I = strate_I * 2.5,
    strate_II = strate_II * 8.75,
    strate_III = strate_III * 18.75,
    strate_IV = strate_IV * 37.5,
    strate_V = strate_V * 75,
    strate_VI = strate_VI * 150
  )

d.bota_tran_mediane

#calcul de la moyenne des hauteurs par point d'observation
moyenne_h_bota_tran_par_point <- d.bota_tran_mediane %>%
  rowwise() %>% #effectue les opérations ligne par ligne, chaque ligne = un point d'obs
  mutate(
    hauteur_moyenne = if (all(is.na(c_across(strate_I:strate_VI)))) { #nouvelle colonne = hauteur moyenne, 
      NA_real_ # verifie si toutes les strates sont vides, dans ce cas, NA
    } else {
      mean(c_across(strate_I:strate_VI), na.rm = TRUE) #moyenne entre toutes les valeurs non NA des strates
    }
  ) %>%
  ungroup() #a remettre après rowwise 

View(moyenne_h_bota_tran_par_point)

#jointure bota transect avec modalites et reserves
bota_tran_modalites <- moyenne_h_bota_tran_par_point %>%
  filter(transect %in% c("T1", "T2")) %>% ##???
  left_join(
    d.placettes %>%
      select(ref_placette, modalite, reserve) %>%
      distinct(),
    by = "ref_placette"
  )

bota_tran_modalites

#hauteur moyenne de strates par modalites et par réserves
h_moy_bota_tran_modalites_reserves <- bota_tran_modalites %>%
  group_by(reserve, modalite) %>%
  summarise(
    moyenne = mean(hauteur_moyenne, na.rm = TRUE),
    ecart_type = sd(hauteur_moyenne, na.rm = TRUE),
        .groups = "drop" #modalités côte à côte
  )

h_moy_bota_tran_modalites_reserves

#graphique hauteur moyenne par modalités et par réserves
graphe_h_moy_bota_tran_modalites_reserves <- ggplot(
  h_moy_bota_tran_modalites_reserves,
  aes(x = reserve, y = moyenne, fill = modalite)
) +
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = moyenne - ecart_type,
      ymax = moyenne + ecart_type
    ),
    position = position_dodge(width = 0.7),
    width = 0.2
  ) +
  labs(
    x = "Réserve",
    y = "Hauteur moyenne de végétation (cm)",
    fill = "Modalité",
    title = "Flore transect : Hauteur moyenne de végétation par réserve et par modalité"
  ) +
  theme_classic()

graphe_h_moy_bota_tran_modalites_reserves

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_h_moy_bota_tran_modalites_reserves.png"),
  plot = graphe_h_moy_bota_tran_modalites_reserves,
  width = 8,
  height = 6,
  dpi = 300
)

#test graphique "Diagramme de dispersion avec barres d'erreur" proposé par Guillaume pour mieux voir la comparaison entre les deux modalités

comparaison_h_moy_modalite_bota_tran <- h_moy_bota_tran_modalites_reserves %>%
  select(reserve, modalite, moyenne, ecart_type) %>%
  pivot_wider(
    names_from = modalite,#d'où viennent les noms des colonnes
    values_from = c(moyenne, ecart_type) #d'où viennent les valeurs qui remplissent les colonnes
  )

comparaison_h_moy_modalite_bota_tran

#graphique de dispersion
graphe_comparaison_h_moy_modalite_bota_tran <- ggplot(
  comparaison_h_moy_modalite_bota_tran,
  aes(x = moyenne_temoin, y = moyenne_mesure)
) +
  geom_point(size = 3) +
  coord_fixed(
    ratio = 1,
    xlim = c(0, 20),
    ylim = c(0, 20),
    expand = FALSE)+
  geom_errorbar(
    aes(
      ymin = moyenne_mesure - ecart_type_mesure,
      ymax = moyenne_mesure + ecart_type_mesure
    ),
    width = 0
  ) +
  geom_errorbar(
    aes(
      xmin = moyenne_temoin - ecart_type_temoin,
      xmax = moyenne_temoin + ecart_type_temoin
    ),
    width = 0
  ) +
  geom_abline(#ici on met la ligne x=y pour bien voir la séparation
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_text(# on rajoute le nom des réserves pour chaque point
    aes(label = reserve),
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Hauteur moyenne (témoin)",
    y = "Hauteur moyenne (mesure)",
    title = "Flore transects : comparaison de la hauteur moyenne entre les modalités témoin et mesure"
  ) +
  theme_classic()

graphe_comparaison_h_moy_modalite_bota_tran

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_comparaison_h_moy_modalite_bota_tran.png"),
  plot = graphe_comparaison_h_moy_modalite_bota_tran,
  width = 8,
  height = 6,
  dpi = 300
)













####
#GRAPHIQUE SIMPLES AVIFAUNE
####

###
#Graphique richesse avifaune par modalités
###

# Richesse spécifique par placette (je ne distingue pas dans placette et hors-placette pour le moment)
richesse_avifaune <- d.avifaune %>%
  group_by(ref_placette) %>%
  summarise(
    richesse = n_distinct(Nom_espece, na.rm = TRUE)#compte le nombre d'espèces différentes dans la colonne Nom_espece et na.rm c'est ignore les valeurs manquantes
  )

richesse_avifaune

# jointure richesse spécifique aux modalités "mesure"/"témoin" et aux réserves
richesse_avifaune_modalités <- richesse_avifaune %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

richesse_avifaune_modalités


# richesse spécifique moyenne par modalité
richesse_moy_avifaune_modalités <- richesse_avifaune_modalités %>%
  group_by(modalite) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )

richesse_moy_avifaune_modalités

# graphique richesse spé moyenne avifaune par modalité
graphe_richesse_moy_avifaune_modalités<- ggplot(richesse_moy_avifaune_modalités, aes(x = modalite, y = moyenne)) +
  geom_col(fill = "green", width = 0.6) +
  geom_errorbar(
    aes(ymin = moyenne - ecart_type, #barres d'erreur ecart type + et -
        ymax = moyenne + ecart_type),
    width = 0.2
  ) +
  labs(
    x = "Modalité",
    y = "Richesse spécifique moyenne",
    title = "Avifaune : richesse spécifique moyenne par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_avifaune_modalités

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_avifaune_modalités.png"),
  plot = graphe_richesse_moy_avifaune_modalités,
  width = 8,
  height = 6,
  dpi = 300
)

# richesse spécifique moyenne par modalité par réserve
richesse_moy_avifaune_modalites_reserves <- richesse_avifaune_modalités %>%
  group_by(modalite, reserve) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )
richesse_moy_avifaune_modalites_reserves

# graphique richesse spécifique moyenne par modalité par réserve
graphe_richesse_moy_avifaune_modalites_reserve <- ggplot(
  richesse_moy_avifaune_modalites_reserves,
  aes(x = reserve, y = moyenne, fill = modalite)
) +
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = moyenne - ecart_type,
      ymax = moyenne + ecart_type
    ),
    position = position_dodge(width = 0.7),
    width = 0.2
  ) +
  labs(
    x = "Réserve",
    y = "Richesse spécifique moyenne",
    fill = "Modalité",
    title = "Avifaune : Richesse spécifique moyenne par réserve et par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_avifaune_modalites_reserve

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_avifaune_modalites_reserve.png"),
  plot = graphe_richesse_moy_avifaune_modalites_reserve,
  width = 8,
  height = 6,
  dpi = 300
)


#test graphique "Diagramme de dispersion avec barres d'erreur" proposé par Guillaume pour mieux voir la comparaison entre les deux modalités

richesse_comparaison_modalite_avifaune <- richesse_moy_avifaune_modalites_reserves %>%
  select(reserve, modalite, moyenne, ecart_type) %>%
  pivot_wider(
    names_from = modalite,#d'où viennent les noms des colonnes
    values_from = c(moyenne, ecart_type) #d'où viennent les valeurs qui remplissent les colonnes
  )

richesse_comparaison_modalite_avifaune


graphe_comparaison_modalite_avifaune <- ggplot(
  richesse_comparaison_modalite_avifaune,
  aes(x = moyenne_temoin, y = moyenne_mesure)
) +
  geom_point(size = 3) +
  coord_fixed(
    ratio = 1,
    xlim = c(5, 10),
    ylim = c(5, 10),
    expand = FALSE)+
  geom_errorbar(
    aes(
      ymin = moyenne_mesure - ecart_type_mesure,
      ymax = moyenne_mesure + ecart_type_mesure
    ),
    width = 0
  ) +
  geom_errorbar(
    aes(
      xmin = moyenne_temoin - ecart_type_temoin,
      xmax = moyenne_temoin + ecart_type_temoin
    ),
    width = 0
  ) +
  geom_abline(#ici on met la ligne x=y pour bien voir la séparation
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_text(# on rajoute le nom des réserves pour chaque point
    aes(label = reserve),
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Richesse spécifique moyenne (témoin)",
    y = "Richesse spécifique moyenne (mesure)",
    title = "Avifaune : comparaison de la richesse spécifique entre les modalités témoin et mesure"
  ) +
  theme_classic()

graphe_comparaison_modalite_avifaune

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_comparaison_modalite_avifaune.png"),
  plot = graphe_comparaison_modalite_avifaune,
  width = 8,
  height = 6,
  dpi = 300
)










####
#GRAPHIQUE SIMPLES ORTHOPTERES
####

###
#Graphique richesse orthopteres par modalités
###

# Richesse spécifique par placette
richesse_orth <- d.orth %>%
  group_by(ref_placette) %>%
  summarise(
    richesse = n_distinct(Nom_espece, na.rm = TRUE)#compte le nombre d'espèces différentes dans la colonne Nom_espece et na.rm c'est ignore les valeurs manquantes
  )

richesse_orth

# jointure richesse spécifique aux modalités "mesure"/"témoin" et aux réserves
richesse_orth_modalités <- richesse_orth %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

richesse_orth_modalités


# richesse spécifique moyenne par modalité
richesse_moy_orth_modalités <- richesse_orth_modalités %>%
  group_by(modalite) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )

richesse_moy_orth_modalités

# graphique richesse spé moyenne avifaune par modalité
graphe_richesse_moy_orth_modalités<- ggplot(richesse_moy_orth_modalités, aes(x = modalite, y = moyenne)) +
  geom_col(fill = "green", width = 0.6) +
  geom_errorbar(
    aes(ymin = moyenne - ecart_type, #barres d'erreur ecart type + et -
        ymax = moyenne + ecart_type),
    width = 0.2
  ) +
  labs(
    x = "Modalité",
    y = "Richesse spécifique moyenne",
    title = "Orthoptères : richesse spécifique moyenne par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_orth_modalités

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_orth_modalités.png"),
  plot = graphe_richesse_moy_orth_modalités,
  width = 8,
  height = 6,
  dpi = 300
)


# richesse spécifique moyenne par modalité par réserve
richesse_moy_orth_modalites_reserves <- richesse_orth_modalités %>%
  group_by(modalite, reserve) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )
richesse_moy_orth_modalites_reserves

# graphique richesse spécifique moyenne par modalité par réserve
graphe_richesse_moy_orth_modalites_reserve <- ggplot(
  richesse_moy_orth_modalites_reserves,
  aes(x = reserve, y = moyenne, fill = modalite)
) +
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = moyenne - ecart_type,
      ymax = moyenne + ecart_type
    ),
    position = position_dodge(width = 0.7),
    width = 0.2
  ) +
  labs(
    x = "Réserve",
    y = "Richesse spécifique moyenne",
    fill = "Modalité",
    title = "Orthoptères : Richesse spécifique moyenne par réserve et par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_orth_modalites_reserve

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_orth_modalites_reserve.png"),
  plot = graphe_richesse_moy_orth_modalites_reserve,
  width = 8,
  height = 6,
  dpi = 300
)


#test graphique "Diagramme de dispersion avec barres d'erreur" proposé par Guillaume pour mieux voir la comparaison entre les deux modalités

richesse_comparaison_modalite_orth <- richesse_moy_orth_modalites_reserves %>%
  select(reserve, modalite, moyenne, ecart_type) %>%
  pivot_wider(
    names_from = modalite,#d'où viennent les noms des colonnes
    values_from = c(moyenne, ecart_type) #d'où viennent les valeurs qui remplissent les colonnes
  )

richesse_comparaison_modalite_orth


graphe_comparaison_modalite_orth <- ggplot(
  richesse_comparaison_modalite_orth,
  aes(x = moyenne_temoin, y = moyenne_mesure)
) +
  geom_point(size = 3) +
  coord_fixed(
    ratio = 1,
    xlim = c(2, 14),
    ylim = c(2, 14),
    expand = FALSE)+
  geom_errorbar(
    aes(
      ymin = moyenne_mesure - ecart_type_mesure,
      ymax = moyenne_mesure + ecart_type_mesure
    ),
    width = 0
  ) +
  geom_errorbar(
    aes(
      xmin = moyenne_temoin - ecart_type_temoin,
      xmax = moyenne_temoin + ecart_type_temoin
    ),
    width = 0
  ) +
  geom_abline(#ici on met la ligne x=y pour bien voir la séparation
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_text(# on rajoute le nom des réserves pour chaque point
    aes(label = reserve),
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Richesse spécifique moyenne (témoin)",
    y = "Richesse spécifique moyenne (mesure)",
    title = "Orthoptères : comparaison de la richesse spécifique entre les modalités témoin et mesure"
  ) +
  theme_classic()

graphe_comparaison_modalite_orth

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_comparaison_modalite_orth.png"),
  plot = graphe_comparaison_modalite_orth,
  width = 8,
  height = 6,
  dpi = 300
)






####
#GRAPHIQUE SIMPLES RHOPALOCERES
####

###
#Graphique richesse rhopaloceres par modalités
###

# Richesse spécifique par placette
richesse_rhop <- d.rhop %>%
  group_by(ref_placette) %>%
  summarise(
    richesse = n_distinct(Nom_espece, na.rm = TRUE)#compte le nombre d'espèces différentes dans la colonne Nom_espece et na.rm c'est ignore les valeurs manquantes
  )

richesse_rhop

# jointure richesse spécifique aux modalités "mesure"/"témoin" et aux réserves
richesse_rhop_modalités <- richesse_rhop %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

richesse_rhop_modalités


# richesse spécifique moyenne par modalité
richesse_moy_rhop_modalités <- richesse_rhop_modalités %>%
  group_by(modalite) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )

richesse_moy_rhop_modalités

# graphique richesse spé moyenne avifaune par modalité
graphe_richesse_moy_rhop_modalités<- ggplot(richesse_moy_rhop_modalités, aes(x = modalite, y = moyenne)) +
  geom_col(fill = "green", width = 0.6) +
  geom_errorbar(
    aes(ymin = moyenne - ecart_type, #barres d'erreur ecart type + et -
        ymax = moyenne + ecart_type),
    width = 0.2
  ) +
  labs(
    x = "Modalité",
    y = "Richesse spécifique moyenne",
    title = "Rhopalocères : richesse spécifique moyenne par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_rhop_modalités

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_rhop_modalités.png"),
  plot = graphe_richesse_moy_rhop_modalités,
  width = 8,
  height = 6,
  dpi = 300
)


# richesse spécifique moyenne par modalité par réserve
richesse_moy_rhop_modalites_reserves <- richesse_rhop_modalités %>%
  group_by(modalite, reserve) %>%
  summarise(
    moyenne = mean(richesse),
    ecart_type = sd(richesse),
    n = n()
  )
richesse_moy_rhop_modalites_reserves

# graphique richesse spécifique moyenne par modalité par réserve
graphe_richesse_moy_rhop_modalites_reserve <- ggplot(
  richesse_moy_rhop_modalites_reserves,
  aes(x = reserve, y = moyenne, fill = modalite)
) +
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  geom_errorbar(
    aes(
      ymin = moyenne - ecart_type,
      ymax = moyenne + ecart_type
    ),
    position = position_dodge(width = 0.7),
    width = 0.2
  ) +
  labs(
    x = "Réserve",
    y = "Richesse spécifique moyenne",
    fill = "Modalité",
    title = "Rhopalocères : Richesse spécifique moyenne par réserve et par modalité"
  ) +
  theme_classic()

graphe_richesse_moy_rhop_modalites_reserve

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_richesse_moy_rhop_modalites_reserve.png"),
  plot = graphe_richesse_moy_rhop_modalites_reserve,
  width = 8,
  height = 6,
  dpi = 300
)


#test graphique "Diagramme de dispersion avec barres d'erreur" proposé par Guillaume pour mieux voir la comparaison entre les deux modalités

richesse_comparaison_modalite_rhop <- richesse_moy_rhop_modalites_reserves %>%
  select(reserve, modalite, moyenne, ecart_type) %>%
  pivot_wider(
    names_from = modalite,#d'où viennent les noms des colonnes
    values_from = c(moyenne, ecart_type) #d'où viennent les valeurs qui remplissent les colonnes
  )

richesse_comparaison_modalite_rhop


graphe_comparaison_modalite_rhop <- ggplot(
  richesse_comparaison_modalite_rhop,
  aes(x = moyenne_temoin, y = moyenne_mesure)
) +
  geom_point(size = 3) +
  coord_fixed(
    ratio = 1,
    xlim = c(5, 20),
    ylim = c(5, 20),
    expand = FALSE)+
  geom_errorbar(
    aes(
      ymin = moyenne_mesure - ecart_type_mesure,
      ymax = moyenne_mesure + ecart_type_mesure
    ),
    width = 0
  ) +
  geom_errorbar(
    aes(
      xmin = moyenne_temoin - ecart_type_temoin,
      xmax = moyenne_temoin + ecart_type_temoin
    ),
    width = 0
  ) +
  geom_abline(#ici on met la ligne x=y pour bien voir la séparation
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_text(# on rajoute le nom des réserves pour chaque point
    aes(label = reserve),
    vjust = -0.8,
    size = 5
  ) +
  labs(
    x = "Richesse spécifique moyenne (témoin)",
    y = "Richesse spécifique moyenne (mesure)",
    title = "Rhopalocères : comparaison de la richesse spécifique entre les modalités témoin et mesure"
  ) +
  theme_classic()

graphe_comparaison_modalite_rhop

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_comparaison_modalite_rhop.png"),
  plot = graphe_comparaison_modalite_rhop,
  width = 8,
  height = 6,
  dpi = 300
)






####
#Graphiques types biologiques
####

View(richesse_quadrat_flore)

type_bio_rich_flore <- d.placettes_habitat %>%
  left_join(richesse_quadrat_flore %>%
              select(ref_placette, richesse),
            by = "ref_placette"
  )

View(type_bio_rich_flore)

#moy richesse par habitat
type_bio_rich_flore_moy <- type_bio_rich_flore %>%
  group_by(Habitat) %>%
  summarise(
    richesse_moyenne = mean(richesse, na.rm = TRUE),
    ecart_type = sd(richesse, na.rm = TRUE),
    n = sum(!is.na(richesse)),
    .groups = "drop"
  )


graphe_type_bio_rich_flore <- ggplot(
  type_bio_rich_flore_moy,
  aes(x = str_wrap(Habitat, width = 25),
      y = richesse_moyenne)
) +
  geom_col(fill = "darkgreen", width = 0.6) +
  geom_errorbar(
    aes(
      ymin = richesse_moyenne - ecart_type,
      ymax = richesse_moyenne + ecart_type
    ),
    width = 0.2
  ) +
  labs(
    x = "Habitat",
    y = "Richesse spécifique moyenne",
    title = "Richesse spécifique moyenne par habitat"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 0.5)
  )

graphe_type_bio_rich_flore


#graphique type biologique par réserve
graphe_type_bio_reserve <- ggplot(
  type_bio_rich_flore,
  aes(x = reserve, fill = Habitat)
) +
  geom_bar(position = "stack") +
  labs(
    x = "Réserve",
    y = "Nombre d'observations",
    fill = "Habitat",
    title = "Répartition des types biologiques par réserve"
  ) +
  theme_classic()

graphe_type_bio_reserve
                                   
                                  






####
#Paramètres abiotiques parcelles
####


#graphiques altitudes par modalités par réserve
graphe_altitude_reserve <- ggplot(d.placettes, aes(x = reserve, y = altitude, fill = modalite)) +
  geom_boxplot() +
  labs(
    x = "Modalité",
    y = "Altitude (m)",
    fill = "Réserve",
    title = "Distribution des altitudes selon les modalités et les réserves"
  ) +
  theme_minimal()

graphe_altitude_reserve

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_altitude_reserve.png"),
  plot = graphe_altitude_reserve,
  width = 8,
  height = 6,
  dpi = 300
)





