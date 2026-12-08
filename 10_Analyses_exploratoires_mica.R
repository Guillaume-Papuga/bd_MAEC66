#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 10_Analyses_exploratoires
# Premières analyses d'exploration des données
# Author : Mica Sanson
# Last update : 7 décembre 2026
#######################################################

####
#GRAPHIQUES SIMPLES FLORE
# - richesse spé quadrat ~ modalité mesure témoin

####

###
#GRAPHIQUE richesse spécifique flore mesure/témoin global
###

# Richesse spécifique par quadrat
richesse_quadrat_flore <- d.bota_quad %>%
  group_by(ref_placette) %>%
  summarise(
    richesse = n_distinct(espece, na.rm = TRUE)#compte le nombre d'espèces différentes dans la colonne espece et na.rm c'est ignore les valeurs manquantes
  )

richesse_quadrat_flore


# association richesse spécifique aux modalités "mesure"/"témoin"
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
    title = "Flore : richesse spécifique moyenne par modalité"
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


