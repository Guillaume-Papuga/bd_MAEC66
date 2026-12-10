#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 12_Analyses_multivariees
# Analyses multivariées
# Author : Mica Sanson
# Last update : 10 décembre 2026
#######################################################


source("01_package_mica.R")

####
#graphiques de fréquences des taxons par modalité
####

#Graphiques du calcul des fréquences de chaque espèce dans les placettes (0 à 4) par site, pour chaque modalité

####
#AVIFAUNE
####

d.avifaune_reserve <- d.avifaune %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

View(d.avifaune_reserve)

#calcul des fréquences
frequence_especes_avifaune <- d.avifaune_reserve %>%
  distinct(Nom_espece, ref_placette, reserve, modalite) %>%
  group_by(Nom_espece, reserve, modalite) %>%
  summarise(
    frequence = n_distinct(ref_placette),
    .groups = "drop"
  )

frequence_especes_avifaune

#creation d'un tableau avec oiseaux en ligne, et frequence par reserve et modalites
table_frequence_especes_avifaune <- frequence_especes_avifaune %>%
  pivot_wider(
    names_from = modalite,
    values_from = frequence,
    values_fill = 0 #pour mettre 0 quand l'oiseau n'a pas été vu et donc a une fréquence de 0
  )%>%
  rename(
    Ftemoin = temoin,
    Fmesure = mesure
  )

View(table_frequence_especes_avifaune)

#calcul différence Ftemoin - Fmesure

# Calculer la différence entre les deux modalités
table_frequence_especes_avifaune_diff <- table_frequence_especes_avifaune %>%
  mutate(
    difference = Ftemoin - Fmesure #rajoute une colonne de la différence
  )

View(table_frequence_especes_avifaune_diff)


# Réordonner les espèces au sein de chaque réserve
frequence_especes_avifaune <- table_frequence_especes_avifaune_diff %>%
  mutate(
    espece_ord = reorder_within(Nom_espece, difference, reserve)
  )

# Graphique
ggplot(frequence_especes_avifaune,
       aes(x = difference, y = espece_ord)) +
  geom_segment(
    aes(x = 0, xend = difference,
        y = espece_ord, yend = espece_ord),
    linewidth = 0.6
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +#ligne horizontale
  facet_wrap(~ reserve, scales = "free_y") + #permet d'avoir un facet par réserve
  scale_y_reordered() +
  labs(
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces d'oiseaux",
    title = "Différence de fréquence (Ftémoin-Femesure) des espèces d'oiseaux pour chaque réserve"
  ) +
  theme_classic()

####
#ORTHOPTERES
####


