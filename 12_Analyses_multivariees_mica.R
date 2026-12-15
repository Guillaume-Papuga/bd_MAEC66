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

#calcul des fréquences, fréquence de 1 quand l'espèce a été vue dans une placette, 2 dans 2, etc.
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
graphe_frequ_avifaune <- ggplot(frequence_especes_avifaune,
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

graphe_frequ_avifaune

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_frequ_avifaune.png"),
  plot = graphe_frequ_avifaune,
  width = 8,
  height = 6,
  dpi = 300
)













####
#ORTHOPTERES
####

d.orth_reserve <- d.orth %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

View(d.orth_reserve)

#calcul des fréquences
frequence_especes_orth <- d.orth_reserve %>%
  distinct(Nom_espece, ref_placette, reserve, modalite) %>%
  group_by(Nom_espece, reserve, modalite) %>%
  summarise(
    frequence = n_distinct(ref_placette),
    .groups = "drop"
  )

frequence_especes_orth

#creation d'un tableau avec orthoptères en ligne, et frequence par reserve et modalites
table_frequence_especes_orth <- frequence_especes_orth %>%
  pivot_wider(
    names_from = modalite,
    values_from = frequence,
    values_fill = 0 #pour mettre 0 quand l'orthoptère n'a pas été vu et donc a une fréquence de 0
  )%>%
  rename(
    Ftemoin = temoin,
    Fmesure = mesure
  )

View(table_frequence_especes_orth)

#calcul différence Ftemoin - Fmesure

# Calculer la différence entre les deux modalités
table_frequence_especes_orth_diff <- table_frequence_especes_orth %>%
  mutate(
    difference = Ftemoin - Fmesure #rajoute une colonne de la différence
  )

View(table_frequence_especes_orth_diff)


# Réordonner les espèces au sein de chaque réserve
frequence_especes_orth <- table_frequence_especes_orth_diff %>%
  mutate(
    espece_ord = reorder_within(Nom_espece, difference, reserve)
  )

# Graphique
graphe_frequ_orth <- ggplot(frequence_especes_orth,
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
    y = "Espèces d'orthoptères",
    title = "Différence de fréquence (Ftémoin-Femesure) des espèces d'orthoptères pour chaque réserve"
  ) +
  theme_classic()

graphe_frequ_orth

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_frequ_orth.png"),
  plot = graphe_frequ_orth,
  width = 8,
  height = 6,
  dpi = 300
)








####
#RHOPALOCERES
####

d.rhop_reserve <- d.rhop %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

View(d.rhop_reserve)

#calcul des fréquences
frequence_especes_rhop <- d.rhop_reserve %>%
  distinct(Nom_espece, ref_placette, reserve, modalite) %>%
  group_by(Nom_espece, reserve, modalite) %>%
  summarise(
    frequence = n_distinct(ref_placette),
    .groups = "drop"
  )

frequence_especes_rhop

#creation d'un tableau avec orthoptères en ligne, et frequence par reserve et modalites
table_frequence_especes_rhop <- frequence_especes_rhop %>%
  pivot_wider(
    names_from = modalite,
    values_from = frequence,
    values_fill = 0 #pour mettre 0 quand l'orthoptère n'a pas été vu et donc a une fréquence de 0
  )%>%
  rename(
    Ftemoin = temoin,
    Fmesure = mesure
  )

View(table_frequence_especes_rhop)

#calcul différence Ftemoin - Fmesure

# Calculer la différence entre les deux modalités
table_frequence_especes_rhop_diff <- table_frequence_especes_rhop %>%
  mutate(
    difference = Ftemoin - Fmesure #rajoute une colonne de la différence
  )

View(table_frequence_especes_rhop_diff)


# Réordonner les espèces au sein de chaque réserve
frequence_especes_rhop <- table_frequence_especes_rhop_diff %>%
  mutate(
    espece_ord = reorder_within(Nom_espece, difference, reserve)
  )

# Graphique
graphe_frequ_rhop <- ggplot(frequence_especes_rhop,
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
    y = "Espèces de rhopalocères",
    title = "Différence de fréquence (Ftémoin-Femesure) des espèces de rhopalocères pour chaque réserve"
  ) +
  theme_classic()

graphe_frequ_rhop

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_frequ_rhop.png"),
  plot = graphe_frequ_rhop,
  width = 8,
  height = 6,
  dpi = 300
)








####
#ORTHOPTERES
####

d.orth_reserve <- d.orth %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

View(d.orth_reserve)

#calcul des fréquences
frequence_especes_orth <- d.orth_reserve %>%
  distinct(Nom_espece, ref_placette, reserve, modalite) %>%
  group_by(Nom_espece, reserve, modalite) %>%
  summarise(
    frequence = n_distinct(ref_placette),
    .groups = "drop"
  )

frequence_especes_orth

#creation d'un tableau avec orthoptères en ligne, et frequence par reserve et modalites
table_frequence_especes_orth <- frequence_especes_orth %>%
  pivot_wider(
    names_from = modalite,
    values_from = frequence,
    values_fill = 0 #pour mettre 0 quand l'orthoptère n'a pas été vu et donc a une fréquence de 0
  )%>%
  rename(
    Ftemoin = temoin,
    Fmesure = mesure
  )

View(table_frequence_especes_orth)

#calcul différence Ftemoin - Fmesure

# Calculer la différence entre les deux modalités
table_frequence_especes_orth_diff <- table_frequence_especes_orth %>%
  mutate(
    difference = Ftemoin - Fmesure #rajoute une colonne de la différence
  )

View(table_frequence_especes_orth_diff)


# Réordonner les espèces au sein de chaque réserve
frequence_especes_orth <- table_frequence_especes_orth_diff %>%
  mutate(
    espece_ord = reorder_within(Nom_espece, difference, reserve)
  )

# Graphique
graphe_frequ_orth <- ggplot(frequence_especes_orth,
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
    y = "Espèces d'orthoptères",
    title = "Différence de fréquence (Ftémoin-Femesure) des espèces d'orthoptères pour chaque réserve"
  ) +
  theme_classic()

graphe_frequ_orth

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_frequ_orth.png"),
  plot = graphe_frequ_orth,
  width = 8,
  height = 6,
  dpi = 300
)












####
#FLORE
####

d.bota_reserve <- d.bota_quad %>%
  left_join(d.placettes %>%
              select(ref_placette, modalite, reserve),
            by = "ref_placette"
  )

View(d.bota_reserve)

#calcul des fréquences
frequence_especes_bota <- d.bota_reserve %>%
  distinct(espece, ref_placette, reserve, modalite) %>%
  group_by(espece, reserve, modalite) %>%
  summarise(
    frequence = n_distinct(ref_placette),#frequence +1 si présent dans une placette du meme site et de la meme modalité
    .groups = "drop"
  )

frequence_especes_bota

#creation d'un tableau avec orthoptères en ligne, et frequence par reserve et modalites
table_frequence_especes_bota <- frequence_especes_bota %>%
  pivot_wider(
    names_from = modalite,
    values_from = frequence,
    values_fill = 0 #pour mettre 0 quand l'orthoptère n'a pas été vu et donc a une fréquence de 0
  )%>%
  rename(
    Ftemoin = temoin,
    Fmesure = mesure
  )

View(table_frequence_especes_bota)

#calcul différence Ftemoin - Fmesure

# Calculer la différence entre les deux modalités
table_frequence_especes_bota_diff <- table_frequence_especes_bota %>%
  mutate(
    difference = Ftemoin - Fmesure #rajoute une colonne de la différence
  )

View(table_frequence_especes_bota_diff)


# Réordonner les espèces au sein de chaque réserve
frequence_especes_bota <- table_frequence_especes_bota_diff %>%
  mutate(
    espece_ord = reorder_within(espece, difference, reserve)
  )

# Graphique
graphe_frequ_bota <- ggplot(frequence_especes_bota,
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
    y = "Espèces de flore",
    title = "Différence de fréquence (Ftémoin-Femesure) des espèces de flore pour chaque réserve"
  ) +
  theme_classic()

graphe_frequ_bota

#graphiques illisibles, on sépare les 5 sites en 5 graphiques

# Créer un graphique par réserve

# Eyne
graphe_frequ_bota_Eyne <- frequence_especes_bota %>%
  filter(reserve == "Eyne") %>%
  ggplot(aes(x = difference,
             y = reorder(espece, difference))) +
  geom_segment(
    aes(x = 0, xend = difference,
        yend = reorder(espece, difference))
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Eyne",
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces de flore"
  ) +
  theme_classic()

graphe_frequ_bota_Eyne

#Nohedes
graphe_frequ_bota_Nohedes <- frequence_especes_bota %>%
  filter(reserve == "Nohedes") %>%
  ggplot(aes(x = difference,
             y = reorder(espece, difference))) +
  geom_segment(
    aes(x = 0, xend = difference,
        yend = reorder(espece, difference))
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Nohedes",
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces de flore"
  ) +
  theme_classic()

graphe_frequ_bota_Nohedes

#Prats
graphe_frequ_bota_Prats <- frequence_especes_bota %>%
  filter(reserve == "Prats") %>%
  ggplot(aes(x = difference,
             y = reorder(espece, difference))) +
  geom_segment(
    aes(x = 0, xend = difference,
        yend = reorder(espece, difference))
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Prats",
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces de flore"
  ) +
  theme_classic()

graphe_frequ_bota_Prats

#Py
graphe_frequ_bota_Py <- frequence_especes_bota %>%
  filter(reserve == "Py") %>%
  ggplot(aes(x = difference,
             y = reorder(espece, difference))) +
  geom_segment(
    aes(x = 0, xend = difference,
        yend = reorder(espece, difference))
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Py",
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces de flore"
  ) +
  theme_classic()

graphe_frequ_bota_Py

#Mantet
graphe_frequ_bota_Mantet <- frequence_especes_bota %>%
  filter(reserve == "Mantet") %>%
  ggplot(aes(x = difference,
             y = reorder(espece, difference))) +
  geom_segment(
    aes(x = 0, xend = difference,
        yend = reorder(espece, difference))
  ) +
  geom_point(size = 2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title = "Mantet",
    x = "Fréquence témoin - fréquence mesure",
    y = "Espèces de flore"
  ) +
  theme_classic()

graphe_frequ_bota_Mantet

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "graphe_frequ_bota_Py.png"),
  plot = graphe_frequ_bota_Py,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  filename = here::here("outputs mica", "graphe_frequ_bota_Eyne.png"),
  plot = graphe_frequ_bota_Eyne,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  filename = here::here("outputs mica", "graphe_frequ_bota_Mantet.png"),
  plot = graphe_frequ_bota_Mantet,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  filename = here::here("outputs mica", "graphe_frequ_bota_Nohedes.png"),
  plot = graphe_frequ_bota_Nohedes,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  filename = here::here("outputs mica", "graphe_frequ_bota_Prats.png"),
  plot = graphe_frequ_bota_Prats,
  width = 8,
  height = 6,
  dpi = 300
)












