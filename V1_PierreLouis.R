avifaune <- read.csv2("C:/Users/pierr/Desktop/bd_MAEC66/data/raw/datas_2025/faune/FRNC_MAEC_2025_AVIFAUNE.csv")
othopteres <- read.csv("C:/Users/pierr/Desktop/bd_MAEC66/data/raw/datas_2025/faune/FRNC_MAEC_2025_ORTHOPTERES.csv")
rhopaloceres <- read.csv2("C:/Users/pierr/Desktop/bd_MAEC66/data/raw/datas_2025/faune/FRNC_MAEC_2025_RHOPALOCERES.csv")
placettes <- read.csv2("C:/Users/pierr/Desktop/bd_MAEC66/data/raw/datas_2025/placettes/descriptions_placettes.csv")

library(tidyr)
library(dplyr)
library(ggplot2)

###1###Oiseaux
avifaune_large <- pivot_wider(avifaune,
                              id_cols      = ref_placette,
                              names_from   = Nom_espece,
                              values_from  = Nombre,
                              values_fn    = sum,
                              values_fill  = 0)


richesse <- avifaune |>
  group_by(ref_placette) |>
  summarise(S = n_distinct(Nom_espece))

donnees <- placettes |>
  select(ref_placette, reserve, temoin) |>
  left_join(richesse, by = "ref_placette") |>
  mutate(S = ifelse(is.na(S), 0, S),          # placette sans oiseau = 0 espèce
         temoin = factor(temoin, levels = c("temoin", "mesure")))

resume <- donnees |>
  group_by(reserve, temoin) |>
  summarise(moy = mean(S), sd = sd(S), .groups = "drop")

ggplot(resume, aes(x = reserve, y = moy, fill = temoin)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = moy - sd, ymax = moy + sd),
                position = position_dodge(width = 0.8), width = 0.2) +
  scale_fill_manual(values = c(temoin = "grey60", mesure = "forestgreen"),
                    labels = c(temoin = "Témoin", mesure = "Mesure")) +
  labs(x = "Site", y = "Richesse spécifique moyenne par placette",
       fill = "Modalité") +
  theme_classic()

###2###Orthoptères
othopteres_large <- pivot_wider(othopteres,
                              id_cols      = ref_placette,
                              names_from   = Nom_espece,
                              values_from  = Nombre,
                              values_fn    = sum,
                              values_fill  = 0)


richesse2 <- othopteres |>
  group_by(ref_placette) |>
  summarise(S = n_distinct(Nom_espece))

donnees2 <- placettes |>
  select(ref_placette, reserve, temoin) |>
  left_join(richesse2, by = "ref_placette") |>
  mutate(S = ifelse(is.na(S), 0, S),          
         temoin = factor(temoin, levels = c("temoin", "mesure")))

resume2 <- donnees2 |>
  group_by(reserve, temoin) |>
  summarise(moy = mean(S), sd = sd(S), .groups = "drop")

ggplot(resume2, aes(x = reserve, y = moy, fill = temoin)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = moy - sd, ymax = moy + sd),
                position = position_dodge(width = 0.8), width = 0.2) +
  scale_fill_manual(values = c(temoin = "grey60", mesure = "forestgreen"),
                    labels = c(temoin = "Témoin", mesure = "Mesure")) +
  labs(x = "Site", y = "Richesse spécifique moyenne par placette",
       fill = "Modalité") +
  theme_classic()

###1###Rhopalocères
rhopaloceres_large <- pivot_wider(rhopaloceres,
                              id_cols      = ref_placette,
                              names_from   = Nom_espece,
                              values_from  = Nombre,
                              values_fn    = sum,
                              values_fill  = 0)


richesse3 <- rhopaloceres |>
  group_by(ref_placette) |>
  summarise(S = n_distinct(Nom_espece))

donnees3 <- placettes |>
  select(ref_placette, reserve, temoin) |>
  left_join(richesse3, by = "ref_placette") |>
  mutate(S = ifelse(is.na(S), 0, S),          
         temoin = factor(temoin, levels = c("temoin", "mesure")))

resume3 <- donnees3 |>
  group_by(reserve, temoin) |>
  summarise(moy = mean(S), sd = sd(S), .groups = "drop")

ggplot(resume3, aes(x = reserve, y = moy, fill = temoin)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = moy - sd, ymax = moy + sd),
                position = position_dodge(width = 0.8), width = 0.2) +
  scale_fill_manual(values = c(temoin = "grey60", mesure = "forestgreen"),
                    labels = c(temoin = "Témoin", mesure = "Mesure")) +
  labs(x = "Site", y = "Richesse spécifique moyenne par placette",
       fill = "Modalité") +
  theme_classic()

