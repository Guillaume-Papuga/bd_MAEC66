avifaune <- read.csv2("~/bd_MAEC66/data/raw/datas_2025/faune/FRNC_MAEC_2025_AVIFAUNE.csv")
# ---- Packages ----
library(tidyverse)

# ---- Création de la variable "zone" (M ou T) ----
# On récupère la lettre M ou T qui est suivie du numéro à la fin (M1, M2, T3...)
avifaune <- avifaune %>%
  mutate(zone = str_extract(ref_placette, "[MT](?=\\d+$)"),
         zone = factor(zone, levels = c("M", "T")))

table(avifaune$zone)   # vérification

# =====================================================
# GRAPHIQUE 1 : richesse spécifique (nb d'espèces) par zone
# =====================================================

# a) Richesse totale par zone
richesse_zone <- avifaune %>%
  group_by(zone) %>%
  summarise(richesse = n_distinct(Nom_espece))

ggplot(richesse_zone, aes(x = zone, y = richesse, fill = zone)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = richesse), vjust = -0.4, size = 5) +
  scale_fill_manual(values = c("M" = "#2a9d8f", "T" = "#e9c46a")) +
  labs(x = "Zone", y = "Richesse spécifique (nb d'espèces)",
       title = "Richesse spécifique par zone") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

# b) Richesse par placette, comparée entre zones (boxplot)
richesse_placette <- avifaune %>%
  group_by(ref_placette, zone) %>%
  summarise(richesse = n_distinct(Nom_espece), .groups = "drop")

ggplot(richesse_placette, aes(x = zone, y = richesse, fill = zone)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) +
  geom_jitter(width = 0.1, size = 2, alpha = 0.8) +
  scale_fill_manual(values = c("M" = "#2a9d8f", "T" = "#e9c46a")) +
  labs(x = "Zone", y = "Nb d'espèces par placette",
       title = "Richesse spécifique par placette") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

# =====================================================
# GRAPHIQUE 2 : pour chaque espèce, effectif par zone
# =====================================================
effectifs <- avifaune %>%
  group_by(Nom_espece, zone) %>%
  summarise(effectif = sum(Nombre, na.rm = TRUE), .groups = "drop")

# Ordre des espèces selon l'effectif total
ordre <- effectifs %>%
  group_by(Nom_espece) %>%
  summarise(tot = sum(effectif)) %>%
  arrange(tot) %>%
  pull(Nom_espece)

ggplot(effectifs, aes(x = factor(Nom_espece, levels = ordre),
                      y = effectif, fill = zone)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = c("M" = "#2a9d8f", "T" = "#e9c46a")) +
  labs(x = NULL, y = "Effectif cumulé", fill = "Zone",
       title = "Effectif de chaque espèce selon la zone") +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_text(face = "italic"))

# ---- (optionnel) Sauvegarde ----
# ggsave("richesse_zones.png", width = 8, height = 6, dpi = 300)
