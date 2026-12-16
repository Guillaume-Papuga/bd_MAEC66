#1 . Charger les packages 
library(tidyverse)
library(ade4)
library(FactoMineR)
library(factoextra)
library(readr)
library(ggplot2)

# 2. Lire les données
rhop <- read_delim("data/raw/FRNC_MAEC_2025_RHOPALOCERES.csv",
                   delim = ";")
placettes <- read.csv("data/processed/d.placettes.csv")

# 3.Montrer les colonnes
names(rhopaloceres)   
names(placettes)

# Tableau Sites x environnement : une ligne par placette
rho.env <- placettes %>%
  select(ref_placette, altitude, modalite, reserve) %>%
  arrange(ref_placette)
rownames(rho.env) <- rho.env$ref_placette

# Tableau Sites x espèces
rho.sp <- rhopaloceres %>%
  filter(Nom_scientifique != "No_Papilionoidea") %>%
  pivot_wider(id_cols = ref_placette,
              names_from = Nom_scientifique,
              values_from = Nombre,
              values_fn = ~ sum(.x, na.rm = TRUE),
              values_fill = 0) %>%
  as.data.frame()
rownames(rho.sp) <- rho.sp$ref_placette
rho.sp$ref_placette <- NULL

###explications## 
"id_cols = ref_placette : une seule ligne par placette (EY_M1, M_T2…).
names_from = Nom_scientifique : chaque espèce devient une colonne.
values_from = Nombre : les cases contiennent le nombre d'individus.
values_fn = ~ sum(.x, na.rm = TRUE) : si une placette a plusieurs observations de la même espèce (plusieurs passages, par exemple), on additionne les effectifs. .x désigne l'ensemble des valeurs concernées, et na.rm = TRUE ignore les valeurs manquantes.
values_fill = 0 : si une espèce n'a jamais été vue sur une placette, la case reçoit 0 au lieu de NA"

# Mettre les deux tableaux dans le même ordre
rho.env <- rho.env[rownames(rho.sp), ]

dim(rho.sp)                        # 40 placettes x 75 espèces
sum(rowSums(rho.sp) == 0)          # placettes sans papillon (à éviter dans l'AFC)

# AFC
afc.rho.1 <- dudi.coa(rho.sp, scannf = FALSE, nf = 3)
fc1 <- fviz_ca(afc.rho.1, col.row = "#3b528b", col.col = "#fde725",
               title = "AFC - Rhopalocères")
print(fc1)

# Légendes et axes 
afc.rho.1$eig
# coordonnées des sites ( = lignes)
head(afc.rho.1$li)
# scores normés des sites ( = lignes)
head(afc.rho.1$l1)
# coordonnées des espèces ( = colonnes)
head(afc.rho.1$co)
# scores normés des espèces ( = colonnes)
head(afc.rho.1$c1)
# poids des sites ( = lignes)
head(afc.rho.1$lw)
# poids des espèces ( = colonnes)
head(afc.rho.1$cw)

###########sans-les-sites-N-PM-PY#################################################################################################################################################################
#Garder seulement les sites EY et M
rhop <- rhop[grepl("^(EY|M)_", rhop$ref_placette), ]

# 3. Enlever les relevés sans papillon
rhop <- rhop[rhop$Nom_scientifique != "No_Papilionoidea", ]

# 4. Tableau placettes x espèces (somme des individus)
tab <- as.data.frame.matrix(xtabs(Nombre ~ ref_placette + Nom_scientifique, data = rhop))
dim(tab)     # 16 placettes x 47 espèces

# 5. AFC et graphique
afc <- dudi.coa(tab, scannf = FALSE, nf = 3)
fviz_ca(afc, title = "AFC - Rhopalocères (sites EY et M)")



# 2. Garder les sites EY et M, sans les relevés vides
rhop <- rhop[grepl("^(EY|M)_", rhop$ref_placette), ]
rhop <- rhop[rhop$Nom_scientifique != "No_Papilionoidea", ]

# 3. Tableau placettes x espèces et AFC
tab <- as.data.frame.matrix(xtabs(Nombre ~ ref_placette + Nom_scientifique, data = rhop))
afc.rho.2 <- dudi.coa(tab, scannf = FALSE, nf = 3)

# 4. Coordonnées des placettes + réserve et modalité
sites <- afc$li
sites$ref_placette <- rownames(sites)
sites$reserve  <- placettes$reserve[match(sites$ref_placette, placettes$ref_placette)]
sites$modalite <- placettes$modalite[match(sites$ref_placette, placettes$ref_placette)]


# 6. Graphique- ZOOME
coord2 <- as.data.frame(get_ca_row(afc.rho.2)$coord[, 1:2])
names(coord2) <- c("Dim1", "Dim2")
coord2$Site     <- rownames(coord2)                                      # <- nouveau
coord2$Reserve  <- sub("_.*", "", rownames(coord2))                      # EY, M
coord2$Modalite <- substr(sub(".*_", "", rownames(coord2)), 1, 1)        # M ou T
coord2$Modalite <- ifelse(coord2$Modalite == "M", "mesure", "temoin")

fc4 <- fviz_ca(afc.rho.2, col.row = "#3b528b", col.col = "#006400",
               title = "AFC - Rhopalocere - EY-M", invisible = "row") +
  stat_ellipse(data = coord2, aes(Dim1, Dim2, group = Modalite, linetype = Modalite),
               type = "t", level = 0.8, inherit.aes = FALSE) +
  geom_point(data = coord2, aes(Dim1, Dim2, colour = Reserve, shape = Modalite),
             size = 3, inherit.aes = FALSE) +
  ggrepel::geom_text_repel(data = coord2, aes(Dim1, Dim2, label = Site, colour = Reserve),   # <- nouveau
                           size = 3.5, fontface = "bold", show.legend = FALSE,
                           inherit.aes = FALSE) +
  scale_colour_manual(values = c(EY = "#e41a1c", M = "#377eb8"))

print(fc4)

###############avec zoom sur la zone centrale#######################
# Coordonnées des placettes
coord2 <- as.data.frame(get_ca_row(afc.rho.2)$coord[, 1:2])
names(coord2) <- c("Dim1", "Dim2")
coord2$Site     <- rownames(coord2)
coord2$Reserve  <- sub("_.*", "", rownames(coord2))                      # EY, M
coord2$Modalite <- substr(sub(".*_", "", rownames(coord2)), 1, 1)        # M ou T
coord2$Modalite <- ifelse(coord2$Modalite == "M", "mesure", "temoin")

##### Solution 1 : Zoom sur l'AFC
fc4 <- fviz_ca(afc.rho.2, col.row = "#00008B", col.col = "darkgreen",
               repel = TRUE, invisible = "row",
               title = "AFC - Rhopalocères EY-M (zoom)") +
  stat_ellipse(data = coord2, aes(Dim1, Dim2, group = Modalite, linetype = Modalite),
               type = "t", level = 0.8, inherit.aes = FALSE) +
  geom_point(data = coord2, aes(Dim1, Dim2, colour = Reserve, shape = Modalite),
             size = 3, inherit.aes = FALSE) +
  ggrepel::geom_text_repel(data = coord2, aes(Dim1, Dim2, label = Site, colour = Reserve),
                           size = 3.5, fontface = "bold", show.legend = FALSE,
                           inherit.aes = FALSE) +
  scale_colour_manual(values = c(EY = "#e41a1c", M = "#377eb8")) +
  coord_cartesian(xlim = c(-1.2, 1.5), ylim = c(-1, 1.2))      # <- le zoom
fc4
ggsave("~/Documents/afc_rhopaloceres_zoom.png", plot = fc4,
       width = 10, height = 8, dpi = 300)

system("open ~/Documents") 
dir.create("~/Documents/Documents-Macbook Air de Lara/RAINET/Cours/ProjetFIM2/bd_MAEC66/Lara/GraphiqueACP", showWarnings = FALSE)
ggsave("~/Documents/Documents-Macbook Air de Lara/RAINET/Cours/ProjetFIM2/bd_MAEC66/Lara/GraphiqueACP", plot = fc4,
       width = 10, height = 8, dpi = 300)
`file.exists("Lara/GraphiqueACP")`

dossier <- "/Users/larapalomba/Documents/Documents - MacBook Air de Lara/RAINET/Cours /Projet FI M2/bd_MAEC66/Lara/Graphique ACP"
file.exists(dossier) 
ggsave(file.path(dossier, "afc_rhopaloceres_zoom.png"), plot = fc4,
       width = 10, height = 8, dpi = 300)