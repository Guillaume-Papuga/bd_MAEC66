##########AFC
avifaune <- read.csv("C:/Users/pierr/Desktop/bd_MAEC66/data/processed/d.avifaune.csv")
placettes <- read.csv("C:/Users/pierr/Desktop/bd_MAEC66/data/processed/d.placettes.csv")
library(ade4)
library(factoextra)
library(FactoMineR)
library(factoextra)
library(ggplot2)
names(avifaune)


avi.env <- avifaune %>%
  select(ref_placette) %>%
  distinct() %>%
  left_join(
    placettes %>%
      select(ref_placette, altitude, modalite, reserve),
    by = "ref_placette"
  ) %>%
  select(ref_placette, altitude, modalite, reserve) %>%
  arrange(ref_placette)

avi.sp <- avifaune[,c(1,4,16)]
rownames(avi.env)= avi.env$ref_placette
avi.sp <- avi.sp %>%
  pivot_wider(id_cols = ref_placette,           # une seule ligne par placette
              names_from = Nom_scientifique,    # espèces en colonnes
              values_from = Nombre,             # abondance
              values_fn = ~ sum(.x, na.rm = TRUE),   # additionne les observations
              values_fill = 0) %>%
  as.data.frame()

rownames(avi.sp) <- avi.sp$ref_placette
avi.sp$ref_placette <- NULL

colnames(avi.sp) <- sub("^(.)[^ ]*\\s+", "\\1. ", colnames(avi.sp))
any(duplicated(colnames(avi.sp)))

###AFC - Avifaune
afc.avi.1<-dudi.coa(avi.sp,scannf = F, nf = 3)


## représentations graphiques :
fc1 <- fviz_ca(afc.avi.1,col.row = "darkblue",col.col = "darkgreen",
               title = "AFC - Avifaune")
fc1


# Groupes déduits des noms de placettes (à adapter si besoin)
coord <- as.data.frame(get_ca_row(afc.avi.1)$coord[, 1:2])
names(coord) <- c("Dim1", "Dim2")
coord$Reserve  <- sub("_.*", "", rownames(coord))                  # EY, M, N, PM, PY
coord$Modalite <- substr(sub(".*_", "", rownames(coord)), 1, 1)    # M ou T

fc2 <- fviz_ca(afc.avi.1, col.row = "darkblue", col.col = "darkgreen",
               title = "AFC - Avifaune", invisible = "row") +
  stat_ellipse(data = coord, aes(Dim1, Dim2, group = Reserve),
               type = "t", level = 0.8, inherit.aes = FALSE) +
  geom_point(data = coord, aes(Dim1, Dim2, colour = Modalite),
             size = 3, inherit.aes = FALSE)
fc2




##########################S
avi.sp2  <- avi.sp[!grepl("^(PY|N|PM)_", rownames(avi.sp)), ]
avi.sp2  <- avi.sp2[, colSums(avi.sp) > 0]          # retire les espèces absentes des 2 réserves restantes
avi.env2 <- avi.env[!grepl("^(PY|N|PM)_", avi.env$ref_placette), ]
### <<<

###AFC - Avifaune
afc.avi.2<-dudi.coa(avi.sp2,scannf = F, nf = 3)


## représentations graphiques :
fc3 <- fviz_ca(afc.avi.2,col.row = "darkblue",col.col = "darkgreen",
               title = "AFC - Avifaune")
fc3

# 1. Reconstruire coord2 proprement, avec la colonne Site
coord2 <- as.data.frame(get_ca_row(afc.avi.2)$coord[, 1:2])
names(coord2) <- c("Dim1", "Dim2")
coord2$Site     <- rownames(coord2)
coord2$Reserve  <- sub("_.*", "", coord2$Site)
coord2$Modalite <- substr(sub(".*_", "", coord2$Site), 1, 1)

head(coord2)   # vérifier que Site contient bien EY_M1, EY_M2, etc.

# 2. Graphique
fc4 <- fviz_ca(afc.avi.2, col.row = "#00008B", col.col = "darkgreen",
               repel = TRUE, invisible = "row",
               title = "AFC - Avifaune EY-M") +
  stat_ellipse(data = coord2, aes(Dim1, Dim2, group = Modalite, linetype = Modalite),
               type = "t", level = 0.8, inherit.aes = FALSE) +
  geom_point(data = coord2, aes(Dim1, Dim2, colour = Reserve, shape = Modalite),
             size = 3, inherit.aes = FALSE) +
  ggrepel::geom_text_repel(data = coord2, aes(Dim1, Dim2, label = Site, colour = Reserve),
                           size = 3.5, fontface = "bold", show.legend = FALSE,
                           max.overlaps = Inf, inherit.aes = FALSE) +
  scale_colour_manual(values = c(EY = "#e41a1c", M = "#377eb8"))

fc4
##################################Plantes
bota <- read.csv("C:/Users/pierr/Desktop/bd_MAEC66/data/processed/d.bota_quad.csv")
