#######################################################
# Project : MAEC Réserves naturelles catalanes
# Script : 14_Analyses_multivariees_AFC
# Analyses multivariées
# Author : Mica Sanson
# Last update : 15 décembre 2026
#######################################################

source("01_package_mica.R")

#####
#ORTHOPTERES AFC
#####

#préparation des données

# Matrice environnement : Il faut récupérer altitude des placettes dans d.placettes

orth.env <- d.orth %>%
  select(ref_placette, Vent, Nebulosite) %>% #conserve que colonnes env de d.orth
  distinct() %>%
  left_join(
    d.placettes %>%
      select(ref_placette, altitude, modalite, reserve), #ajoute ça de d.placettes
    by = "ref_placette"
  ) %>%
  select(ref_placette, altitude, modalite, reserve) %>%
  arrange(ref_placette) #trie dans cet ordre là

View(orth.env)

# Matrice espèces
orth.sp <- d.orth %>%
  select(ref_placette, Nom_scientifique, Nombre) %>%
  pivot_wider(
    names_from = Nom_scientifique,
    values_from = Nombre,
    values_fill = 0
  ) %>%
  arrange(ref_placette)

# Réduction des noms scientifiques
noms <- colnames(orth.sp)
noms_courts <- sub("^([A-Za-z]{3})[^ ]*\\s+([A-Za-z]{3})[^ ]*.*", "\\1.\\2", noms)

# On conserve les noms complets en cas de doublons
doublons <- duplicated(noms_courts) | duplicated(noms_courts, fromLast = TRUE)
noms_courts[doublons] <- noms[doublons]

colnames(orth.sp) <- noms_courts

# Vérification
any(duplicated(colnames(orth.sp)))

View(orth.sp)

# Définir les noms des lignes en commun dans les 2 matrices environnement et espèces
rownames(orth.env) <- orth.env$ref_placette
rownames(orth.sp) <- orth.sp$ref_placette

head(rownames(orth.env))
head(rownames(orth.sp))

# check que chaque table env esp est ok compatible pour l'AFC

identical(
  rownames(orth.env),
  rownames(orth.sp)
)

### AFC !!!

afc.orth<-dudi.coa(orth.sp,scannf = F, nf = 3)


## représentations graphiques :
fc1 <- fviz_ca(afc.orth,col.row = "darkblue",col.col = "darkgreen",
               title = "AFC - Orthoptères")
fc1

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "AFC", "fc1.png"),
  plot = fc1,
  width = 8,
  height = 6,
  dpi = 300
)

fc2 <-fviz_ca_row(afc.orth,col.row = "darkblue",col.col = "darkgreen",
              title = "AFC - Orthoptères : placettes")

fc2

# SAUVEGARDE OUTPUTS mica
ggsave(filename = here::here("outputs mica", "AFC", "fc2.png"),
  plot = fc2,width = 8,height = 6,dpi = 300)

fc3 <- fviz_screeplot(afc.orth, addlabels = TRUE,
                      title = "Eboulis des variances de l'AFC (AFC 1)",
                      xlab = "Dimensions (= composantes)",
                      ylab = "% d'inertie expliquée")
fc3



coord_orth <- as.data.frame(afc.orth$li) #recupere identifiants placettes avec li
coord_orth$modalite <- orth.env$modalite #ajout des modalites dans l'aFC

fc4 <- fc1 + #ajout des ellipses par modalites
  stat_ellipse(
    data = coord_orth,
    aes(x = Axis1, y = Axis2,
        group = modalite, color = modalite),
    level = 0.95,
    linewidth = 1
  )

fc4

ggsave(filename = here::here("outputs mica", "AFC", "fc4.png"),
       plot = fc4,width = 8,height = 6,dpi = 300)

coord_orth <- as.data.frame(afc.orth$li) #recupere identifiants placettes avec li
coord_orth$reserve <- orth.env$reserve #ajout des modalites dans l'aFC

fc5 <- fc1 + #ajout des ellipses par modalites
  stat_ellipse(
    data = coord_orth,
    aes(x = Axis1, y = Axis2,
        group = reserve, color = reserve),
    level = 0.95,
    linewidth = 1
  )

fc5

ggsave(filename = here::here("outputs mica", "AFC", "fc5.png"),
       plot = fc5,width = 8,height = 6,dpi = 300)


















### AFC SANS Prats

# Suppression de la réserve de Prats
orth.env_noprats <- orth.env %>%
  filter(reserve != "Prats")

orth.sp_noprats <- orth.sp %>%
  filter(ref_placette %in% orth.env_noprats$ref_placette)

# Ajout des références des placettes comme noms de lignes
orth.sp_noprats <- as.data.frame(orth.sp_noprats)
rownames(orth.sp_noprats) <- orth.sp_noprats$ref_placette
orth.sp_noprats$ref_placette <- NULL

# Calcul AFC sans Prats
afc.orth_noprats <- dudi.coa(orth.sp_noprats, scannf = FALSE, nf = 3)

# Graphique
afcnoprats <- fviz_ca(afc.orth_noprats, col.row = "darkblue", col.col = "darkgreen",
                      title = "AFC - Orthoptères (sans la réserve de Prats)")

afcnoprats





# AFC sans prats avec les ellipses
coord_orth_noprats <- as.data.frame(afc.orth_noprats$li)
coord_orth_noprats$ref_placette <- rownames(coord_orth_noprats)

coord_orth_noprats <- coord_orth_noprats %>%
  left_join(
    orth.env_noprats %>% select(ref_placette, modalite, reserve),
    by = "ref_placette"
  )


# AFC sans Prats : ellipses par modalités
fc4_noprats <- afcnoprats +
  stat_ellipse(
    data = coord_orth_noprats,
    aes(x = Axis1, y = Axis2,
        group = modalite, color = modalite),
    level = 0.95,
    linewidth = 1
  )

fc4_noprats

ggsave(filename = here::here("outputs mica", "AFC", "fc4_noprats.png"),
       plot = fc4_noprats, width = 8, height = 6, dpi = 300)


# AFC sans Prats : ellipses par réserve
fc5_noprats <- afcnoprats +
  stat_ellipse(
    data = coord_orth_noprats,
    aes(x = Axis1, y = Axis2,
        group = reserve, color = reserve),
    level = 0.95,
    linewidth = 1
  )

fc5_noprats

ggsave(filename = here::here("outputs mica", "AFC", "fc5_noprats.png"),
       plot = fc5_noprats, width = 8, height = 6, dpi = 300)














# AFC sans prats, gradient d'altitude
coord_orth <- as.data.frame(afc.orth$li)

coord_orth$ref_placette <- rownames(coord_orth)

coord_orth$modalite <- orth.env_noprats$modalite[match(coord_orth$ref_placette, orth.env_noprats$ref_placette)]

coord_orth$altitude <- orth.env_noprats$altitude[match(coord_orth$ref_placette, orth.env_noprats$ref_placette)]


# Graphique AFC - Avec les couleurs et légendes de Lara pour être raccord !
afcnoprats_alt <- fviz_ca(afc.orth,
                      col.row = "#00008B",
                      col.col = "darkgreen",
                      repel = TRUE,
                      invisible = "row",
                      title = "AFC - Orthoptères (sans Prats)") +
  geom_point(data = coord_orth,
             aes(Axis1, Axis2, colour = altitude, shape = modalite),
             size = 3) +
  geom_text(data = coord_orth,
            aes(Axis1, Axis2, label = ref_placette),
            size = 3.5, show.legend = FALSE) +
  scale_colour_gradient(low = "lightblue", high = "darkred",
                        name = "Altitude (m)") +
  labs(shape = "Modalité", linetype = "Modalité")

afcnoprats_alt

# SAUVEGARDE OUTPUTS mica
ggsave(filename = here::here("outputs mica", "AFC", "afcnoprats_alt.png"),
  plot = afcnoprats_alt,width = 8,height = 6,dpi = 300)























### AFC SANS PRATS, NOHEDES ni PY

# Matrice environnement
orth.env_manteyne <- orth.env %>%
  filter(!reserve %in% c("Prats", "Nohedes", "Py"))

# Matrice espèces
orth.sp_manteyne <- orth.sp %>%
  filter(ref_placette %in% orth.env_manteyne$ref_placette) %>%
  arrange(ref_placette)

# Mettre les noms des placettes pour les points sites
orth.sp_manteyne_afc <- orth.sp_manteyne %>%
  select(-ref_placette)

rownames(orth.sp_manteyne_afc) <- orth.sp_manteyne$ref_placette

# AFC
afc.orth_manteyne <- dudi.coa(orth.sp_manteyne_afc,
                              scannf = FALSE, nf = 3)

## Représentation graphique
fc_manteyne <- fviz_ca(afc.orth_manteyne,
                       col.row = "darkblue",
                       col.col = "darkgreen",
                       repel = TRUE,
                       title = "AFC - Orthoptères (sans Prats, Noehedes et Py)")

fc_manteyne

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "AFC", "fc_manteyne.png"),
  plot = fc_manteyne,
  width = 8,
  height = 6,
  dpi = 300
)



# Coordonnées des placettes et ajout des variables
coord_orth <- as.data.frame(afc.orth_manteyne$li)

coord_orth$ref_placette <- rownames(coord_orth)

coord_orth$modalite <- orth.env_manteyne$modalite[
  match(coord_orth$ref_placette, orth.env_manteyne$ref_placette)
]

coord_orth$reserve <- orth.env_manteyne$reserve[
  match(coord_orth$ref_placette, orth.env_manteyne$ref_placette)
]


# Graphique AFC avec ellipses, points et noms des placettes
fc4_manteyne <- fviz_ca(afc.orth_manteyne,col.row = "darkblue",col.col = "darkgreen",repel = TRUE,
                        invisible = "row",
                        title = "AFC - Orthoptères (sans Prats, Noehedes et Py)") +
  stat_ellipse(data = coord_orth,aes(Axis1, Axis2, group = modalite, linetype = modalite),type = "t", level = 0.8) +
  geom_point(data = coord_orth,aes(Axis1, Axis2, colour = reserve, shape = modalite),size = 3) +
  geom_text(data = coord_orth,
            aes(Axis1, Axis2, label = ref_placette, colour = reserve),
            size = 3.5, fontface = "bold", show.legend = FALSE) +
  scale_colour_brewer(palette = "Set1", name = "Réserve") +
  labs(shape = "Modalité", linetype = "Modalité")

fc4_manteyne

# SAUVEGARDE OUTPUTS mica
ggsave(
  filename = here::here("outputs mica", "AFC", "fc4_manteyne.png"),
  plot = fc4_manteyne,
  width = 8,
  height = 6,
  dpi = 300
)























#####
# FLORE AFC
#####

# 1. Préparation des données

# Classes de recouvrement converties en % (milieu de classe)
# 1 = 0-10, 2 = 10-30, 3 = 30-50, 4 = 50-70, 5 = >70 % ; i, r, + = classe 0-10 %
conv_rec <- c("i" = 0.1, "r" = 0.5, "+" = 1,
              "1" = 5, "2" = 20, "3" = 40, "4" = 60, "5" = 85)

d.bota_quad <- d.bota_quad %>%
  mutate(recouvrement = trimws(as.character(recouvrement)),
         recouvrement = ifelse(recouvrement == "11", "4", recouvrement),  # coquille de saisie
         rec_num = unname(conv_rec[recouvrement]))

# Matrice environnement
flore.env <- d.bota_quad %>%
  distinct(ref_placette) %>%
  left_join(d.placettes %>% select(ref_placette, altitude, modalite, reserve),
            by = "ref_placette") %>%
  arrange(ref_placette)

# Matrice espèces (max du recouvrement en cas de doublon placette x espèce)
flore.sp <- d.bota_quad %>%
  group_by(ref_placette, espece) %>%
  summarise(rec = max(rec_num), .groups = "drop") %>%
  pivot_wider(names_from = espece, values_from = rec, values_fill = 0) %>%
  arrange(ref_placette)

flore.sp  <- flore.sp  %>% column_to_rownames("ref_placette")
flore.env <- flore.env %>% column_to_rownames("ref_placette")

# Noms d'espèces raccourcis : "Genre espèce" -> "Gen.esp"
raccourcir <- function(x) {
  x <- gsub("\\b(gr|sp|spp|subsp|ssp|var)\\b\\.?", "", x, perl = TRUE)
  x <- trimws(gsub("\\s+", " ", x))
  sapply(strsplit(x, " "), function(m) {
    paste0(substr(m[1], 1, 3), ".", if (length(m) > 1) substr(m[2], 1, 3) else "sp")
  })
}

noms_complets <- colnames(flore.sp)
colnames(flore.sp) <- make.unique(raccourcir(noms_complets), sep = "_")
correspondance <- data.frame(nom_complet = noms_complets, nom_court = colnames(flore.sp))

# Retrait des lignes et colonnes vides
flore.sp  <- flore.sp[rowSums(flore.sp) > 0, colSums(flore.sp) > 0]
flore.env <- flore.env[rownames(flore.sp), ]


#### 2. AFC toutes réserves ####

afc.flore <- dudi.coa(flore.sp, scannf = FALSE, nf = 2)

ff1 <- fviz_ca_biplot(afc.flore, repel = FALSE,
                      col.row = "darkblue", col.col = "darkgreen",
                      shape.row = 19, shape.col = 17,
                      title = "AFC - Flore")
ff1
ggsave(here::here("outputs mica", "AFC", "ff1.png"),
       plot = ff1, width = 8, height = 6, dpi = 300)

coord_flore <- as.data.frame(afc.flore$li)
coord_flore$modalite <- flore.env$modalite
coord_flore$reserve  <- flore.env$reserve

# Ellipses par modalité
ff4 <- ff1 +
  stat_ellipse(data = coord_flore,
               aes(x = Axis1, y = Axis2, group = modalite, color = modalite),
               level = 0.95, linewidth = 1)
ff4
ggsave(here::here("outputs mica", "AFC", "ff4.png"),
       plot = ff4, width = 8, height = 6, dpi = 300)

# Ellipses par réserve
ff5 <- ff1 +
  stat_ellipse(data = coord_flore,
               aes(x = Axis1, y = Axis2, group = reserve, color = reserve),
               level = 0.95, linewidth = 1)
ff5
ggsave(here::here("outputs mica", "AFC", "ff5.png"),
       plot = ff5, width = 8, height = 6, dpi = 300)


#### 3. AFC sans Prats, Nohedes ni Py ####

flore.env_manteyne <- flore.env %>%
  mutate(ref_placette = rownames(.)) %>%
  filter(!reserve %in% c("Prats", "Nohedes", "Py"))

flore.sp_manteyne <- flore.sp[flore.env_manteyne$ref_placette, ]
flore.sp_manteyne <- flore.sp_manteyne[rowSums(flore.sp_manteyne) > 0,
                                       colSums(flore.sp_manteyne) > 0]
flore.env_manteyne <- flore.env_manteyne %>%
  filter(ref_placette %in% rownames(flore.sp_manteyne))

afc.flore_manteyne <- dudi.coa(flore.sp_manteyne, scannf = FALSE, nf = 3)

ff_manteyne <- fviz_ca(afc.flore_manteyne,
                       col.row = "darkblue", col.col = "darkgreen",
                       repel = TRUE,
                       title = "AFC - Flore (sans Prats, Nohedes et Py)")
ff_manteyne
ggsave(here::here("outputs mica", "AFC", "ff_manteyne.png"),
       plot = ff_manteyne, width = 8, height = 6, dpi = 300)

# Coordonnées des placettes et variables
coord_manteyne <- as.data.frame(afc.flore_manteyne$li)
coord_manteyne$ref_placette <- rownames(coord_manteyne)
coord_manteyne$modalite <- flore.env_manteyne$modalite[
  match(coord_manteyne$ref_placette, flore.env_manteyne$ref_placette)]
coord_manteyne$reserve <- flore.env_manteyne$reserve[
  match(coord_manteyne$ref_placette, flore.env_manteyne$ref_placette)]

# Fond commun : espèces seules, placettes redessinées par-dessus
base_manteyne <- fviz_ca(afc.flore_manteyne,
                         col.row = "darkblue", col.col = "darkgreen",
                         repel = TRUE, invisible = "row",
                         title = "AFC - Flore (sans Prats, Nohedes et Py)")

couches_placettes <- list(
  geom_point(data = coord_manteyne,
             aes(Axis1, Axis2, colour = reserve, shape = modalite), size = 3),
  geom_text(data = coord_manteyne,
            aes(Axis1, Axis2, label = ref_placette, colour = reserve),
            size = 3.5, fontface = "bold", show.legend = FALSE),
  scale_colour_brewer(palette = "Set1", name = "Réserve")
)

# Ellipses par modalité
ff4_manteyne <- base_manteyne +
  stat_ellipse(data = coord_manteyne,
               aes(Axis1, Axis2, group = modalite, linetype = modalite),
               type = "t", level = 0.8) +
  couches_placettes +
  labs(shape = "Modalité", linetype = "Modalité")
ff4_manteyne
ggsave(here::here("outputs mica", "AFC", "ff4_manteyne.png"),
       plot = ff4_manteyne, width = 8, height = 6, dpi = 300)

# Ellipses par réserve
ff5_manteyne <- base_manteyne +
  stat_ellipse(data = coord_manteyne,
               aes(Axis1, Axis2, group = reserve, colour = reserve),
               type = "t", level = 0.8, linewidth = 1) +
  couches_placettes +
  labs(shape = "Modalité")
ff5_manteyne
ggsave(here::here("outputs mica", "AFC", "ff5_manteyne.png"),
       plot = ff5_manteyne, width = 8, height = 6, dpi = 300)