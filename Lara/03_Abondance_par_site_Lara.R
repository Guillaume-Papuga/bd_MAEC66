##########ABONDANCE PAR SITE##########
# Abondance des espèces par site (avifaune, rhopalocères, orthoptères)
library(ggplot2)
library(dplyr)

dossier <- "data/raw/datas_2025/faune/"   # à lancer depuis le projet bd_MAEC66
sortie  <- "graphiques_abondance"
dir.create(sortie, showWarnings = FALSE)

lire <- function(fichier, sep) {
  read.table(paste0(dossier, fichier), sep = sep, header = TRUE, quote = "\"",
             fill = TRUE, comment.char = "", check.names = FALSE,
             colClasses = "character")}

oiseaux <- lire("FRNC_MAEC_2025_AVIFAUNE.csv", ";")
ortho   <- lire("FRNC_MAEC_2025_ORTHOPTERES.csv", ",")
rhop    <- lire("FRNC_MAEC_2025_RHOPALOCERES.csv", ";")
stopifnot(nrow(oiseaux) == 399, nrow(ortho) == 236, nrow(rhop) == 607)   # toutes les lignes lues

# Rhopalocères : la latitude et la longitude à virgule sont coupées en deux,
# tout est décalé de 2 colonnes et l'effectif se trouve dans la 17e colonne.
stopifnot(all(rhop[[11]] == "42"), all(rhop[[13]] %in% c("1", "2", "3")))

preparer <- function(ref, espece, nombre, groupe) {
  data.frame(ref = ref, espece = gsub("_", " ", trimws(espece)),
             nombre = as.numeric(nombre), groupe = groupe)}

tout <- bind_rows(
  preparer(oiseaux$ref_placette, oiseaux$Nom_scientifique, oiseaux$Nombre, "Avifaune"),
  preparer(rhop$ref_placette,    rhop$Nom_scientifique,    rhop[[17]],     "Rhopalocères"),
  preparer(ortho$ref_placette,   ortho$Nom_scientifique,   ortho$Nombre,   "Orthoptères")
)
stopifnot(!anyNA(tout$nombre))

# ref_placette = SITE_M1 (mesure) ou SITE_T1 (témoin)
tout <- tout %>%
  mutate(site = sub("_.*", "", ref),
         modalite = ifelse(grepl("_M", ref), "Mesure", "Témoin"))

abondance <- tout %>%
  filter(nombre > 0) %>%                # retire les relevés sans papillon
  group_by(site, groupe, espece, modalite) %>%
  summarise(effectif = sum(nombre), .groups = "drop")

for (s in sort(unique(abondance$site))) {
  d <- filter(abondance, site == s)
  n_max <- max(table(unique(d[c("groupe", "espece")])$groupe))
  
  g <- ggplot(d, aes(effectif, reorder(espece, effectif, sum), fill = modalite)) +
    geom_col() +
    facet_wrap(~ groupe, scales = "free") +
    scale_fill_manual(values = c("Mesure" = "#1b9e77", "Témoin" = "#d95f02")) +
    labs(title = paste("Abondance des espèces - site", s),
         x = "Nombre d'individus (cumul des relevés)", y = NULL, fill = NULL) +
    theme_bw(base_size = 11) +
    theme(axis.text.y = element_text(face = "italic"), legend.position = "top")
  
  ggsave(file.path(sortie, paste0("abondance_", s, ".png")), g,
         width = 16, height = max(6, 0.22 * n_max + 2), dpi = 150)}
list.files("graphiques_abondance")
system("open graphiques_abondance")
