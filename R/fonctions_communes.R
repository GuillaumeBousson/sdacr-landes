# Fonctions et réglages partagés par tous les scripts.

suppressPackageStartupMessages({
  library(data.table)
  library(sf)
  library(ggplot2)
  library(scales)
})

source("R/config.R")
for (d in c(DOSSIER_PREP, DOSSIER_SORTIES, DOSSIER_FIGURES, DOSSIER_TABLES)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# Les fichiers ouverts sous Windows et sous Linux doivent donner les mêmes résultats
options(stringsAsFactors = FALSE, scipen = 999)
suppressMessages(sf_use_s2(FALSE))

# --- Couleurs -------------------------------------------------------------
# Une teinte pour le SDIS, une teinte d'alerte, et des gris pour le reste.
ROUGE <- "#B3261E"     # alerte, délais longs
BLEU <- "#1F4E79"      # SDIS, référence
ORANGE <- "#D9822B"
VERT <- "#3C7A4A"
GRIS <- "#8A8F98"
GRIS_CLAIR <- "#D9DCE1"
FOND_CARTE <- "#F4F1EA"
BLEU_EAU <- "#D4E4F0"

# Échelle séquentielle des temps de trajet : clair = court, foncé = long
PALETTE_TEMPS <- c("#FFF3D6", "#F9C784", "#F08A4B", "#C8553D", "#7A1E1E")
CLASSES_TEMPS <- c(0, 5, 10, 15, 20, Inf)
LIBELLES_TEMPS <- c("moins de 5 min", "5 à 10 min", "10 à 15 min", "15 à 20 min", "plus de 20 min")

theme_sdacr <- function(base = 10) {
  theme_minimal(base_size = base) +
    theme(
      plot.title = element_text(face = "bold", size = base + 2, colour = "#1B1B1B"),
      plot.subtitle = element_text(colour = "#4A4A4A", margin = margin(b = 8)),
      plot.caption = element_text(colour = GRIS, size = base - 2, hjust = 0),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "top",
      legend.title = element_text(size = base - 1),
      plot.title.position = "plot",
      plot.caption.position = "plot"
    )
}

theme_carte <- function(base = 10) {
  theme_void(base_size = base) +
    theme(
      plot.title = element_text(face = "bold", size = base + 2),
      plot.subtitle = element_text(colour = "#4A4A4A", margin = margin(b = 6)),
      plot.caption = element_text(colour = GRIS, size = base - 2, hjust = 0),
      legend.position = "right",
      plot.background = element_rect(fill = "white", colour = NA),
      plot.title.position = "plot",
      plot.caption.position = "plot"
    )
}

enregistrer <- function(graphique, nom, largeur = 17, hauteur = 11) {
  f <- file.path(DOSSIER_FIGURES, paste0(nom, ".png"))
  ggsave(f, graphique, width = largeur, height = hauteur, units = "cm", dpi = 200, bg = "white")
  invisible(f)
}

ecrire_table <- function(x, nom) {
  fwrite(x, file.path(DOSSIER_TABLES, paste0(nom, ".csv")), sep = ";", dec = ",", bom = TRUE)
}

# --- Mise en forme des nombres --------------------------------------------
nb <- function(x, d = 0) format(round(x, d), big.mark = " ", decimal.mark = ",", nsmall = d, trim = TRUE)
pct <- function(x, d = 1) paste0(format(round(100 * x, d), decimal.mark = ",", nsmall = d, trim = TRUE), " %")

# Lit un nombre écrit à la française ("1 234", "1 234,5") ou avec des espaces insécables
lire_nombre <- function(x) {
  x <- gsub("[^0-9,.-]", "", as.character(x))
  suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
}

# --- Données de base ------------------------------------------------------
lire_communes <- function() st_read(file.path(DOSSIER_PREP, "territoire.gpkg"), "communes", quiet = TRUE)
lire_carreaux <- function() st_read(file.path(DOSSIER_PREP, "territoire.gpkg"), "carreaux", quiet = TRUE)
lire_casernes <- function(actives_seulement = TRUE) {
  cs <- st_read(file.path(DOSSIER_PREP, "territoire.gpkg"), "casernes", quiet = TRUE)
  if (actives_seulement) cs <- cs[cs$actif, ]
  cs
}
contour_departement <- function(communes = lire_communes()) {
  st_as_sf(data.frame(nom = NOM_DEPARTEMENT), geometry = st_union(communes))
}

# Fond commun des cartes : contour du département et limites communales discrètes
fond_carte <- function(communes) {
  list(
    geom_sf(data = communes, fill = FOND_CARTE, colour = "white", linewidth = 0.15),
    geom_sf(data = contour_departement(communes), fill = NA, colour = "#5A5A5A", linewidth = 0.35)
  )
}

# Plans d'eau (lacs et étangs) pour l'habillage des cartes
lire_eau <- function() {
  osm <- file.path(DOSSIER_BRUT, "osm_landes.gpkg")
  if (!"eau" %in% st_layers(osm)$name) return(NULL)
  eau <- st_read(osm, "eau", quiet = TRUE)
  suppressWarnings(st_intersection(eau, st_union(lire_communes())))
}
couche_eau <- function(eau) if (is.null(eau)) NULL else geom_sf(data = eau, fill = BLEU_EAU, colour = NA)
