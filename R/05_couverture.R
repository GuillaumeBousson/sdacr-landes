# Axe 3 – Couverture opérationnelle.
#
# Pour chaque carreau habité : temps de trajet théorique depuis le centre le plus
# proche, puis depuis le deuxième (utile quand le premier est déjà engagé).
# On lit ensuite ces temps à travers trois populations : les habitants, les
# 80 ans et plus (gros consommateurs de secours à personne) et la population
# estivale théorique.

source("R/fonctions_communes.R")
source("R/fonctions_reseau.R")

reseau <- readRDS(FICHIER_RESEAU)
ratt <- readRDS(file.path(DOSSIER_PREP, "rattachements.rds"))
communes <- lire_communes()
carreaux <- lire_carreaux()
casernes <- lire_casernes()

src <- ratt$casernes[match(casernes$centre, ratt$casernes$centre)]
dst <- ratt$carreaux[match(carreaux$id, ratt$carreaux$id)]
M <- temps_trajet(reseau, src, dst)
rownames(M) <- casernes$centre
saveRDS(M, file.path(DOSSIER_PREP, "matrice_temps.rds"))

pp <- plus_proches(M, casernes$centre)
carreaux <- cbind(carreaux, pp)
carreaux$delai_arrivee <- carreaux$temps_1 + DELAI_TRAITEMENT_ALERTE + DELAI_MOBILISATION
carreaux$classe_temps <- cut(carreaux$temps_1, CLASSES_TEMPS, LIBELLES_TEMPS, right = FALSE)
st_write(carreaux, file.path(DOSSIER_PREP, "couverture.gpkg"), "carreaux", quiet = TRUE, delete_layer = TRUE)

# ---------------------------------------------------------------------------
# 1. Indicateurs départementaux
populations <- list(
  "Habitants" = carreaux$population,
  "80 ans et plus" = carreaux$pop_80_plus,
  "Population estivale théorique" = carreaux$population_estivale
)
couverture <- rbindlist(lapply(names(populations), function(p) {
  w <- populations[[p]]
  data.table(population = p, seuil = SEUILS_TRAJET,
             part_1er_centre = part_couverte(carreaux$temps_1, w),
             part_2e_centre = part_couverte(carreaux$temps_2, w),
             effectif_au_dela = sapply(SEUILS_TRAJET, function(s) sum(w[carreaux$temps_1 > s])))
}))
ecrire_table(couverture, "couverture_departement")

moy <- function(t, w) sum(t * w) / sum(w)
cat(sprintf(paste0(
  "Temps de trajet moyen (pondéré par la population) : %s min ; médian au carreau : %s min.\n",
  "Habitants à plus de %d min de trajet : %s (%s).\n",
  "Habitants à plus de 15 min : %s (%s). Plus de 20 min : %s.\n",
  "Délai d'arrivée moyen avec %d min d'alerte et de mobilisation : %s min.\n"),
  nb(moy(carreaux$temps_1, carreaux$population), 1), nb(median(carreaux$temps_1), 1),
  SEUIL_REFERENCE, nb(sum(carreaux$population[carreaux$temps_1 > SEUIL_REFERENCE])),
  pct(1 - part_couverte(carreaux$temps_1, carreaux$population, SEUIL_REFERENCE)),
  nb(sum(carreaux$population[carreaux$temps_1 > 15])),
  pct(1 - part_couverte(carreaux$temps_1, carreaux$population, 15)),
  nb(sum(carreaux$population[carreaux$temps_1 > 20])),
  DELAI_TRAITEMENT_ALERTE + DELAI_MOBILISATION,
  nb(moy(carreaux$delai_arrivee, carreaux$population), 1)))

# ---------------------------------------------------------------------------
# 2. Par commune
dt <- as.data.table(st_drop_geometry(carreaux))
par_commune <- dt[, .(
  population = sum(population),
  temps_moyen = sum(temps_1 * population) / sum(population),
  temps_max = max(temps_1),
  temps_moyen_2e = sum(temps_2 * population) / sum(population),
  part_hors_objectif = sum(population[temps_1 > SEUIL_REFERENCE]) / sum(population),
  pop_80_plus = sum(pop_80_plus),
  population_estivale = sum(population_estivale),
  centre_principal = names(which.max(tapply(population, centre_1, sum)))
), by = code_commune]
par_commune[, nom := communes$nom[match(code_commune, communes$code)]]
setcolorder(par_commune, c("code_commune", "nom"))
ecrire_table(par_commune[order(-temps_moyen)], "couverture_communes")
saveRDS(par_commune, file.path(DOSSIER_PREP, "couverture_communes.rds"))

# ---------------------------------------------------------------------------
# 3. Par centre : secteur de premier appel théorique
par_centre <- dt[, .(
  carreaux = .N,
  population_defendue = sum(population),
  population_estivale = sum(population_estivale),
  pop_80_plus = sum(pop_80_plus),
  temps_moyen = sum(temps_1 * population) / sum(population),
  temps_max = max(temps_1)
), by = .(centre = centre_1)]
# Population pour laquelle ce centre est le seul à respecter l'objectif de délai
seul <- dt[temps_1 <= SEUIL_REFERENCE & temps_2 > SEUIL_REFERENCE, .(population_dependante = sum(population)), by = .(centre = centre_1)]
par_centre <- merge(par_centre, seul, by = "centre", all.x = TRUE)
par_centre[is.na(population_dependante), population_dependante := 0]
par_centre[, ratio_estival := population_estivale / population_defendue]
ecrire_table(par_centre[order(-population_defendue)], "secteurs_premier_appel")
saveRDS(par_centre, file.path(DOSSIER_PREP, "secteurs.rds"))

# ---------------------------------------------------------------------------
# 4. Sensibilité aux vitesses retenues (+/- 15 %)
sens <- rbindlist(lapply(c(0.85, 1, 1.15), function(f) {
  t <- (M - outer(src$temps_approche, dst$temps_approche, "+")) / f +
       outer(src$temps_approche, dst$temps_approche, "+")
  t1 <- apply(t, 2, min)
  data.table(facteur_vitesse = f,
             temps_moyen = moy(t1, carreaux$population),
             part_dans_objectif = part_couverte(t1, carreaux$population, SEUIL_REFERENCE),
             part_moins_15 = part_couverte(t1, carreaux$population, 15))
}))
ecrire_table(sens, "sensibilite_vitesses")
print(sens)

# ---------------------------------------------------------------------------
# 5. Cartes et graphiques
contour <- contour_departement(communes)
etiquettes <- casernes[casernes$centre %in% c("Mont-de-Marsan", "Dax", "Biscarrosse", "Mimizan",
                                               "Aire-sur-l'Adour", "Capbreton", "Hagetmau", "Morcenx",
                                               "Pissos", "Gabarret", "Peyrehorade"), ]

# Pour la carte, on calcule aussi les temps sur une grille régulière de 500 m
# couvrant tout le département, habité ou non : c'est plus lisible que les
# carreaux habités, trop petits à cette échelle.
grille500 <- st_make_grid(contour, cellsize = 500, what = "centers")
grille500 <- st_sf(geometry = grille500[lengths(st_intersects(grille500, contour)) > 0])
osm <- file.path(DOSSIER_BRUT, "osm_landes.gpkg")
if ("eau" %in% st_layers(osm)$name) {
  eau <- st_read(osm, "eau", quiet = TRUE)
  grille500 <- grille500[lengths(st_intersects(grille500, eau)) == 0, ]
}
g_ratt <- rattacher(grille500, reseau)
grille500$temps <- apply(temps_trajet(reseau, src, g_ratt), 2, min)
xy <- st_coordinates(grille500)
grille_dt <- data.table(x = xy[, 1], y = xy[, 2], temps = grille500$temps)
grille_dt[, classe := cut(temps, CLASSES_TEMPS, LIBELLES_TEMPS, right = FALSE)]
saveRDS(grille_dt, file.path(DOSSIER_PREP, "grille_temps_500m.rds"))

carte_temps <- ggplot() +
  geom_tile(data = grille_dt, aes(x, y, fill = classe), width = 500, height = 500) +
  couche_eau(lire_eau()) +
  geom_sf(data = communes, fill = NA, colour = "white", linewidth = 0.12, alpha = 0.6) +
  geom_sf(data = contour, fill = NA, colour = "#3A3A3A", linewidth = 0.4) +
  geom_sf(data = casernes, shape = 21, fill = BLEU, colour = "white", size = 1.8, stroke = 0.4) +
  ggrepel::geom_text_repel(data = etiquettes, aes(geometry = geom, label = centre), stat = "sf_coordinates",
                           size = 2.6, colour = "#1B1B1B", min.segment.length = 0.2, seed = 1,
                           bg.color = "white", bg.r = 0.12, box.padding = 0.4) +
  scale_fill_manual(values = PALETTE_TEMPS, name = "Trajet depuis le centre le plus proche", drop = FALSE) +
  guides(fill = guide_legend(nrow = 1, title.position = "top")) +
  coord_sf(expand = FALSE) +
  labs(title = "Temps de trajet théorique depuis le centre le plus proche",
       subtitle = "Grille de 500 m, engin disponible, temps de route seul (hors alerte et mobilisation)",
       caption = "Sources : OpenStreetMap (réseau routier), SDIS 40 et OpenStreetMap (centres). Calculs de l'auteur.") +
  theme_carte() + theme(legend.position = "bottom")
enregistrer(carte_temps, "carte_temps_trajet", 16, 17)

# Courbes de couverture : part de chaque population atteinte en moins de t minutes
grille <- 0:25
courbes <- rbindlist(lapply(names(populations), function(p) {
  w <- populations[[p]]
  data.table(population = p, minutes = grille, part = part_couverte(carreaux$temps_1, w, grille))
}))
courbes2 <- data.table(population = "Habitants, si le 1er centre est engagé", minutes = grille,
                       part = part_couverte(carreaux$temps_2, carreaux$population, grille))
courbes <- rbind(courbes, courbes2)
g_courbes <- ggplot(courbes, aes(minutes, part, colour = population, linetype = population)) +
  geom_vline(xintercept = SEUIL_REFERENCE, colour = GRIS_CLAIR, linewidth = 0.6) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c("Habitants" = BLEU, "80 ans et plus" = ORANGE,
                                 "Population estivale théorique" = VERT,
                                 "Habitants, si le 1er centre est engagé" = ROUGE), name = NULL) +
  scale_linetype_manual(values = c("Habitants" = "solid", "80 ans et plus" = "solid",
                                   "Population estivale théorique" = "solid",
                                   "Habitants, si le 1er centre est engagé" = "22"), name = NULL) +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1), expand = c(0, 0)) +
  scale_x_continuous(breaks = seq(0, 25, 5), expand = c(0, 0)) +
  guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2)) +
  labs(title = "Part de la population atteinte en moins de t minutes de trajet",
       x = "Temps de trajet (minutes)", y = NULL,
       caption = "Temps de route théorique depuis le centre le plus proche (ou le deuxième, en pointillés).") +
  theme_sdacr()
enregistrer(g_courbes, "courbes_couverture", 17, 11)

# Secteurs de premier appel : on fusionne les carreaux par centre
secteurs <- aggregate(carreaux["population"], by = list(centre = carreaux$centre_1), FUN = sum)
carte_secteurs <- ggplot() +
  fond_carte(communes) +
  geom_sf(data = secteurs, fill = "#C9D6E3", colour = BLEU, linewidth = 0.25) +
  geom_sf(data = contour, fill = NA, colour = "#5A5A5A", linewidth = 0.35) +
  geom_sf(data = casernes, shape = 21, fill = BLEU, colour = "white", size = 1.6, stroke = 0.3) +
  labs(title = "Secteurs théoriques de premier appel",
       subtitle = "Chaque zone habitée est rattachée au centre qui l'atteint le plus vite",
       caption = "Le secteur réel dépend aussi des effectifs disponibles et du règlement opérationnel.") +
  theme_carte()
enregistrer(carte_secteurs, "carte_secteurs", 16, 19)
cat("Couverture calculée.\n")
