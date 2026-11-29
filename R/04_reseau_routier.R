# Construction du graphe routier, puis rattachement des centres et des carreaux.
# Sorties : data/prep/reseau.rds, data/prep/reseau_forestier.rds, data/prep/rattachements.rds

source("R/fonctions_communes.R")
source("R/fonctions_reseau.R")

osm <- file.path(DOSSIER_BRUT, "osm_landes.gpkg")
routes <- st_read(osm, "routes", quiet = TRUE)
routes <- st_cast(routes, "LINESTRING", warn = FALSE)

v_routes <- vitesse_troncon(routes$fclass, routes$maxspeed)
reseau <- construire_graphe(routes, v_routes, sens = routes$oneway)
saveRDS(reseau, FICHIER_RESEAU)
cat(sprintf("Réseau routier : %s tronçons, %s sommets, %s arcs (%s des sommets dans la composante principale).\n",
            nb(nrow(routes)), nb(vcount(reseau$graphe)), nb(ecount(reseau$graphe)),
            pct(mean(reseau$noeuds$principal))))

# Réseau « feux de forêt » : les routes plus les pistes forestières, parcourues
# par un camion-citerne feux de forêt à vitesse réduite.
VITESSE_PISTE <- 25
if ("pistes" %in% st_layers(osm)$name) {
  pistes <- st_cast(st_read(osm, "pistes", quiet = TRUE), "LINESTRING", warn = FALSE)
  pistes$maxspeed <- 0
  toutes <- rbind(routes[, c("fclass", "oneway", "maxspeed")], pistes[, c("fclass", "oneway", "maxspeed")])
  v <- c(v_routes, rep(VITESSE_PISTE, nrow(pistes)))
  # Sur une piste, le sens unique n'a pas de sens pour un engin de lutte
  sens <- c(routes$oneway, rep("B", nrow(pistes)))
  reseau_foret <- construire_graphe(toutes, v, sens = sens)
  saveRDS(reseau_foret, file.path(DOSSIER_PREP, "reseau_forestier.rds"))
  cat(sprintf("Réseau forestier : %s pistes ajoutées.\n", nb(nrow(pistes))))
} else {
  message("Couche des pistes absente : relancez R/01_telecharger_donnees.R pour l'ajouter.")
}

# Rattachement des centres et des carreaux au réseau routier
casernes <- lire_casernes(actives_seulement = FALSE)
carreaux <- lire_carreaux()
ratt <- list(
  casernes = cbind(data.table(centre = casernes$centre), rattacher(casernes, reseau)),
  carreaux = cbind(data.table(id = carreaux$id), rattacher(carreaux, reseau))
)
saveRDS(ratt, file.path(DOSSIER_PREP, "rattachements.rds"))

cat(sprintf("Rattachement : distance médiane d'un carreau à la route %s m, 95e centile %s m.\n",
            nb(median(ratt$carreaux$distance_m)), nb(quantile(ratt$carreaux$distance_m, 0.95))))
cat(sprintf("Centre le plus éloigné de son point de rattachement : %s (%s m).\n",
            ratt$casernes$centre[which.max(ratt$casernes$distance_m)], nb(max(ratt$casernes$distance_m))))

# Contrôle de vraisemblance : trajet entre les deux centres de secours principaux
i <- match(c("Mont-de-Marsan", "Dax"), ratt$casernes$centre)
t <- temps_trajet(reseau, ratt$casernes[i[1]], ratt$casernes[i[2]])
cat(sprintf("Contrôle : Mont-de-Marsan -> Dax en %s min.\n", nb(t[1, 1], 1)))
