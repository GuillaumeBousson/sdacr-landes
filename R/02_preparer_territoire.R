# Préparation du territoire : communes, population au carreau de 200 m,
# population estivale et implantation des centres d'incendie et de secours.
# Sortie : data/prep/territoire.gpkg (couches communes, carreaux, casernes)

source("R/fonctions_communes.R")
SORTIE <- file.path(DOSSIER_PREP, "territoire.gpkg")
if (file.exists(SORTIE)) file.remove(SORTIE)

# ---------------------------------------------------------------------------
# 1. Communes
communes <- st_read(file.path(DOSSIER_BRUT, "communes_landes.geojson"), quiet = TRUE)
communes <- st_transform(communes[, c("code", "nom", "population", "surface")], CRS_L93)
communes$surface_km2 <- as.numeric(st_area(communes)) / 1e6
communes$surface <- NULL

# Résidences secondaires (recensement 2022) et hébergements marchands (Insee 2023)
rp <- fread(file.path(DOSSIER_BRUT, "serie_historique_landes.csv"), colClasses = c(CODGEO = "character"))
tour <- fread(file.path(DOSSIER_BRUT, "tourisme_landes.csv"), colClasses = c(CODGEO = "character"))
num <- function(x) { x <- suppressWarnings(as.numeric(x)); fifelse(is.na(x), 0, x) }
tour[, lits_marchands := LITS_PAR_CHAMBRE_HOTEL * num(HTCH23) +
                         LITS_PAR_EMPLACEMENT_CAMPING * num(CPGE23) +
                         num(VVLIT23) + num(RTLIT23) + num(AJCSLIT23)]
communes$residences_secondaires <- num(rp$P22_RSECOCC[match(communes$code, rp$CODGEO)])
communes$lits_marchands <- num(tour$lits_marchands[match(communes$code, tour$CODGEO)])
communes$lits_touristiques <- LITS_PAR_RESIDENCE_SECONDAIRE * communes$residences_secondaires +
  communes$lits_marchands
# Population présente un jour de pleine saison, si tous les lits sont occupés :
# c'est un maximum théorique, pas une fréquentation observée.
communes$population_estivale <- communes$population + communes$lits_touristiques
communes$ratio_estival <- communes$population_estivale / pmax(communes$population, 1)

# ---------------------------------------------------------------------------
# 2. Carreaux de 200 m (Filosofi 2021)
car <- fread(file.path(DOSSIER_BRUT, "filosofi2021_200m_landes.csv"))
setnames(car, tolower(names(car)))
# L'identifiant contient l'angle sud-ouest du carreau en ETRS89-LAEA (EPSG:3035)
car[, nord := as.numeric(sub(".*N([0-9]+)E.*", "\\1", idcar_200m))]
car[, est := as.numeric(sub(".*E([0-9]+)$", "\\1", idcar_200m))]

carres <- lapply(seq_len(nrow(car)), function(i) {
  x <- car$est[i]; y <- car$nord[i]
  st_polygon(list(matrix(c(x, y, x + 200, y, x + 200, y + 200, x, y + 200, x, y), ncol = 2, byrow = TRUE)))
})
carreaux <- st_sf(
  id = car$idcar_200m,
  population_filosofi = car$ind,
  pop_65_79 = car$ind_65_79,
  pop_80_plus = car$ind_80p,
  menages_pauvres = car$men_pauv,
  menages = car$men,
  geometry = st_sfc(carres, crs = 3035)
)
carreaux <- st_transform(carreaux, CRS_L93)

# Rattachement à une commune : celle qui contient le centre du carreau,
# sinon la première commune landaise citée par l'Insee.
centres <- st_centroid(st_geometry(carreaux))
dedans <- st_intersects(centres, communes)
code_lcog <- vapply(car$lcog_geo, function(x) {
  n <- nchar(x); codes <- substring(x, seq(1, n, 5), seq(5, n, 5))
  codes[codes %in% communes$code][1]
}, character(1))
carreaux$code_commune <- ifelse(lengths(dedans) > 0,
                                communes$code[vapply(dedans, function(k) k[1], integer(1))],
                                code_lcog)

# Filosofi ne compte que les ménages fiscaux (pas les personnes en communauté) :
# on recale chaque commune sur sa population légale, en gardant la répartition fine.
somme <- tapply(carreaux$population_filosofi, carreaux$code_commune, sum)
coef <- communes$population[match(names(somme), communes$code)] / somme
carreaux$population <- carreaux$population_filosofi * coef[carreaux$code_commune]
carreaux$pop_80_plus <- carreaux$pop_80_plus * coef[carreaux$code_commune]
carreaux$pop_65_79 <- carreaux$pop_65_79 * coef[carreaux$code_commune]

# Lits touristiques répartis dans la commune au prorata des habitants
part <- carreaux$population / ave(carreaux$population, carreaux$code_commune, FUN = sum)
carreaux$lits_touristiques <- part * communes$lits_touristiques[match(carreaux$code_commune, communes$code)]
carreaux$population_estivale <- carreaux$population + carreaux$lits_touristiques

communes_sans_carreau <- setdiff(communes$code, carreaux$code_commune)
if (length(communes_sans_carreau) > 0) {
  message("Communes sans carreau habité : ", paste(communes_sans_carreau, collapse = ", "))
}

# ---------------------------------------------------------------------------
# 3. Centres d'incendie et de secours
ref <- fread("data/referentiel_casernes.csv", colClasses = c(osm_id = "character"), encoding = "UTF-8")
osm <- st_read(file.path(DOSSIER_BRUT, "osm_landes.gpkg"), "casernes_osm", quiet = TRUE)
osm$osm_id <- as.character(osm$osm_id)
absents <- setdiff(ref$osm_id, osm$osm_id)
if (length(absents) > 0) {
  warning("Centres du référentiel introuvables dans OpenStreetMap : ",
          paste(ref$centre[ref$osm_id %in% absents], collapse = ", "))
}
casernes <- merge(osm[, "osm_id"], ref, by = "osm_id")
casernes$actif <- casernes$actif == "oui"
casernes$cite_par_sdis <- casernes$cite_par_sdis == "oui"
casernes$code_commune <- communes$code[vapply(st_intersects(casernes, communes),
                                              function(k) if (length(k)) k[1] else NA_integer_, integer(1))]
casernes$commune <- communes$nom[match(casernes$code_commune, communes$code)]
casernes <- casernes[order(casernes$centre), c("centre", "commune", "code_commune", "cite_par_sdis", "actif", "remarque", "osm_id")]

# ---------------------------------------------------------------------------
st_write(communes, SORTIE, layer = "communes", quiet = TRUE)
st_write(carreaux, SORTIE, layer = "carreaux", quiet = TRUE)
st_write(casernes, SORTIE, layer = "casernes", quiet = TRUE)

cat(sprintf(paste0(
  "Territoire prêt : %d communes, %s habitants, %s carreaux habités.\n",
  "Population estivale théorique : %s (x%s).\n",
  "Centres retenus : %d (dont %d cités par le SDIS).\n"),
  nrow(communes), nb(sum(communes$population)), nb(nrow(carreaux)),
  nb(sum(communes$population_estivale)), nb(sum(communes$population_estivale) / sum(communes$population), 2),
  sum(casernes$actif), sum(casernes$actif & casernes$cite_par_sdis)))
