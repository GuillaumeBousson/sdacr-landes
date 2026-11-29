# Simulateur de scénarios de couverture.
#
# C'est la brique « jumeau numérique » du projet : on charge une fois le réseau,
# les carreaux et la matrice des temps, puis on rejoue la couverture en changeant
# une hypothèse (un centre en plus ou en moins, des vitesses plus lentes, un délai
# de mobilisation différent, la population d'été plutôt que celle d'hiver).
#
# Exemple :
#   j <- charger_jumeau()
#   simuler(j, retirer = "Losse")
#   simuler(j, ajouter = "Tarnos", poids = "population_estivale")
#   simuler(j, delai_mobilisation = 5)

source("R/fonctions_reseau.R")

charger_jumeau <- function() {
  carreaux <- lire_carreaux()
  casernes <- lire_casernes()
  M <- readRDS(file.path(DOSSIER_PREP, "matrice_temps.rds"))
  ratt <- readRDS(file.path(DOSSIER_PREP, "rattachements.rds"))
  list(
    reseau = readRDS(FICHIER_RESEAU),
    ratt = ratt,
    carreaux = carreaux,
    pop = as.data.table(st_drop_geometry(carreaux)),
    casernes = casernes,
    M = M,
    approche_src = ratt$casernes$temps_approche[match(rownames(M), ratt$casernes$centre)],
    approche_dst = ratt$carreaux$temps_approche[match(carreaux$id, ratt$carreaux$id)]
  )
}

# Point d'implantation proposé pour une commune : le centre de son carreau le plus peuplé
point_commune <- function(j, communes_noms) {
  communes <- lire_communes()
  codes <- communes$code[match(communes_noms, communes$nom)]
  if (anyNA(codes)) stop("Commune inconnue : ", paste(communes_noms[is.na(codes)], collapse = ", "))
  idx <- vapply(codes, function(cd) {
    k <- which(j$carreaux$code_commune == cd)
    k[which.max(j$carreaux$population[k])]
  }, integer(1))
  st_sf(nom = communes_noms, geometry = st_centroid(st_geometry(j$carreaux)[idx]))
}

simuler <- function(j, ajouter = NULL, retirer = NULL, facteur_vitesse = 1,
                    delai_mobilisation = DELAI_MOBILISATION, poids = "population",
                    objectif = OBJECTIF_DELAI_ARRIVEE, nom = NULL) {
  garder <- setdiff(rownames(j$M), retirer)
  if (length(retirer) > 0 && !all(retirer %in% rownames(j$M))) {
    stop("Centre inconnu : ", paste(setdiff(retirer, rownames(j$M)), collapse = ", "))
  }
  M <- j$M[garder, , drop = FALSE]
  approche <- outer(j$approche_src[match(garder, rownames(j$M))], j$approche_dst, "+")
  M <- (M - approche) / facteur_vitesse + approche

  if (!is.null(ajouter)) {
    if (is.character(ajouter)) ajouter <- point_commune(j, ajouter)
    r <- rattacher(ajouter, j$reseau)
    dst <- j$ratt$carreaux[match(j$carreaux$id, j$ratt$carreaux$id)]
    N <- temps_trajet(j$reseau, r, dst)
    a <- outer(r$temps_approche, dst$temps_approche, "+")
    N <- (N - a) / facteur_vitesse + a
    rownames(N) <- paste("Nouveau :", ajouter$nom)
    M <- rbind(M, N)
  }

  t1 <- apply(M, 2, min)
  delai <- t1 + DELAI_TRAITEMENT_ALERTE + delai_mobilisation
  w <- j$pop[[poids]]
  if (is.null(nom)) {
    morceaux <- c(if (length(retirer)) paste("sans", paste(retirer, collapse = ", ")),
                  if (!is.null(ajouter)) paste("avec", paste(ajouter$nom, collapse = ", ")),
                  if (facteur_vitesse != 1) paste0("vitesses x", facteur_vitesse),
                  if (delai_mobilisation != DELAI_MOBILISATION) paste0("mobilisation ", delai_mobilisation, " min"))
    nom <- if (length(morceaux)) paste(morceaux, collapse = " ; ") else "Situation de référence"
  }
  list(
    indicateurs = data.table(
      scenario = nom,
      population = poids,
      centres = nrow(M),
      trajet_moyen = sum(t1 * w) / sum(w),
      delai_moyen = sum(delai * w) / sum(w),
      part_dans_objectif = sum(w[delai <= objectif]) / sum(w),
      hors_objectif = sum(w[delai > objectif])
    ),
    temps = t1,
    delai = delai
  )
}
