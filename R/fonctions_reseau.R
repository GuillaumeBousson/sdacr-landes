# Calcul des temps de trajet sur le réseau routier.
#
# Le réseau OpenStreetMap est transformé en graphe orienté : chaque tronçon entre
# deux sommets devient un arc dont le poids est son temps de parcours. Les temps
# entre centres et carreaux sont ensuite des plus courts chemins (Dijkstra).

suppressPackageStartupMessages(library(igraph))

FICHIER_RESEAU <- file.path(DOSSIER_PREP, "reseau.rds")

# Vitesse d'un tronçon : vitesse de référence du type de route, plafonnée par la
# limitation OSM quand elle est renseignée.
vitesse_troncon <- function(fclass, maxspeed, vitesses = VITESSES) {
  v <- unname(vitesses[fclass])
  v[is.na(v)] <- 20
  limite <- suppressWarnings(as.numeric(maxspeed))
  ifelse(!is.na(limite) & limite > 0, pmin(v, limite), v)
}

construire_graphe <- function(lignes, vitesse_kmh, sens = NULL) {
  co <- as.data.table(st_coordinates(lignes))
  setnames(co, c("x", "y", "ligne"))
  co[, `:=`(rx = round(x, 1), ry = round(y, 1))]
  co[, noeud := .GRP, by = .(rx, ry)]

  # Arcs entre sommets consécutifs d'une même ligne
  n <- nrow(co)
  meme <- co$ligne[-1] == co$ligne[-n]
  arcs <- data.table(de = co$noeud[-n][meme], vers = co$noeud[-1][meme], ligne = co$ligne[-n][meme])
  arcs[, longueur := sqrt((co$x[-1][meme] - co$x[-n][meme])^2 + (co$y[-1][meme] - co$y[-n][meme])^2)]
  arcs[, temps := longueur / (vitesse_kmh[ligne] / 3.6) / 60]   # minutes
  arcs <- arcs[de != vers]

  # Sens de circulation (Geofabrik : B = deux sens, F = sens du tracé, T = sens inverse)
  if (is.null(sens)) sens <- rep("B", nrow(lignes))
  s <- sens[arcs$ligne]
  aller <- arcs[s %in% c("B", "F")]
  retour <- arcs[s %in% c("B", "T"), .(de = vers, vers = de, ligne, longueur, temps)]
  arcs <- rbind(aller, retour)

  noeuds <- unique(co[, .(noeud, x = rx, y = ry)], by = "noeud")[order(noeud)]
  g <- make_graph(as.vector(t(as.matrix(arcs[, .(de, vers)]))), n = nrow(noeuds), directed = TRUE)
  E(g)$temps <- arcs$temps
  E(g)$longueur <- arcs$longueur

  # On ne rattache les points qu'aux sommets de la plus grande composante
  # fortement connexe : depuis eux, on peut aller partout et revenir.
  comp <- components(g, mode = "strong")
  noeuds[, principal := comp$membership == which.max(comp$csize)]
  list(graphe = g, noeuds = noeuds)
}

# Rattache des points au sommet le plus proche du réseau principal.
# Renvoie le sommet et le temps d'approche à vitesse réduite.
rattacher <- function(points, reseau, vitesse = VITESSE_RACCORDEMENT) {
  nd <- reseau$noeuds[principal == TRUE]
  pts_noeuds <- st_as_sf(nd, coords = c("x", "y"), crs = CRS_L93)
  p <- st_geometry(points)
  if (!all(st_geometry_type(p) == "POINT")) p <- st_centroid(p)
  i <- st_nearest_feature(p, pts_noeuds)
  d <- as.numeric(st_distance(p, pts_noeuds[i, ], by_element = TRUE))
  data.table(noeud = nd$noeud[i], distance_m = d, temps_approche = d / (vitesse / 3.6) / 60)
}

# Matrice des temps (minutes) des sources vers les cibles.
# sources et cibles sont des tables renvoyées par rattacher().
temps_trajet <- function(reseau, sources, cibles) {
  cibles_uniques <- unique(cibles$noeud)
  m <- distances(reseau$graphe, v = sources$noeud, to = cibles_uniques,
                 mode = "out", weights = E(reseau$graphe)$temps)
  m <- m[, match(cibles$noeud, cibles_uniques), drop = FALSE]
  m + outer(sources$temps_approche, cibles$temps_approche, "+")
}

# Pour chaque cible : centre le plus proche, son temps, et le deuxième centre.
plus_proches <- function(m, noms) {
  o <- apply(m, 2, order)
  data.table(
    centre_1 = noms[o[1, ]],
    temps_1 = m[cbind(o[1, ], seq_len(ncol(m)))],
    centre_2 = noms[o[2, ]],
    temps_2 = m[cbind(o[2, ], seq_len(ncol(m)))]
  )
}

# Part de la population à moins de s minutes, pour chaque seuil
part_couverte <- function(temps, poids, seuils = SEUILS_TRAJET) {
  sapply(seuils, function(s) sum(poids[temps <= s]) / sum(poids))
}
