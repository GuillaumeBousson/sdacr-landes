# Axe 3 (suite) – Scénarios d'aide à la décision.
#
# 1. Poids de chaque centre dans la couverture (que se passe-t-il s'il est indisponible ?)
# 2. Où un centre supplémentaire apporterait-il le plus ?
# 3. Combien pèse le délai de mobilisation des équipages ?
# 4. Que change la saison estivale ?

source("R/fonctions_communes.R")
source("R/fonctions_scenarios.R")

j <- charger_jumeau()
communes <- lire_communes()
ref <- simuler(j)
ref_ete <- simuler(j, poids = "population_estivale")
cat(sprintf("Référence : %s des habitants dans l'objectif de %d min (%s hors objectif) ; été : %s.\n",
            pct(ref$indicateurs$part_dans_objectif), OBJECTIF_DELAI_ARRIVEE,
            nb(ref$indicateurs$hors_objectif), pct(ref_ete$indicateurs$part_dans_objectif)))

# ---------------------------------------------------------------------------
# 1. Indisponibilité de chaque centre, un par un
impact <- rbindlist(lapply(rownames(j$M), function(cn) {
  s <- simuler(j, retirer = cn)$indicateurs
  e <- simuler(j, retirer = cn, poids = "population_estivale")$indicateurs
  data.table(centre = cn,
             habitants_basculant_hors_objectif = s$hors_objectif - ref$indicateurs$hors_objectif,
             estivants_basculant_hors_objectif = e$hors_objectif - ref_ete$indicateurs$hors_objectif,
             hausse_trajet_moyen_s = 60 * (s$trajet_moyen - ref$indicateurs$trajet_moyen))
}))
setorder(impact, -habitants_basculant_hors_objectif)
ecrire_table(impact, "impact_indisponibilite_centres")
saveRDS(impact, file.path(DOSSIER_PREP, "impact_centres.rds"))

top <- head(impact, 15)
top[, centre := factor(centre, levels = rev(centre))]
g_impact <- ggplot(top, aes(habitants_basculant_hors_objectif, centre)) +
  geom_col(fill = BLEU, width = 0.65) +
  geom_text(aes(label = nb(habitants_basculant_hors_objectif)), hjust = -0.15, size = 3, colour = "#1B1B1B") +
  scale_x_continuous(labels = label_number(big.mark = " "), expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Les centres dont l'absence pèse le plus",
       subtitle = sprintf("Habitants qui sortiraient de l'objectif de %d min si le centre était indisponible", OBJECTIF_DELAI_ARRIVEE),
       x = NULL, y = NULL,
       caption = "Chaque centre est retiré seul, les autres restant disponibles. Hypothèses de délai : voir config.R.") +
  theme_sdacr() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#EEEEEE"))
enregistrer(g_impact, "impact_centres", 17, 12)

# ---------------------------------------------------------------------------
# 2. Implantation d'un centre supplémentaire
# Un site candidat par commune sans centre : le cœur de son carreau le plus peuplé.
communes_sans <- setdiff(communes$nom[communes$code %in% j$carreaux$code_commune], j$casernes$commune)
candidats <- point_commune(j, communes_sans)
r_cand <- rattacher(candidats, j$reseau)
dst <- j$ratt$carreaux[match(j$carreaux$id, j$ratt$carreaux$id)]
C <- temps_trajet(j$reseau, r_cand, dst)
rownames(C) <- candidats$nom

# Recherche gloutonne : on ajoute le meilleur site, puis le meilleur suivant, etc.
glouton <- function(poids, n = 3) {
  w <- j$pop[[poids]]
  t <- ref$temps
  hors <- function(tt) sum(w[tt + DELAI_TRAITEMENT_ALERTE + DELAI_MOBILISATION > OBJECTIF_DELAI_ARRIVEE])
  choix <- list()
  for (k in seq_len(n)) {
    gains <- apply(C, 1, function(cnd) hors(t) - hors(pmin(t, cnd)))
    best <- names(which.max(gains))
    choix[[k]] <- data.table(rang = k, commune = best, gain = max(gains),
                             hors_objectif_apres = hors(pmin(t, C[best, ])))
    t <- pmin(t, C[best, ])
  }
  rbindlist(choix)[, population := poids]
}
ajouts <- rbind(glouton("population"), glouton("population_estivale"))
ecrire_table(ajouts, "implantations_supplementaires")
print(ajouts)

# Classement des 10 meilleurs sites isolés (habitants)
w <- j$pop$population
hors_ref <- ref$indicateurs$hors_objectif
seuls <- data.table(commune = rownames(C),
  gain_habitants = apply(C, 1, function(cnd) hors_ref - sum(w[pmin(ref$temps, cnd) > SEUIL_REFERENCE])),
  gain_estivants = apply(C, 1, function(cnd) ref_ete$indicateurs$hors_objectif -
                           sum(j$pop$population_estivale[pmin(ref$temps, cnd) > SEUIL_REFERENCE])))
setorder(seuls, -gain_habitants)
ecrire_table(seuls, "sites_candidats")
saveRDS(list(ajouts = ajouts, seuls = seuls, candidats = candidats), file.path(DOSSIER_PREP, "sites_candidats.rds"))

meilleur <- ajouts[population == "population" & rang == 1, commune]
avec <- simuler(j, ajouter = meilleur)
cat(sprintf("Meilleur site isolé : %s. Habitants hors objectif : %s -> %s.\n",
            meilleur, nb(hors_ref), nb(avec$indicateurs$hors_objectif)))

# Carte des gains par site candidat
cand_sf <- merge(candidats, seuls, by.x = "nom", by.y = "commune")
cand_sf <- cand_sf[order(cand_sf$gain_habitants), ]
carte_cand <- ggplot() +
  fond_carte(communes) +
  geom_sf(data = j$casernes, shape = 3, colour = GRIS, size = 1.2, stroke = 0.5) +
  geom_sf(data = cand_sf[cand_sf$gain_habitants > 0, ], aes(size = gain_habitants, fill = gain_habitants),
          shape = 21, colour = "white", stroke = 0.3, alpha = 0.9) +
  ggrepel::geom_text_repel(data = head(cand_sf[order(-cand_sf$gain_habitants), ], 6),
                           aes(geometry = geometry, label = nom), stat = "sf_coordinates",
                           size = 2.7, seed = 2, bg.color = "white", bg.r = 0.12, box.padding = 0.5) +
  scale_size_area(max_size = 9, guide = "none") +
  scale_fill_gradient(low = "#F9C784", high = ROUGE, name = "Habitants ramenés\ndans l'objectif",
                      labels = label_number(big.mark = " ")) +
  labs(title = "Où un centre supplémentaire apporterait-il le plus ?",
       subtitle = sprintf("Gain pour un site implanté dans chaque commune sans centre (objectif %d min)", OBJECTIF_DELAI_ARRIVEE),
       caption = "Croix grises : centres existants. Gains calculés un site à la fois.") +
  theme_carte()
enregistrer(carte_cand, "carte_sites_candidats", 16, 17)

# Deux lectures à vérifier avant de conclure sur le Seignanx :
# - OpenStreetMap place une « caserne » sans nom à Tarnos : s'il s'agit d'un centre
#   du SDIS, il change la donne ;
# - les centres des départements voisins peuvent intervenir en premier appel
#   par convention (Anglet est à quelques minutes de Tarnos).
osm_cs <- st_read(file.path(DOSSIER_BRUT, "osm_landes.gpkg"), "casernes_osm", quiet = TRUE)
en_points <- function(x, nom) st_sf(nom = nom, geometry = st_geometry(x))
point_tarnos <- en_points(osm_cs[osm_cs$osm_id == "12073857673", ], "point OSM sans nom (Tarnos)")
v <- osm_cs[lengths(st_intersects(osm_cs, contour_departement(communes))) == 0 & grepl("^Centre d", osm_cs$name), ]
voisins <- en_points(v, v$name)
lectures <- rbind(
  simuler(j, ajouter = point_tarnos, nom = "Si le point OSM de Tarnos est un centre du SDIS")$indicateurs,
  simuler(j, ajouter = voisins, nom = sprintf("Avec les %d centres voisins hors Landes", nrow(voisins)))$indicateurs,
  simuler(j, ajouter = rbind(voisins, point_tarnos), nom = "Avec les deux")$indicateurs
)
lectures[, gain_ondres_restant := NA_real_]
for (k in seq_len(nrow(lectures))) {
  base_k <- switch(k, rbind(point_tarnos), voisins, rbind(voisins, point_tarnos))
  avec_ondres <- simuler(j, ajouter = rbind(base_k, point_commune(j, "Ondres")))$indicateurs
  lectures$gain_ondres_restant[k] <- lectures$hors_objectif[k] - avec_ondres$hors_objectif
}
ecrire_table(lectures, "lectures_seignanx")
print(lectures)

# ---------------------------------------------------------------------------
# 3. Délai de mobilisation : le levier humain
mob <- rbindlist(lapply(seq(2, 14, 1), function(d) {
  rbind(simuler(j, delai_mobilisation = d)$indicateurs[, mobilisation := d],
        simuler(j, delai_mobilisation = d, poids = "population_estivale")$indicateurs[, mobilisation := d])
}))
ecrire_table(mob, "sensibilite_mobilisation")
mob[, lib := fifelse(population == "population", "Habitants", "Population estivale théorique")]
g_mob <- ggplot(mob, aes(mobilisation, part_dans_objectif, colour = lib)) +
  geom_vline(xintercept = DELAI_MOBILISATION, colour = GRIS_CLAIR, linewidth = 0.6) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.6) +
  scale_colour_manual(values = c("Habitants" = BLEU, "Population estivale théorique" = VERT), name = NULL) +
  scale_y_continuous(labels = label_percent(), limits = c(0, 1)) +
  scale_x_continuous(breaks = seq(2, 14, 2)) +
  labs(title = sprintf("Part de la population atteinte en moins de %d minutes", OBJECTIF_DELAI_ARRIVEE),
       subtitle = "Selon le temps que met l'équipage à partir après l'alerte",
       x = "Délai de mobilisation de l'équipage (minutes)", y = NULL,
       caption = sprintf("Trajet théorique depuis le centre le plus proche, %d min de traitement de l'alerte. Trait vertical : hypothèse retenue.", DELAI_TRAITEMENT_ALERTE)) +
  theme_sdacr()
enregistrer(g_mob, "sensibilite_mobilisation", 17, 10.5)

# ---------------------------------------------------------------------------
# 4. Tableau de synthèse des scénarios
scen <- rbind(
  ref$indicateurs, ref_ete$indicateurs,
  simuler(j, facteur_vitesse = 0.85, nom = "Vitesses -15 %")$indicateurs,
  simuler(j, delai_mobilisation = 5, nom = "Mobilisation en 5 min")$indicateurs,
  simuler(j, delai_mobilisation = 12, nom = "Mobilisation en 12 min")$indicateurs,
  avec$indicateurs,
  simuler(j, ajouter = ajouts[population == "population", commune], nom = "Trois centres supplémentaires")$indicateurs
)
ecrire_table(scen, "synthese_scenarios")
print(scen)
