# Axe 2 – Analyse des risques et vulnérabilité des communes.
#
# 1. Les feux de forêt depuis 2006 (BDIFF) : saisons, causes, communes touchées
# 2. L'accès des engins aux massifs, routes et pistes forestières comprises
# 3. Les risques recensés par l'État (GASPAR) et les catastrophes naturelles
# 4. Un indice de vulnérabilité communal, croisé avec la couverture

source("R/fonctions_communes.R")
source("R/fonctions_reseau.R")

communes <- lire_communes()
casernes <- lire_casernes()
contour <- contour_departement(communes)
osm <- file.path(DOSSIER_BRUT, "osm_landes.gpkg")

# ---------------------------------------------------------------------------
# 1. Feux de forêt (BDIFF)
f <- unzip(file.path(DOSSIER_BRUT, "bdiff_landes.zip"), files = "Incendies.csv", exdir = tempdir())
lignes <- readLines(f, encoding = "UTF-8")
debut <- grep("^\"?Ann", lignes)[1]
bdiff <- fread(text = lignes[debut:length(lignes)], sep = ";", encoding = "UTF-8", colClasses = c("Code INSEE" = "character"))
setnames(bdiff, 1:7, c("annee", "numero", "dep", "code", "commune", "date", "surface_m2"))
setnames(bdiff, "Nature", "nature")
bdiff[, `:=`(surface_ha = surface_m2 / 1e4, mois = as.integer(substr(date, 6, 7)),
             heure = as.integer(substr(date, 12, 13)))]
bdiff[nature == "" | is.na(nature), nature := "Non renseignée"]
annees_bdiff <- ANNEE_DEBUT_BDIFF:ANNEE_FIN_BDIFF
fwrite(bdiff[, .(annee, code, commune, date, surface_ha, nature)], file.path(DOSSIER_PREP, "feux_foret.csv"))

par_an <- bdiff[, .(feux = .N, surface_ha = sum(surface_ha, na.rm = TRUE)), by = annee][order(annee)]
ecrire_table(par_an, "feux_par_an")
cat(sprintf("Feux de forêt %d-%d : %s feux, %s ha parcourus. Année record : %d (%s ha).\n",
            min(annees_bdiff), max(annees_bdiff), nb(nrow(bdiff)), nb(sum(par_an$surface_ha)),
            par_an[which.max(surface_ha), annee], nb(max(par_an$surface_ha))))

g_feux <- ggplot(par_an, aes(annee, surface_ha)) +
  geom_col(fill = ROUGE, width = 0.7) +
  geom_text(aes(label = nb(feux)), vjust = -0.4, size = 2.6, colour = GRIS) +
  scale_y_continuous(labels = label_number(big.mark = " "), expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = seq(2006, 2025, 2)) +
  labs(title = "Surface parcourue par les feux de forêt dans les Landes",
       subtitle = "Hectares par an (barres) et nombre de feux (chiffres)",
       x = NULL, y = NULL, caption = "Source : BDIFF (IGN, ministère de l'Agriculture), feux de forêt recensés dans les Landes.") +
  theme_sdacr()
enregistrer(g_feux, "feux_par_an", 17, 10)

mois <- bdiff[, .N, by = .(mois, cause = fifelse(nature == "Naturelle", "Foudre (cause naturelle)", "Autres causes ou non renseignée"))]
mois[, mois_lib := factor(month.abb[mois], levels = month.abb)]
levels(mois$mois_lib) <- c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")
g_mois <- ggplot(mois, aes(mois_lib, N, fill = cause)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c("Foudre (cause naturelle)" = ORANGE, "Autres causes ou non renseignée" = ROUGE), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Quand les feux démarrent",
       subtitle = sprintf("Nombre de feux de forêt par mois d'éclosion, %d-%d", min(annees_bdiff), max(annees_bdiff)),
       x = NULL, y = NULL, caption = "Source : BDIFF.") +
  theme_sdacr()
enregistrer(g_mois, "feux_par_mois", 17, 9.5)

feux_commune <- bdiff[, .(feux = .N, surface_ha = sum(surface_ha, na.rm = TRUE),
                          grands_feux = sum(surface_ha >= 10, na.rm = TRUE)), by = code]

# Part de la commune couverte de forêt ou de lande (OpenStreetMap)
veg <- st_read(osm, "vegetation", quiet = TRUE)
veg <- st_union(st_make_valid(veg))
inter <- suppressWarnings(st_intersection(communes[, "code"], veg))
communes$part_vegetation <- 0
communes$part_vegetation[match(inter$code, communes$code)] <-
  as.numeric(st_area(inter)) / 1e6 / communes$surface_km2[match(inter$code, communes$code)]
communes$part_vegetation <- pmin(communes$part_vegetation, 1)

# ---------------------------------------------------------------------------
# 2. Accès des engins aux massifs
# Points tous les 1 km dans la forêt ; temps depuis le centre le plus proche
# sur le réseau routes + pistes forestières (camion-citerne feux de forêt).
f_reseau_foret <- file.path(DOSSIER_PREP, "reseau_forestier.rds")
avec_pistes <- file.exists(f_reseau_foret)
reseau_f <- if (avec_pistes) readRDS(f_reseau_foret) else readRDS(FICHIER_RESEAU)
pts <- st_make_grid(contour, cellsize = 1000, what = "centers")
pts <- st_sf(geometry = pts[lengths(st_intersects(pts, veg)) > 0])
pts <- pts[lengths(st_intersects(pts, contour)) > 0, ]
eau <- lire_eau()
if (!is.null(eau)) pts <- pts[lengths(st_intersects(pts, eau)) == 0, ]
r_pts <- rattacher(pts, reseau_f, vitesse = 5)   # dernier tronçon hors piste, à pied ou en tout-terrain
r_cas <- rattacher(casernes, reseau_f)
pts$temps_acces <- apply(temps_trajet(reseau_f, r_cas, r_pts), 2, min)
pts$code <- communes$code[vapply(st_intersects(pts, communes), function(k) if (length(k)) k[1] else NA_integer_, integer(1))]
saveRDS(pts, file.path(DOSSIER_PREP, "acces_massifs.rds"))
acces_commune <- as.data.table(st_drop_geometry(pts))[, .(acces_foret_moyen = mean(temps_acces),
                                                          acces_foret_p90 = quantile(temps_acces, 0.9)), by = code]
cat(sprintf("Accès aux massifs (%s) : médiane %s min, 90 %% des points en moins de %s min.\n",
            if (avec_pistes) "routes et pistes" else "routes seules", nb(median(pts$temps_acces), 1),
            nb(quantile(pts$temps_acces, 0.9), 1)))

xy <- st_coordinates(pts)
pts_dt <- data.table(x = xy[, 1], y = xy[, 2], temps = pts$temps_acces)
pts_dt[, classe := cut(temps, CLASSES_TEMPS, LIBELLES_TEMPS, right = FALSE)]
grands <- merge(communes[, c("code", "nom")], bdiff[surface_ha >= 50, .(surface_ha = sum(surface_ha)), by = code], by = "code")
grands <- suppressWarnings(st_point_on_surface(grands))
carte_foret <- ggplot() +
  geom_sf(data = communes, fill = FOND_CARTE, colour = "white", linewidth = 0.12) +
  geom_tile(data = pts_dt, aes(x, y, fill = classe), width = 1000, height = 1000) +
  couche_eau(eau) +
  geom_sf(data = contour, fill = NA, colour = "#3A3A3A", linewidth = 0.4) +
  geom_sf(data = casernes, shape = 21, fill = BLEU, colour = "white", size = 1.6, stroke = 0.3) +
  geom_sf(data = grands, aes(size = surface_ha), shape = 1, colour = "#1B1B1B", stroke = 0.7) +
  scale_fill_manual(values = PALETTE_TEMPS, name = "Accès depuis le centre le plus proche", drop = FALSE) +
  scale_size_area(max_size = 8, name = "Surface brûlée cumulée\n(feux de 50 ha et plus)", breaks = c(100, 300, 500)) +
  guides(fill = guide_legend(nrow = 1, title.position = "top", order = 1),
         size = guide_legend(title.position = "top", order = 2)) +
  coord_sf(expand = FALSE) +
  labs(title = "Accès des engins aux massifs forestiers et grands feux depuis 2006",
       subtitle = if (avec_pistes) "Temps théorique par les routes et les pistes forestières, points tous les kilomètres en forêt"
                  else "Temps théorique par les routes, points tous les kilomètres en forêt",
       caption = "Sources : OpenStreetMap (routes, pistes, forêts), BDIFF. Cercles placés au centre de la commune touchée.") +
  theme_carte() + theme(legend.position = "bottom", legend.box = "vertical")
enregistrer(carte_foret, "carte_acces_massifs", 16, 19)

# ---------------------------------------------------------------------------
# 3. Risques recensés (GASPAR) et catastrophes naturelles
risq <- fread(file.path(DOSSIER_BRUT, "gaspar_risques_landes.csv"), colClasses = "character", encoding = "UTF-8")
a_risque <- function(nums) communes$code %in% risq[num_risque %in% nums, cod_commune]
communes$risque_feu_foret <- a_risque("16")
communes$risque_inondation <- a_risque(c("11", "112"))
communes$risque_littoral <- a_risque(c("117", "126"))
communes$risque_industriel <- a_risque("21")
communes$risque_tmd <- a_risque("24")

f_catnat <- file.path(DOSSIER_BRUT, "gaspar_catnat_landes.csv")
communes$catnat_inondation <- 0
if (file.exists(f_catnat)) {
  cat_nat <- fread(f_catnat, colClasses = "character", encoding = "UTF-8")
  inond <- cat_nat[grepl("Inondation|submersion|Coul", lib_risque_jo, ignore.case = TRUE),
                   .(n = uniqueN(id_gaspar)), by = code_commune]
  communes$catnat_inondation <- inond$n[match(communes$code, inond$code_commune)]
  communes$catnat_inondation[is.na(communes$catnat_inondation)] <- 0
}

# ---------------------------------------------------------------------------
# 4. Indice de vulnérabilité
# Six composantes, chacune ramenée à son rang centile (0 à 1), puis moyennées.
# Le choix des poids égaux est assumé : c'est une base de discussion, pas un verdict.
communes <- merge(communes, feux_commune, by.x = "code", by.y = "code", all.x = TRUE)
for (v in c("feux", "surface_ha", "grands_feux")) communes[[v]][is.na(communes[[v]])] <- 0
communes <- merge(communes, acces_commune, by = "code", all.x = TRUE)
pop80 <- as.data.table(st_drop_geometry(lire_carreaux()))[, .(pop_80_plus = sum(pop_80_plus)), by = .(code = code_commune)]
communes <- merge(communes, pop80, by = "code", all.x = TRUE)
communes$pop_80_plus[is.na(communes$pop_80_plus)] <- 0

rang <- function(x) (rank(x, ties.method = "average", na.last = "keep") - 1) / (sum(!is.na(x)) - 1)
communes$v_personnes <- rang(communes$pop_80_plus / pmax(communes$population, 1))
communes$v_densite <- rang(communes$population / communes$surface_km2)
communes$v_feu <- rang(communes$feux / communes$surface_km2 * 10 + communes$part_vegetation)
communes$v_eau <- rang(communes$catnat_inondation + 3 * (communes$risque_inondation | communes$risque_littoral))
communes$v_techno <- rang(2 * communes$risque_industriel + communes$risque_tmd)
communes$v_tourisme <- rang(communes$ratio_estival)
comp <- c("v_personnes", "v_densite", "v_feu", "v_eau", "v_techno", "v_tourisme")
communes$indice_vulnerabilite <- rowMeans(st_drop_geometry(communes)[, comp])
communes$classe_vulnerabilite <- cut(communes$indice_vulnerabilite,
                                     quantile(communes$indice_vulnerabilite, seq(0, 1, 0.2)),
                                     c("très faible", "faible", "moyenne", "forte", "très forte"), include.lowest = TRUE)

# Croisement avec la couverture
cc <- readRDS(file.path(DOSSIER_PREP, "couverture_communes.rds"))
communes$temps_moyen <- cc$temps_moyen[match(communes$code, cc$code_commune)]
communes$part_hors_objectif <- cc$part_hors_objectif[match(communes$code, cc$code_commune)]
communes$priorite <- communes$indice_vulnerabilite >= quantile(communes$indice_vulnerabilite, 0.8) &
                     communes$temps_moyen > SEUIL_REFERENCE
st_write(communes, file.path(DOSSIER_PREP, "risques.gpkg"), "communes", quiet = TRUE, delete_layer = TRUE)

tab <- as.data.table(st_drop_geometry(communes))[order(-indice_vulnerabilite),
  .(code, nom, population, indice_vulnerabilite = round(indice_vulnerabilite, 3), classe_vulnerabilite,
    temps_moyen = round(temps_moyen, 1), feux, surface_ha = round(surface_ha), part_vegetation = round(part_vegetation, 2),
    risque_feu_foret, risque_inondation, risque_littoral, risque_industriel, risque_tmd, catnat_inondation,
    ratio_estival = round(ratio_estival, 2), priorite)]
ecrire_table(tab, "vulnerabilite_communes")
cat(sprintf("Communes prioritaires (vulnérabilité dans le quintile supérieur et trajet moyen > %d min) : %s.\n",
            SEUIL_REFERENCE, paste(tab[priorite == TRUE, nom], collapse = ", ")))

carte_vul <- ggplot() +
  geom_sf(data = communes, aes(fill = classe_vulnerabilite), colour = "white", linewidth = 0.12) +
  geom_sf(data = contour, fill = NA, colour = "#3A3A3A", linewidth = 0.4) +
  geom_sf(data = suppressWarnings(st_point_on_surface(communes[communes$priorite, ])), shape = 21, fill = "white",
          colour = "#1B1B1B", size = 2.2, stroke = 0.8) +
  scale_fill_manual(values = c("#F3EFE6", "#E6D3B3", "#D9A86C", "#C0673A", "#7A1E1E"), name = "Vulnérabilité") +
  guides(fill = guide_legend(nrow = 1, title.position = "top")) +
  labs(title = "Indice de vulnérabilité des communes",
       subtitle = "Personnes âgées, densité, feux de forêt, inondation, risque technologique, afflux touristique",
       caption = sprintf("Points blancs : communes très vulnérables dont le trajet moyen dépasse %d min. Indice relatif (quintiles), poids égaux.",
                         SEUIL_REFERENCE)) +
  theme_carte() + theme(legend.position = "bottom")
enregistrer(carte_vul, "carte_vulnerabilite", 16, 18)

# Nuage : vulnérabilité contre temps de trajet
dt <- as.data.table(st_drop_geometry(communes))
g_crois <- ggplot(dt, aes(temps_moyen, indice_vulnerabilite)) +
  annotate("rect", xmin = SEUIL_REFERENCE, xmax = Inf, ymin = quantile(dt$indice_vulnerabilite, 0.8), ymax = Inf,
           fill = ROUGE, alpha = 0.07) +
  geom_point(aes(size = population), colour = BLEU, alpha = 0.45) +
  ggrepel::geom_text_repel(data = dt[priorite == TRUE | population > 15000], aes(label = nom),
                           size = 2.6, seed = 3, min.segment.length = 0.1) +
  geom_vline(xintercept = SEUIL_REFERENCE, colour = GRIS, linetype = "22") +
  geom_hline(yintercept = quantile(dt$indice_vulnerabilite, 0.8), colour = GRIS, linetype = "22") +
  scale_size_area(max_size = 9, guide = "none") +
  labs(title = "Croiser la vulnérabilité et la distance aux secours",
       subtitle = "Chaque point est une commune, sa taille dépend de la population",
       x = "Temps de trajet moyen depuis le centre le plus proche (min)", y = "Indice de vulnérabilité",
       caption = sprintf("Zone rouge : vulnérabilité dans le quintile supérieur et trajet moyen supérieur à %d min.", SEUIL_REFERENCE)) +
  theme_sdacr()
enregistrer(g_crois, "croisement_vulnerabilite", 17, 12)
