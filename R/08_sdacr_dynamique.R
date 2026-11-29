# Axe 4 – Vers un SDACR dynamique.
#
# Ce script rassemble les résultats dans trois supports qui se mettent à jour
# à chaque exécution du pipeline :
#   - outputs/sdacr_landes.gpkg : la base géographique, ouverte par le projet QGIS
#   - outputs/tableau_de_bord_sdacr.xlsx : les indicateurs pour la lecture rapide
#   - outputs/historique_indicateurs.csv : une ligne par exécution, pour suivre
#     les indicateurs dans le temps au lieu de les recalculer tous les cinq ans

source("R/fonctions_communes.R")
suppressPackageStartupMessages(library(openxlsx))

communes <- st_read(file.path(DOSSIER_PREP, "risques.gpkg"), "communes", quiet = TRUE)
carreaux <- st_read(file.path(DOSSIER_PREP, "couverture.gpkg"), "carreaux", quiet = TRUE)
casernes <- lire_casernes(actives_seulement = FALSE)
secteurs <- readRDS(file.path(DOSSIER_PREP, "secteurs.rds"))
impact <- readRDS(file.path(DOSSIER_PREP, "impact_centres.rds"))
sites <- readRDS(file.path(DOSSIER_PREP, "sites_candidats.rds"))
activite <- readRDS(file.path(DOSSIER_PREP, "activite.rds"))
grille <- readRDS(file.path(DOSSIER_PREP, "grille_temps_500m.rds"))
acces <- readRDS(file.path(DOSSIER_PREP, "acces_massifs.rds"))
couv <- fread(file.path(DOSSIER_TABLES, "couverture_departement.csv"), dec = ",")

# ---------------------------------------------------------------------------
# 1. Base géographique
if (file.exists(BASE_SIG)) file.remove(BASE_SIG)
ecrire <- function(x, couche) st_write(x, BASE_SIG, layer = couche, quiet = TRUE)

com_out <- communes[, c("code", "nom", "population", "population_estivale", "ratio_estival", "pop_80_plus",
                        "temps_moyen", "part_hors_objectif", "acces_foret_moyen", "feux", "surface_ha",
                        "part_vegetation", "catnat_inondation", "risque_feu_foret", "risque_inondation",
                        "risque_littoral", "risque_industriel", "risque_tmd", "indice_vulnerabilite",
                        "classe_vulnerabilite", "priorite")]
com_out$classe_vulnerabilite <- as.character(com_out$classe_vulnerabilite)
ecrire(com_out, "communes")

cs <- merge(casernes, secteurs, by = "centre", all.x = TRUE)
cs <- merge(cs, impact, by = "centre", all.x = TRUE)
ecrire(cs, "centres")

car_out <- carreaux[, c("id", "code_commune", "population", "population_estivale", "pop_80_plus",
                        "centre_1", "temps_1", "centre_2", "temps_2", "delai_arrivee")]
car_out$dans_objectif <- car_out$delai_arrivee <= OBJECTIF_DELAI_ARRIVEE
ecrire(car_out, "carreaux_200m")

sect <- aggregate(carreaux[c("population", "population_estivale")], by = list(centre = carreaux$centre_1), FUN = sum)
ecrire(sect, "secteurs_premier_appel")

# Grille de temps : on reconstruit des carrés de 500 m pour un affichage propre dans QGIS
g <- st_as_sf(grille, coords = c("x", "y"), crs = CRS_L93)
g <- st_sf(temps = grille$temps, classe = as.character(grille$classe),
           geometry = st_buffer(st_geometry(g), 250, endCapStyle = "SQUARE"))
ecrire(g, "temps_trajet_500m")

a <- acces
a$classe <- as.character(cut(a$temps_acces, CLASSES_TEMPS, LIBELLES_TEMPS, right = FALSE))
a <- st_sf(temps_acces = a$temps_acces, classe = a$classe, code = a$code,
           geometry = st_buffer(st_geometry(a), 500, endCapStyle = "SQUARE"))
ecrire(a, "acces_massifs_1km")

cand <- merge(sites$candidats, sites$seuls, by.x = "nom", by.y = "commune")
ecrire(cand, "sites_candidats")
cat("Base géographique écrite :", BASE_SIG, "\n")

# ---------------------------------------------------------------------------
# 2. Indicateurs clés
pc <- function(pop, s) couv[population == pop & seuil == s, part_1er_centre]
dt_car <- as.data.table(st_drop_geometry(carreaux))
inter <- activite$inter
derniere <- max(inter$annee)
c40 <- activite$proj[scenario == "Central" & annee == 2040]
indic <- data.table(
  theme = c("Couverture", "Couverture", "Couverture", "Couverture", "Couverture",
            "Activité", "Activité", "Activité", "Feux de forêt", "Feux de forêt", "Territoire", "Territoire"),
  indicateur = c(
    "Trajet moyen depuis le centre le plus proche (min, pondéré par la population)",
    sprintf("Habitants atteints en moins de %d min (délai d'arrivée estimé)", OBJECTIF_DELAI_ARRIVEE),
    sprintf("Population estivale atteinte en moins de %d min", OBJECTIF_DELAI_ARRIVEE),
    sprintf("Habitants hors objectif de %d min", OBJECTIF_DELAI_ARRIVEE),
    sprintf("Habitants dont le 2e centre arrive en moins de %d min", OBJECTIF_DELAI_ARRIVEE),
    sprintf("Interventions totales (%d)", derniere),
    sprintf("Secours d'urgence aux personnes (%d)", derniere),
    "Secours d'urgence aux personnes projeté en 2040 (démographie seule)",
    sprintf("Feux de forêt recensés %d-%d", ANNEE_DEBUT_BDIFF, ANNEE_FIN_BDIFF),
    "Points de forêt à plus de 20 min d'un centre (routes et pistes)",
    "Centres d'incendie et de secours pris en compte",
    "Communes prioritaires (très vulnérables et loin des secours)"),
  valeur = c(
    sum(dt_car$temps_1 * dt_car$population) / sum(dt_car$population),
    pc("Habitants", SEUIL_REFERENCE),
    pc("Population estivale théorique", SEUIL_REFERENCE),
    sum(dt_car$population[dt_car$delai_arrivee > OBJECTIF_DELAI_ARRIVEE]),
    couv[population == "Habitants" & seuil == SEUIL_REFERENCE, part_2e_centre],
    inter[annee == derniere, total],
    inter[annee == derniere, suap],
    c40$suap_demographie,
    nrow(fread(file.path(DOSSIER_PREP, "feux_foret.csv"))),
    mean(acces$temps_acces > 20),
    sum(casernes$actif),
    sum(communes$priorite)),
  format = c("min", "pct", "pct", "nb", "pct", "nb", "nb", "nb", "nb", "pct", "nb", "nb"),
  source = c("OSM, Insee Filosofi", "OSM, Insee", "OSM, Insee tourisme", "OSM, Insee", "OSM, Insee",
             "DGSCGC", "DGSCGC", "DGSCGC, Insee Omphale", "BDIFF", "OSM", "SDIS 40, OSM", "Calcul du projet")
)
ecrire_table(indic, "indicateurs_cles")

# Historique : une ligne par exécution
hist_f <- file.path(DOSSIER_SORTIES, "historique_indicateurs.csv")
ligne <- data.table(date_execution = format(Sys.time(), "%Y-%m-%d %H:%M"), t(setNames(indic$valeur, indic$indicateur)))
if (file.exists(hist_f)) ligne <- rbind(fread(hist_f, sep = ";", dec = ","), ligne, fill = TRUE)
fwrite(ligne, hist_f, sep = ";", dec = ",", bom = TRUE)

# ---------------------------------------------------------------------------
# 3. Tableau de bord Excel
wb <- createWorkbook()
modifyBaseFont(wb, fontSize = 10, fontName = "Calibri")
titre <- createStyle(fontSize = 14, textDecoration = "bold", fontColour = BLEU)
entete <- createStyle(textDecoration = "bold", fgFill = BLEU, fontColour = "white", wrapText = TRUE,
                      valign = "center", border = "bottom")
note <- createStyle(fontColour = "#666666", wrapText = TRUE, valign = "top")
st_pct <- createStyle(numFmt = "0.0%")
st_nb <- createStyle(numFmt = "# ##0")
st_dec <- createStyle(numFmt = "0.0")

ajouter <- function(nom, df, texte, largeurs = NULL, formats = list()) {
  addWorksheet(wb, nom, gridLines = FALSE)
  writeData(wb, nom, nom, startRow = 1); addStyle(wb, nom, titre, rows = 1, cols = 1)
  writeData(wb, nom, texte, startRow = 2); addStyle(wb, nom, note, rows = 2, cols = 1)
  mergeCells(wb, nom, cols = 1:max(6, ncol(df)), rows = 2); setRowHeights(wb, nom, 2, 42)
  writeDataTable(wb, nom, df, startRow = 4, tableStyle = "TableStyleLight1", withFilter = TRUE, headerStyle = entete)
  for (col in names(formats)) {
    j <- match(col, names(df)); if (!is.na(j)) addStyle(wb, nom, formats[[col]], rows = 5:(nrow(df) + 4), cols = j, gridExpand = TRUE)
  }
  setColWidths(wb, nom, seq_along(df), if (is.null(largeurs)) "auto" else largeurs)
  freezePane(wb, nom, firstActiveRow = 5)
}

# Lisez-moi
addWorksheet(wb, "Lisez-moi", gridLines = FALSE)
txt <- c(
  "Diagnostic de couverture des risques – Landes",
  "",
  "Ce classeur est produit automatiquement par le pipeline R du projet (script 08). Il se régénère à chaque exécution.",
  "Les temps de trajet sont théoriques : réseau OpenStreetMap, vitesses de référence par type de route, engin disponible.",
  sprintf("Le délai d'arrivée ajoute %d min de traitement de l'alerte et %d min de mobilisation de l'équipage (hypothèses, voir Paramètres).",
          DELAI_TRAITEMENT_ALERTE, DELAI_MOBILISATION),
  "Ces hypothèses sont à remplacer par les valeurs mesurées du SDIS : tout le reste se recalcule.",
  "",
  "Onglets : Indicateurs, Communes, Centres, Sites candidats, Activité, Scénarios, Paramètres.",
  sprintf("Dernière exécution : %s", format(Sys.time(), "%d/%m/%Y %H:%M")))
writeData(wb, "Lisez-moi", txt, startRow = 1)
addStyle(wb, "Lisez-moi", titre, rows = 1, cols = 1)
setColWidths(wb, "Lisez-moi", 1, 120)

ind_x <- copy(indic)[, valeur_affichee := fifelse(format == "pct", pct(valeur),
                                           fifelse(format == "min", paste(nb(valeur, 1), "min"), nb(valeur)))]
ajouter("Indicateurs", ind_x[, .(Thème = theme, Indicateur = indicateur, Valeur = valeur_affichee, Source = source)],
        "Les chiffres clés du diagnostic. Leur évolution d'une exécution à l'autre est conservée dans outputs/historique_indicateurs.csv.",
        c(14, 70, 16, 24))

com_x <- as.data.table(st_drop_geometry(communes))[order(-indice_vulnerabilite), .(
  Code = code, Commune = nom, Habitants = population, `Population estivale` = round(population_estivale),
  `Trajet moyen (min)` = round(temps_moyen, 1), `Part hors objectif` = part_hors_objectif,
  `Accès forêt (min)` = round(acces_foret_moyen, 1), `Feux 2006-2025` = feux, `Surface brûlée (ha)` = round(surface_ha),
  `Arrêtés CatNat inondation` = catnat_inondation, `Indice de vulnérabilité` = round(indice_vulnerabilite, 3),
  Classe = as.character(classe_vulnerabilite), Prioritaire = fifelse(priorite, "oui", ""))]
ajouter("Communes", com_x, "Une ligne par commune, triée par vulnérabilité décroissante. Filtres disponibles sur chaque colonne.",
        c(8, 26, 11, 12, 11, 11, 11, 10, 11, 11, 12, 12, 10),
        list(`Part hors objectif` = st_pct, Habitants = st_nb, `Population estivale` = st_nb))
n <- nrow(com_x)
conditionalFormatting(wb, "Communes", cols = 11, rows = 5:(n + 4), type = "colourScale",
                      style = c("#F7F3EC", "#D9A86C", "#7A1E1E"))
conditionalFormatting(wb, "Communes", cols = 5, rows = 5:(n + 4), type = "databar", style = ORANGE)

cen_x <- as.data.table(st_drop_geometry(cs))[actif == TRUE][order(-population_defendue), .(
  Centre = centre, Commune = commune, `Cité par le SDIS` = fifelse(cite_par_sdis, "oui", "à confirmer"),
  `Habitants en premier appel` = round(population_defendue), `Population estivale` = round(population_estivale),
  `Ratio été / hiver` = round(ratio_estival, 2), `Trajet moyen (min)` = round(temps_moyen, 1),
  `Seul centre dans l'objectif pour (hab.)` = round(population_dependante),
  `Hab. hors objectif si indisponible` = round(habitants_basculant_hors_objectif))]
ajouter("Centres", cen_x, "Secteur théorique de premier appel de chaque centre et poids du centre dans la couverture.",
        c(24, 22, 12, 14, 14, 10, 11, 16, 16),
        list(`Habitants en premier appel` = st_nb, `Population estivale` = st_nb,
             `Seul centre dans l'objectif pour (hab.)` = st_nb, `Hab. hors objectif si indisponible` = st_nb))

sit_x <- sites$seuls[order(-gain_habitants)][1:30, .(Commune = commune, `Habitants ramenés dans l'objectif` = round(gain_habitants),
                                                     `Estivants ramenés dans l'objectif` = round(gain_estivants))]
ajouter("Sites candidats", sit_x, "Gain d'un centre supplémentaire implanté au cœur habité de la commune, un site à la fois. Voir aussi la table lectures_seignanx.csv.",
        c(28, 18, 18), list(`Habitants ramenés dans l'objectif` = st_nb, `Estivants ramenés dans l'objectif` = st_nb))

act_x <- inter[, .(Année = annee, Total = total, `Secours d'urgence aux personnes` = suap, Incendies = incendies,
                   `Feux de végétation` = feux_vegetation, `Opérations diverses` = operations_diverses,
                   `Risques technologiques` = risques_technologiques)]
ajouter("Activité", act_x, "Interventions du SDIS des Landes (DGSCGC). L'année 2012 n'est plus disponible en données ouvertes.",
        c(8, 10, 14, 10, 10, 12, 12))

scen <- fread(file.path(DOSSIER_TABLES, "synthese_scenarios.csv"), dec = ",")
scen_x <- scen[, .(Scénario = scenario, Population = fifelse(population == "population", "Habitants", "Estivale"),
                   Centres = centres, `Trajet moyen (min)` = round(trajet_moyen, 1),
                   `Délai moyen (min)` = round(delai_moyen, 1), `Part dans l'objectif` = part_dans_objectif,
                   `Hors objectif` = round(hors_objectif))]
ajouter("Scénarios", scen_x, "Résultats du simulateur (R/fonctions_scenarios.R). Chaque ligne change une seule hypothèse par rapport à la référence.",
        c(40, 12, 9, 12, 12, 12, 12), list(`Part dans l'objectif` = st_pct, `Hors objectif` = st_nb))

par_x <- data.table(
  Paramètre = c("Objectif de délai d'arrivée (min)", "Traitement de l'alerte (min)", "Mobilisation de l'équipage (min)",
                "Seuil de trajet correspondant (min)", "Vitesse de raccordement au réseau (km/h)",
                "Lits par résidence secondaire", "Lits par chambre d'hôtel", "Lits par emplacement de camping",
                "Rapport de sollicitation SUAP 75 ans et plus / moins de 75 ans (central)"),
  Valeur = c(OBJECTIF_DELAI_ARRIVEE, DELAI_TRAITEMENT_ALERTE, DELAI_MOBILISATION, SEUIL_REFERENCE, VITESSE_RACCORDEMENT,
             LITS_PAR_RESIDENCE_SECONDAIRE, LITS_PAR_CHAMBRE_HOTEL, LITS_PAR_EMPLACEMENT_CAMPING, RAPPORT_TAUX_75_PLUS[["central"]]))
par_x <- rbind(par_x, data.table(Paramètre = paste("Vitesse de référence (km/h) :", names(VITESSES)), Valeur = unname(VITESSES)))
ajouter("Paramètres", par_x, "Toutes les hypothèses du modèle. Elles se modifient dans R/config.R, puis on relance R/00_tout_executer.R.", c(70, 10))

saveWorkbook(wb, file.path(DOSSIER_SORTIES, "tableau_de_bord_sdacr.xlsx"), overwrite = TRUE)
cat("Tableau de bord écrit.\n")
print(ind_x[, .(indicateur, valeur_affichee)])
