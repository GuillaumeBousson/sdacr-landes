# Téléchargement des données ouvertes.
#
# Toutes les sources sont publiques. Le script ne retélécharge pas un fichier
# déjà présent : on peut donc le relancer sans risque après une coupure.
# Les gros fichiers nationaux (carte routière, carreaux de population) sont
# découpés sur les Landes dès la fin du téléchargement, pour que data/brut
# reste léger.

source("R/config.R")
suppressPackageStartupMessages({
  library(data.table)
  library(sf)
  library(curl)
})

options(timeout = 3600)
dir.create(DOSSIER_BRUT, recursive = TRUE, showWarnings = FALSE)
TMP <- file.path(DOSSIER_BRUT, "_temp")
dir.create(TMP, showWarnings = FALSE)

bilan <- data.table(source = character(), statut = character(), detail = character())
noter <- function(source, statut, detail = "") {
  bilan <<- rbind(bilan, data.table(source = source, statut = statut, detail = detail))
  message(sprintf("[%s] %s %s", statut, source, detail))
}

telecharger <- function(url, dest, taille_min = 500) {
  if (file.exists(dest) && file.size(dest) > taille_min) return(invisible(dest))
  message("Téléchargement : ", basename(dest))
  download.file(url, dest, mode = "wb", quiet = TRUE)
  if (!file.exists(dest) || file.size(dest) <= taille_min) stop("fichier vide ou trop petit : ", url)
  invisible(dest)
}

etape <- function(nom, code) {
  res <- tryCatch({ code; "OK" }, error = function(e) conditionMessage(e))
  if (identical(res, "OK")) noter(nom, "OK") else noter(nom, "ÉCHEC", res)
}

# Codes Insee des communes des Landes : on lit la liste fournie par l'API Géo.
communes_landes <- function() {
  f <- file.path(DOSSIER_BRUT, "communes_landes.geojson")
  unique(st_read(f, quiet = TRUE)$code)
}

# ---------------------------------------------------------------------------
# 1. Contours et population des communes (API Géo, Etalab)
etape("Communes des Landes (API Géo)", {
  telecharger(
    paste0("https://geo.api.gouv.fr/departements/", DEPARTEMENT,
           "/communes?fields=nom,code,codesPostaux,population,surface,centre",
           "&format=geojson&geometry=contour"),
    file.path(DOSSIER_BRUT, "communes_landes.geojson"))
})

# ---------------------------------------------------------------------------
# 2. Interventions des services d'incendie et de secours (DGSCGC, data.gouv)
# Le fichier 2012 n'est plus en ligne sur data.gouv : cette année manque à la série.
urls_interventions <- c(
  "2024" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20260702-094350/interventions2024.csv",
  "2023" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20250804-085406/interventions2023.csv",
  "2022" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20240403-145437/interventions2022.csv",
  "2021" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20230309-084757/interventions2021.csv",
  "2020" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20220110-100617/interventions2020.csv",
  "2019" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20201021-115017/interventions2019.csv",
  "2018" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20200407-114847/interventions2018.csv",
  "2017" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20181221-100637/interventions2017.csv",
  "2016" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20180112-143830/interventions2016.csv",
  "2015" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20170509-105407/interventions2015.csv",
  "2014" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20151112-114639/interventions2014.csv",
  "2013" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20150120-112936/interventions.csv",
  "2011" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20170509-110050/interventions2011.csv",
  "2010" = "https://static.data.gouv.fr/resources/interventions-realisees-par-les-services-d-incendie-et-de-secours/20170509-110128/interventions2010.csv"
)
dir.create(file.path(DOSSIER_BRUT, "interventions"), showWarnings = FALSE)
for (a in names(urls_interventions)) {
  etape(paste("Interventions", a), {
    telecharger(urls_interventions[[a]],
                file.path(DOSSIER_BRUT, "interventions", paste0("interventions", a, ".csv")))
  })
}

# ---------------------------------------------------------------------------
# 3. Population par département et âge (Insee) et projections Omphale 2022
etape("Estimations de population par âge (Insee)", {
  telecharger("https://www.insee.fr/fr/statistiques/fichier/1893198/estim-pop-dep-sexe-aq-1975-2023.xls",
              file.path(DOSSIER_BRUT, "estim-pop-dep-sexe-aq-1975-2023.xls"))
})
for (sc in c("Central", "Pop_basse", "Pop_haute")) {
  etape(paste("Projections Omphale", sc), {
    telecharger(paste0("https://www.insee.fr/fr/statistiques/fichier/7747107/donnees_det_", sc, ".xlsx"),
                file.path(DOSSIER_BRUT, paste0("projections_", sc, ".xlsx")))
  })
}

# ---------------------------------------------------------------------------
# 4. Population carroyée à 200 m (Insee, Filosofi 2021), découpée sur les Landes
etape("Carreaux de population 200 m (Filosofi 2021)", {
  dest <- file.path(DOSSIER_BRUT, "filosofi2021_200m_landes.csv")
  if (!file.exists(dest)) {
    zip <- file.path(TMP, "Filosofi2021_carreaux_200m_csv.zip")
    telecharger("https://www.insee.fr/fr/statistiques/fichier/8735162/Filosofi2021_carreaux_200m_csv.zip", zip)
    fichiers <- unzip(zip, list = TRUE)$Name
    f_csv <- fichiers[grepl("\\.csv$", fichiers, ignore.case = TRUE) & !grepl("reun|mart|guad|guya|mayo", fichiers, ignore.case = TRUE)]
    unzip(zip, files = f_csv, exdir = TMP, junkpaths = TRUE)
    car <- rbindlist(lapply(file.path(TMP, basename(f_csv)), fread, colClasses = "character"), fill = TRUE)
    setnames(car, tolower(names(car)))
    codes <- communes_landes()
    # lcog_geo concatène les codes des communes que touche le carreau (5 caractères chacun)
    car <- car[grepl(DEPARTEMENT, lcog_geo, fixed = TRUE)]
    dans_landes <- vapply(car$lcog_geo, function(x) {
      n <- nchar(x); any(substring(x, seq(1, n, 5), seq(5, n, 5)) %in% codes)
    }, logical(1))
    fwrite(car[dans_landes], dest)
  }
})

# ---------------------------------------------------------------------------
# 5. Hébergement touristique (Insee 2023) et logements, dont résidences secondaires (RP 2022)
etape("Capacité d'hébergement touristique (Insee)", {
  dest <- file.path(DOSSIER_BRUT, "tourisme_landes.csv")
  if (!file.exists(dest)) {
    zip <- file.path(TMP, "tourisme.zip")
    telecharger("https://www.insee.fr/fr/statistiques/fichier/2021703/base-cc-tourisme-2023-geo2023-CSV.zip", zip)
    f <- unzip(zip, exdir = TMP)
    f <- f[grepl("\\.csv$", f, ignore.case = TRUE) & !grepl("meta", f, ignore.case = TRUE)][1]
    t <- fread(f, colClasses = c(CODGEO = "character"))
    fwrite(t[substr(CODGEO, 1, 2) == DEPARTEMENT], dest)
  }
})
etape("Séries historiques du recensement (Insee)", {
  dest <- file.path(DOSSIER_BRUT, "serie_historique_landes.csv")
  if (!file.exists(dest)) {
    zip <- file.path(TMP, "serie_historique.zip")
    telecharger("https://www.insee.fr/fr/statistiques/fichier/8582555/base-cc-serie-historique-2022_csv.zip", zip)
    f <- unzip(zip, exdir = TMP)
    f <- f[grepl("\\.csv$", f, ignore.case = TRUE) & !grepl("meta", f, ignore.case = TRUE)][1]
    s <- fread(f, colClasses = c(CODGEO = "character"))
    fwrite(s[substr(CODGEO, 1, 2) == DEPARTEMENT], dest)
  }
})

# ---------------------------------------------------------------------------
# 6. Risques recensés et arrêtés de catastrophe naturelle (base GASPAR, Géorisques)
etape("Base GASPAR (Géorisques)", {
  dest_risq <- file.path(DOSSIER_BRUT, "gaspar_risques_landes.csv")
  dest_catnat <- file.path(DOSSIER_BRUT, "gaspar_catnat_landes.csv")
  if (!file.exists(dest_risq) || !file.exists(dest_catnat)) {
    zip <- file.path(TMP, "gaspar.zip")
    telecharger("https://files.georisques.fr/GASPAR/gaspar.zip", zip)
    f <- unzip(zip, exdir = file.path(TMP, "gaspar"))
    filtrer <- function(motif, dest) {
      fi <- f[grepl(motif, basename(f), ignore.case = TRUE)][1]
      if (is.na(fi)) stop("fichier introuvable dans gaspar.zip : ", motif)
      d <- fread(fi, colClasses = "character", encoding = "UTF-8")
      col <- names(d)[grepl("^cod(e)?_commune$|^code_insee$|^cod_com", names(d), ignore.case = TRUE)][1]
      fwrite(d[substr(get(col), 1, 2) == DEPARTEMENT], dest)
    }
    filtrer("risq_gaspar", dest_risq)
    filtrer("^catnat_gaspar", dest_catnat)
  }
})

# ---------------------------------------------------------------------------
# 7. Incendies de forêt (BDIFF, IGN). Le portail demande d'abord une recherche,
# puis renvoie l'export de cette recherche : on garde donc la même session.
etape("Incendies de forêt (BDIFF)", {
  dest <- file.path(DOSSIER_BRUT, "bdiff_landes.zip")
  if (!file.exists(dest)) {
    h <- new_handle(cookiefile = "", useragent = "R (projet SDACR Landes, donnees ouvertes)")
    params <- c(
      "if[dateAlerteDeb][date]" = sprintf("01/01/%d", ANNEE_DEBUT_BDIFF),
      "if[dateAlerteDeb][time][hour]" = "0", "if[dateAlerteDeb][time][minute]" = "0",
      "if[dateAlerteFin][date]" = sprintf("31/12/%d", ANNEE_FIN_BDIFF),
      "if[dateAlerteFin][time][hour]" = "23", "if[dateAlerteFin][time][minute]" = "59",
      "if[surfaceDeInc]" = "1", "if[surfaceAInc]" = "1", "if[fr]" = "1",
      "if[deprts][value]" = DEPARTEMENT, "if[submit]" = "")
    q <- paste(curl_escape(names(params)), curl_escape(params), sep = "=", collapse = "&")
    r <- curl_fetch_memory(paste0("https://bdiff.agriculture.gouv.fr/incendies?", q), handle = h)
    if (r$status_code != 200) stop("recherche BDIFF refusée (", r$status_code, ")")
    curl_download("https://bdiff.agriculture.gouv.fr/incendies/zip", dest, handle = h)
  }
})

# ---------------------------------------------------------------------------
# 8. Réseau routier, casernes et forêts (OpenStreetMap, extraction Geofabrik)
etape("OpenStreetMap (Geofabrik)", {
  dest <- file.path(DOSSIER_BRUT, "osm_landes.gpkg")
  attendues <- c("routes", "pistes", "casernes_osm", "vegetation", "eau")
  presentes <- if (file.exists(dest)) st_layers(dest)$name else character(0)
  if (!all(attendues %in% presentes)) {
    zip <- file.path(TMP, "aquitaine-latest-free.shp.zip")
    message("La carte routière fait environ 560 Mo : comptez quelques minutes.")
    telecharger("https://download.geofabrik.de/europe/france/aquitaine-latest-free.shp.zip", zip, 1e8)
    couches <- c("gis_osm_roads_free_1", "gis_osm_pois_free_1", "gis_osm_pois_a_free_1",
                "gis_osm_landuse_a_free_1", "gis_osm_water_a_free_1")
    dossier_osm <- file.path(TMP, "osm")
    if (!all(file.exists(file.path(dossier_osm, paste0(couches, ".shp"))))) {
      contenu <- unzip(zip, list = TRUE)$Name
      unzip(zip, files = contenu[sub("\\.[^.]+$", "", basename(contenu)) %in% couches],
            exdir = dossier_osm, junkpaths = TRUE)
    }

    landes <- st_union(st_read(file.path(DOSSIER_BRUT, "communes_landes.geojson"), quiet = TRUE))
    emprise <- st_buffer(st_transform(landes, CRS_L93), MARGE_RESEAU)
    filtre <- st_as_text(st_geometry(st_transform(emprise, 4326)))
    lire <- function(couche, requete = NULL) {
      st_read(file.path(dossier_osm, paste0(couche, ".shp")), quiet = TRUE,
              wkt_filter = filtre, query = requete)
    }
    ecrire <- function(x, couche) st_write(x, dest, layer = couche, quiet = TRUE, delete_layer = TRUE)

    if (!"routes" %in% presentes) {
      routes <- lire("gis_osm_roads_free_1",
        paste0("SELECT osm_id, fclass, name, ref, oneway, maxspeed, bridge, tunnel FROM gis_osm_roads_free_1 ",
               "WHERE fclass IN ('", paste(names(VITESSES), collapse = "','"), "')"))
      ecrire(st_transform(routes, CRS_L93), "routes")
    }
    # Pistes forestières (dont les pistes DFCI) : utiles pour l'accès aux massifs
    if (!"pistes" %in% presentes) {
      pistes <- lire("gis_osm_roads_free_1",
        paste0("SELECT osm_id, fclass, name, oneway FROM gis_osm_roads_free_1 ",
               "WHERE fclass IN ('track','track_grade1','track_grade2','track_grade3','track_grade4','track_grade5')"))
      ecrire(st_transform(pistes, CRS_L93), "pistes")
    }
    if (!"casernes_osm" %in% presentes) {
      p1 <- lire("gis_osm_pois_free_1", "SELECT osm_id, fclass, name FROM gis_osm_pois_free_1 WHERE fclass = 'fire_station'")
      p2 <- lire("gis_osm_pois_a_free_1", "SELECT osm_id, fclass, name FROM gis_osm_pois_a_free_1 WHERE fclass = 'fire_station'")
      p2 <- suppressWarnings(st_point_on_surface(st_make_valid(st_transform(p2, CRS_L93))))
      ecrire(rbind(st_transform(p1, CRS_L93), p2), "casernes_osm")
    }
    if (!"vegetation" %in% presentes) {
      foret <- lire("gis_osm_landuse_a_free_1",
        "SELECT osm_id, fclass FROM gis_osm_landuse_a_free_1 WHERE fclass IN ('forest','scrub','heath')")
      ecrire(st_transform(foret, CRS_L93), "vegetation")
    }
    # Grands plans d'eau (lacs, étangs), pour ne pas les compter comme zones à atteindre
    if (!"eau" %in% presentes) {
      eau <- lire("gis_osm_water_a_free_1",
        "SELECT osm_id, fclass, name FROM gis_osm_water_a_free_1 WHERE fclass IN ('water','reservoir','wetland')")
      eau <- st_make_valid(st_transform(eau, CRS_L93))
      eau <- eau[as.numeric(st_area(eau)) > 1e5, ]
      ecrire(eau, "eau")
    }
  }
})

# ---------------------------------------------------------------------------
fwrite(bilan, file.path(DOSSIER_BRUT, "bilan_telechargement.csv"))
print(bilan)
if (any(bilan$statut != "OK")) {
  message("\nCertaines sources n'ont pas pu être récupérées : relancez le script, ",
          "il reprendra là où il s'est arrêté.")
} else {
  unlink(TMP, recursive = TRUE)  # on ne supprime les gros fichiers que si tout s'est bien passé
  message("\nToutes les données sont prêtes dans ", DOSSIER_BRUT, ".")
}
