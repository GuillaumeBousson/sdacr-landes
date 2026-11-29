# Paramètres du projet. Tout ce qu'on peut vouloir changer est ici.

DEPARTEMENT <- "40"
NOM_DEPARTEMENT <- "Landes"

# Dossiers
DOSSIER_BRUT <- "data/brut"
DOSSIER_PREP <- "data/prep"
DOSSIER_SORTIES <- "outputs"
DOSSIER_FIGURES <- file.path(DOSSIER_SORTIES, "figures")
DOSSIER_TABLES <- file.path(DOSSIER_SORTIES, "tables")
BASE_SIG <- file.path(DOSSIER_SORTIES, "sdacr_landes.gpkg")

# Projection de travail : Lambert-93, en mètres
CRS_L93 <- 2154

# Marge autour du département pour le réseau routier (m).
# Un engin peut emprunter une route qui sort un instant du département.
MARGE_RESEAU <- 15000

# Départements de comparaison pour l'activité opérationnelle :
# les voisins, plus deux départements ruraux et forestiers de taille proche.
DEP_COMPARAISON <- c("33", "64", "47", "32", "24", "17")

# Vitesses de référence d'un engin de secours, en km/h, par type de route OSM.
# Ce sont des hypothèses de travail : elles se calibrent sur les traces GPS réelles
# des engins, que le SDIS possède et que ce projet n'a pas.
VITESSES <- c(
  motorway = 100, motorway_link = 60,
  trunk = 85, trunk_link = 55,
  primary = 75, primary_link = 50,
  secondary = 65, secondary_link = 45,
  tertiary = 55, tertiary_link = 40,
  unclassified = 45, residential = 30, living_street = 15,
  service = 20, road = 30
)
# Sur une route dont la vitesse maximale est connue dans OSM, l'engin ne dépasse
# pas cette limite et roule au plus à la vitesse ci-dessus.
# Raccordement au réseau (du centre du carreau à la route la plus proche)
VITESSE_RACCORDEMENT <- 20

# Délais avant le départ de l'engin (minutes) : traitement de l'appel puis
# mobilisation de l'équipage. Valeurs indicatives, à remplacer par celles du SDIS.
DELAI_TRAITEMENT_ALERTE <- 2
DELAI_MOBILISATION <- 8

# Objectif de lecture : délai d'arrivée sur les lieux (alerte + mobilisation + trajet).
# 20 minutes est un repère fréquent dans les SDACR pour le secours d'urgence aux
# personnes ; le SDIS 40 fixe le sien dans son propre schéma.
OBJECTIF_DELAI_ARRIVEE <- 20
SEUIL_REFERENCE <- OBJECTIF_DELAI_ARRIVEE - DELAI_TRAITEMENT_ALERTE - DELAI_MOBILISATION  # minutes de trajet
SEUILS_TRAJET <- c(5, 10, 15, 20)

# Lits touristiques par hébergement (conventions habituelles de l'Insee et de la DGE)
LITS_PAR_RESIDENCE_SECONDAIRE <- 5
LITS_PAR_CHAMBRE_HOTEL <- 2
LITS_PAR_EMPLACEMENT_CAMPING <- 3

# Années d'analyse
ANNEES_INTERVENTIONS <- 2010:2024
ANNEE_DEBUT_BDIFF <- 2006
ANNEE_FIN_BDIFF <- 2025
HORIZONS_PROJECTION <- c(2030, 2035, 2040)

# Combien de fois plus une personne de 75 ans et plus sollicite le secours d'urgence
# qu'une personne plus jeune. Hypothèse : les données ouvertes ne donnent pas l'âge
# des victimes. Le SDIS peut la recalculer directement à partir de ses bilans.
RAPPORT_TAUX_75_PLUS <- c(bas = 3, central = 4, haut = 5)
