"""Construit le projet QGIS du diagnostic (qgis/sdacr_landes.qgz).

Le projet lit outputs/sdacr_landes.gpkg en chemin relatif : il suffit de relancer
le pipeline R pour que les cartes se mettent à jour à la prochaine ouverture.

Lancement (avec le Python de QGIS) :
    python3 qgis/construire_projet_qgis.py
Sous Windows, depuis l'OSGeo4W Shell :
    python-qgis qgis/construire_projet_qgis.py
"""
import os
import sys

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")
from qgis.core import (
    Qgis, QgsApplication, QgsProject, QgsVectorLayer, QgsRasterLayer, QgsCoordinateReferenceSystem,
    QgsCategorizedSymbolRenderer, QgsRendererCategory, QgsFillSymbol, QgsMarkerSymbol,
    QgsSingleSymbolRenderer, QgsPalLayerSettings, QgsTextFormat, QgsTextBufferSettings,
    QgsVectorLayerSimpleLabeling, QgsGraduatedSymbolRenderer, QgsRendererRange,
    QgsMapSettings, QgsMapRendererParallelJob, QgsRectangle, QgsLayerTreeGroup,
)
from qgis.PyQt.QtGui import QColor, QFont
from qgis.PyQt.QtCore import QSize

RACINE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BASE = os.path.join(RACINE, "outputs", "sdacr_landes.gpkg")
SORTIE = os.path.join(RACINE, "qgis", "sdacr_landes.qgz")

PALETTE_TEMPS = {
    "moins de 5 min": "#FFF3D6", "5 à 10 min": "#F9C784", "10 à 15 min": "#F08A4B",
    "15 à 20 min": "#C8553D", "plus de 20 min": "#7A1E1E",
}
PALETTE_VULN = {
    "très faible": "#F3EFE6", "faible": "#E6D3B3", "moyenne": "#D9A86C",
    "forte": "#C0673A", "très forte": "#7A1E1E",
}
BLEU = "#1F4E79"

app = QgsApplication([], False)
app.initQgis()
projet = QgsProject.instance()
projet.setCrs(QgsCoordinateReferenceSystem("EPSG:2154"))
projet.setTitle("Diagnostic de couverture des risques – Landes")
projet.setFilePathStorage(Qgis.FilePathType.Relative)


def couche(nom_couche, titre, filtre=None):
    uri = f"{BASE}|layername={nom_couche}"
    lyr = QgsVectorLayer(uri, titre, "ogr")
    if not lyr.isValid():
        sys.exit(f"Couche introuvable : {nom_couche}")
    if filtre:
        lyr.setSubsetString(filtre)
    return lyr


def categories(lyr, champ, palette, contour=None):
    cats = []
    for valeur, couleur in palette.items():
        sym = QgsFillSymbol.createSimple({
            "color": couleur,
            "outline_style": "solid" if contour else "no",
            "outline_color": contour or couleur,
            "outline_width": "0.1",
        })
        cats.append(QgsRendererCategory(valeur, sym, valeur))
    lyr.setRenderer(QgsCategorizedSymbolRenderer(champ, cats))


def etiquettes(lyr, champ, taille=8, echelle_max=None):
    s = QgsPalLayerSettings()
    s.fieldName = champ
    fmt = QgsTextFormat()
    fmt.setFont(QFont("Arial"))
    fmt.setSize(taille)
    buf = QgsTextBufferSettings()
    buf.setEnabled(True)
    buf.setSize(0.8)
    buf.setColor(QColor("white"))
    fmt.setBuffer(buf)
    s.setFormat(fmt)
    if echelle_max:
        s.scaleVisibility = True
        s.minimumScale = echelle_max
        s.maximumScale = 1
    lyr.setLabeling(QgsVectorLayerSimpleLabeling(s))
    lyr.setLabelsEnabled(True)


racine = projet.layerTreeRoot()
g_decision = racine.addGroup("Aide à la décision")
g_couv = racine.addGroup("Couverture opérationnelle")
g_risques = racine.addGroup("Risques et vulnérabilité")
g_fond = racine.addGroup("Fond de carte")

# --- Aide à la décision ------------------------------------------------------
centres = couche("centres", "Centres d'incendie et de secours", '"actif" = 1')
centres.setRenderer(QgsSingleSymbolRenderer(QgsMarkerSymbol.createSimple(
    {"name": "circle", "color": BLEU, "outline_color": "white", "outline_width": "0.4", "size": "3"})))
etiquettes(centres, "centre", 8, echelle_max=600000)

prio = couche("communes", "Communes prioritaires", '"priorite" = 1')
prio.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
    {"color": "0,0,0,0", "outline_color": "#1B1B1B", "outline_width": "0.8"})))
etiquettes(prio, "nom", 8)

sites = couche("sites_candidats", "Sites candidats pour un centre supplémentaire", '"gain_habitants" > 2000')
rangs = []
for bas, haut, taille, lib in [(2000, 6000, 4, "2 000 à 6 000 habitants"),
                               (6000, 1e7, 7, "plus de 6 000")]:
    sym = QgsMarkerSymbol.createSimple({"name": "circle", "color": "#C8553D", "outline_color": "white", "size": str(taille)})
    rangs.append(QgsRendererRange(bas, haut, sym, lib))
sites.setRenderer(QgsGraduatedSymbolRenderer("gain_habitants", rangs))
etiquettes(sites, "nom", 7)
sites.setOpacity(0.85)

for lyr in (centres, prio, sites):
    projet.addMapLayer(lyr, False)
    g_decision.addLayer(lyr)

# --- Couverture --------------------------------------------------------------
secteurs = couche("secteurs_premier_appel", "Secteurs théoriques de premier appel")
secteurs.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
    {"color": "0,0,0,0", "outline_color": BLEU, "outline_width": "0.3"})))
temps = couche("temps_trajet_500m", "Temps de trajet depuis le centre le plus proche")
categories(temps, "classe", PALETTE_TEMPS)
carreaux = couche("carreaux_200m", "Carreaux habités de 200 m (délai d'arrivée)")
rangs = []
for bas, haut, couleur, lib in [(0, 15, "#FFF3D6", "moins de 15 min"), (15, 20, "#F9C784", "15 à 20 min"),
                                (20, 25, "#C8553D", "20 à 25 min"), (25, 999, "#7A1E1E", "plus de 25 min")]:
    rangs.append(QgsRendererRange(bas, haut, QgsFillSymbol.createSimple({"color": couleur, "outline_style": "no"}), lib))
carreaux.setRenderer(QgsGraduatedSymbolRenderer("delai_arrivee", rangs))
for lyr, visible in ((secteurs, False), (temps, True), (carreaux, False)):
    projet.addMapLayer(lyr, False)
    noeud = g_couv.addLayer(lyr)
    noeud.setItemVisibilityChecked(visible)

# --- Risques -----------------------------------------------------------------
vuln = couche("communes", "Indice de vulnérabilité des communes")
categories(vuln, "classe_vulnerabilite", PALETTE_VULN, contour="#FFFFFF")
acces = couche("acces_massifs_1km", "Accès des engins aux massifs (routes et pistes)")
categories(acces, "classe", PALETTE_TEMPS)
for lyr in (vuln, acces):
    projet.addMapLayer(lyr, False)
    noeud = g_risques.addLayer(lyr)
    noeud.setItemVisibilityChecked(False)

# --- Fond --------------------------------------------------------------------
limites = couche("communes", "Limites communales")
limites.setRenderer(QgsSingleSymbolRenderer(QgsFillSymbol.createSimple(
    {"color": "#F4F1EA", "outline_color": "#FFFFFF", "outline_width": "0.15"})))
etiquettes(limites, "nom", 7, echelle_max=150000)
projet.addMapLayer(limites, False)
g_fond.addLayer(limites)
osm = QgsRasterLayer("type=xyz&url=https://tile.openstreetmap.org/{z}/{x}/{y}.png&zmax=19&zmin=0",
                     "OpenStreetMap (connexion internet)", "wms")
projet.addMapLayer(osm, False)
noeud = g_fond.addLayer(osm)
noeud.setItemVisibilityChecked(False)

# Vue de départ centrée sur les Landes (sinon QGIS s'ouvre sur une carte vide)
from qgis.core import QgsReferencedRectangle
emprise = limites.extent()
emprise.grow(5000)
projet.viewSettings().setDefaultViewExtent(QgsReferencedRectangle(emprise, projet.crs()))
projet.viewSettings().setPresetFullExtent(QgsReferencedRectangle(emprise, projet.crs()))

projet.write(SORTIE)
print("Projet écrit :", SORTIE)

# --- Aperçu de contrôle --------------------------------------------------------
if "--apercu" in sys.argv:
    reglages = QgsMapSettings()
    reglages.setLayers([centres, prio, temps, limites])
    reglages.setDestinationCrs(projet.crs())
    reglages.setOutputSize(QSize(1100, 1250))
    reglages.setBackgroundColor(QColor("white"))
    ext = limites.extent()
    ext.grow(3000)
    reglages.setExtent(ext)
    job = QgsMapRendererParallelJob(reglages)
    job.start()
    job.waitForFinished()
    job.renderedImage().save(os.path.join(RACINE, "docs", "apercu_qgis.png"))
    print("Aperçu enregistré.")

app.exitQgis()
