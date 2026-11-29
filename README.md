# Diagnostic de couverture des risques des Landes

Ce projet reprend, avec les seules données ouvertes, la démarche d'un schéma départemental d'analyse et de couverture des risques (SDACR) appliquée aux Landes. Il fait le bilan de l'activité du SDIS et analyse les risques du territoire. Il mesure aussi en combien de temps les secours peuvent atteindre chaque zone habitée et chaque massif forestier, puis teste des scénarios d'organisation. Tout est automatisé : une seule commande retélécharge les données et recalcule chaque chiffre, chaque carte et le tableau de bord.

Je l'ai construit en novembre 2026 pour me confronter concrètement au travail de révision d'un SDACR. Les données internes du SDIS (interventions géolocalisées, délais réels, disponibilité des équipages) n'étant pas publiques, les temps calculés ici sont **théoriques**. Le projet est pensé pour que ces données viennent remplacer les hypothèses sans rien changer au reste.

**La note de synthèse de cinq pages est ici : [docs/note_de_synthese.pdf](docs/note_de_synthese.pdf).**

![Temps de trajet théorique depuis le centre le plus proche](outputs/figures/carte_temps_trajet.png)

## Ce que montre le diagnostic

**Le maillage est dense : l'enjeu est la disponibilité des équipages plus que la distance.** Avec 60 centres, le trajet moyen jusqu'à un habitant est de 5,9 minutes et 99,4 % de la population est à moins de 15 minutes de route. Mais si l'on ajoute 2 minutes de traitement de l'alerte et 8 minutes de mobilisation de l'équipage, 86,9 % des habitants sont atteints en moins de 20 minutes. Ce chiffre bouge beaucoup avec le délai de départ. Avec un départ en 5 minutes, on atteint 97 %. À 12 minutes, on tombe à 55 %.

**Quand le centre le plus proche est déjà engagé, la couverture chute.** Le deuxième centre n'atteint que 35 % des habitants dans le même délai. C'est la question que posent la hausse de l'activité et les interventions simultanées.

**Le secours à personne a presque doublé et continuera d'augmenter.** Le secours d'urgence aux personnes est passé de 19 430 interventions en 2010 à 35 927 en 2024. Rapporté à la population, il était au niveau des départements voisins en 2010 (51 pour 1 000 habitants). En 2023, il les dépasse de 28 % (82 contre 64). L'essentiel de la hausse depuis 2015 vient des malaises à domicile (+7 971), puis des carences ambulancières (+1 793). À l'horizon 2040, le vieillissement seul porterait l'activité vers 42 400 interventions. Si la tendance récente se poursuit, on irait jusqu'à 57 400.

**Le Seignanx ressort comme la zone la moins bien couverte… sous une réserve.** Tarnos, Ondres et Labenne cumulent une forte vulnérabilité et des temps de trajet supérieurs à 10 minutes. Un centre supplémentaire à Ondres ramènerait 17 300 habitants dans l'objectif de 20 minutes, c'est le meilleur site du département. OpenStreetMap signale pourtant à Tarnos une « caserne » sans nom, que je n'ai pas pu identifier. S'il s'agit d'un centre du SDIS, le gain d'un centre à Ondres tombe à 1 400 habitants. Le projet chiffre les deux lectures plutôt que d'en choisir une.

**L'été change l'échelle du littoral.** En pleine saison, la population présente peut théoriquement doubler. Le secteur de Moliets passe de 1 600 à 26 700 personnes, celui d'Albret de 3 500 à 40 100. Une indisponibilité du centre de Capbreton ferait sortir 91 000 personnes de l'objectif en été, contre 19 400 en hiver.

**Les grands feux touchent les massifs les plus difficiles d'accès.** Depuis 2006, la base BDIFF recense 1 905 feux de forêt dans les Landes, dont 29 % dus à la foudre, pour 4 558 hectares parcourus, dont 1 344 en 2022. Les plus étendus (Callen, Moustey, Mano) se situent au nord-est du massif. C'est là que les engins mettent le plus de temps à arriver, même en empruntant les 44 000 tronçons de pistes forestières.

| | |
|---|---|
| ![Part de la population atteinte selon le délai de mobilisation](outputs/figures/sensibilite_mobilisation.png) | ![Origine de la hausse du secours à personne](outputs/figures/hausse_secours_personne.png) |
| ![Sites candidats pour un centre supplémentaire](outputs/figures/carte_sites_candidats.png) | ![Accès aux massifs et grands feux](outputs/figures/carte_acces_massifs.png) |

## Comment le projet est construit

Le projet suit les axes d'une révision de SDACR.

| Axe | Script | Ce qu'il fait |
|---|---|---|
| Données | `01_telecharger_donnees.R` | Télécharge les 25 sources et découpe les fichiers nationaux sur les Landes |
| Territoire | `02_preparer_territoire.R` | Population au carreau de 200 m, population estivale, référentiel des centres |
| 1. Bilan et prospective | `03_activite_operationnelle.R` | Interventions 2010-2024, comparaison avec les voisins, origine de la hausse, projection 2040 |
| 3. Couverture | `04_reseau_routier.R`, `05_couverture.R` | Graphe routier de 911 000 sommets, temps de trajet vers 33 201 carreaux habités |
| 3. Aide à la décision | `06_scenarios.R` | Poids de chaque centre, meilleurs sites d'implantation, effet de la mobilisation |
| 2. Risques | `07_risques_vulnerabilite.R` | Feux de forêt, accès aux massifs, risques GASPAR, indice de vulnérabilité |
| 4. SDACR dynamique | `08_sdacr_dynamique.R` | Base géographique, tableau de bord Excel, historique des indicateurs |

Quelques choix de méthode :

- **Les temps de trajet** sont des plus courts chemins sur le réseau OpenStreetMap, transformé en graphe orienté. Le graphe respecte les sens uniques et la vitesse de chaque tronçon dépend du type de route. Un second graphe ajoute les pistes forestières pour les camions-citernes feux de forêt. Un contrôle simple : Mont-de-Marsan → Dax ressort à 48 minutes.
- **La population** vient des carreaux de 200 m de l'Insee (Filosofi 2021), recalés sur la population légale de chaque commune. La population estivale ajoute les lits touristiques : 5 par résidence secondaire, 2 par chambre d'hôtel, 3 par emplacement de camping.
- **Le référentiel des centres** croise la liste publiée par le SDIS 40 (57 centres) avec OpenStreetMap, qui en ajoute trois (Soustons, Saint-Justin, Lencouacq). Le SDIS annonce 59 centres. Le fichier `data/referentiel_casernes.csv` se corrige à la main et tout se recalcule.
- **Pour la projection**, j'ai d'abord voulu estimer l'effet du vieillissement sur un panel des départements métropolitains, avec des effets fixes département et année. Les données agrégées ne le permettent pas : la part des 75 ans et plus évolue trop lentement et de la même façon partout. Le coefficient n'est pas significatif. La projection repose donc sur une hypothèse explicite : une personne de 75 ans et plus sollicite le secours d'urgence 4 fois plus qu'une personne plus jeune, avec une fourchette de 3 à 5. Le SDIS peut la recalculer en quelques minutes à partir de ses bilans.
- **L'indice de vulnérabilité** combine six composantes à poids égaux, chacune ramenée à son rang : part des 80 ans et plus, densité, feux de forêt, inondation, risque technologique et afflux touristique. C'est une base de discussion, pas un classement définitif.

## Le simulateur

`R/fonctions_scenarios.R` recalcule la couverture en changeant une seule hypothèse à la fois :

```r
source("R/fonctions_communes.R"); source("R/fonctions_scenarios.R")
j <- charger_jumeau()
simuler(j)                                        # situation de référence
simuler(j, retirer = "Capbreton", poids = "population_estivale")
simuler(j, ajouter = "Ondres")                    # un centre de plus
simuler(j, delai_mobilisation = 5)                # équipages plus rapides
simuler(j, facteur_vitesse = 0.85)                # routes plus lentes
```

## Lancer le projet

Il faut R (4.3 ou plus) et une connexion internet pour le premier lancement, qui télécharge environ 1 Go de données.

```r
source("R/00_installer_packages.R")   # une seule fois
source("R/00_tout_executer.R")        # 10 à 15 minutes
```

Les résultats arrivent dans `outputs/` : les figures et les tables, le tableau de bord `tableau_de_bord_sdacr.xlsx` et la base `sdacr_landes.gpkg`. Le projet QGIS `qgis/sdacr_landes.qgz` lit cette base et s'ouvre directement, avec les couches déjà mises en forme ([aperçu](docs/apercu_qgis.png)). Il est reconstruit par `qgis/construire_projet_qgis.py` si besoin.

Toutes les hypothèses sont réunies dans `R/config.R` : vitesses, délais d'alerte et de mobilisation, objectif de délai, lits touristiques. On les modifie, on relance, et chaque exécution ajoute une ligne à `outputs/historique_indicateurs.csv`.

## Limites

- Les temps sont théoriques. Ils ne tiennent pas compte du trafic, de la disponibilité réelle des engins ni du centre réellement engagé. Les traces GPS et les bilans d'intervention du SDIS permettraient de les calibrer.
- La population estivale est un maximum, avec tous les lits occupés. Les lits sont répartis dans la commune au prorata des habitants, alors que les campings sont souvent en bord de mer.
- Les données BDIFF localisent les feux à la commune, pas au point d'éclosion.
- Le secours à personne de 2012 manque : le fichier n'est plus en ligne sur data.gouv.

## Sources

Toutes ouvertes : DGSCGC (interventions des SIS), Insee (Filosofi 2021 carroyé, estimations de population, projections Omphale 2022, recensement 2022, hébergement touristique), OpenStreetMap via Geofabrik (routes, pistes, centres, forêts, plans d'eau), API Géo d'Etalab (communes), BDIFF (IGN, ministère de l'Agriculture), base GASPAR (Géorisques), SDIS 40 (liste des centres).
