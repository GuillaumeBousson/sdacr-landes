// Note de synthèse du diagnostic (docs/note_de_synthese.docx puis PDF)
const fs = require("fs");
const path = require("path");
const {
  Document, Packer, Paragraph, TextRun, ImageRun, Table, TableRow, TableCell, AlignmentType,
  WidthType, BorderStyle, ShadingType, Footer, PageNumber, LevelFormat, HeadingLevel, TabStopType,
} = require("docx");

const RACINE = path.join(__dirname, "..");
const FIG = (f) => fs.readFileSync(path.join(RACINE, "outputs", "figures", f));
const BLEU = "1F4E79", GRIS = "6B6B6B", ROUGE = "B3261E";
const POLICE = "Arial";

// Espaces insécables dans les nombres (« 35 927 ») et devant « % »
const nbsp = (t) => t.replace(/(\d) (?=\d{3}\b)/g, "$1\u00A0").replace(/ %/g, "\u00A0%").replace(/ :/g, "\u00A0:");
const T = (t, o = {}) => new TextRun({ text: nbsp(t), ...o });
const p = (texte, opts = {}) => new Paragraph({
  spacing: { after: 120, line: 288 }, alignment: AlignmentType.JUSTIFIED, ...opts,
  children: (Array.isArray(texte) ? texte : [texte]).map((t) => typeof t === "string" ? T(t) : t),
});
const b = (t) => T(t, { bold: true });
const h1 = (t) => new Paragraph({ heading: HeadingLevel.HEADING_1, children: [new TextRun(t)] });
const h2 = (t) => new Paragraph({ heading: HeadingLevel.HEADING_2, children: [new TextRun(t)] });
const puce = (texte) => new Paragraph({
  numbering: { reference: "puces", level: 0 }, spacing: { after: 80, line: 276 }, alignment: AlignmentType.JUSTIFIED,
  children: (Array.isArray(texte) ? texte : [texte]).map((t) => typeof t === "string" ? T(t) : t),
});
const figure = (fichier, largeur_px, hauteur_px, cible_cm, legende) => {
  const w = Math.round(cible_cm / 2.54 * 96);
  const h = Math.round(w * hauteur_px / largeur_px);
  return [
    new Paragraph({ alignment: AlignmentType.CENTER, spacing: { before: 120, after: 40 }, keepNext: true,
      children: [new ImageRun({ type: "png", data: FIG(fichier), transformation: { width: w, height: h },
        altText: { title: legende, description: legende, name: fichier } })] }),
    new Paragraph({ alignment: AlignmentType.CENTER, spacing: { after: 200 },
      children: [new TextRun({ text: legende, italics: true, size: 17, color: GRIS })] }),
  ];
};

// Tableau des scénarios
const bord = { style: BorderStyle.SINGLE, size: 4, color: "D9DCE1" };
const bords = { top: bord, bottom: bord, left: { style: BorderStyle.NONE, size: 0, color: "FFFFFF" }, right: { style: BorderStyle.NONE, size: 0, color: "FFFFFF" } };
const LARG = [5200, 1950, 1950];
const cellule = (t, j, entete = false) => new TableCell({
  width: { size: LARG[j], type: WidthType.DXA }, borders: bords,
  shading: entete ? { fill: BLEU, type: ShadingType.CLEAR, color: "auto" } : undefined,
  margins: { top: 60, bottom: 60, left: 100, right: 100 },
  children: [new Paragraph({ alignment: j === 0 ? AlignmentType.LEFT : AlignmentType.RIGHT,
    children: [T(t, { bold: entete, color: entete ? "FFFFFF" : "1B1B1B", size: 18 })] })],
});
const lignes = [
  ["Scénario", "Habitants atteints en moins de 20 min", "Habitants hors objectif"],
  ["Situation de référence (60 centres)", "86,9 %", "56 900"],
  ["Mobilisation des équipages en 5 min", "97,3 %", "11 500"],
  ["Mobilisation des équipages en 12 min", "54,5 %", "197 200"],
  ["Vitesses réduites de 15 %", "77,3 %", "98 400"],
  ["Un centre supplémentaire à Ondres", "90,9 %", "39 600"],
  ["Trois centres (Ondres, Orist, Saint-Martin-de-Hinx)", "93,3 %", "29 200"],
];
const tableau = new Table({
  width: { size: LARG.reduce((a, c) => a + c, 0), type: WidthType.DXA }, columnWidths: LARG,
  rows: lignes.map((l, i) => new TableRow({ tableHeader: i === 0, children: l.map((t, j) => cellule(t, j, i === 0)) })),
});

const doc = new Document({
  creator: "Guillaume Bousson",
  title: "Diagnostic de couverture des risques des Landes – note de synthèse",
  styles: {
    default: { document: { run: { font: POLICE, size: 21, color: "1B1B1B" } } },
    paragraphStyles: [
      { id: "Heading1", name: "Heading 1", basedOn: "Normal", next: "Normal", quickFormat: true,
        run: { font: POLICE, size: 28, bold: true, color: BLEU },
        paragraph: { spacing: { before: 300, after: 120 }, keepNext: true, outlineLevel: 0 } },
      { id: "Heading2", name: "Heading 2", basedOn: "Normal", next: "Normal", quickFormat: true,
        run: { font: POLICE, size: 23, bold: true, color: "1B1B1B" },
        paragraph: { spacing: { before: 200, after: 80 }, keepNext: true, outlineLevel: 1 } },
    ],
  },
  numbering: { config: [{ reference: "puces", levels: [{ level: 0, format: LevelFormat.BULLET, text: "•",
    alignment: AlignmentType.LEFT, style: { paragraph: { indent: { left: 400, hanging: 260 } } } }] }] },
  sections: [{
    properties: { page: { margin: { top: 1250, bottom: 1250, left: 1250, right: 1250 } } },
    footers: { default: new Footer({ children: [new Paragraph({
      tabStops: [{ type: TabStopType.RIGHT, position: 9400 }],
      children: [new TextRun({ text: "Diagnostic de couverture des risques des Landes – Guillaume Bousson", size: 16, color: GRIS }),
                 new TextRun({ children: ["\t", PageNumber.CURRENT], size: 16, color: GRIS })] })] }) },
    children: [
      new Paragraph({ spacing: { after: 60 }, children: [new TextRun({ text: "NOTE DE SYNTHÈSE", bold: true, size: 18, color: ROUGE, characterSpacing: 40 })] }),
      new Paragraph({ spacing: { after: 80 }, children: [new TextRun({ text: "Diagnostic de couverture des risques des Landes", bold: true, size: 38, color: BLEU })] }),
      new Paragraph({ spacing: { after: 240 }, border: { bottom: { style: BorderStyle.SINGLE, size: 6, color: BLEU, space: 6 } },
        children: [new TextRun({ text: "Une révision de SDACR menée sur données ouvertes  ·  Guillaume Bousson  ·  novembre 2026", size: 19, color: GRIS })] }),

      h2("En bref"),
      puce([b("Le maillage est dense. "), "Avec 60 centres, le trajet moyen jusqu'à un habitant est de 5,9 minutes et 99,4 % de la population vit à moins de 15 minutes de route d'un centre."]),
      puce([b("Le délai dépend surtout du départ des équipages. "), "En comptant 10 minutes d'alerte et de mobilisation, 86,9 % des habitants sont atteints en moins de 20 minutes. Ce serait 97 % avec un départ en 5 minutes, et 55 % avec un départ en 12 minutes."]),
      puce([b("La couverture se fragilise quand le premier centre est déjà engagé. "), "Le deuxième centre n'atteint que 35 % des habitants dans le même délai."]),
      puce([b("Le secours à personne a presque doublé depuis 2010 "), "et progresse plus vite que chez les voisins. La hausse vient d'abord des malaises à domicile. Le vieillissement à lui seul porterait l'activité de 35 100 interventions en 2023 à environ 42 400 en 2040."]),
      puce([b("Deux territoires demandent une attention particulière : "), "le Seignanx (Tarnos, Ondres, Labenne), sous réserve d'une vérification sur l'implantation des centres, et le nord-est du massif forestier, où ont eu lieu les plus grands feux et où l'accès est le plus long."]),

      h1("1. Objet et méthode"),
      p("Un SDACR dresse l'inventaire des risques du département et fixe les objectifs de couverture du SDIS. Ce travail en reprend la démarche avec les seules données publiques. Il commence par le bilan de l'activité et sa projection. Viennent ensuite l'analyse des risques et de la vulnérabilité des communes, puis l'étude de la couverture opérationnelle et de scénarios d'organisation. Il se termine par un outil qui se met à jour sans repartir de zéro."),
      p("Les temps de trajet sont calculés sur le réseau routier OpenStreetMap, transformé en graphe de 911 000 points. La vitesse dépend du type de route et un second réseau ajoute les 44 000 tronçons de pistes forestières. La population provient des carreaux de 200 mètres de l'Insee. La population estivale ajoute les lits touristiques de chaque commune. Les centres sont ceux publiés par le SDIS 40, positionnés grâce à OpenStreetMap. Tous les temps sont théoriques : ils supposent un engin disponible et une circulation normale. Les données internes du SDIS permettraient de les caler sur la réalité."),

      h1("2. Une activité qui change de nature"),
      p(["Le SDIS des Landes a réalisé 39 383 interventions en 2024. Le secours d'urgence aux personnes en représente 91 %. Il est passé de 19 430 interventions en 2010 à 35 927 en 2024, soit une hausse de 85 %, quand la population n'augmentait que d'environ 12 %. Rapporté au nombre d'habitants, ce taux était identique à celui des départements voisins en 2010, autour de 51 pour 1 000. ", b("En 2023, il les dépasse de 28 %"), " (82 contre 64)."]),
      p("Le détail des natures d'intervention montre d'où vient la hausse. Entre 2015 et 2024, les malaises à domicile avec urgence vitale sont passés de 7 043 à 15 014. Viennent ensuite les carences ambulancières (+1 793), puis les relevages et aides à la personne (+1 478). Ces missions traduisent le vieillissement et les tensions de l'offre de soins plus qu'une montée des accidents."),
      ...figure("hausse_secours_personne.png", 1338, 748, 14, "Figure 1. Évolution du secours d'urgence aux personnes par nature, 2015-2024"),
      p("Pour la projection, j'ai d'abord cherché à mesurer l'effet du vieillissement sur un panel des départements métropolitains. Les données agrégées ne le permettent pas : la part des 75 ans et plus évolue trop lentement et partout au même rythme. La projection repose donc sur une hypothèse affichée, qu'une personne de 75 ans et plus sollicite le secours quatre fois plus qu'une personne plus jeune. Avec les projections de population de l'Insee, l'activité atteindrait environ 42 400 interventions en 2040. Si la sollicitation par habitant continue aussi de croître comme depuis 2014, elle approcherait 57 400. Les bilans du SDIS, qui renseignent l'âge des victimes, permettraient de fixer ce rapport en quelques minutes."),

      h1("3. Les risques du territoire"),
      p(["La base BDIFF recense ", b("1 905 feux de forêt dans les Landes depuis 2006"), ", pour 4 558 hectares parcourus. Près de 29 % sont dus à la foudre et la plupart éclosent en juillet et en août. L'année 2022 domine la série avec 1 344 hectares. Les feux les plus étendus, à Callen, Moustey et Mano, se situent au nord-est du massif. C'est aussi la zone où les engins mettent le plus de temps à arriver, même en empruntant les pistes forestières."]),
      p("Un indice de vulnérabilité croise six dimensions pour chaque commune : part des 80 ans et plus, densité, feux de forêt, inondation, risque technologique et afflux touristique. Les composantes sont ramenées à leur rang et pondérées à égalité, ce qui en fait une base de discussion plutôt qu'un classement définitif. Huit communes combinent une forte vulnérabilité et un trajet moyen supérieur à 10 minutes : Ondres, Labenne et Tarnos sur la côte sud, puis Azur, Rivière-Saas-et-Gourby, Saubusse, Maillas et Saint-Gor."),

      ...figure("carte_acces_massifs.png", 1259, 1496, 8.6, "Figure 2. Temps d'accès théorique aux massifs par les routes et les pistes, et grands feux depuis 2006"),
      h1("4. Une couverture dense, une disponibilité fragile"),
      p("La carte des temps de trajet montre un maillage régulier. Les zones à plus de 20 minutes sont pour l'essentiel des espaces inhabités : la forêt du nord-est, la bande côtière sans route entre les grands lacs et l'océan, et les marges du département. Pour les habitants, la vraie variable est le délai de départ. Chaque minute de mobilisation gagnée ou perdue déplace des dizaines de milliers de personnes de part et d'autre de l'objectif de 20 minutes."),
      ...figure("sensibilite_mobilisation.png", 1338, 826, 13.5, "Figure 3. Part de la population atteinte en moins de 20 minutes selon le délai de mobilisation"),
      p("Le simulateur rejoue la couverture en changeant une hypothèse à la fois. Le tableau ci-dessous résume les principaux scénarios. Retirer un centre montre aussi son poids réel dans le dispositif. Une indisponibilité du centre de Capbreton ferait sortir de l'objectif 19 400 habitants en hiver et 91 000 personnes en été. Viennent ensuite Mont-de-Marsan, Saint-Martin-de-Seignanx et Biscarrosse."),
      tableau,
      new Paragraph({ spacing: { before: 60, after: 200 }, children: [new TextRun({ text: "Tableau 1. Effet de quelques scénarios sur la couverture des habitants (délai d'arrivée estimé)", italics: true, size: 17, color: GRIS })] }),
      p(["L'été change l'échelle du littoral. Le secteur théorique de Moliets passe de 1 600 à 26 700 personnes, celui d'Albret de 3 500 à 40 100. ", b("Le dimensionnement des centres côtiers devrait se raisonner sur la population de pointe"), ", qui peut doubler à l'échelle du département."]),

      h1("5. Le Seignanx : un besoin à confirmer"),
      p("Le résultat le plus net du modèle porte sur la côte sud. Tarnos, Ondres et Labenne comptent près de 27 000 habitants. Les deux premières dépendent en premier appel du centre de Saint-Martin-de-Seignanx, la troisième de celui de Capbreton, et toutes trois sont en moyenne à plus de 10 minutes de trajet. Un centre supplémentaire à Ondres ramènerait 17 300 habitants dans l'objectif de 20 minutes, de loin le meilleur gain du département. Orist et Saint-Martin-de-Hinx suivent, avec environ 5 900 et 4 500 habitants."),
      p("Ce résultat repose pourtant sur une information que les données ouvertes ne tranchent pas. OpenStreetMap signale à Tarnos une caserne sans nom, absente de la liste publiée par le SDIS et que je n'ai pas pu identifier. S'il s'agit d'un centre du SDIS, le gain d'un centre à Ondres tombe à 1 400 habitants. Les centres des départements voisins, Anglet notamment, ne changent presque rien au constat. La première chose à faire serait donc de vérifier ce point avec le service SIG, avant toute conclusion."),

      h1("6. Vers un SDACR dynamique"),
      p("Tout le diagnostic se relance d'une seule commande, qui retélécharge les données et recalcule chaque chiffre. Il produit trois supports. Une base géographique est ouverte par un projet QGIS déjà mis en forme. Un tableau de bord Excel trie les communes et les centres. Un historique des indicateurs s'enrichit d'une ligne à chaque exécution. On peut ainsi suivre la couverture chaque année plutôt que tous les cinq ans, et mesurer l'effet d'une décision au moment où elle est prise."),
      p("Le modèle a été conçu pour accueillir les données du SDIS sans changer d'architecture. Trois apports le rendraient bien plus précis :"),
      puce([b("les traces GPS des engins, "), "pour remplacer les vitesses de référence par des vitesses observées ;"]),
      puce([b("les délais de mobilisation par centre et par heure, "), "pour remplacer l'hypothèse uniforme de 8 minutes, qui pèse le plus sur les résultats ;"]),
      puce([b("les interventions géolocalisées, "), "pour pondérer la couverture par la demande réelle et calibrer la projection par âge."]),

      h2("Limites"),
      p("Les temps restent théoriques et ne tiennent compte ni du trafic ni de la disponibilité réelle des engins. La population estivale est un maximum, calculé avec tous les lits occupés. Les feux sont localisés à la commune et non au point d'éclosion. Le référentiel compte 60 centres pour 59 annoncés par le SDIS : l'écart est signalé et se corrige dans un simple fichier."),
      h2("Annexe : temps de trajet théorique depuis le centre le plus proche"),
      ...figure("carte_temps_trajet.png", 1259, 1338, 11.5, "Figure 4. Temps de trajet théorique sur une grille de 500 m, engin disponible, hors alerte et mobilisation"),
      new Paragraph({ spacing: { before: 200 }, children: [new TextRun({ text: "Sources : DGSCGC, Insee (Filosofi 2021, estimations de population, Omphale 2022, recensement 2022, tourisme), OpenStreetMap (Geofabrik), API Géo, BDIFF, base GASPAR, SDIS 40. Code et données : github.com/GuillaumeBousson/sdacr-landes.", size: 16, color: GRIS })] }),
    ],
  }],
});

Packer.toBuffer(doc).then((buf) => {
  fs.writeFileSync(path.join(__dirname, "note_de_synthese.docx"), buf);
  console.log("note écrite");
});
