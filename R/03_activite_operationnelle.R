# Axe 1 – Bilan de l'activité opérationnelle et projection du secours à personne.
#
# Sources : statistiques annuelles des SIS (DGSCGC, data.gouv), estimations de
# population par âge (Insee) et projections Omphale 2022 (Insee).
#
# La série 2012 manque (fichier retiré de data.gouv). La nomenclature des
# interventions a changé en 2014 : avant, une partie des accidents de la route
# était comptée en secours à victime. On travaille donc sur le « secours
# d'urgence aux personnes » (SUAP = secours à personne + accidents de
# circulation), qui reste comparable d'une nomenclature à l'autre.

source("R/fonctions_communes.R")
suppressPackageStartupMessages(library(readxl))

# ---------------------------------------------------------------------------
# 1. Interventions par département et par année
lire_interventions <- function(f) {
  d <- fread(f, encoding = "Latin-1", sep = ";", colClasses = "character")
  n <- iconv(names(d), "latin1", "UTF-8")
  n <- gsub(" ", " ", n)
  setnames(d, n)
  pick <- function(motif) {
    col <- names(d)[grepl(motif, names(d), ignore.case = TRUE)][1]
    if (is.na(col)) return(rep(NA_real_, nrow(d)))
    lire_nombre(d[[col]])
  }
  data.table(
    annee = as.integer(d[[1]]),
    code = d[[4]],
    departement = iconv(d[[5]], "latin1", "UTF-8"),
    incendies = pick("^Incendies$"),
    feux_vegetation = pick("^Feux de v.g.tations?$"),
    secours_personne = pick("^Secours . personne$"),
    accidents_circulation = pick("^Accidents de circulation$"),
    risques_technologiques = pick("^Risques technologiques$"),
    operations_diverses = pick("^Op.rations diverses$"),
    total = pick("^Total interventions$")
  )
}
fichiers <- list.files(file.path(DOSSIER_BRUT, "interventions"), "\\.csv$", full.names = TRUE)
inter <- rbindlist(lapply(fichiers, lire_interventions))
inter[grepl("^[0-9]$", code), code := paste0("0", code)]
inter[, suap := secours_personne + accidents_circulation]

# ---------------------------------------------------------------------------
# 2. Population par département et âge (estimations Insee au 1er janvier)
lire_pop_annee <- function(a) {
  x <- suppressMessages(read_excel(file.path(DOSSIER_BRUT, "estim-pop-dep-sexe-aq-1975-2023.xls"),
                                   sheet = as.character(a), col_names = FALSE, .name_repair = "minimal"))
  x <- as.data.table(x)[!is.na(x[[2]]) & grepl("^[0-9][0-9AB]{1,2}$", x[[1]])]
  v <- function(j) as.numeric(x[[j]])
  data.table(annee = a, code = x[[1]], population = v(23),
             pop_75_plus = v(18) + v(19) + v(20) + v(21) + v(22),
             pop_80_plus = v(19) + v(20) + v(21) + v(22))
}
pop <- rbindlist(lapply(2010:2023, lire_pop_annee))
pop[, part_75_plus := pop_75_plus / population]

act <- merge(inter, pop, by = c("annee", "code"))
act[, `:=`(taux_total = 1000 * total / population, taux_suap = 1000 * suap / population,
           taux_incendies = 1000 * incendies / population)]
fwrite(act, file.path(DOSSIER_PREP, "activite_departements.csv"))

# Départements « ordinaires » : on écarte Paris et la petite couronne (BSPP),
# les Bouches-du-Rhône (Marseille relève du BMPM) et l'outre-mer.
exclus <- c("75", "92", "93", "94", "13")
metro <- act[!code %in% exclus & nchar(code) == 2]

# ---------------------------------------------------------------------------
# 3. Les Landes face aux départements voisins et à la métropole
inter_landes <- inter[code == DEPARTEMENT][order(annee)]
ecrire_table(inter_landes, "interventions_landes")
reference <- rbind(
  act[code == DEPARTEMENT, .(groupe = "Landes", taux_suap = taux_suap, taux_incendies = taux_incendies, annee)],
  act[code %in% DEP_COMPARAISON, .(groupe = "Départements voisins",
      taux_suap = 1000 * sum(suap) / sum(population), taux_incendies = 1000 * sum(incendies) / sum(population)), by = annee],
  metro[, .(groupe = "Métropole (hors BSPP et BMPM)",
      taux_suap = 1000 * sum(suap) / sum(population), taux_incendies = 1000 * sum(incendies) / sum(population)), by = annee]
)
ecrire_table(reference, "taux_comparaison")

couleurs_groupes <- c("Landes" = ROUGE, "Départements voisins" = BLEU, "Métropole (hors BSPP et BMPM)" = GRIS)
g_suap <- ggplot(reference, aes(annee, taux_suap, colour = groupe)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.5) +
  scale_colour_manual(values = couleurs_groupes, name = NULL) +
  scale_x_continuous(breaks = seq(2010, 2024, 2)) +
  scale_y_continuous(limits = c(0, NA), labels = label_number(decimal.mark = ",")) +
  labs(title = "Secours d'urgence aux personnes pour 1 000 habitants",
       subtitle = "Secours à personne et accidents de circulation",
       x = NULL, y = NULL,
       caption = "Sources : DGSCGC (interventions des SIS), Insee (population au 1er janvier). Année 2012 absente des données ouvertes.\nDépartements voisins : Gironde, Pyrénées-Atlantiques, Lot-et-Garonne, Gers, Dordogne, Charente-Maritime.") +
  theme_sdacr()
enregistrer(g_suap, "taux_suap", 17, 10.5)

# Évolution des familles d'intervention dans les Landes
fam <- melt(inter_landes[, .(annee, `Secours d'urgence aux personnes` = suap, Incendies = incendies,
                             `Opérations diverses` = operations_diverses,
                             `Risques technologiques` = risques_technologiques)],
            id.vars = "annee", variable.name = "famille", value.name = "interventions")
g_fam <- ggplot(fam, aes(annee, interventions, fill = famille)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = c("Secours d'urgence aux personnes" = BLEU, "Incendies" = ROUGE,
                               "Opérations diverses" = GRIS, "Risques technologiques" = ORANGE), name = NULL) +
  scale_x_continuous(breaks = seq(2010, 2024, 2)) +
  scale_y_continuous(labels = label_number(big.mark = " "), expand = expansion(mult = c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "Interventions du SDIS des Landes par grande famille",
       x = NULL, y = NULL, caption = "Source : DGSCGC, statistiques annuelles des SIS. Année 2012 absente des données ouvertes.") +
  theme_sdacr()
enregistrer(g_fam, "familles_interventions", 17, 10.5)

# D'où vient la hausse du secours à personne ? Détail par nature (2015 -> dernière année)
detail <- function(a) {
  f <- file.path(DOSSIER_BRUT, "interventions", sprintf("interventions%d.csv", a))
  d <- fread(f, encoding = "Latin-1", sep = ";", colClasses = "character")
  setnames(d, gsub("\u00a0", " ", iconv(names(d), "latin1", "UTF-8")))
  d <- d[d[[4]] == DEPARTEMENT]
  v <- vapply(d[, 7:ncol(d)], lire_nombre, numeric(1))
  data.table(annee = a, nature = names(v), n = v)
}
derniere <- max(inter_landes$annee)
det <- rbind(detail(2015), detail(derniere))
regroupe <- function(n) fcase(
  n == "Malaises à domicile : urgence vitale", "Malaises à domicile (urgence vitale)",
  n == "Malaises à domicile : carence", "Carences ambulancières",
  n %in% c("Accidents sur voie publique", "Accidents routiers"), "Accidents de la route",
  n %in% c("Relevage de personnes", "Aides à personne", "Recherche de personnes"), "Relevages et aides à la personne",
  n == "Malaises sur voie publique", "Malaises sur la voie publique",
  n == "Accidents à domicile", "Accidents à domicile",
  n == "Autolyses", "Autolyses",
  n %in% c("Accidents sur lieux de travail", "Accidents de sport", "Malaises sur lieux de travail", "Malaises en sport",
           "Secours en piscines ou eaux intérieures", "Secours en mer (FDSM)", "Intoxications", "Autres SAV",
           "Secours en montagne"), "Autres secours",
  default = NA_character_)
det[, groupe := regroupe(nature)]
hausse <- dcast(det[!is.na(groupe), .(n = sum(n)), by = .(groupe, annee)], groupe ~ annee, value.var = "n")
setnames(hausse, c("groupe", "debut", "fin"))
hausse[, ecart := fin - debut]
ecrire_table(hausse[order(-ecart)], "hausse_secours_personne")
hausse[, groupe := factor(groupe, levels = hausse[order(ecart), groupe])]
g_hausse <- ggplot(hausse, aes(ecart, groupe)) +
  geom_col(aes(fill = ecart > 0), width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = paste0(ifelse(ecart > 0, "+", ""), nb(ecart)), hjust = ifelse(ecart > 0, -0.15, 1.15)), size = 3) +
  scale_fill_manual(values = c(`TRUE` = BLEU, `FALSE` = GRIS)) +
  scale_x_continuous(labels = label_number(big.mark = " "), expand = expansion(mult = c(0.08, 0.15))) +
  labs(title = sprintf("D'où vient la hausse du secours d'urgence aux personnes (2015-%d)", derniere),
       subtitle = "Écart du nombre d'interventions par nature, SDIS des Landes",
       x = NULL, y = NULL,
       caption = "Source : DGSCGC. Accidents de la route : toutes rubriques confondues (leur classement a changé entre 2015 et 2024).") +
  theme_sdacr() + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#EEEEEE"))
enregistrer(g_hausse, "hausse_secours_personne", 17, 9.5)

# ---------------------------------------------------------------------------
# 4. Peut-on mesurer l'effet du vieillissement avec ces données ?
# Modèle de panel sur les départements métropolitains, 2014-2023 (nomenclature stable) :
#   log(SUAP pour 1 000 hab.) = b * part des 75 ans et plus + effet département + effet année
# Résultat : non. La part des 75 ans et plus évolue lentement et au même rythme
# partout, si bien que son effet se confond avec l'effet année. Le coefficient
# n'est pas significatif. On le garde comme constat, pas comme paramètre.
panel <- metro[annee >= 2014 & is.finite(log(taux_suap))]
panel[, `:=`(y = log(taux_suap), x = 100 * part_75_plus)]
modele <- lm(y ~ x + factor(code) + factor(annee), data = panel)
b <- coef(modele)[["x"]]
# Erreurs robustes regroupées par département (calcul manuel, sans package externe)
X <- model.matrix(modele); e <- residuals(modele); bread <- solve(crossprod(X))
meat <- Reduce(`+`, lapply(split(seq_along(e), panel$code), function(i) {
  s <- crossprod(X[i, , drop = FALSE], e[i]); s %*% t(s)
}))
G <- length(unique(panel$code)); n <- nrow(X); k <- ncol(X)
vc <- (G / (G - 1)) * ((n - 1) / (n - k)) * bread %*% meat %*% bread
se_cl <- sqrt(vc["x", "x"])
effet_annee <- coef(modele)[grepl("factor\\(annee\\)", names(coef(modele)))]
annees_fe <- c(2014, as.integer(sub(".*\\)", "", names(effet_annee))))
tendance <- unname(coef(lm(c(0, effet_annee) ~ annees_fe))[2])

res_modele <- data.table(
  parametre = c("Effet d'un point de 75 ans et plus sur le taux de SUAP (log)", "Erreur type (regroupée par département)",
                "Tendance commune annuelle du taux de SUAP (log)", "Départements", "Observations"),
  valeur = c(b, se_cl, tendance, G, n))
ecrire_table(res_modele, "modele_suap")
cat(sprintf("Panel : effet du vieillissement non identifiable (%+.1f %% par point, erreur type %.1f). Tendance commune : %+.1f %% par an.\n",
            100 * (exp(b) - 1), 100 * se_cl, 100 * (exp(tendance) - 1)))

# ---------------------------------------------------------------------------
# 5. Projection du SUAP dans les Landes à l'horizon 2040
lire_projection <- function(scenario) {
  x <- suppressMessages(read_excel(file.path(DOSSIER_BRUT, paste0("projections_", scenario, ".xlsx")),
                                   sheet = "Population", skip = 5))
  x <- as.data.table(x)[ZONE == NOM_DEPARTEMENT]
  long <- melt(x, id.vars = c("ZONE", "SEXE", "TRAGE"), variable.name = "annee", value.name = "pop")
  long[, annee := as.integer(sub("POP_", "", annee))]
  long[, age_min := as.integer(sub("^\\[([0-9]+);.*", "\\1", TRAGE))]
  long[, .(population = sum(pop), pop_75_plus = sum(pop[age_min >= 75])), by = annee][
    , `:=`(part_75_plus = pop_75_plus / population, scenario = scenario)]
}
proj <- rbindlist(lapply(c("Central", "Pop_basse", "Pop_haute"), lire_projection))

base <- act[code == DEPARTEMENT & annee == 2023]
suap_2024 <- inter_landes[annee == 2024, suap]
proj <- proj[annee >= 2023]
p23 <- proj[annee == 2023, .(scenario, pop23 = population, part23 = part_75_plus)]
proj <- merge(proj, p23, by = "scenario")
# Demande « équivalente » : un habitant de 75 ans et plus compte pour k habitants plus jeunes
pond <- function(pop, p75, k) (pop - p75) + k * p75
p23k <- proj[annee == 2023, .(scenario, p75_23 = pop_75_plus)]
proj <- merge(proj, p23k, by = "scenario")
for (nm in names(RAPPORT_TAUX_75_PLUS)) {
  k <- RAPPORT_TAUX_75_PLUS[[nm]]
  proj[, (paste0("suap_k_", nm)) := base$suap * pond(population, pop_75_plus, k) / pond(pop23, p75_23, k)]
}
proj[, suap_volume_seul := base$suap * population / pop23]
proj[, suap_demographie := suap_k_central]
# Variante : la sollicitation par habitant continue aussi de croître comme depuis 2014
proj[, suap_tendance := suap_demographie * exp(tendance * (annee - 2023))]
ecrire_table(proj[annee %in% c(2023, HORIZONS_PROJECTION),
                  .(scenario, annee, population, part_75_plus, suap_volume_seul,
                    suap_k_bas, suap_k_central, suap_k_haut, suap_tendance)], "projection_suap")
saveRDS(list(proj = proj, b = b, se = se_cl, tendance = tendance, inter = inter_landes),
        file.path(DOSSIER_PREP, "activite.rds"))

hist <- inter_landes[, .(annee, suap)]
central <- proj[scenario == "Central" & annee <= 2040]
ruban <- proj[annee <= 2040, .(bas = min(suap_k_bas), haut = max(suap_k_haut)), by = annee]
g_proj <- ggplot() +
  geom_ribbon(data = ruban, aes(annee, ymin = bas, ymax = haut), fill = BLEU, alpha = 0.12) +
  geom_line(data = central, aes(annee, suap_demographie, linetype = "Effet de la démographie"), colour = BLEU, linewidth = 0.9) +
  geom_line(data = central, aes(annee, suap_tendance, linetype = "Démographie et poursuite de la tendance 2014-2023"), colour = ROUGE, linewidth = 0.9) +
  geom_line(data = hist, aes(annee, suap), colour = "#1B1B1B", linewidth = 0.9) +
  geom_point(data = hist, aes(annee, suap), colour = "#1B1B1B", size = 1.5) +
  scale_linetype_manual(values = c("Effet de la démographie" = "solid", "Démographie et poursuite de la tendance 2014-2023" = "22"), name = NULL) +
  guides(linetype = guide_legend(override.aes = list(colour = c(ROUGE, BLEU)))) +
  scale_y_continuous(labels = label_number(big.mark = " "), limits = c(0, NA)) +
  scale_x_continuous(breaks = seq(2010, 2040, 5)) +
  labs(title = "Secours d'urgence aux personnes dans les Landes : observé et projeté",
       subtitle = "Interventions par an. Projection fondée sur les projections de population Omphale 2022",
       x = NULL, y = NULL,
       caption = paste0("Hypothèse : une personne de 75 ans et plus sollicite le SUAP ", RAPPORT_TAUX_75_PLUS[["central"]],
                        " fois plus qu'une personne plus jeune.\nLa bande couvre ", RAPPORT_TAUX_75_PLUS[["bas"]], " à ",
                        RAPPORT_TAUX_75_PLUS[["haut"]], " fois et les scénarios de population bas et haut de l'Insee. Sources : DGSCGC, Insee (Omphale 2022).")) +
  theme_sdacr()
enregistrer(g_proj, "projection_suap", 17, 10.5)

c40 <- central[annee == 2040]
cat(sprintf("SUAP Landes : %s en 2023, %s en 2024. Projection 2040 (central) : %s par la démographie (%s par le seul volume), %s si la tendance se poursuit.\n",
            nb(base$suap), nb(suap_2024), nb(c40$suap_demographie), nb(c40$suap_volume_seul), nb(c40$suap_tendance)))
cat(sprintf("Part des 75 ans et plus dans les Landes : %s en 2023, %s en 2040 (Omphale central).\n",
            pct(central[annee == 2023, part_75_plus]), pct(c40$part_75_plus)))
