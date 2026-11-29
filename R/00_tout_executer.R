# Lance tout le diagnostic, du téléchargement des données au tableau de bord.
# Durée indicative : 10 à 15 minutes, dont 3 à 4 pour les scénarios.
# Un journal est écrit dans outputs/journal_execution.txt.

etapes <- c(
  "R/01_telecharger_donnees.R",       # données ouvertes (ne retélécharge pas ce qui est déjà là)
  "R/02_preparer_territoire.R",       # communes, carreaux, population estivale, centres
  "R/03_activite_operationnelle.R",   # axe 1 : bilan et projection
  "R/04_reseau_routier.R",            # graphe routier et forestier
  "R/05_couverture.R",                # axe 3 : temps de trajet et couverture
  "R/06_scenarios.R",                 # axe 3 : aide à la décision
  "R/07_risques_vulnerabilite.R",     # axe 2 : feux, risques, vulnérabilité
  "R/08_sdacr_dynamique.R"            # axe 4 : base SIG, tableau de bord, historique
)

dir.create("outputs", showWarnings = FALSE)
journal <- file("outputs/journal_execution.txt", open = "wt", encoding = "UTF-8")
ecrire <- function(...) {
  ligne <- paste0(format(Sys.time(), "%H:%M:%S"), "  ", ...)
  cat(ligne, "\n"); writeLines(ligne, journal); flush(journal)
}

ecrire("Début du diagnostic")
for (e in etapes) {
  t0 <- Sys.time()
  ecrire("-> ", e)
  sortie <- capture.output(res <- tryCatch({ source(e, local = new.env(), encoding = "UTF-8"); "ok" },
                                           error = function(err) conditionMessage(err)), type = "output")
  writeLines(sortie, journal)
  if (!identical(res, "ok")) {
    ecrire("ÉCHEC : ", res)
    close(journal)
    stop("Le diagnostic s'est arrêté à ", e, " : ", res, call. = FALSE)
  }
  ecrire(sprintf("   terminé en %.0f s", as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
ecrire("Diagnostic terminé. Résultats dans outputs/, projet QGIS dans qgis/sdacr_landes.qgz.")
close(journal)
