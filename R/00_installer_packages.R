# À lancer une seule fois : installe les packages utilisés par le projet.
paquets <- c("data.table", "sf", "igraph", "ggplot2", "scales", "readxl",
             "openxlsx", "curl", "jsonlite", "ggrepel", "patchwork")
manquants <- setdiff(paquets, rownames(installed.packages()))
if (length(manquants) > 0) install.packages(manquants)
cat("Packages prêts :", paste(paquets, collapse = ", "), "\n")
