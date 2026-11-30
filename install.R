# Installer uniquement les dépendances nécessaires, sans réinstaller les packages fonctionnels.
options(repos=c(CRAN="https://cloud.r-project.org"))
packages <- c("dplyr","tidyr","ggplot2","tibble","rvest","sandwich","lmtest","xml2")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing)) install.packages(missing, dependencies=NA)
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly=TRUE)) stop(paste("Package indisponible :", pkg, "— vérifier le message de chargement."))
}
message("Dépendances chargées.")
