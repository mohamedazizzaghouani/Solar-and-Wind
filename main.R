
# ============================================================
# SOLAR & WIND
# Execution complete du projet
# Version R 4.6.1
# ============================================================

message("DEMARRAGE DU PROJET SOLAR & WIND")

# Creation des dossiers

dir.create("data", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

# Etape 1 : Collecte

message("ETAPE 1/4 : Collecte des donnees")
source("01_scraping.R")

# Etape 2 : Nettoyage

message("ETAPE 2/4 : Nettoyage des donnees")
source("02_data_cleaning.R")

# Etape 3 : Analyse statistique

message("ETAPE 3/4 : Analyse statistique")
source("03_statistical_analysis.R")

# Etape 4 : Visualisations

message("ETAPE 4/4 : Visualisations")
source("04_visualizations.R")

message("====================================")
message("PROJET TERMINE AVEC SUCCES")
message("70 observations mensuelles")
message("5 graphiques ggplot2")
message("Resultats disponibles dans results/")
message("Figures disponibles dans figures/")
message("====================================")
