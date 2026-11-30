
# ============================================================
# SOLAR & WIND
# Script 03 : Analyse statistique
# Periode : 2021-2026
# Compatible R 4.6.1
# ============================================================

library(dplyr)
library(tidyr)
library(sandwich)
library(lmtest)

# 1. Importation des donnees

data_clean <- read.csv("data/clean_data.csv")
data_clean$date <- as.Date(data_clean$date)

dir.create("results", showWarnings = FALSE)

# 2. Statistiques descriptives

statistiques <- data_clean |>
  pivot_longer(
    cols = -date,
    names_to = "indice",
    values_to = "prix"
  ) |>
  group_by(indice) |>
  summarise(
    n = n(),
    moyenne = mean(prix),
    mediane = median(prix),
    ecart_type = sd(prix),
    minimum = min(prix),
    Q1 = quantile(prix, 0.25),
    Q3 = quantile(prix, 0.75),
    maximum = max(prix),
    CV = 100 * sd(prix) / mean(prix)
  )

# Conversion pour eviter le probleme utf8

statistiques_df <- as.data.frame(statistiques)

print(statistiques_df)

write.csv(
  statistiques_df,
  "results/descriptive_statistics.csv",
  row.names = FALSE
)

# 3. Spreads et Capture Rates

stopifnot(all(data_clean$TGeBASEm > 0))

data_clean <- data_clean |>
  mutate(
    spread_solar = TGePVm - TGeBASEm,
    spread_wind = TGeONSHOREm - TGeBASEm,
    capture_solar = 100 * TGePVm / TGeBASEm,
    capture_wind = 100 * TGeONSHOREm / TGeBASEm
  )

resultats_spread <- data.frame(
  Profil = c("Solar", "Wind"),
  
  Spread_moyen = c(
    mean(data_clean$spread_solar),
    mean(data_clean$spread_wind)
  ),
  
  Capture_rate_moyen = c(
    mean(data_clean$capture_solar),
    mean(data_clean$capture_wind)
  ),
  
  Pourcentage_mois_sous_BASE = c(
    100 * mean(data_clean$spread_solar < 0),
    100 * mean(data_clean$spread_wind < 0)
  )
)

print(resultats_spread)

write.csv(
  resultats_spread,
  "results/spreads_capture_rates.csv",
  row.names = FALSE
)

# 4. Correlations de Pearson

correlations <- cor(
  data_clean[, c(
    "TGeBASEm",
    "TGeONSHOREm",
    "TGePVm"
  )]
)

print(round(correlations, 4))

write.csv(
  correlations,
  "results/correlations.csv"
)

# 5. Tests de Student

test_solar <- t.test(data_clean$spread_solar)
test_wind <- t.test(data_clean$spread_wind)

test_comparaison <- t.test(
  data_clean$TGePVm,
  data_clean$TGeONSHOREm,
  paired = TRUE
)

# 6. Diagnostic d'autocorrelation

lb_solar <- Box.test(
  data_clean$spread_solar,
  lag = 12,
  type = "Ljung-Box"
)

lb_wind <- Box.test(
  data_clean$spread_wind,
  lag = 12,
  type = "Ljung-Box"
)

print(lb_solar)
print(lb_wind)

# 7. Modeles statistiques

modele_solar <- lm(
  spread_solar ~ 1,
  data = data_clean
)

modele_wind <- lm(
  spread_wind ~ 1,
  data = data_clean
)

modele_comparaison <- lm(
  I(TGePVm - TGeONSHOREm) ~ 1,
  data = data_clean
)

# 8. Correction Newey-West

nw_solar <- coeftest(
  modele_solar,
  vcov. = NeweyWest(modele_solar)
)

nw_wind <- coeftest(
  modele_wind,
  vcov. = NeweyWest(modele_wind)
)

nw_comparaison <- coeftest(
  modele_comparaison,
  vcov. = NeweyWest(modele_comparaison)
)

# 9. Tableau des resultats

tests_nw <- data.frame(
  Comparaison = c(
    "Solar - BASE",
    "Wind - BASE",
    "Solar - Wind"
  ),
  
  Estimation = c(
    nw_solar[1, 1],
    nw_wind[1, 1],
    nw_comparaison[1, 1]
  ),
  
  Erreur_standard = c(
    nw_solar[1, 2],
    nw_wind[1, 2],
    nw_comparaison[1, 2]
  ),
  
  P_value = c(
    nw_solar[1, 4],
    nw_wind[1, 4],
    nw_comparaison[1, 4]
  )
)

tests_nw$Significatif <- ifelse(
  tests_nw$P_value < 0.05,
  "Oui",
  "Non"
)

print(tests_nw)

write.csv(
  tests_nw,
  "results/tests_newey_west.csv",
  row.names = FALSE
)

# 10. Sauvegarde des donnees enrichies

write.csv(
  data_clean,
  "results/enriched_data.csv",
  row.names = FALSE
)

message("Analyse statistique terminee avec succes.")
