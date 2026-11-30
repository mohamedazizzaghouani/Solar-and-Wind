# SOLAR & WIND
# Script 02 : Nettoyage des donnees
# Compatible R 4.6.1

library(dplyr)

# Importation du fichier CSV

data_raw <- read.csv(
  "data/raw_data.csv",
  skip = 1,
  header = TRUE,
  sep = ",",
  dec = ".",
  check.names = FALSE,
  fill = TRUE
)

# Selection des variables

data_clean <- data_raw |>
  select(
    month,
    TGeBASEm,
    TGeONSHOREm,
    TGePVm
  ) |>
  filter(
    !is.na(TGeBASEm),
    !is.na(TGeONSHOREm),
    !is.na(TGePVm)
  )

# Conversion des dates sans lubridate

mois <- match(
  sub(" .*", "", trimws(data_clean$month)),
  month.name
)

annee <- 2000 + as.integer(
  sub(".* ", "", trimws(data_clean$month))
)

data_clean$date <- as.Date(
  sprintf("%04d-%02d-01", annee, mois)
)

# Organisation des donnees

data_clean <- data_clean |>
  select(date, TGeBASEm, TGeONSHOREm, TGePVm) |>
  filter(
    date >= as.Date("2021-01-01"),
    date <= as.Date("2026-10-01")
  ) |>
  arrange(date)

# Verification de la qualite des donnees

stopifnot(
  nrow(data_clean) == 70,
  sum(is.na(data_clean)) == 0,
  sum(duplicated(data_clean$date)) == 0,
  identical(
    data_clean$date,
    seq(
      as.Date("2021-01-01"),
      as.Date("2026-10-01"),
      by = "month"
    )
  )
)

# Sauvegarde

write.csv(
  data_clean,
  "data/clean_data.csv",
  row.names = FALSE
)

message("Nettoyage termine : 70 observations validees.")

print(head(as.data.frame(data_clean)))