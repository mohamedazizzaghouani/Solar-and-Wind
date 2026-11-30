# SOLAR & WIND
# Script 01 : Collecte des donnees TGE

dir.create("data", showWarnings = FALSE)

url <- paste0(
  "https://tge.pl/pub/TGE/",
  "indeksy%20miesieczne/TGE_s_monthly_indices.xlsx"
)

if (!file.exists("data/raw_data.xlsx")) {
  download.file(
    url,
    destfile = "data/raw_data.xlsx",
    mode = "wb"
  )
}

if (!file.exists("data/raw_data.csv")) {
  stop("Convertir raw_data.xlsx en raw_data.csv avec Excel.")
}

message("Collecte des donnees terminee.")