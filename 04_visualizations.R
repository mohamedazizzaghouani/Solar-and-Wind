
# ============================================================
# SOLAR & WIND
# Script 04 : Visualisations statistiques
# Periode : Janvier 2021 - Octobre 2026
# Compatible R 4.6.1
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# 1. Importation des donnees nettoyees

data_clean <- read.csv("data/clean_data.csv")

data_clean$date <- as.Date(data_clean$date)

dir.create("figures", showWarnings = FALSE)

# 2. Preparation des donnees

data_long <- data_clean |>
  select(date, TGeBASEm, TGePVm, TGeONSHOREm) |>
  pivot_longer(
    cols = -date,
    names_to = "indice",
    values_to = "prix"
  )

couleurs <- c(
  "TGeBASEm" = "#64748B",
  "TGePVm" = "#E9B949",
  "TGeONSHOREm" = "#0D9488"
)

# Theme graphique commun

theme_projet <- theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# ============================================================
# FIGURE 1 : Evolution temporelle des prix
# ============================================================

p1 <- ggplot(
  data_long,
  aes(x = date, y = prix, color = indice)
) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = couleurs) +
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  labs(
    title = "Evolution des prix de l'electricite",
    subtitle = "Pologne | Janvier 2021 - Octobre 2026",
    x = NULL,
    y = "Prix (PLN/MWh)",
    color = "Indice",
    caption = "Source : TGE"
  ) +
  theme_projet

# ============================================================
# FIGURE 2 : Distribution des prix
# ============================================================

p2 <- ggplot(
  data_long,
  aes(x = indice, y = prix, fill = indice)
) +
  geom_boxplot(alpha = 0.8) +
  scale_fill_manual(values = couleurs) +
  labs(
    title = "Distribution comparative des prix",
    x = NULL,
    y = "Prix (PLN/MWh)",
    caption = "Source : TGE"
  ) +
  theme_projet +
  theme(legend.position = "none")

# ============================================================
# FIGURE 3 : Spreads par rapport au marche
# ============================================================

data_spread <- data_clean |>
  mutate(
    Solaire = TGePVm - TGeBASEm,
    Eolien = TGeONSHOREm - TGeBASEm
  ) |>
  select(date, Solaire, Eolien) |>
  pivot_longer(
    cols = -date,
    names_to = "profil",
    values_to = "spread"
  )

p3 <- ggplot(
  data_spread,
  aes(x = date, y = spread, fill = profil)
) +
  geom_col() +
  geom_hline(yintercept = 0) +
  facet_wrap(~profil, ncol = 1) +
  scale_fill_manual(
    values = c(
      "Solaire" = "#E9B949",
      "Eolien" = "#0D9488"
    )
  ) +
  labs(
    title = "Prime ou decote par rapport au marche",
    x = NULL,
    y = "Spread (PLN/MWh)",
    caption = "Source : TGE"
  ) +
  theme_projet +
  theme(legend.position = "none")

# ============================================================
# FIGURE 4 : Correlation et regression
# ============================================================

data_regression <- data_clean |>
  select(TGeBASEm, TGePVm, TGeONSHOREm) |>
  pivot_longer(
    cols = c(TGePVm, TGeONSHOREm),
    names_to = "indice",
    values_to = "prix"
  )

p4 <- ggplot(
  data_regression,
  aes(x = TGeBASEm, y = prix, color = indice)
) +
  geom_point(size = 2, alpha = 0.7) +
  geom_smooth(method = "lm", formula = y ~ x,
              se = FALSE) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  facet_wrap(~indice) +
  scale_color_manual(values = couleurs) +
  labs(
    title = "Relation avec le prix de reference",
    x = "TGeBASEm (PLN/MWh)",
    y = "Prix du profil (PLN/MWh)",
    caption = "Source : TGE"
  ) +
  theme_projet +
  theme(legend.position = "none")

# ============================================================
# FIGURE 5 : Capture Rate et saisonnalite
# ============================================================

data_capture <- data_clean |>
  filter(TGeBASEm > 0) |>
  mutate(
    mois = as.integer(format(date, "%m")),
    annee = format(date, "%Y"),
    Solaire = 100 * TGePVm / TGeBASEm,
    Eolien = 100 * TGeONSHOREm / TGeBASEm
  ) |>
  select(mois, annee, Solaire, Eolien) |>
  pivot_longer(
    cols = c(Solaire, Eolien),
    names_to = "profil",
    values_to = "capture"
  )

p5 <- ggplot(
  data_capture,
  aes(x = mois, y = annee, fill = capture)
) +
  geom_tile(color = "white") +
  facet_wrap(~profil, ncol = 1) +
  scale_x_continuous(breaks = 1:12) +
  scale_fill_gradient2(
    low = "#B45309",
    mid = "#FFFFFF",
    high = "#0D9488",
    midpoint = 100
  ) +
  labs(
    title = "Saisonnalite de la valorisation",
    subtitle = "Capture Rate : reference du marche = 100 %",
    x = "Mois",
    y = "Annee",
    fill = "Capture (%)",
    caption = "Source : TGE"
  ) +
  theme_projet

# ============================================================
# EXPORTATION DES CINQ FIGURES
# ============================================================

ggsave("figures/evolution.png",
       p1, width = 12, height = 6, dpi = 300)

ggsave("figures/boxplots.png",
       p2, width = 9, height = 6, dpi = 300)

ggsave("figures/spreads.png",
       p3, width = 12, height = 8, dpi = 300)

ggsave("figures/correlation.png",
       p4, width = 12, height = 6, dpi = 300)

ggsave("figures/seasonality.png",
       p5, width = 12, height = 9, dpi = 300)

message("Les cinq graphiques ont ete generes.")

