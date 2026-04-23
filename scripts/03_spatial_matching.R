# ============================================================
# PROJET 3 — Difference-in-Differences
# Script 03 : Matching spatial et calcul des distances
# ============================================================
# Objectif : Pour chaque bien immobilier, trouver l'installation
#            IREP la plus proche et calculer la distance.
#            Filtrer selon un seuil de distance raisonnable.
#
# Input  : data/clean_real_estate.rds, data/clean_treatment.rds
# Output : data/matched_data.rds
# ============================================================

# --- 0) Librairies -------------------------------------------
library(tidyverse)
library(sf)

sf_use_s2(FALSE)  # Éviter les erreurs topologiques

cat("=== STEP 3 : Matching spatial et distances ===\n\n")

# --- Working directory ----------------------------------------
if (basename(getwd()) == "scripts") setwd("..")
cat("Working directory :", getwd(), "\n\n")

# --- 1) Charger les données -----------------------------------
maisons_sf <- readRDS("data/clean_real_estate.rds")
irep_sf    <- readRDS("data/clean_treatment.rds")

cat("Biens immobiliers :", nrow(maisons_sf), "\n")
cat("Installations IREP :", nrow(irep_sf), "\n\n")

# Vérifier que les deux sont en EPSG:2154
cat("CRS maisons :", st_crs(maisons_sf)$epsg, "\n")
cat("CRS IREP    :", st_crs(irep_sf)$epsg, "\n\n")

# --- 2) Trouver l'installation la plus proche -----------------
cat("Calcul de l'installation IREP la plus proche...\n")
cat("(Cela peut prendre quelques minutes)\n\n")

# Index de l'installation la plus proche pour chaque bien
nearest_idx <- st_nearest_feature(maisons_sf, irep_sf)

# --- 3) Calcul des distances ---------------------------------
cat("Calcul des distances...\n")

dist_m <- st_distance(
  maisons_sf,
  irep_sf[nearest_idx, ],
  by_element = TRUE
)

# Ajouter les résultats au dataset
maisons_matched <- maisons_sf %>%
  st_drop_geometry() %>%  # Plus rapide pour les manipulations
  mutate(
    dist_irep_m  = as.numeric(dist_m),
    dist_irep_km = dist_irep_m / 1000,
    # Récupérer les infos de l'installation la plus proche
    nearest_irep_id   = irep_sf$identifiant[nearest_idx],
    nearest_irep_name = irep_sf$nom_etablissement[nearest_idx],
    nearest_irep_year = irep_sf$installation_year[nearest_idx],
    nearest_irep_date = irep_sf$installation_date[nearest_idx]
  )

# --- 4) Diagnostics de distance --------------------------------
cat("\n--- Distribution des distances (km) ---\n")
print(summary(maisons_matched$dist_irep_km))

cat("\n--- Quantiles ---\n")
print(quantile(maisons_matched$dist_irep_km,
               probs = c(0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99)))

# --- 5) Filtrage par distance ---------------------------------
# On garde les biens dans un rayon de 20 km d'une installation
# (au-delà, l'effet est peu plausible)

DISTANCE_MAX_KM <- 20

maisons_filtered <- maisons_matched %>%
  filter(dist_irep_km <= DISTANCE_MAX_KM)

cat("\n--- Filtre distance ≤", DISTANCE_MAX_KM, "km ---\n")
cat("Observations avant :", nrow(maisons_matched), "\n")
cat("Observations après  :", nrow(maisons_filtered), "\n")
cat("Biens uniques       :", n_distinct(maisons_filtered$id_parcelle), "\n")
cat("% conservé          :", round(100 * nrow(maisons_filtered) / nrow(maisons_matched), 1), "%\n")

# Vérifier qu'on a toujours des biens avec >= 2 transactions
ventes_ok <- maisons_filtered %>%
  count(id_parcelle) %>%
  filter(n >= 2)

cat("\nBiens avec >= 2 transactions après filtre distance :", nrow(ventes_ok), "\n")

# Ne garder que les biens avec >= 2 transactions
maisons_filtered <- maisons_filtered %>%
  semi_join(ventes_ok, by = "id_parcelle")

cat("Observations finales :", nrow(maisons_filtered), "\n")

# --- 6) Distribution par classe de distance -------------------
maisons_filtered <- maisons_filtered %>%
  mutate(
    dist_classe = case_when(
      dist_irep_km <= 1  ~ "0-1 km",
      dist_irep_km <= 3  ~ "1-3 km",
      dist_irep_km <= 5  ~ "3-5 km",
      dist_irep_km <= 10 ~ "5-10 km",
      TRUE               ~ "10-20 km"
    ),
    dist_classe = factor(dist_classe,
                         levels = c("0-1 km", "1-3 km", "3-5 km",
                                    "5-10 km", "10-20 km"))
  )

cat("\n--- Observations par classe de distance ---\n")
print(table(maisons_filtered$dist_classe))

cat("\n--- Prix moyen par classe de distance ---\n")
maisons_filtered %>%
  group_by(dist_classe) %>%
  summarise(
    n = n(),
    prix_moyen = mean(prix, na.rm = TRUE),
    prix_m2_moyen = mean(prix_m2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  print()

# --- 7) Sauvegarde --------------------------------------------
saveRDS(maisons_filtered, "data/matched_data.rds")
cat("\n✓ Fichier sauvegardé : data/matched_data.rds\n")
cat("  (", nrow(maisons_filtered), "observations,",
    n_distinct(maisons_filtered$id_parcelle), "biens uniques)\n")
