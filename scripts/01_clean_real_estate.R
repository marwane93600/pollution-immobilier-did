# ============================================================
# PROJET 3 — Difference-in-Differences
# Script 01 : Nettoyage du dataset immobilier (DVF+)
# ============================================================
# Objectif : Charger, nettoyer et préparer le dataset DVF+
#            pour l'analyse en panel DiD.
# Input  : ../maison_dvf_plus.csv (ou parquet)
# Output : data/clean_real_estate.rds
# ============================================================

# --- 0) Librairies -------------------------------------------
library(tidyverse)
library(sf)
library(arrow)       # pour lire le parquet directement

cat("=== STEP 1 : Nettoyage du dataset immobilier ===\n\n")

# --- Working directory ----------------------------------------
# S'assurer que le working directory est Projet3/
# (si lancé depuis scripts/, remonter d'un niveau)
if (basename(getwd()) == "scripts") setwd("..")
cat("Working directory :", getwd(), "\n\n")

# --- 1) Import des données -----------------------------------
# On utilise le fichier parquet (plus rapide) ou le CSV
# Adapter le chemin selon votre configuration

# Option A : Parquet (si arrow est installé)
# maisons_raw <- read_parquet("data/maison_dvf_plus.parquet")

# Option B : CSV
maisons_raw <- read_csv(
  "data/maison_dvf_plus.csv",
  show_col_types = FALSE
)

cat("Dimensions brutes :", nrow(maisons_raw), "lignes x", ncol(maisons_raw), "colonnes\n")
cat("Colonnes :", paste(names(maisons_raw), collapse = ", "), "\n\n")

# --- 2) Premiers diagnostics ----------------------------------
cat("--- Distribution par année ---\n")
print(table(maisons_raw$anneemut))

cat("\n--- Résumé des prix ---\n")
print(summary(maisons_raw$valeur.fonciere))

cat("\n--- Résumé des surfaces ---\n")
print(summary(maisons_raw$surface.bati))

# --- 3) Nettoyage des variables --------------------------------
maisons <- maisons_raw %>%
  # Renommer les variables pour faciliter le travail
  rename(
    date_mutation  = datemut,
    annee          = anneemut,
    mois           = moismut,
    code_dep       = coddep,
    code_insee     = l_codinsee,
    prix           = valeur.fonciere,
    surface_terrain = surface.terrain,
    surface_bati   = surface.bati,
    nb_pieces      = nb.pieces,
    nb_locaux      = nblocdep,
    x              = geompar_x,
    y              = geompar_y,
    nb_ventes      = nb.ventes,
    id_parcelle    = l_idpar
  ) %>%
  mutate(
    # Convertir les types
    date_mutation = as.Date(date_mutation),
    annee         = as.integer(annee),
    mois          = as.integer(mois),
    prix          = as.numeric(prix),
    surface_bati  = as.numeric(surface_bati),
    surface_terrain = as.numeric(surface_terrain),
    nb_pieces     = as.integer(nb_pieces),
    x             = as.numeric(x),
    y             = as.numeric(y),
    nb_ventes     = as.integer(nb_ventes),
    # Code département en format standard
    code_dep      = str_pad(as.character(code_dep), 2, pad = "0")
  )

cat("\nAprès conversion des types :", nrow(maisons), "obs\n")

# --- 4) Filtres de qualité ------------------------------------

# 4a) Coordonnées valides (Lambert 93 / EPSG:2154)
maisons <- maisons %>%
  filter(!is.na(x), !is.na(y))

cat("Après filtre coordonnées :", nrow(maisons), "obs\n")

# 4b) Prix valides et réalistes
# Supprimer les valeurs manquantes et les outliers extrêmes
maisons <- maisons %>%
  filter(
    !is.na(prix),
    prix > 10000,          # Exclure prix < 10k€ (erreurs ou garages)
    prix < 5000000          # Exclure prix > 5M€ (biens exceptionnels)
  )

cat("Après filtre prix :", nrow(maisons), "obs\n")

# 4c) Surface bâtie valide
maisons <- maisons %>%
  filter(
    !is.na(surface_bati),
    surface_bati > 20,      # > 20 m² (exclure caves, garages)
    surface_bati < 500       # < 500 m² (exclure bâtiments industriels)
  )

cat("Après filtre surface :", nrow(maisons), "obs\n")

# 4d) Prix au m² réaliste
maisons <- maisons %>%
  mutate(prix_m2 = prix / surface_bati) %>%
  filter(
    prix_m2 > 500,          # > 500 €/m²
    prix_m2 < 15000          # < 15 000 €/m² (hors ultra-luxe)
  )

cat("Après filtre prix/m² :", nrow(maisons), "obs\n")

# --- 5) Garder uniquement les biens vendus au moins 2 fois ----
# ESSENTIEL pour l'estimateur within (effets fixes individuels)
# La variable nb_ventes indique déjà le nombre de ventes par bien

maisons <- maisons %>%
  filter(nb_ventes >= 2)

cat("Après filtre nb_ventes >= 2 :", nrow(maisons), "obs\n")

# Vérification : compter les ventes par id_parcelle après filtres
ventes_par_bien <- maisons %>%
  count(id_parcelle, name = "n_obs") %>%
  filter(n_obs >= 2)

cat("Nombre de biens avec >= 2 transactions après filtres :", nrow(ventes_par_bien), "\n")

# Ne garder que ces biens
maisons <- maisons %>%
  semi_join(ventes_par_bien, by = "id_parcelle")

cat("Observations finales dans le panel :", nrow(maisons), "\n\n")

# --- 6) Variables supplémentaires -----------------------------
maisons <- maisons %>%
  mutate(
    log_prix    = log(prix),
    log_prix_m2 = log(prix_m2),
    # Créer un identifiant numérique pour le bien (pour fixest)
    property_id = as.integer(factor(id_parcelle))
  )

# --- 7) Convertir en objet sf (EPSG:2154 = Lambert 93) -------
maisons_sf <- maisons %>%
  st_as_sf(coords = c("x", "y"), crs = 2154)

# --- 8) Statistiques descriptives rapides ---------------------
cat("=== RÉSUMÉ FINAL ===\n")
cat("Période :", min(maisons$annee), "-", max(maisons$annee), "\n")
cat("Observations :", nrow(maisons), "\n")
cat("Biens uniques :", n_distinct(maisons$id_parcelle), "\n")
cat("Départements :", n_distinct(maisons$code_dep), "\n")

cat("\n--- Prix ---\n")
print(summary(maisons$prix))

cat("\n--- Surface bâtie ---\n")
print(summary(maisons$surface_bati))

cat("\n--- Prix au m² ---\n")
print(summary(maisons$prix_m2))

cat("\n--- Transactions par année ---\n")
print(table(maisons$annee))

cat("\n--- Distribution nb_ventes par bien ---\n")
print(table(maisons$nb_ventes))

# --- 9) Sauvegarde --------------------------------------------
saveRDS(maisons_sf, "data/clean_real_estate.rds")
cat("\n✓ Fichier sauvegardé : data/clean_real_estate.rds\n")

# Sauvegarder aussi une version tabulaire (sans géométrie) pour rapidité
saveRDS(maisons, "data/clean_real_estate_df.rds")
cat("✓ Fichier sauvegardé : data/clean_real_estate_df.rds\n")
