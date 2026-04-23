# ============================================================
# PROJET 3 — Difference-in-Differences
# Script Master : Exécution de tout le pipeline
# ============================================================
# Ce script lance les 6 étapes dans l'ordre.
# Ouvrir le projet via Projet3.Rproj dans RStudio,
# puis exécuter ce fichier.
#
# Packages requis :
#   tidyverse, sf, arrow, fixest, did, scales
#
# Pour les installer :
#   install.packages(c("tidyverse", "sf", "arrow",
#                      "fixest", "did", "scales"))
# ============================================================

cat("============================================\n")
cat("   PROJET 3 — PIPELINE COMPLET\n")
cat("   Difference-in-Differences\n")
cat("============================================\n\n")

t0 <- Sys.time()

# S'assurer qu'on est dans Projet3/
if (basename(getwd()) == "scripts") setwd("..")
stopifnot(file.exists("scripts/01_clean_real_estate.R"))
cat("Working directory :", getwd(), "\n\n")

# --- STEP 1 : Nettoyage immobilier ---
cat("▶ STEP 1/6 : Nettoyage du dataset immobilier...\n")
source("scripts/01_clean_real_estate.R", echo = FALSE)
cat("\n")

# --- STEP 2 : Nettoyage traitement ---
cat("▶ STEP 2/6 : Nettoyage du dataset de traitement...\n")
source("scripts/02_clean_treatment.R", echo = FALSE)
cat("\n")

# --- STEP 3 : Matching spatial ---
cat("▶ STEP 3/6 : Matching spatial et distances...\n")
source("scripts/03_spatial_matching.R", echo = FALSE)
cat("\n")

# --- STEP 4 : Construction du panel ---
cat("▶ STEP 4/6 : Construction du panel DiD...\n")
source("scripts/04_panel_construction.R", echo = FALSE)
cat("\n")

# --- STEP 5 : Statistiques descriptives ---
cat("▶ STEP 5/6 : Statistiques descriptives...\n")
source("scripts/05_descriptive_stats.R", echo = FALSE)
cat("\n")

# --- STEP 6 : Estimations ---
cat("▶ STEP 6/6 : Estimations économétriques...\n")
source("scripts/06_estimations.R", echo = FALSE)
cat("\n")

# --- Terminé ---
t1 <- Sys.time()
duree <- round(difftime(t1, t0, units = "mins"), 1)

cat("\n============================================\n")
cat("   PIPELINE TERMINÉ\n")
cat("   Durée totale :", duree, "minutes\n")
cat("============================================\n\n")

cat("Fichiers générés :\n")
cat("  data/     →", list.files("data"), "\n")
cat("  figures/  →", list.files("figures"), "\n")
cat("  outputs/  →", list.files("outputs"), "\n")
