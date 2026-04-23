# ============================================================
# PROJET 3 — Difference-in-Differences
# Script 04 : Construction du panel et variables de traitement
# ============================================================
# Objectif : Construire le panel (bien × temps) avec les
#            variables DiD : post, treated, treated×post.
#            Attention : DiD ÉCHELONNÉ (staggered) car chaque
#            bien a sa propre date de traitement.
#
# Input  : data/matched_data.rds
# Output : data/panel_did.rds
# ============================================================

# --- 0) Librairies -------------------------------------------
library(tidyverse)

cat("=== STEP 4 : Construction du panel DiD ===\n\n")

# --- Working directory ----------------------------------------
if (basename(getwd()) == "scripts") setwd("..")
cat("Working directory :", getwd(), "\n\n")

# --- 1) Charger les données matchées --------------------------
df <- readRDS("data/matched_data.rds")

cat("Observations :", nrow(df), "\n")
cat("Biens uniques :", n_distinct(df$id_parcelle), "\n\n")

# --- 2) Seuils de traitement ---------------------------------
# Le traitement est défini par la PROXIMITÉ à une installation :
# - treated = 1 si distance < seuil (zone d'impact)
# - treated = 0 sinon (zone de contrôle)
#
# Nous utilisons deux seuils pour des analyses de robustesse :
# - Seuil principal : 5 km (littérature standard)
# - Seuil alternatif : 3 km (plus restrictif)

SEUIL_PRINCIPAL <- 5   # km
SEUIL_ALTERNATIF <- 3  # km

# --- 3) Variables de traitement DiD ---------------------------
panel <- df %>%
  mutate(
    # === Variable TREATED ===
    # = 1 si le bien est dans la zone d'impact de l'installation
    treated_5km = as.integer(dist_irep_km <= SEUIL_PRINCIPAL),
    treated_3km = as.integer(dist_irep_km <= SEUIL_ALTERNATIF),

    # === Variable POST ===
    # = 1 si la vente a lieu APRÈS la date d'installation
    # (strictement après : la feuille de route spécifie "après")
    # C'est un DiD ÉCHELONNÉ : chaque bien a sa propre date de traitement
    post = as.integer(annee > nearest_irep_year),

    # === Interaction treated × post (= effet DiD) ===
    did_5km = treated_5km * post,
    did_3km = treated_3km * post,

    # === Variables pour Callaway & Sant'Anna ===
    # treatment_year : année de traitement pour les biens traités
    # (= 0 ou Inf pour les biens du groupe de contrôle)
    treatment_year_5km = if_else(treated_5km == 1L,
                                  nearest_irep_year,
                                  0L),
    treatment_year_3km = if_else(treated_3km == 1L,
                                  nearest_irep_year,
                                  0L),

    # === Variables temporelles ===
    year = annee,

    # === Log du prix (variable dépendante) ===
    log_prix    = log(prix),
    log_prix_m2 = log(prix_m2),

    # === Identifiant numérique du bien ===
    property_id = as.integer(factor(id_parcelle))
  )

# --- 4) Diagnostics du panel ---------------------------------
cat("=== STRUCTURE DU PANEL ===\n\n")

cat("--- Dimensions ---\n")
cat("Observations totales :", nrow(panel), "\n")
cat("Biens uniques :", n_distinct(panel$property_id), "\n")
cat("Années :", min(panel$year), "-", max(panel$year), "\n\n")

cat("--- Groupes de traitement (seuil 5 km) ---\n")
cat("Treated (< 5 km) :", sum(panel$treated_5km == 1), "obs\n")
cat("Control (≥ 5 km) :", sum(panel$treated_5km == 0), "obs\n\n")

cat("--- Groupes de traitement (seuil 3 km) ---\n")
cat("Treated (< 3 km) :", sum(panel$treated_3km == 1), "obs\n")
cat("Control (≥ 3 km) :", sum(panel$treated_3km == 0), "obs\n\n")

cat("--- Croisement treated × post (5 km) ---\n")
print(table(Treated = panel$treated_5km, Post = panel$post))

cat("\n--- Distribution des cohortes de traitement (5 km) ---\n")
panel %>%
  filter(treated_5km == 1) %>%
  count(treatment_year_5km) %>%
  print()

cat("\n--- Nombre moyen de transactions par bien ---\n")
panel %>%
  count(property_id) %>%
  pull(n) %>%
  summary() %>%
  print()

# --- 5) Vérification de la variation within -------------------
# Pour que les effets fixes individuels fonctionnent,
# il faut de la variation dans le temps pour chaque bien

variation_check <- panel %>%
  group_by(property_id) %>%
  summarise(
    n_obs = n(),
    n_years = n_distinct(year),
    has_variation_post = n_distinct(post) > 1,
    .groups = "drop"
  )

cat("\n--- Variation within ---\n")
cat("Biens avec variation pre/post :",
    sum(variation_check$has_variation_post),
    "(", round(100 * mean(variation_check$has_variation_post), 1), "%)\n")
cat("Biens sans variation pre/post :",
    sum(!variation_check$has_variation_post), "\n")

# --- 6) Résumé des variables clés -----------------------------
cat("\n=== VARIABLES DU PANEL ===\n")
cat("Variable dépendante : log_prix, log_prix_m2\n")
cat("Traitement : treated_5km, treated_3km\n")
cat("Post-traitement : post\n")
cat("Interaction DiD : did_5km, did_3km\n")
cat("Effets fixes : property_id (bien), year (année)\n")
cat("Cohorte CS : treatment_year_5km, treatment_year_3km\n")

# --- 7) Sauvegarde --------------------------------------------
saveRDS(panel, "data/panel_did.rds")
cat("\n✓ Fichier sauvegardé : data/panel_did.rds\n")
cat("  (", nrow(panel), "observations,",
    n_distinct(panel$property_id), "biens)\n")
