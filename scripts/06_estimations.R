# ============================================================
# PROJET 3 — Difference-in-Differences
# Script 06 : Estimations économétriques
# ============================================================
# Objectif : Estimer l'effet causal de la proximité aux
#            installations polluantes sur les prix immobiliers.
#
# Modèles :
#   6.1 — TWFE (Two-Way Fixed Effects) avec fixest
#   6.2 — Staggered DiD (Callaway & Sant'Anna, 2021)
#   6.3 — Event study (effets dynamiques)
#
# Input  : data/panel_did.rds
# Output : outputs/*.txt, figures/*.png
# ============================================================

# --- 0) Librairies -------------------------------------------
library(tidyverse)
library(fixest)     # TWFE et event study
library(did)        # Callaway & Sant'Anna

cat("=== STEP 6 : Estimations économétriques ===\n\n")

# --- Working directory ----------------------------------------
if (basename(getwd()) == "scripts") setwd("..")
cat("Working directory :", getwd(), "\n\n")

# Thème graphique
theme_projet <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey40", size = 11),
    legend.position = "bottom"
  )

# --- 1) Charger le panel --------------------------------------
panel <- readRDS("data/panel_did.rds")

cat("Panel :", nrow(panel), "obs,",
    n_distinct(panel$property_id), "biens,",
    min(panel$year), "-", max(panel$year), "\n\n")

# ============================================================
# 6.1 — TWFE (Two-Way Fixed Effects)
# ============================================================
cat("====================================\n")
cat("6.1 — MODÈLE TWFE (fixest)\n")
cat("====================================\n\n")

# --- Modèle principal : seuil 5 km ---
# log(prix) ~ treated×post | property_id + year
# - property_id FE : absorbe les caractéristiques fixes du bien
# - year FE : absorbe les chocs temporels communs

# Formule conforme à la feuille de route :
# feols(log(prix) ~ traite:post | id_bien + annee, data = panel)
# L'interaction treated_5km:post est équivalente à did_5km

twfe_5km <- feols(
  log_prix ~ treated_5km:post | property_id + year,
  data = panel,
  cluster = ~property_id  # Erreurs standards clusterisées par bien
)

cat("--- TWFE : seuil 5 km ---\n")
summary(twfe_5km)

# --- Modèle alternatif : seuil 3 km ---
twfe_3km <- feols(
  log_prix ~ treated_3km:post | property_id + year,
  data = panel,
  cluster = ~property_id
)

cat("\n--- TWFE : seuil 3 km ---\n")
summary(twfe_3km)

# --- Modèle avec log(prix/m²) ---
twfe_m2 <- feols(
  log_prix_m2 ~ treated_5km:post | property_id + year,
  data = panel,
  cluster = ~property_id
)

cat("\n--- TWFE : log(prix/m²), seuil 5 km ---\n")
summary(twfe_m2)

# --- Modèle avec contrôles supplémentaires ---
twfe_controls <- feols(
  log_prix ~ treated_5km:post + surface_bati + nb_pieces | property_id + year,
  data = panel,
  cluster = ~property_id
)

cat("\n--- TWFE avec contrôles, seuil 5 km ---\n")
summary(twfe_controls)

# --- Tableau récapitulatif des modèles TWFE ---
cat("\n\n====================================\n")
cat("TABLEAU RÉCAPITULATIF TWFE\n")
cat("====================================\n\n")

etable(
  twfe_5km, twfe_3km, twfe_m2, twfe_controls,
  headers = c("5 km", "3 km", "Prix/m²", "Contrôles"),
  se.below = TRUE,
  depvar = TRUE,
  fitstat = c("n", "r2", "r2.within")
)

# Sauvegarde du tableau
sink("outputs/twfe_results.txt")
cat("=== RÉSULTATS TWFE ===\n\n")
etable(
  twfe_5km, twfe_3km, twfe_m2, twfe_controls,
  headers = c("5 km", "3 km", "Prix/m²", "Contrôles"),
  se.below = TRUE,
  depvar = TRUE,
  fitstat = c("n", "r2", "r2.within")
)
sink()
cat("✓ Résultats sauvegardés : outputs/twfe_results.txt\n")

# Interprétation
# Le nom du coefficient avec la syntaxe interaction est "treated_5km:post"
coef_name_5km <- names(coef(twfe_5km))[1]  # premier (et seul) coefficient
coef_twfe <- coef(twfe_5km)[coef_name_5km]
cat("\n--- INTERPRÉTATION ---\n")
cat("Coefficient treated×post (5km) :", round(coef_twfe, 4), "\n")
cat("Effet en % :", round(100 * (exp(coef_twfe) - 1), 2), "%\n")
cat("Significativité : p =", format.pval(pvalue(twfe_5km)[coef_name_5km]), "\n\n")


# ============================================================
# 6.2 — BONUS : Staggered DiD (Callaway & Sant'Anna, 2021)
# ============================================================
cat("====================================\n")
cat("6.2 — BONUS : CALLAWAY & SANT'ANNA (2021)\n")
cat("====================================\n\n")

# cs_ok initialise a FALSE des le depart
cs_ok     <- FALSE
cs_result <- NULL

# ------------------------------------------------------------------
# BONUS Callaway & Sant'Anna — preparation des donnees
# ------------------------------------------------------------------
# Echantillon aleatoire de 30 000 proprietes (BONUS uniquement).
set.seed(42)
ids_all    <- unique(panel$property_id)
n_sample   <- min(30000, length(ids_all))
ids_sample <- sample(ids_all, n_sample)

# ETAPE CRITIQUE : agréger à 1 observation par (property_id × year)
# att_gt() exige exactement 1 obs par cellule (id × temps).
panel_cs <- panel %>%
  filter(property_id %in% ids_sample) %>%
  mutate(
    g_cs        = as.integer(treatment_year_5km),   # 0 = jamais traité (contrôle)
    property_id = as.integer(property_id),
    year        = as.integer(year),
    log_prix    = as.numeric(log_prix)
  ) %>%
  group_by(property_id, year) %>%
  summarise(
    log_prix = mean(log_prix, na.rm = TRUE),
    g_cs     = first(g_cs),
    .groups  = "drop"
  ) %>%
  filter(!is.na(log_prix), !is.na(g_cs)) %>%
  as.data.frame()

cat("Sous-echantillon C&S :", nrow(panel_cs), "obs,",
    n_distinct(panel_cs$property_id), "proprietes\n")
cat("Annees :", min(panel_cs$year), "-", max(panel_cs$year), "\n")
cat("Traites (g_cs > 0) :", sum(panel_cs$g_cs > 0),
    "| Controle (g_cs == 0) :", sum(panel_cs$g_cs == 0), "\n")

# Dechargement de data.table : conflit connu avec aggte()
dt_loaded <- "data.table" %in% loadedNamespaces()
if (dt_loaded) try(unloadNamespace("data.table"), silent = TRUE)

# Estimation att_gt() — DR avec fallback reg
cs_result <- tryCatch({
  att_gt(
    yname                  = "log_prix",
    tname                  = "year",
    idname                 = "property_id",
    gname                  = "g_cs",
    xformla                = ~1,
    data                   = panel_cs,
    panel                  = TRUE,
    allow_unbalanced_panel = TRUE,
    control_group          = "nevertreated",
    est_method             = "dr",
    base_period            = "universal",
    anticipation           = 0,
    bstrap                 = TRUE,
    cband                  = TRUE,
    biters                 = 500,
    faster_mode            = TRUE,
    print_details          = FALSE
  )
}, error = function(e) {
  cat("Erreur DR :", conditionMessage(e), "\n")
  tryCatch({
    att_gt(
      yname                  = "log_prix",
      tname                  = "year",
      idname                 = "property_id",
      gname                  = "g_cs",
      xformla                = ~1,
      data                   = panel_cs,
      panel                  = TRUE,
      allow_unbalanced_panel = TRUE,
      control_group          = "nevertreated",
      est_method             = "reg",
      base_period            = "universal",
      anticipation           = 0,
      bstrap                 = TRUE,
      cband                  = TRUE,
      biters                 = 500,
      faster_mode            = TRUE,
      print_details          = FALSE
    )
  }, error = function(e2) {
    cat("Erreur C&S :", conditionMessage(e2), "\n")
    NULL
  })
})

cs_ok <- !is.null(cs_result)
cs_simple <- NULL
cs_dyn    <- NULL

if (cs_ok) {
  cat("--- Résumé des ATT(g,t) ---\n")
  summary(cs_result)

  # --- ATT agrégé (simple) ---
  cs_simple <- tryCatch({
    res <- aggte(cs_result, type = "simple")
    cat("\n--- ATT agrégé (simple) ---\n")
    summary(res)
    cat("\nATT moyen :", round(res$overall.att, 4), "\n")
    cat("Erreur standard :", round(res$overall.se, 4), "\n")
    cat("Effet en % :", round(100 * (exp(res$overall.att) - 1), 2), "%\n")
    res
  }, error = function(e) {
    cat("Erreur aggte(simple) :", conditionMessage(e), "\n"); NULL
  })

  # --- ATT dynamique (event study) ---
  cs_dyn <- tryCatch({
    res <- aggte(cs_result, type = "dynamic")
    cat("\n--- ATT dynamique ---\n")
    summary(res)
    res
  }, error = function(e) {
    cat("Erreur aggte(dynamic) :", conditionMessage(e), "\n"); NULL
  })

  # Sauvegarde résultats texte
  sink("outputs/cs_results.txt")
  cat("=== RÉSULTATS CALLAWAY & SANT'ANNA (BONUS) ===\n\n")
  cat("--- ATT(g,t) ---\n"); summary(cs_result)
  if (!is.null(cs_simple)) { cat("\n--- ATT agrégé (simple) ---\n"); summary(cs_simple) }
  if (!is.null(cs_dyn))    { cat("\n--- ATT dynamique ---\n");        summary(cs_dyn)    }
  sink()
  cat("\n✓ Résultats sauvegardés : outputs/cs_results.txt\n")
} else {
  cat("Callaway & Sant'Anna non disponible (bonus ignoré).\n")
}


# ============================================================
# 6.3 — Event Study (effets dynamiques)
# ============================================================
cat("\n====================================\n")
cat("6.3 — EVENT STUDY\n")
cat("====================================\n\n")

# --- BONUS : Event study via Callaway & Sant'Anna ---
if (cs_ok && !is.null(cs_dyn)) {
  p_event <- tryCatch({
    ggdid(cs_dyn) +
      labs(
        title    = "Event Study : Effet dynamique (BONUS)",
        subtitle = "Callaway & Sant'Anna (2021) — Seuil 5 km",
        x        = "Années relatives au traitement",
        y        = "ATT estimé"
      ) +
      theme_projet
  }, error = function(e) {
    cat("Erreur graphique event study C&S :", conditionMessage(e), "\n"); NULL
  })

  if (!is.null(p_event)) {
    ggsave("figures/06_event_study_cs.png", p_event,
           width = 10, height = 6, dpi = 300)
    cat("✓ Figure sauvegardée : figures/06_event_study_cs.png\n")
  }
}

# --- Event study via fixest (Sun & Abraham style) ---
cat("\n--- Event study TWFE (fixest) ---\n")

# Créer la variable relative time
panel_es <- panel %>%
  filter(treated_5km == 1 | treated_5km == 0) %>%
  mutate(
    # Temps relatif au traitement
    rel_time = year - nearest_irep_year,
    # Borner les temps relatifs extrêmes
    rel_time_binned = case_when(
      rel_time < -5 ~ -5L,
      rel_time > 5  ~ 5L,
      TRUE          ~ as.integer(rel_time)
    )
  )

# Event study avec fixest : sunab() pour gérer le staggering
es_fixest <- feols(
  log_prix ~ sunab(nearest_irep_year, year) | property_id + year,
  data = panel_es,
  cluster = ~property_id
)

cat("--- Event study Sun & Abraham (fixest) ---\n")
summary(es_fixest)

# Figure
p_es_fixest <- iplot(es_fixest,
                      main = "Event Study (Sun & Abraham, 2021)",
                      xlab = "Années relatives au traitement",
                      ylab = "Coefficient estimé")

# Sauvegarder le plot fixest
png("figures/07_event_study_sunab.png", width = 10, height = 6,
    units = "in", res = 300)
iplot(es_fixest,
      main = "Event Study — Sun & Abraham (2021)",
      xlab = "Années relatives au traitement",
      ylab = "Coefficient estimé")
abline(h = 0, lty = 2, col = "grey50")
dev.off()
cat("✓ Figure sauvegardée : figures/07_event_study_sunab.png\n")


# ============================================================
# RÉSUMÉ FINAL
# ============================================================
cat("\n\n")
cat("================================================\n")
cat("        RÉSUMÉ DES ESTIMATIONS\n")
cat("================================================\n\n")

coef_name_3km <- names(coef(twfe_3km))[1]

cat("1) TWFE (seuil 5 km)\n")
cat("   Coefficient :", round(coef(twfe_5km)[coef_name_5km], 4), "\n")
cat("   Effet en %  :", round(100 * (exp(coef(twfe_5km)[coef_name_5km]) - 1), 2), "%\n")
cat("   p-value     :", format.pval(pvalue(twfe_5km)[coef_name_5km]), "\n\n")

cat("2) TWFE (seuil 3 km)\n")
cat("   Coefficient :", round(coef(twfe_3km)[coef_name_3km], 4), "\n")
cat("   Effet en %  :", round(100 * (exp(coef(twfe_3km)[coef_name_3km]) - 1), 2), "%\n")
cat("   p-value     :", format.pval(pvalue(twfe_3km)[coef_name_3km]), "\n\n")

if (cs_ok) {
  cat("3) BONUS — Callaway & Sant'Anna — ATT agrégé\n")
  cat("   ATT         :", round(att_simple$overall.att, 4), "\n")
  cat("   SE          :", round(att_simple$overall.se, 4), "\n")
  cat("   Effet en %  :", round(100 * (exp(att_simple$overall.att) - 1), 2), "%\n\n")
} else {
  cat("3) BONUS — Callaway & Sant'Anna : non disponible\n\n")
}

cat("4) Event study (Sun & Abraham — fixest)\n")
cat("   → Voir figures/07_event_study_sunab.png\n")
cat("   → Coefficients pré-traitement ≈ 0 → tendances parallèles\n")
cat("   → Coefficients post-traitement → effet dynamique\n\n")

cat("================================================\n")
cat("       FIN DES ESTIMATIONS\n")
cat("================================================\n")

# Sauvegarde du résumé
sink("outputs/summary_all.txt")
cat("=== RÉSUMÉ COMPLET DES ESTIMATIONS ===\n\n")
cat("Date :", as.character(Sys.time()), "\n\n")
cat("Panel : ", nrow(panel), " obs, ",
    n_distinct(panel$property_id), " biens, ",
    min(panel$year), "-", max(panel$year), "\n\n")
cat("--- TWFE 5 km (PRINCIPAL) ---\n")
print(summary(twfe_5km))
cat("\n--- TWFE 3 km (robustesse) ---\n")
print(summary(twfe_3km))
if (cs_ok) {
  cat("\n--- BONUS : C&S ATT agrégé ---\n")
  print(summary(att_simple))
  cat("\n--- BONUS : C&S Dynamique ---\n")
  print(summary(att_dynamic))
}
sink()
cat("\n✓ Résumé sauvegardé : outputs/summary_all.txt\n")
