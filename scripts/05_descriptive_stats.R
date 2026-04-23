# ============================================================
# PROJET 3 — Difference-in-Differences
# Script 05 : Statistiques descriptives
# ============================================================
# Objectif : Produire les statistiques descriptives AVANT
#            les régressions (OBLIGATOIRE dans la consigne).
#            - Comparaison treated vs control
#            - Évolution des prix dans le temps par groupe
#            - Vérification visuelle des tendances parallèles
#            - Distribution des distances
#
# Input  : data/panel_did.rds
# Output : figures/*.png, outputs/desc_stats.txt
# ============================================================

# --- 0) Librairies -------------------------------------------
library(tidyverse)
library(scales)

cat("=== STEP 5 : Statistiques descriptives ===\n\n")

# --- Working directory ----------------------------------------
if (basename(getwd()) == "scripts") setwd("..")
cat("Working directory :", getwd(), "\n\n")

# Thème graphique cohérent
theme_projet <- theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "grey40", size = 11),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# Palette de couleurs
couleurs <- c("Traité (< 5 km)" = "#d73027",
              "Contrôle (≥ 5 km)" = "#4575b4")

# --- 1) Charger le panel --------------------------------------
panel <- readRDS("data/panel_did.rds")

cat("Panel chargé :", nrow(panel), "observations,",
    n_distinct(panel$property_id), "biens\n\n")

# --- 2) Tableau comparatif treated vs control -----------------
cat("=== 2) COMPARAISON TREATED vs CONTROL ===\n\n")

comp_table <- panel %>%
  mutate(groupe = if_else(treated_5km == 1,
                          "Traité (< 5 km)",
                          "Contrôle (≥ 5 km)")) %>%
  group_by(groupe) %>%
  summarise(
    n_obs = n(),
    n_biens = n_distinct(property_id),
    prix_moyen = mean(prix, na.rm = TRUE),
    prix_median = median(prix, na.rm = TRUE),
    prix_m2_moyen = mean(prix_m2, na.rm = TRUE),
    prix_m2_median = median(prix_m2, na.rm = TRUE),
    surface_moy = mean(surface_bati, na.rm = TRUE),
    nb_pieces_moy = mean(nb_pieces, na.rm = TRUE),
    dist_irep_moy = mean(dist_irep_km, na.rm = TRUE),
    .groups = "drop"
  )

print(comp_table)

# --- Comparaison avant/après par groupe ---
cat("\n=== COMPARAISON AVANT / APRÈS PAR GROUPE ===\n\n")

comp_pre_post <- panel %>%
  mutate(
    groupe = if_else(treated_5km == 1, "Traité", "Contrôle"),
    periode = if_else(post == 1, "Après", "Avant")
  ) %>%
  group_by(groupe, periode) %>%
  summarise(
    n = n(),
    prix_m2_moyen = mean(prix_m2, na.rm = TRUE),
    log_prix_moyen = mean(log_prix, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(groupe, periode)

print(comp_pre_post)

# --- 3) Évolution des prix par groupe et année ----------------
cat("\n=== 3) ÉVOLUTION TEMPORELLE DES PRIX ===\n\n")

evol_prix <- panel %>%
  mutate(groupe = if_else(treated_5km == 1,
                          "Traité (< 5 km)",
                          "Contrôle (≥ 5 km)")) %>%
  group_by(year, groupe) %>%
  summarise(
    n = n(),
    prix_m2_moyen = mean(prix_m2, na.rm = TRUE),
    log_prix_moyen = mean(log_prix, na.rm = TRUE),
    .groups = "drop"
  )

print(evol_prix)

# --- Figure 1 : Tendances parallèles (prix au m²) ---
p1 <- ggplot(evol_prix, aes(x = year, y = prix_m2_moyen,
                              color = groupe, group = groupe)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(values = couleurs) +
  scale_x_continuous(breaks = seq(2014, 2025, 1)) +
  scale_y_continuous(labels = comma_format(big.mark = " ")) +
  labs(
    title = "Évolution du prix moyen au m² par groupe",
    subtitle = "Vérification visuelle de l'hypothèse de tendances parallèles",
    x = "Année",
    y = "Prix moyen au m² (€)",
    color = "Groupe"
  ) +
  theme_projet

ggsave("figures/01_tendances_paralleles_prix_m2.png", p1,
       width = 10, height = 6, dpi = 300)
cat("✓ Figure sauvegardée : figures/01_tendances_paralleles_prix_m2.png\n")

# --- Figure 2 : Tendances parallèles (log prix) ---
p2 <- ggplot(evol_prix, aes(x = year, y = log_prix_moyen,
                              color = groupe, group = groupe)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_color_manual(values = couleurs) +
  scale_x_continuous(breaks = seq(2014, 2025, 1)) +
  labs(
    title = "Évolution du log(prix) moyen par groupe",
    subtitle = "Vérification des tendances parallèles en échelle logarithmique",
    x = "Année",
    y = "Log(prix) moyen",
    color = "Groupe"
  ) +
  theme_projet

ggsave("figures/02_tendances_paralleles_log_prix.png", p2,
       width = 10, height = 6, dpi = 300)
cat("✓ Figure sauvegardée : figures/02_tendances_paralleles_log_prix.png\n")

# --- 4) Distribution des distances ----------------------------
cat("\n=== 4) DISTRIBUTION DES DISTANCES ===\n\n")

cat("--- Résumé des distances ---\n")
print(summary(panel$dist_irep_km))

# --- Figure 3 : Histogramme des distances ---
p3 <- ggplot(panel, aes(x = dist_irep_km)) +
  geom_histogram(bins = 50, fill = "#4575b4", color = "white", alpha = 0.8) +
  geom_vline(xintercept = 5, linetype = "dashed", color = "#d73027",
             linewidth = 1) +
  annotate("text", x = 5.5, y = Inf, label = "Seuil 5 km",
           vjust = 2, color = "#d73027", fontface = "bold") +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#fc8d59",
             linewidth = 0.8) +
  annotate("text", x = 3.5, y = Inf, label = "Seuil 3 km",
           vjust = 4, color = "#fc8d59") +
  labs(
    title = "Distribution des distances à l'installation IREP la plus proche",
    subtitle = "Avec seuils de traitement à 3 km et 5 km",
    x = "Distance (km)",
    y = "Nombre de transactions"
  ) +
  theme_projet

ggsave("figures/03_distribution_distances.png", p3,
       width = 10, height = 6, dpi = 300)
cat("✓ Figure sauvegardée : figures/03_distribution_distances.png\n")

# --- Figure 4 : Prix au m² par classe de distance ---
stats_dist <- panel %>%
  group_by(dist_classe) %>%
  summarise(
    n = n(),
    prix_m2_median = median(prix_m2, na.rm = TRUE),
    prix_m2_moyen = mean(prix_m2, na.rm = TRUE),
    .groups = "drop"
  )

p4 <- ggplot(stats_dist, aes(x = dist_classe, y = prix_m2_median)) +
  geom_col(fill = "#d73027", alpha = 0.8) +
  geom_text(aes(label = paste0(round(prix_m2_median), " €")),
            vjust = -0.5, size = 3.5) +
  labs(
    title = "Prix médian au m² selon la distance à l'installation IREP",
    subtitle = "Gradient spatial des prix immobiliers",
    x = "Distance à l'installation la plus proche",
    y = "Prix médian au m² (€)"
  ) +
  theme_projet

ggsave("figures/04_prix_par_distance.png", p4,
       width = 10, height = 6, dpi = 300)
cat("✓ Figure sauvegardée : figures/04_prix_par_distance.png\n")

# --- 5) Distribution temporelle des transactions ---------------
cat("\n=== 5) DISTRIBUTION TEMPORELLE ===\n\n")

p5 <- panel %>%
  mutate(groupe = if_else(treated_5km == 1,
                          "Traité (< 5 km)",
                          "Contrôle (≥ 5 km)")) %>%
  count(year, groupe) %>%
  ggplot(aes(x = year, y = n, fill = groupe)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(breaks = seq(2014, 2025, 1)) +
  scale_y_continuous(labels = comma_format(big.mark = " ")) +
  labs(
    title = "Nombre de transactions par année et par groupe",
    x = "Année",
    y = "Nombre de transactions",
    fill = "Groupe"
  ) +
  theme_projet

ggsave("figures/05_transactions_par_annee.png", p5,
       width = 10, height = 6, dpi = 300)
cat("✓ Figure sauvegardée : figures/05_transactions_par_annee.png\n")

# --- 6) Tableau DiD simple (moyennes) -------------------------
cat("\n=== 6) TABLEAU DiD 2×2 (moyennes) ===\n\n")

did_table <- panel %>%
  mutate(
    groupe = if_else(treated_5km == 1, "Traité", "Contrôle"),
    periode = if_else(post == 1, "Après", "Avant")
  ) %>%
  group_by(groupe, periode) %>%
  summarise(
    mean_log_prix = mean(log_prix, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = periode, values_from = mean_log_prix) %>%
  mutate(Difference = Après - Avant)

print(did_table)

# Calcul de l'estimateur DiD naïf
did_naive <- (did_table$Difference[did_table$groupe == "Traité"] -
                did_table$Difference[did_table$groupe == "Contrôle"])
cat("\nEstimateur DiD naïf (différence des différences) :", round(did_naive, 4), "\n")
cat("Interprétation : variation de", round(100 * did_naive, 2),
    "% du prix attribuable au traitement\n")

cat("\n=== Toutes les figures ont été sauvegardées dans figures/ ===\n")
