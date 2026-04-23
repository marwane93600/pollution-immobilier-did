# Pollution & Immobilier — Modèle Causal DiD (2/2)

> Projet R — Économétrie causale | L3 CMI Data Science, Université Paris Nanterre

**Suite directe du [Projet Analyse Spatiale](https://github.com/marwane93600/analyse-spatiale)** — après avoir détecté un biais dans les modèles de régression classiques (Projet 2/2), ce projet applique la méthode **Difference-in-Differences (DiD)** pour estimer causalement l'effet de la proximité aux installations polluantes sur les prix immobiliers.

## Contexte & motivation

Le Projet 2 (analyse spatiale des registres IREP) a mis en évidence que les établissements industriels polluants ne sont pas distribués aléatoirement sur le territoire — ils se concentrent dans des zones avec des caractéristiques socio-économiques distinctes. Une simple régression OLS est donc biaisée par des variables omises.

Ce projet répond à ce problème en exploitant les **variations temporelles** d'ouverture/fermeture d'installations IREP comme traitement naturel, dans un cadre DiD avec hétérogénéité des traitements (Callaway & Sant'Anna, Sun & Abraham).

## Structure

```
pollution-immobilier-did/
├── analysis/
│   └── analyse_did.Rmd           # Analyse complète (R Markdown)
├── data/
│   ├── etablissements.csv        # Registre IREP (installations polluantes)
│   └── [à télécharger] maison_dvf_plus.parquet   # ~160 Mo
├── scripts/
│   ├── 00_run_all.R              # Lance tous les scripts dans l'ordre
│   ├── 01_clean_real_estate.R    # Nettoyage DVF+
│   ├── 02_clean_treatment.R      # Nettoyage IREP
│   ├── 03_spatial_matching.R     # Matching spatial (5 km buffer)
│   ├── 04_panel_construction.R   # Construction du panel DiD
│   ├── 05_descriptive_stats.R    # Statistiques descriptives
│   └── 06_estimations.R          # Estimations DiD
├── outputs/
│   ├── tendances_standard.png    # Test de tendances parallèles
│   ├── event_study_donut.png     # Event study (donut DiD)
│   ├── distribution_distances.png
│   └── prix_distance.png
├── report/
│   ├── Rapport.pdf               # Rapport complet
│   └── presentation_v5.pdf       # Présentation Beamer
└── README.md
```

## ⚠️ Données volumineuses non incluses

| Fichier | Taille | Source |
|---------|--------|--------|
| `maison_dvf_plus.parquet` | ~160 Mo | [DVF+ — data.gouv.fr](https://www.data.gouv.fr/fr/datasets/demandes-de-valeurs-foncieres-geolocalisees/) |

Placer le fichier dans `data/` avant de lancer les scripts.

## Méthodologie

1. **Nettoyage DVF+** — filtrage des maisons, valeurs aberrantes, géocodage
2. **Nettoyage IREP** — sélection des installations avec coordonnées GPS
3. **Matching spatial** — identification des maisons dans un rayon de 5 km d'une installation
4. **Construction du panel** — définition du traitement (première ouverture d'installation à proximité)
5. **Statistiques descriptives** — test des tendances parallèles pré-traitement
6. **Estimations DiD** — Callaway-Sant'Anna + Sun-Abraham (heterogeneous treatment effects)

## Stack technique

| Outil | Usage |
|-------|-------|
| R / R Markdown | Langage & rapport |
| fixest | Régressions à effets fixes |
| did | DiD hétérogène (Callaway-Sant'Anna) |
| sf | Données géospatiales & matching spatial |
| tidyverse | Manipulation des données |
| ggplot2 | Visualisation |
| arrow | Lecture fichiers Parquet |
| LaTeX / Beamer | Rapport & présentation |

## Auteur

**Marwane El Bachir** — [LinkedIn](https://www.linkedin.com/in/marwane-el-bachir-400b8a389/)  
L3 CMI Data Science — Université Paris Nanterre
