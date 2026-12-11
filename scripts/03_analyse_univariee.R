
# ============================================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# Script 03 : Analyse univariée
# ============================================================


# ------------------------------------------------------------
# 1. Chargement des packages
# ------------------------------------------------------------

library(tidyverse)


# ------------------------------------------------------------
# 2. Définition des variables
# ------------------------------------------------------------

# Variables quantitatives
variables_quanti <- c(
  "Taux_acces",
  "Taux_boursiers",
  "Taux_filles",
  "Taux_bac_general",
  "Taux_mention_bien",
  "Taux_mention_tres_bien",
  "Taux_meme_academie"
)

# Variables qualitatives
variables_quali <- c(
  "Type_formation",
  "Selectivite",
  "Statut"
)


# ------------------------------------------------------------
# 3. Statistiques descriptives des variables quantitatives
# ------------------------------------------------------------

# Calcul des principaux indicateurs statistiques :
# - moyenne
# - médiane
# - écart-type
# - minimum et maximum
# - premier et troisième quartiles

statistiques_quanti <- parcoursup_clean %>%
  summarise(
    across(
      all_of(variables_quanti),
      list(
        moyenne = ~ mean(.),
        mediane = ~ median(.),
        ecart_type = ~ sd(.),
        minimum = ~ min(.),
        Q1 = ~ quantile(., 0.25),
        Q3 = ~ quantile(., 0.75),
        maximum = ~ max(.)
      )
    )
  )

print(statistiques_quanti)


# ------------------------------------------------------------
# 4. Histogrammes des variables quantitatives
# ------------------------------------------------------------

# Création d'un histogramme pour chaque variable quantitative

for (variable in variables_quanti) {
  
  graphique <- ggplot(
    parcoursup_clean,
    aes(x = .data[[variable]])
  ) +
    geom_histogram(
      bins = 20,
      fill = "steelblue",
      color = "white"
    ) +
    labs(
      title = paste("Distribution de", variable),
      x = "Valeur (%)",
      y = "Nombre de formations"
    ) +
    theme_minimal()
  
  print(graphique)
}


# ------------------------------------------------------------
# 5. Boxplots des variables quantitatives
# ------------------------------------------------------------

# Les boxplots permettent de visualiser :
# - la médiane
# - les quartiles
# - la dispersion
# - les valeurs extrêmes potentielles

for (variable in variables_quanti) {
  
  graphique <- ggplot(
    parcoursup_clean,
    aes(y = .data[[variable]])
  ) +
    geom_boxplot(
      fill = "lightblue",
      color = "steelblue"
    ) +
    labs(
      title = paste("Dispersion de", variable),
      y = "Valeur (%)"
    ) +
    theme_minimal()
  
  print(graphique)
}


# ------------------------------------------------------------
# 6. Diagrammes en barres des variables qualitatives
# ------------------------------------------------------------

# Création d'un diagramme en barres pour chaque variable qualitative

for (variable in variables_quali) {
  
  graphique <- ggplot(
    parcoursup_clean,
    aes(x = .data[[variable]])
  ) +
    geom_bar(
      fill = "steelblue"
    ) +
    labs(
      title = paste("Répartition de", variable),
      x = variable,
      y = "Nombre de formations"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )
  
  print(graphique)
}


# ------------------------------------------------------------
# 7. Sauvegarde des graphiques
# ------------------------------------------------------------

# Les graphiques seront enregistrés dans le dossier figures/
# (création automatique du dossier s'il n'existe pas)

if (!dir.exists("figures")) {
  dir.create("figures")
}

# Les graphiques seront sauvegardés individuellement
# dans une prochaine étape, après validation de leur rendu.

