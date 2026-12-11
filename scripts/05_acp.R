
# ============================================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# Script 05 : Analyse en composantes principales (ACP)
# ============================================================


# ------------------------------------------------------------
# 1. Chargement des packages
# ------------------------------------------------------------

library(tidyverse)
library(FactoMineR)
library(factoextra)


# ------------------------------------------------------------
# 2. Vérification des données
# ------------------------------------------------------------

if (!exists("parcoursup_clean")) {
  stop("Le jeu de données parcoursup_clean n'est pas disponible.
       Exécute d'abord le script 02_preparation.R.")
}

dim(parcoursup_clean)


# ------------------------------------------------------------
# 3. Sélection des variables quantitatives
# ------------------------------------------------------------

donnees_acp <- parcoursup_clean %>%
  select(
    Taux_acces,
    Taux_boursiers,
    Taux_filles,
    Taux_bac_general,
    Taux_mention_bien,
    Taux_mention_tres_bien,
    Taux_meme_academie
  )

# Vérification des données
glimpse(donnees_acp)

summary(donnees_acp)

# Vérification des valeurs manquantes
colSums(is.na(donnees_acp))


# ------------------------------------------------------------
# 4. Réalisation de l'ACP
# ------------------------------------------------------------

# scale.unit = TRUE :
# les variables sont centrées et réduites.
# Elles contribuent ainsi sur une échelle comparable.

acp <- PCA(
  donnees_acp,
  scale.unit = TRUE,
  graph = FALSE
)


# ------------------------------------------------------------
# 5. Valeurs propres et inertie expliquée
# ------------------------------------------------------------

# Affichage des valeurs propres
print(acp$eig)

# Graphique des pourcentages de variance expliquée
graphique_eigenvalues <- fviz_eig(
  acp,
  addlabels = TRUE,
  ylim = c(0, 100)
) +
  labs(
    title = "Variance expliquée par les composantes principales",
    x = "Composantes principales",
    y = "Pourcentage de variance expliquée"
  ) +
  theme_minimal()

print(graphique_eigenvalues)


# ------------------------------------------------------------
# 6. Cercle des corrélations
# ------------------------------------------------------------

# Représentation des variables sur les deux premiers axes

graphique_variables <- fviz_pca_var(
  acp,
  col.var = "contrib",
  gradient.cols = c("blue", "orange", "red"),
  repel = TRUE
) +
  labs(
    title = "Cercle des corrélations de l'ACP"
  ) +
  theme_minimal()

print(graphique_variables)


# ------------------------------------------------------------
# 7. Représentation des formations
# ------------------------------------------------------------

# Chaque point représente une formation.
# Les couleurs correspondent aux types de formation.
# Le type de formation n'intervient pas dans le calcul de l'ACP.

graphique_individus <- fviz_pca_ind(
  acp,
  geom = "point",
  habillage = parcoursup_clean$Type_formation,
  alpha.ind = 0.3,
  pointsize = 1.5,
  addEllipses = FALSE
) +
  labs(
    title = "Répartition des formations selon les deux premiers axes",
    color = "Type de formation"
  ) +
  theme_minimal()

print(graphique_individus)


# ------------------------------------------------------------
# 8. Contribution des variables aux axes
# ------------------------------------------------------------

# Contribution des variables à l'axe 1

graphique_contribution_1 <- fviz_contrib(
  acp,
  choice = "var",
  axes = 1,
  top = 7
) +
  labs(
    title = "Contribution des variables à l'axe 1"
  ) +
  theme_minimal()

print(graphique_contribution_1)


# Contribution des variables à l'axe 2

graphique_contribution_2 <- fviz_contrib(
  acp,
  choice = "var",
  axes = 2,
  top = 7
) +
  labs(
    title = "Contribution des variables à l'axe 2"
  ) +
  theme_minimal()

print(graphique_contribution_2)


# ------------------------------------------------------------
# 9. Extraction des résultats
# ------------------------------------------------------------

# Coordonnées des variables
coordonnees_variables <- acp$var$coord
print(coordonnees_variables)

# Contributions des variables
contributions_variables <- acp$var$contrib
print(contributions_variables)

# Coordonnées des formations
coordonnees_formations <- acp$ind$coord
print(head(coordonnees_formations))

# Résumé général de l'ACP
summary(acp)


# ------------------------------------------------------------
# FIN DE L'ANALYSE ACP
# ------------------------------------------------------------

