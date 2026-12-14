# Analyse en composantes principales (ACP)

library(tidyverse)
library(FactoMineR)
library(factoextra)

# On selectionne les variables quantis
donnees_acp <- parcoursup_clean %>% select(
    Taux_acces,
    Taux_boursiers,
    Taux_filles,
    Taux_bac_general,
    Taux_mention_bien,
    Taux_mention_tres_bien,
    Taux_meme_academie
  )

# construction de l'ACP (package factomineR qui fait tt : centrage-reduction, calcul des axes, valeurs propres et coordonnées)
acp <- PCA(
  donnees_acp,
  scale.unit = TRUE,
  ncp = 7,
  graph = FALSE
)

# on ecrit les valeurs propres pour savoir quelle axe on garde 
round(acp$eig,1)
# Le critere de Kaiser (lambda>1) nous donnes 3 axes mais le troisieme etant limite (1,02) on choisi de prendre les 2 premiers
# Le 3eme n'apportait que 14% d'infos

#On regarde de quoi sont composé les axes
round(acp$var$coord, 2)
# Axe 1 (32,6 %) : niveau scolaire ↔ local et boursier
# Axe 2 (17,1 %) : accessibilité de la formation
# Axe 3 (14,6 %) : part de filles

# Cercle des corrélations
graphique_variables <- fviz_pca_var(
  acp,
  col.var = "contrib",
  gradient.cols = c("blue", "orange", "red"),
  repel = TRUE
) +
  labs(
    title = "Cercle des corrélations de l'ACP",
    x = "Axe 1 (32,6 %) : niveau scolaire ↔ local et boursier",
    y = "Axe 2 (17,1 %) : accessibilité de la formation"
  ) +
  theme_minimal()

# La part de filles est portée par l'axe 3, donc mal représentée sur ce plan
graphique_variables

# Contribution des variables à l'axe 1
graphique_contribution_1 <- fviz_contrib(
  acp,
  choice = "var",
  axes = 1,
  top = 7
) +
  labs(
    title = "Contribution des variables à l'axe 1 : niveau scolaire ↔ local et boursier"
  ) +
  theme_minimal()

graphique_contribution_1

# Contribution des variables à l'axe 2
graphique_contribution_2 <- fviz_contrib(
  acp,
  choice = "var",
  axes = 2,
  top = 7
) +
  labs(
    title = "Contribution des variables à l'axe 2 : accessibilité"
  ) +
  theme_minimal()

graphique_contribution_2

