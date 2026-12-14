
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

# construction de l'ACP
acp <- PCA(
  donnees_acp,
  scale.unit = TRUE,
  graph = FALSE
)

# on ecrit les valeurs propres
acp$eig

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

# Cercle des corrélations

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


# Nuage qui represente les formations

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

graphique_individus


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


