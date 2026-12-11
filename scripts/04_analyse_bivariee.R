# ============================================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# Script 04 : Analyse bivariée
# ============================================================


# ------------------------------------------------------------
# 1. Chargement des packages
# ------------------------------------------------------------

library(tidyverse)


# ------------------------------------------------------------
# 2. Vérification des données
# ------------------------------------------------------------

# Vérification de la présence du jeu de données préparé
if (!exists("parcoursup_clean")) {
  stop("Le jeu de données parcoursup_clean n'est pas disponible.
       Exécute d'abord le script 02_preparation.R.")
}

# Vérification des dimensions
dim(parcoursup_clean)


# ============================================================
# AXE 2 - TYPE DE FORMATION, PROFIL SOCIAL ET GENRE
# Quanti x Quali
# ============================================================

# Question :
# Les formations présentent-elles des différences de
# composition sociale et de répartition selon le genre ?


# ------------------------------------------------------------
# 7. Statistiques sociales et de genre par type de formation
# ------------------------------------------------------------

statistiques_sociales <- parcoursup_clean %>%
  group_by(Type_formation) %>%
  summarise(
    effectif = n(),
    
    moyenne_boursiers = mean(Taux_boursiers),
    mediane_boursiers = median(Taux_boursiers),
    
    moyenne_filles = mean(Taux_filles),
    mediane_filles = median(Taux_filles),
    
    .groups = "drop"
  )

print(statistiques_sociales)


# ------------------------------------------------------------
# 8. Comparaison de la part de boursiers
# ------------------------------------------------------------

graphique_boursiers <- ggplot(
  parcoursup_clean,
  aes(
    x = reorder(Type_formation, Taux_boursiers, median),
    y = Taux_boursiers
  )
) +
  geom_boxplot(
    fill = "darkseagreen3",
    color = "white"
  ) +
  labs(
    title = "Part de boursiers selon le type de formation",
    x = "Type de formation",
    y = "Part de boursiers (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(graphique_boursiers)


# ------------------------------------------------------------
# 9. Comparaison de la part de filles
# ------------------------------------------------------------

graphique_filles <- ggplot(
  parcoursup_clean,
  aes(
    x = reorder(Type_formation, Taux_filles, median),
    y = Taux_filles
  )
) +
  geom_boxplot(
    fill = "plum2",
    color = "white"
  ) +
  labs(
    title = "Part de filles selon le type de formation",
    x = "Type de formation",
    y = "Part de filles (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(graphique_filles)



# ============================================================
# AXE 3 - PROFIL SOCIAL ET PROFIL SCOLAIRE
# Quanti x Quanti
# ============================================================

# Question :
# Existe-t-il une relation entre la composition sociale
# des formations et le profil scolaire de leurs admis ?


# ------------------------------------------------------------
# 10. Corrélations entre profil social et profil scolaire
# ------------------------------------------------------------

# Calcul des corrélations de Pearson.
# Cette méthode mesure l'intensité et le sens d'une relation
# linéaire entre deux variables quantitatives.

# Relation entre part de boursiers et part de bacheliers généraux
cor_boursiers_bac <- cor.test(
  parcoursup_clean$Taux_boursiers,
  parcoursup_clean$Taux_bac_general,
  method = "pearson"
)

print(cor_boursiers_bac)


# Relation entre part de boursiers et part de mentions Bien
cor_boursiers_bien <- cor.test(
  parcoursup_clean$Taux_boursiers,
  parcoursup_clean$Taux_mention_bien,
  method = "pearson"
)

print(cor_boursiers_bien)


# Relation entre part de boursiers et part de mentions Très Bien
cor_boursiers_tres_bien <- cor.test(
  parcoursup_clean$Taux_boursiers,
  parcoursup_clean$Taux_mention_tres_bien,
  method = "pearson"
)

print(cor_boursiers_tres_bien)


# ------------------------------------------------------------
# 11. Nuage de points : boursiers et bacheliers généraux
# ------------------------------------------------------------

graphique_cor_bac <- ggplot(
  parcoursup_clean,
  aes(
    x = Taux_boursiers,
    y = Taux_bac_general
  )
) +
  geom_point(
    alpha = 0.3,
    color = "steelblue"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "firebrick"
  ) +
  labs(
    title = "Part de boursiers et part de bacheliers généraux",
    x = "Part de boursiers (%)",
    y = "Part de bacheliers généraux (%)"
  ) +
  theme_minimal()

print(graphique_cor_bac)


# ------------------------------------------------------------
# 12. Nuage de points : boursiers et mentions Bien
# ------------------------------------------------------------

graphique_cor_bien <- ggplot(
  parcoursup_clean,
  aes(
    x = Taux_boursiers,
    y = Taux_mention_bien
  )
) +
  geom_point(
    alpha = 0.3,
    color = "steelblue"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "firebrick"
  ) +
  labs(
    title = "Part de boursiers et part de mentions Bien",
    x = "Part de boursiers (%)",
    y = "Part de mentions Bien (%)"
  ) +
  theme_minimal()

print(graphique_cor_bien)


# ------------------------------------------------------------
# 13. Nuage de points : boursiers et mentions Très Bien
# ------------------------------------------------------------

graphique_cor_tres_bien <- ggplot(
  parcoursup_clean,
  aes(
    x = Taux_boursiers,
    y = Taux_mention_tres_bien
  )
) +
  geom_point(
    alpha = 0.3,
    color = "steelblue"
  ) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    color = "firebrick"
  ) +
  labs(
    title = "Part de boursiers et part de mentions Très Bien",
    x = "Part de boursiers (%)",
    y = "Part de mentions Très Bien (%)"
  ) +
  theme_minimal()

print(graphique_cor_tres_bien)


# ------------------------------------------------------------
# 14. Matrice de corrélation
# ------------------------------------------------------------

# Sélection des quatre variables étudiées
donnees_correlation <- parcoursup_clean %>%
  select(
    Taux_boursiers,
    Taux_bac_general,
    Taux_mention_bien,
    Taux_mention_tres_bien
  )

# Calcul de la matrice de corrélation de Pearson
matrice_correlations <- cor(
  donnees_correlation,
  method = "pearson"
)

print(matrice_correlations)

# Transformation de la matrice pour pouvoir la représenter
# avec ggplot2
donnees_matrice <- as.data.frame(
  as.table(matrice_correlations)
)

# Visualisation de la matrice
graphique_matrice <- ggplot(
  donnees_matrice,
  aes(
    x = Var1,
    y = Var2,
    fill = Freq
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(Freq, 2)),
    size = 4
  ) +
  scale_fill_gradient2(
    low = "firebrick",
    mid = "white",
    high = "steelblue",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Matrice de corrélation des profils sociaux et scolaires",
    x = "",
    y = "",
    fill = "Corrélation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(graphique_matrice)



# ============================================================
# AXE 4 - RELATIONS ENTRE VARIABLES QUALITATIVES
# ============================================================

# Question :
# Le type de formation est-il associé à la sélectivité ?


# ------------------------------------------------------------
# 15. Type de formation et sélectivité
# ------------------------------------------------------------

# Tableau de contingence
table_formation_selectivite <- table(
  parcoursup_clean$Type_formation,
  parcoursup_clean$Selectivite
)

print(table_formation_selectivite)

# Proportions par type de formation
prop.table(table_formation_selectivite, margin = 1)

# Diagramme en barres empilées en proportions
graphique_formation_selectivite <- ggplot(
  parcoursup_clean,
  aes(x = Type_formation, fill = Selectivite)
) +
  geom_bar(position = "fill") +
  labs(
    title = "Sélectivité selon le type de formation",
    x = "Type de formation",
    y = "Proportion",
    fill = "Sélectivité"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(graphique_formation_selectivite)


# Test du Khi-deux avec p-value simulée
# Cette méthode est préférable lorsque certains effectifs
# théoriques du tableau sont faibles.
test_selectivite <- chisq.test(
  table_formation_selectivite,
  simulate.p.value = TRUE,
  B = 10000
)

print(test_selectivite)


# ------------------------------------------------------------
# FIN DE L'ANALYSE BIVARIEE
# ------------------------------------------------------------
