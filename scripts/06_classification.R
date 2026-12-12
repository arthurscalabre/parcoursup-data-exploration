
# ============================================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# Script 06 : Classification des formations (Clustering)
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

# Vérification de la présence du jeu de données préparé
if (!exists("parcoursup_clean")) {
  stop("Le jeu de données parcoursup_clean n'est pas disponible.
       Exécute d'abord le script 02_preparation.R.")
}

# Vérification de la présence de l'ACP
if (!exists("acp")) {
  stop("L'objet acp n'est pas disponible.
       Exécute d'abord le script 05_acp.R.")
}

dim(parcoursup_clean)


# ============================================================
# AXE 1 - CLASSIFICATION ASCENDANTE HIERARCHIQUE
# ============================================================

# Objectif :
# Regrouper les formations présentant des profils similaires
# à partir des dimensions issues de l'ACP.


# ------------------------------------------------------------
# 4. Réalisation de la classification HCPC
# ------------------------------------------------------------

# Le nombre de dimensions utilisées est défini
# dans les paramètres de l'ACP en amont.

classification <- HCPC(
  acp,
  nb.clust = -1,
  consol = TRUE,
  graph = FALSE
)
# ------------------------------------------------------------
# 5. Nombre et taille des groupes
# ------------------------------------------------------------

# Récupération du numéro de cluster de chaque formation

parcoursup_clusters <- parcoursup_clean %>%
  mutate(
    Cluster = factor(classification$data.clust$clust)
  )

# Nombre de groupes obtenus
nombre_clusters <- nlevels(parcoursup_clusters$Cluster)

print(nombre_clusters)

# Effectif de chaque groupe
effectifs_clusters <- parcoursup_clusters %>%
  count(Cluster, name = "Effectif")

print(effectifs_clusters)


# ============================================================
# AXE 2 - VISUALISATION DE LA CLASSIFICATION
# ============================================================


# ------------------------------------------------------------
# 6. Dendrogramme de classification
# ------------------------------------------------------------

# Représentation de la construction des groupes

plot(
  classification,
  choice = "tree"
)


# ------------------------------------------------------------
# 7. Répartition des formations selon les clusters
# ------------------------------------------------------------

# Récupération des coordonnées des formations sur les
# deux premiers axes de l'ACP

coordonnees_clusters <- as.data.frame(
  acp$ind$coord[, 1:2]
)

# Ajout du numéro de cluster et du type de formation

coordonnees_clusters <- coordonnees_clusters %>%
  mutate(
    Cluster = parcoursup_clusters$Cluster,
    Type_formation = parcoursup_clusters$Type_formation
  )

# Graphique des formations colorées selon leur cluster

graphique_clusters <- ggplot(
  coordonnees_clusters,
  aes(
    x = Dim.1,
    y = Dim.2,
    color = Cluster
  )
) +
  geom_point(
    alpha = 0.4,
    size = 1.5
  ) +
  labs(
    title = "Classification des formations sur les deux premiers axes de l'ACP",
    x = "Dimension 1",
    y = "Dimension 2",
    color = "Cluster"
  ) +
  theme_minimal()

print(graphique_clusters)


# ============================================================
# AXE 3 - DESCRIPTION DES GROUPES
# ============================================================

# Objectif :
# Comprendre les caractéristiques des formations
# appartenant à chaque groupe.


# ------------------------------------------------------------
# 8. Profil quantitatif moyen des clusters
# ------------------------------------------------------------

variables_quanti <- c(
  "Taux_acces",
  "Taux_boursiers",
  "Taux_filles",
  "Taux_bac_general",
  "Taux_mention_bien",
  "Taux_mention_tres_bien",
  "Taux_meme_academie"
)

# Calcul des moyennes et médianes par groupe

profil_clusters <- parcoursup_clusters %>%
  group_by(Cluster) %>%
  summarise(
    effectif = n(),
    
    across(
      all_of(variables_quanti),
      list(
        moyenne = ~ mean(.x),
        mediane = ~ median(.x)
      )
    ),
    
    .groups = "drop"
  )

print(profil_clusters)


# ------------------------------------------------------------
# 9. Profil standardisé des clusters
# ------------------------------------------------------------

# Standardisation des variables quantitatives.
# Cela permet de comparer les profils des groupes
# sans que les échelles des variables influencent le graphique.

donnees_standardisees <- parcoursup_clusters %>%
  mutate(
    across(
      all_of(variables_quanti),
      ~ as.numeric(scale(.x))
    )
  )

# Calcul des moyennes standardisées par cluster

profil_standardise <- donnees_standardisees %>%
  group_by(Cluster) %>%
  summarise(
    across(
      all_of(variables_quanti),
      mean
    ),
    .groups = "drop"
  )

# Transformation au format long pour le graphique

profil_standardise_long <- profil_standardise %>%
  pivot_longer(
    cols = all_of(variables_quanti),
    names_to = "Variable",
    values_to = "Valeur"
  )

# Graphique comparatif des profils

graphique_profils <- ggplot(
  profil_standardise_long,
  aes(
    x = Variable,
    y = Cluster,
    fill = Valeur
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = round(Valeur, 2)),
    size = 3
  ) +
  scale_fill_gradient2(
    low = "firebrick",
    mid = "white",
    high = "steelblue",
    midpoint = 0
  ) +
  labs(
    title = "Profil quantitatif standardisé des clusters",
    x = "",
    y = "Cluster",
    fill = "Écart à la moyenne"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(graphique_profils)


# ------------------------------------------------------------
# 10. Composition des clusters selon le type de formation
# ------------------------------------------------------------

# Tableau des effectifs par cluster et type de formation

table_clusters_types <- table(
  parcoursup_clusters$Cluster,
  parcoursup_clusters$Type_formation
)

print(table_clusters_types)

# Proportions des types de formation au sein de chaque cluster

proportions_clusters_types <- prop.table(
  table_clusters_types,
  margin = 1
)

print(round(proportions_clusters_types, 3))


# Graphique des proportions

graphique_types_clusters <- ggplot(
  parcoursup_clusters,
  aes(
    x = Cluster,
    fill = Type_formation
  )
) +
  geom_bar(position = "fill") +
  labs(
    title = "Composition des clusters selon le type de formation",
    x = "Cluster",
    y = "Proportion",
    fill = "Type de formation"
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  theme_minimal()

print(graphique_types_clusters)


# ------------------------------------------------------------
# 11. Composition des clusters selon la sélectivité
# ------------------------------------------------------------

table_clusters_selectivite <- table(
  parcoursup_clusters$Cluster,
  parcoursup_clusters$Selectivite
)

print(table_clusters_selectivite)

proportions_clusters_selectivite <- prop.table(
  table_clusters_selectivite,
  margin = 1
)

print(round(proportions_clusters_selectivite, 3))


graphique_selectivite_clusters <- ggplot(
  parcoursup_clusters,
  aes(
    x = Cluster,
    fill = Selectivite
  )
) +
  geom_bar(position = "fill") +
  labs(
    title = "Sélectivité des formations selon leur cluster",
    x = "Cluster",
    y = "Proportion",
    fill = "Sélectivité"
  ) +
  scale_y_continuous(
    labels = scales::percent
  ) +
  theme_minimal()

print(graphique_selectivite_clusters)


# ------------------------------------------------------------
# 12. Composition des clusters selon le statut
# ------------------------------------------------------------

table_clusters_statut <- table(
  parcoursup_clusters$Cluster,
  parcoursup_clusters$Statut
)

print(table_clusters_statut)

proportions_clusters_statut <- prop.table(
  table_clusters_statut,
  margin = 1
)

print(round(proportions_clusters_statut, 3))


# ------------------------------------------------------------
# FIN DE LA CLASSIFICATION
# ------------------------------------------------------------
