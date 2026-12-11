
# ==========================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# 01 - IMPORTATION ET EXPLORATION
# ==========================================

# 1. Chargement des packages
library(tidyverse)

# 2. Importation du fichier CSV --> Manuelle (import dataset)

# 3. Dimensions du jeu de données
dim(parcoursup)

# 4. Aperçu des premières observations
head(parcoursup)

# 5. Noms des variables
names(parcoursup)

# 6. Structure des variables
glimpse(parcoursup)

# 7. Résumé statistique
summary(parcoursup)


# ==========================================
# 02 - FILTRAGE DE L'ILE-DE-FRANCE  (Attention pas d'accent circonflexe dans le fichier data)
# ==========================================

# Filtrer les formations franciliennes
parcoursup_idf <- parcoursup %>%
  filter(Région.de.l.établissement == "Ile-de-France")

# Nombre de formations en Ile-de-France
nrow(parcoursup_idf)

# Vérifier les premières observations
head(parcoursup_idf)

# Répartition par type de formation
parcoursup_idf %>%
  count(Filière.de.formation.très.agrégée,
        sort = TRUE)

# Répartition selon la sélectivité
parcoursup_idf %>%
  count(Sélectivité)


# ==========================================
# 03 - QUALITE DES DONNEES
# ==========================================

# Pourcentage de valeurs manquantes par variable
parcoursup_idf %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  )

