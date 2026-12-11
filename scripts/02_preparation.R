
# ============================================================
# PROJET DATA EXPLORATION - PARCOURSUP 2025
# Script 02 : Préparation et nettoyage des données
# ============================================================

# ------------------------------------------------------------
# 1. Chargement des packages
# ------------------------------------------------------------

library(tidyverse)


# ------------------------------------------------------------
# 2. Sélection des variables
# ------------------------------------------------------------

# Variables quantitatives (7)
variables_quanti <- c(
  "Taux.d.accès",
  "X..d.admis.néo.bacheliers.boursiers",
  "X..d.admis.dont.filles",
  "X..d.admis.néo.bacheliers.généraux",
  "X..d.admis.néo.bacheliers.avec.mention.Bien.au.bac",
  "X..d.admis.néo.bacheliers.avec.mention.Très.Bien.au.bac",
  "X..d.admis.néo.bacheliers.issus.de.la.même.académie..Paris.Créteil.Versailles.réunies."
)

# Variables qualitatives (3)
variables_quali <- c(
  "Filière.de.formation.très.agrégée",
  "Sélectivité",
  "Statut.de.l.établissement.de.la.filière.de.formation..public..privé.."
)

# Regroupement de toutes les variables nécessaires
variables_requises <- c(variables_quanti, variables_quali)


# ------------------------------------------------------------
# 3. Vérification et sélection des colonnes
# ------------------------------------------------------------

# Vérification de la présence des variables dans le jeu de données
colonnes_absentes <- setdiff(variables_requises, names(parcoursup_idf))

if (length(colonnes_absentes) > 0) {
  stop(
    "Colonnes absentes du jeu de données : ",
    paste(colonnes_absentes, collapse = ", ")
  )
}

# Conservation uniquement des 10 variables sélectionnées
parcoursup_clean <- parcoursup_idf %>%
  select(all_of(variables_requises))


# ------------------------------------------------------------
# 4. Renommage des variables
# ------------------------------------------------------------

# Attribution de noms plus courts et plus lisibles
parcoursup_clean <- parcoursup_clean %>%
  rename(
    Taux_acces = Taux.d.accès,
    Taux_boursiers = X..d.admis.néo.bacheliers.boursiers,
    Taux_filles = X..d.admis.dont.filles,
    Taux_bac_general = X..d.admis.néo.bacheliers.généraux,
    Taux_mention_bien = X..d.admis.néo.bacheliers.avec.mention.Bien.au.bac,
    Taux_mention_tres_bien = X..d.admis.néo.bacheliers.avec.mention.Très.Bien.au.bac,
    Taux_meme_academie = X..d.admis.néo.bacheliers.issus.de.la.même.académie..Paris.Créteil.Versailles.réunies.,
    Type_formation = Filière.de.formation.très.agrégée,
    Selectivite = Sélectivité,
    Statut = Statut.de.l.établissement.de.la.filière.de.formation..public..privé..
  )


# ------------------------------------------------------------
# 5. Conversion des types de variables
# ------------------------------------------------------------

# Conversion des 7 variables quantitatives en nombres
parcoursup_clean <- parcoursup_clean %>%
  mutate(
    across(
      all_of(c(
        "Taux_acces",
        "Taux_boursiers",
        "Taux_filles",
        "Taux_bac_general",
        "Taux_mention_bien",
        "Taux_mention_tres_bien",
        "Taux_meme_academie"
      )),
      as.numeric
    )
  )

# Conversion des 3 variables qualitatives en facteurs
parcoursup_clean <- parcoursup_clean %>%
  mutate(
    across(
      c(Type_formation, Selectivite, Statut),
      as.factor
    )
  )


# ------------------------------------------------------------
# 6. Suppression des valeurs manquantes
# ------------------------------------------------------------

# Suppression des 2 formations pour lesquelles le taux d'accès
# n'est pas renseigné.
# Ces observations représentent seulement 0,074 % de l'échantillon
# (2 formations sur 2 691) : leur suppression est négligeable
# et permet de travailler sur un jeu de données complet.

parcoursup_clean <- parcoursup_clean %>%
  drop_na(Taux_acces)


# ------------------------------------------------------------
# 7. Vérification des valeurs manquantes
# ------------------------------------------------------------

# Nombre de valeurs manquantes par variable
manquantes <- parcoursup_clean %>%
  summarise(across(everything(), ~ sum(is.na(.))))

print(manquantes)

# Pourcentage de valeurs manquantes par variable
pourcentage_manquantes <- parcoursup_clean %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100))

print(pourcentage_manquantes)


# ------------------------------------------------------------
# 8. Vérification de la structure des données
# ------------------------------------------------------------

# Affichage des types et de la structure du jeu de données
glimpse(parcoursup_clean)

# Statistiques descriptives des variables
summary(parcoursup_clean)


# ------------------------------------------------------------
# 9. Répartition des variables qualitatives
# ------------------------------------------------------------

# Répartition par type de formation
parcoursup_clean %>%
  count(Type_formation, sort = TRUE)

# Répartition par sélectivité
parcoursup_clean %>%
  count(Selectivite, sort = TRUE)

# Répartition par statut de l'établissement
parcoursup_clean %>%
  count(Statut, sort = TRUE)


# ------------------------------------------------------------
# 10. Dimensions finales du jeu de données
# ------------------------------------------------------------

dim(parcoursup_clean)

