
# Importation manuelle (environement R studio) puis nettoyage du dataset https://data.education.gouv.fr/explore/assets/fr-esr-parcoursup/
# "Parcoursup 2025 - vœux de poursuite d'études et de réorientation dans l'enseignement supérieur et réponses des établissements"

library(tidyverse)

dim(parcoursup) #dimension du tableau de data

head(parcoursup)  #on regarde à quoi il ressemble (montre les premieres ligne)

#on cherche à comprendre comment marche le dataset
names(parcoursup)  # donne tout les noms de variables (tete de colonne) pour qu'on puisse selectionner ce qui nous interesse
glimpse(parcoursup)  #donne le type des variables

#On vas essayer de filtrer le dataset pour le restreindre au formation d'Ile-de-France (sinon trop gros)

parcoursup_idf <- parcoursup %>%  
  filter(Région.de.l.établissement == "Ile-de-France")  # "parcoursup_idf" à toute les variable du dataset mais garde uniquement les formations d'IDF

nrow(parcoursup_idf)  #on verifie qu'on a encore assez de formation en comptant le nombre de ligne (oui il en reste 2691)

head(parcoursup_idf)  #on affiche les premieres ligne pour voir si ça a bien fonctionné
summary(parcoursup_idf)  # résumé statistique de notre dataset : min, max, moyenne, médiane ... pour chaque statistiques (y en a beaucoup trop)

# par curiosité on voulais voir comment etait regroupé les formations dans le dataset
parcoursup_idf %>%
  count(Filière.de.formation.très.agrégée,
        sort = TRUE)
# résultat : BTS, Licence, CPGE, Ingé, BUT, Commerce, LAS, IFSI, EFTS, PASS, Autre