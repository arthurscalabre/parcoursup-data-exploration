# Creation du dataset final (7 variable quanti et 3 quali) qui est detaillé dans le script çi-dessous

library(tidyverse)

# Variables quantitatives (7) (par creation d'un vecteur avec "c")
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

# Regroupement de toutes les variables du projet
variables_requises <- c(variables_quanti, variables_quali)

# Construction du jeu de donnée final (IDF + 10 variables)
parcoursup_clean <- parcoursup_idf %>%
  select(all_of(variables_requises))  # "all_of" s'arrête en cas de manque d'une variable donc garde fou ! 

# Renomage des variables pour simplifier  (syntaxe : nouveau = ancien)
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

# Affichage des types du jeu de données
glimpse(parcoursup_clean)
# Les 7 variables quanti sont bien des nombres (int et dbl) on a juste à passer les quali en facteur (actuellement en chr)

# Conversion des 3 variables qualitatives en facteurs
parcoursup_clean <- parcoursup_clean %>%
  mutate(
    across(
      c(Type_formation, Selectivite, Statut),
      as.factor
    )
  )


# On regarde si des valeurs manque (nb de valeurs manquantes par variable)
manquantes <- parcoursup_clean %>%
  summarise(across(everything(), ~ sum(is.na(.))))

print(manquantes)
# On a 2 formations sur 2 691 dont le taux d'accès n'est pas renseigné (0,074 % de l'échantillon)

# elles sont négligeables on va donc les supprimer par souci de simplicité
parcoursup_clean <- parcoursup_clean %>%
  drop_na(Taux_acces)

# Statistiques descriptives des variables
summary(parcoursup_clean)


# On verifie que notre jeu de données finale à des dimension raisonables (2689 x 10 donc cv)
dim(parcoursup_clean)

