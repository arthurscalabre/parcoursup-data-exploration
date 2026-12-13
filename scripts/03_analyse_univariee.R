# Analyse de nos 10 variables de façons individuelles
library(tidyverse)

# Calcul des principaux indicateurs statistiques pour les quantitatives (moyenne, quartiles, medianes, minimum et maximum)
summary(select(parcoursup_clean, Taux_acces))
summary(select(parcoursup_clean, Taux_boursiers))
summary(select(parcoursup_clean, Taux_filles))
summary(select(parcoursup_clean, Taux_bac_general))
summary(select(parcoursup_clean, Taux_mention_bien))
summary(select(parcoursup_clean, Taux_mention_tres_bien))
summary(select(parcoursup_clean, Taux_meme_academie))

# grace aux "summary" on a trouvé différentes stats intéréssantes qu'on veut mettre en graphique : 

# Histogrammes des variables (Taux_acces, Taux_boursiers, Taux_mention_tres_bien et Taux_bac_general)
hist(parcoursup_clean$Taux_acces, main = "Taux d'accès", xlab = "%", ylab = "Nombre de formations")
hist(parcoursup_clean$Taux_boursiers, main = "Part de néo-bacheliers boursiers", xlab = "%", ylab = "Nombre de formations")
hist(parcoursup_clean$Taux_mention_tres_bien, main = "Part de mentions Très Bien", xlab = "%", ylab = "Nombre de formations")
hist(parcoursup_clean$Taux_bac_general, main = "Part de bacheliers généraux", xlab = "%", ylab = "Nombre de formations")

# Boxplot pour Taux_filles et Taux_mention_tres_bien
boxplot(parcoursup_clean$Taux_mention_tres_bien, main = "Part de mentions Très Bien", ylab = "%")
boxplot(parcoursup_clean$Taux_filles, main = "Part de Filles", ylab = "%")

# Diagrammes en barres des qualitatives
ggplot(parcoursup_clean, aes(x = Type_formation)) +
  geom_bar() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(parcoursup_clean, aes(x = Selectivite)) + geom_bar()
ggplot(parcoursup_clean, aes(x = Statut)) + geom_bar()
