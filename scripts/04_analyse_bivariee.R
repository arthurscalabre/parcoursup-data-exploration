# Analyse des variables deux par deux (bivariée)
library(tidyverse)

# Quanti x Quali  (Question : Les formations présentent-elles des différences de composition sociale et de répartition selon le genre ?)
# On a les stat quanti (filles et boursiers) x types de formations
statistiques_sociales <- parcoursup_clean %>%
  group_by(Type_formation) %>%
  summarise(
    effectif = n(),
    
    moyenne_boursiers = mean(Taux_boursiers),
    mediane_boursiers = median(Taux_boursiers),
    
    moyenne_filles = mean(Taux_filles),
    mediane_filles = median(Taux_filles),
  )

statistiques_sociales

# On change les marges 
par(mar = c(10, 4, 4, 2))
# Comparaison de la part de boursiers
boxplot(Taux_boursiers ~ reorder(Type_formation, Taux_boursiers, median),
        data = parcoursup_clean, las = 2, xlab = "",
        ylab = "Part de boursiers (%)",
        main = "Part de boursiers selon le type de formation")

# Comparaison de la part de filles
boxplot(Taux_filles ~ reorder(Type_formation, Taux_filles, median),
        data = parcoursup_clean, las = 2, xlab = "",
        ylab = "Part de filles (%)",
        main = "Part de filles selon le type de formation")

# Quanti x Quanti (Question : Existe-t-il une relation entre la composition sociale des formations et le profil scolaire de leurs admis ?)
# Calcul des corrélations de Pearson. (matrice boursier x bac gen x mention bien x mention TB)

quanti_sel <- select(parcoursup_clean, Taux_boursiers, Taux_bac_general,
                     Taux_mention_bien, Taux_mention_tres_bien)
round(cor(quanti_sel), 2)

# Quali x Quali (Question : Le type de formation est-il associé à la sélectivité ?)

# Tableau de contingence
table_formation_selectivite <- table(
  parcoursup_clean$Type_formation,
  parcoursup_clean$Selectivite
)

table_formation_selectivite

# Proportions par type de formation
round(prop.table(table_formation_selectivite, margin = 1),2)

# Diagramme en barres empilées en proportions
barplot(t(prop.table(table_formation_selectivite, margin = 1))[2:1, ], las = 2, legend.text = TRUE,
        main = "Sélectivité selon le type de formation", ylab = "Proportion")

par(mar = c(5, 4, 4, 2))  # On remets bien les marges pour le script suivant
