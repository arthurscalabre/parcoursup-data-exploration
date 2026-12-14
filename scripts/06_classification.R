# Classification des formations (clustering)
library(tidyverse)
library(FactoMineR)
library(factoextra)

# HCPC classe sur tous les axes de l'objet qu'on lui donne. On refait donc une ACP à 3 axes (ceux retenus par Kaiser, 64,3 % de l'information)
# uniquement pour le clustering (objectif eviter le bruit car à 7 axes c'etait incompréhensible)
acp_clust <- PCA(donnees_acp, scale.unit = TRUE, ncp = 3, graph = FALSE)
classification <- HCPC(acp_clust, nb.clust = -1, consol = TRUE, graph = FALSE)

# Gain d'inertie : un grand saut entre deux barres justifie le nombre de groupes
plot(classification, choice = "bar")

# Cluster de chaque formation, nombre de groupes et effectifs
parcoursup_clusters <- parcoursup_clean %>%
  mutate(Cluster = classification$data.clust$clust)
table(parcoursup_clusters$Cluster)

# Formations colorées par cluster, sur le plan 1-2 (l'axe 3 n'apparaît pas, donc les groupes peuvent se chevaucher)
fviz_cluster(classification, geom = "point", show.clust.cent = FALSE,
             main = "Classification des formations (plan 1-2 de l'ACP)") +
  labs(x = "Axe 1 (32,6 %) : niveau scolaire ↔ local et boursier",
       y = "Axe 2 (17,1 %) : accessibilité de la formation")

# Profil moyen de chaque cluster (valeurs réelles, en %)
aggregate(donnees_acp, by = list(Cluster = parcoursup_clusters$Cluster), FUN = mean)

# Profil standardisé : > 0 au-dessus de la moyenne générale, < 0 en dessous
aggregate(as.data.frame(scale(donnees_acp)),
                by = list(Cluster = parcoursup_clusters$Cluster), FUN = mean)
# Grace aux deux aggregate on comprends la formations des clusters !!! la voici : 
# 1 : Formations masculinisées, peu de bacs généraux
# 2 : Formations locales, boursières et féminines
# 3 : Formations très accessibles
# 4 : Formations à bons profils scolaires, plutôt féminins
# 5 : Formations d'excellence, très sélectives et à recrutement national


# Composition des clusters selon le type de formation
tab_type <- table(parcoursup_clusters$Cluster, parcoursup_clusters$Type_formation)
round(prop.table(tab_type, margin = 1), 2)

par(mar = c(5, 4, 4, 12), xpd = TRUE)
barplot(t(prop.table(tab_type, margin = 1)), col = hcl.colors(ncol(tab_type)),
        legend.text = TRUE, args.legend = list(x = "right", inset = c(-0.45, 0), cex = 0.8, bty = "n"),
        main = "Composition des clusters selon le type de formation",
        xlab = "Cluster", ylab = "Proportion")
par(mar = c(5, 4, 4, 2), xpd = FALSE)

# Sélectivité et statut de chaque cluster
round(prop.table(table(parcoursup_clusters$Cluster, parcoursup_clusters$Selectivite), margin = 1), 2)
round(prop.table(table(parcoursup_clusters$Cluster, parcoursup_clusters$Statut), margin = 1), 2)
