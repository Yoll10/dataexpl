# Importer les données et sélectionner les variables quantitatives
donnees <- read.table("Student_Depression_Dataset.csv", header = TRUE, sep = ",")
variables <- c("Age", "Current_semester", "CGPA", "Cost_without_study")
x <- donnees[, variables, drop = FALSE]

# Mettre les variables sur une échelle commune.
z <- scale(x)

# La silhouette utilise les distances entre étudiants
distances <- dist(z)

# Reproduire les mêmes choix de centres de départ à chaque exécution
set.seed(123)
k_testes <- 2:8
modeles <- vector("list", length(k_testes))
silhouettes <- numeric(length(k_testes))
inerties <- numeric(length(k_testes))

for (i in seq_along(k_testes)) {
  k <- k_testes[i]

  # Garder le meilleur des 50 départs selon l'inertie intra-groupes.
  modele_k <- kmeans(z, centers = k, nstart = 50, iter.max = 300)
  modeles[[i]] <- modele_k
  inerties[i] <- modele_k$tot.withinss

  # Une silhouette par étudiant, puis la moyenne pour ce k.
  silhouette_k <- cluster::silhouette(modele_k$cluster, distances)
  silhouettes[i] <- mean(silhouette_k[, "sil_width"])
}

resultats <- data.frame(k = k_testes, silhouette = silhouettes, inertie = inerties)
print(resultats)
plot(k_testes, silhouettes, type = "b", xlab = "Nombre de groupes",
     ylab = "Silhouette moyenne")

# Retenir le k de silhouette maximale, puis numéroter les groupes par âge moyen
meilleur_indice <- which.max(silhouettes)
meilleur_k <- k_testes[meilleur_indice]
modele <- modeles[[meilleur_indice]]
cat("Nombre de groupes retenu :", meilleur_k, "\n")
groupe <- match(modele$cluster, order(modele$centers[, "Age"]))
print(table(groupe))
# Utiliser x pour retrouver les unités d’origine dans le tableau
print(aggregate(x, by = list(groupe = groupe), FUN = mean))

# Décrire les autres variables, dont Depression, après le clustering
for (nom in setdiff(names(donnees), variables)) {
  cat("\n", nom, "\n")
  effectifs <- table(groupe, donnees[[nom]])
  print(effectifs)
  # margin = 1 donne les pourcentages au sein de chaque groupe
  print(round(100 * prop.table(effectifs, margin = 1), 1))
}

# L'ACP sert uniquement à visualiser la partition en deux dimensions
acp <- prcomp(z, center = FALSE, scale. = FALSE)
couleurs <- hcl.colors(nrow(modele$centers), "Dark 3")
plot(acp$x[, 1:2], col = couleurs[groupe], pch = 16, cex = 0.5,
     xlab = "Axe 1 de l'ACP", ylab = "Axe 2 de l'ACP",
     main = "Groupes K-means sur le plan de l'ACP")
legend("topright", legend = seq_along(couleurs), col = couleurs, pch = 16,
       title = "Groupe")

write.csv(data.frame(ligne_donnees = seq_len(nrow(donnees)), groupe = groupe),
          "groupes_kmeans_R.csv", row.names = FALSE)
