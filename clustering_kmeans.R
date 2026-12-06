# Si nécessaire : install.packages(c("readxl", "cluster"))
donnees <- as.data.frame(readxl::read_excel(file.choose()))
variables <- c("Age", "Current_semester", "CGPA", "Cost_without_study")
x <- donnees[, variables, drop = FALSE]
stopifnot(all(vapply(x, is.numeric, logical(1))), all(is.finite(as.matrix(x))),
          all(vapply(x, sd, numeric(1)) > 0))

# Centrer et réduire chacune des quatre variables.
z <- scale(x)
distances <- dist(z)

# Comparer les partitions avec la silhouette moyenne.
set.seed(123)
k_testes <- 2:8
modeles <- lapply(k_testes, function(k) {
  kmeans(z, centers = k, nstart = 50, iter.max = 300)
})
silhouettes <- vapply(modeles, function(m) {
  mean(cluster::silhouette(m$cluster, distances)[, "sil_width"])
}, numeric(1))
print(data.frame(k = k_testes, silhouette = silhouettes,
                 inertie = vapply(modeles, function(m) m$tot.withinss, numeric(1))))
plot(k_testes, silhouettes, type = "b", xlab = "Nombre de groupes",
     ylab = "Silhouette moyenne")

# Numéroter les groupes par âge moyen croissant.
modele <- modeles[[which.max(silhouettes)]]
groupe <- match(modele$cluster, order(modele$centers[, "Age"]))
print(table(groupe))
print(aggregate(x, by = list(groupe = groupe), FUN = mean))

# Décrire a posteriori les variables qualitatives.
for (nom in setdiff(names(donnees), variables)) {
  cat("\n", nom, "\n")
  effectifs <- table(groupe, donnees[[nom]])
  print(effectifs)
  print(round(100 * prop.table(effectifs, margin = 1), 1))
}

# L'ACP sert uniquement à visualiser la partition en deux dimensions.
acp <- prcomp(z, center = FALSE, scale. = FALSE)
couleurs <- hcl.colors(nrow(modele$centers), "Dark 3")
plot(acp$x[, 1:2], col = couleurs[groupe], pch = 16, cex = 0.5,
     xlab = "Axe 1 de l'ACP", ylab = "Axe 2 de l'ACP",
     main = "Groupes K-means sur le plan de l'ACP")
legend("topright", legend = seq_along(couleurs), col = couleurs, pch = 16,
       title = "Groupe")

write.csv(data.frame(ligne_donnees = seq_len(nrow(donnees)), groupe = groupe),
          "groupes_kmeans_R.csv", row.names = FALSE)
