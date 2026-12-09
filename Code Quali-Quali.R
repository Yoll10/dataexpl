# 1. Chargement des données
df = read.csv("Student_Depression_Dataset.csv", header = T)
quali = c("Depression", "Gender", "Family_background", "Relationship_status", 
          "Marital_status", "Living_style", "friend_circle", "Health_condition", 
          "Home_division")

# 2. Bilan global des 36 couples (test du Chi-2 et seuil à 5%)
noms_36 = c()
chi2_36 = c()
seuil_36 = c()

for (i in 1:(length(quali) - 1)) {
  for (j in (i + 1):length(quali)) {
    tab = table(df[, quali[i]], df[, quali[j]])
    res = chisq.test(tab)
    seuil = qchisq(0.95, res$parameter)
    
    noms_36 = c(noms_36, paste(quali[i], "-", quali[j]))
    chi2_36 = c(chi2_36, res$statistic)
    seuil_36 = c(seuil_36, seuil)
    
    cat(quali[i], "-", quali[j], "| Chi2 =", res$statistic, "| Seuil =", seuil, "\n")
  }
}

# Graphique des 36 couples : Chi-2 observé vs Seuil critique (TP2)
rapport = chi2_36 / seuil_36

barplot(rapport, 
        names.arg = 1:36, 
        ylim = c(0, 5), 
        xpd = FALSE, 
        col = "steelblue", 
        main = "Validation des 36 couples (Chi-2 / Seuil critique à 5%)", 
        xlab = "Couples (1 à 36)", 
        ylab = "Rapport Chi-2 / Seuil")
abline(h = 1, col = "red", lwd = 2)

cat("--- Les 2 couples indépendants (Chi2 < Seuil) ---\n")
for (k in which(chi2_36 < seuil_36)) {
  cat("Barre", k, ":", noms_36[k], "| Chi2 =", chi2_36[k], "< Seuil =", seuil_36[k], "\n")
}

cat("\n--- Les 5 couples retenus ---\n")
retenus = c("Depression - Health_condition", "Depression - Relationship_status", 
            "Depression - friend_circle", "Depression - Gender", "Gender - Living_style")

for (nom in retenus) {
  k = which(noms_36 == nom)
  cat("Barre", k, ":", noms_36[k], "| Chi2 =", chi2_36[k], "| Seuil =", seuil_36[k], "\n")
}

# Graphique récapitulatif des 5 liens retenus (Chi-2)
chi2_5 = c(2952.51, 711.85, 312.06, 47.29, 0.22)
barplot(chi2_5, 
        names.arg = c("Dep-Health", "Gen-Living", "Dep-Relat", "Dep-Friend", "Dep-Gender"),
        main = "Comparaison des valeurs du Chi-2 des 5 liens", 
        col = "blue")

# 3. Analyse détaillée des 5 liens retenus (étapes exactes du TP4)
var1 = c("Depression", "Depression", "Depression", "Depression", "Gender")
var2 = c("Health_condition", "Relationship_status", "friend_circle", "Gender", "Living_style")

for (i in 1:5) {
  titre = paste(var1[i], "-", var2[i])
  cat("\n===", titre, "===\n")
  
  data = table(df[, var1[i]], df[, var2[i]])
  if (i == 3) {
    rownames(data) = c("No", "Yes")
    colnames(data) = c("Without friends", "With friends")
  }
  print(addmargins(data)) # effectifs marginaux
  print(prop.table(data)) # fréquences
  
  # Profils lignes
  Lin = prop.table(data, 1)
  LinMoy = colSums(data) / sum(data)
  A = rbind(Lin, LinMoy)
  print(A)
  mosaicplot(A, main = paste(titre))
  
  # Profils colonnes
  Col = prop.table(data, 2)
  ColMoy = rowSums(data) / sum(data)
  B = cbind(Col, ColMoy)
  print(B)
  mosaicplot(t(B), main = paste(titre))
  
  # Test du Chi-2, seuil et fiabilité
  res = chisq.test(data)
  print(res$statistic)                # chi-2 calculé
  print(res$parameter)                # ddl
  print(qchisq(0.95, res$parameter))  # seuil à 5%
  print(res$expected)                 # effectifs théoriques (tous >= 5 -> fiable)
  
  frequence = res$expected / sum(data)
  print(frequence)                    # fréquences théoriques
}

# 4. Conclusions des 5 tests (Chi-2 vs Seuil à 5%)
# Depression - Health_condition    : Chi2 = 2952.51 > 7.81 (liées, fiable)
# Depression - Relationship_status : Chi2 = 312.06  > 5.99 (liées, fiable)
# Depression - friend_circle       : Chi2 = 47.29   > 3.84 (liées, fiable)
# Depression - Gender              : Chi2 = 0.22    < 3.84 (indépendantes, fiable)
# Gender - Living_style            : Chi2 = 711.85  > 3.84 (liées, fiable)
