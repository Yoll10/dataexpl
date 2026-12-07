# 1. Chargement des données
df <- read.csv("Student_Depression_Dataset.csv", stringsAsFactors = TRUE)
quali <- c("Depression", "Gender", "Family_background", "Relationship_status",
           "Marital_status", "Living_style", "friend_circle", "Health_condition", "Home_division")

# 2. Bilan global des 36 couples (triés par V de Cramer décroissant)
bilan <- do.call(rbind, combn(quali, 2, function(v) {
  tab <- table(df[[v[1]]], df[[v[2]]])
  res <- chisq.test(tab, correct = FALSE)
  v_cramer <- sqrt(as.numeric(res$statistic) / (sum(tab) * (min(dim(tab)) - 1)))
  data.frame(Var1 = v[1], Var2 = v[2], Chi2 = round(as.numeric(res$statistic), 2),
             ddl = as.numeric(res$parameter), Seuil = round(qchisq(0.95, res$parameter), 2),
             p_val = signif(res$p.value, 3), Cramer_V = round(v_cramer, 3))
}, simplify = FALSE))
print(bilan[order(-bilan$Cramer_V), ], row.names = FALSE)

# 3. Fonction reprenant exactement les étapes du TP (Exos 1, 2 et 3)
analyse_tp <- function(v1, v2, titre) {
  data <- table(v1, v2)
  print(addmargins(data))           # effectifs marginaux
  print(round(prop.table(data), 3)) # fréquences
  
  # Profils lignes
  Lin <- prop.table(data, 1)
  LinMoy <- colSums(data) / sum(data)
  A <- rbind(Lin, LinMoy)
  print(round(A, 3))
  mosaicplot(A, main = paste("Profils lignes :", titre))
  
  # Profils colonnes
  Col <- prop.table(data, 2)
  ColMoy <- rowSums(data) / sum(data)
  B <- cbind(Col, ColMoy)
  print(round(B, 3))
  mosaicplot(t(B), main = paste("Profils colonnes :", titre))
  
  # Test du Chi-2, seuil et fiabilité
  res <- chisq.test(data, correct = FALSE)
  print(res)
  print(qchisq(0.95, res$parameter)) # seuil à 5%
  print(round(res$expected, 2))      # effectifs théoriques (tous >= 5 -> fiable)
  frequence <- res$expected / sum(data)
  print(round(frequence, 3))         # fréquences théoriques
}

# 4. Application aux 5 corrélations majeures
analyse_tp(df$Depression, df$Health_condition, "Depression - Health_condition")       # Chi2 = 2952.51 > 7.81 (liées, fiable)
analyse_tp(df$Gender, df$Living_style, "Gender - Living_style")                       # Chi2 = 713.47 > 3.84 (liées, fiable)
analyse_tp(df$Gender, df$Relationship_status, "Gender - Relationship_status")         # Chi2 = 598.90 > 5.99 (liées, fiable)
analyse_tp(df$Depression, df$Relationship_status, "Depression - Relationship_status") # Chi2 = 312.06 > 5.99 (liées, fiable)
analyse_tp(df$Gender, df$Family_background, "Gender - Family_background")             # Chi2 = 311.47 > 5.99 (liées, fiable)
