library(FactoMineR)
library(factoextra)

data <- read.csv("Student_Depression_Dataset.csv", stringsAsFactors = TRUE)

res <- PCA(data, quali.sup = which(sapply(data, is.factor)), graph = FALSE)

# Afficher les graphiques (variables et individus selon Depression)
fviz_pca_var(res)
fviz_pca_ind(res, geom.ind = "point", habillage = "Depression", alpha = 0.3)

# Afficher les tableaux d'analyse (corrélations, inertie, liens variables-axes)
vars <- data[, c("Age", "Current_semester", "CGPA", "Cost_without_study")]
round(cor(vars), 2)
res$eig
res$var$cor