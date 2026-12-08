
tab = read.table("Student_Depression_Dataset.csv", header = TRUE, sep = ",")

quanti = tab[, c("Age", "Current_semester", "CGPA", "Cost_without_study")]

# Résumé statistique et boîtes à moustaches
summary(quanti)
boxplot(quanti$Age, quanti$Current_semester,
        names = c("Age", "Current_semester"),
        main = "Boîtes à moustaches : Age et Semestre")

# Matrice de corrélation linéaire
cor(quanti)

# Nuage de points
plot(tab$Age, tab$Current_semester,
     main = "Semestre actuel en fonction de l'âge",
     xlab = "Age",
     ylab = "Current_semester",
     pch = 19, cex = 0.5) #pch19 pour le design du point et cex pour sa taille
grid()

# Corrélation entre les deux variables
cat("Coeff de corr r(Age, Current_semester) :",
    cor(tab$Age, tab$Current_semester), "\n")

# Modèle linéaire
modele = lm(Current_semester ~ Age, data = tab) #lm estime une relation lineaire type Y = AX+B

# Droite de régression sur le nuage de points
plot(tab$Age, tab$Current_semester,
     main = "Semestre actuel en fonction de l'âge",
     xlab = "Age",
     ylab = "Current_semester",
     pch = 19, cex = 0.5)
abline(modele$coef[1], modele$coef[2], col = "red", lwd=2)
legend("topleft", legend=paste("R² =", round(summary(modele)$r.squared*100,1),"%"),bty="n", text.col="red")

#résidus
head(modele$residuals)
cat("Moyenne des résidus :", mean(modele$residuals), "\n")
cat("Covariance résidus / Age :", cov(modele$residuals, tab$Age), "\n")

# Résidus standardisés et détection des points atypiques (|res_std| > 2)
restd <- rstandard(modele)
plot(modele$fitted.values, restd,
     ylim = range(-2, 2, restd),
     main = "Résidus standardisés",
     xlab = "Valeurs ajustées",
     ylab = "Résidus standardisés")
abline(h = 2, col = "red", lwd = 2)
abline(h = -2, col = "red", lwd = 2)

cat("Points atypiques (|restd|>2) :", round(mean(abs(restd)>2)*100,1), "% \n")

