
tab = as.data.frame(read_excel("Student_Depression_Dataset.xlsx"))

quanti = tab[, c("Age", "Current_semester", "CGPA", "Cost_without_study")]

# Résumé statistique et boîtes à moustaches
summary(quanti)
boxplot(quanti$Age, quanti$Current_semester,
        names = c("Age", "Current_semester"),
        main = "Boîtes à moustaches : Age et Semestre")

# Matrice de corrélation linéaire
cor(quanti, use = "complete.obs")

# Nuage de points
plot(tab$Age, tab$Current_semester,
     main = "Semestre actuel en fonction de l'âge",
     xlab = "Age",
     ylab = "Current_semester",
     pch = 19, cex = 0.5)
grid()

# Corrélation entre les deux variables
cat("Coeff de corr r(Age, Current_semester) :",
    cor(tab$Age, tab$Current_semester), "\n")

# Modèle linéaire
modele <- lm(Current_semester ~ Age, data = tab)

# Droite de régression sur le nuage de points
plot(tab$Age, tab$Current_semester,
     main = "Semestre actuel en fonction de l'âge",
     xlab = "Age",
     ylab = "Current_semester",
     pch = 19, cex = 0.5)
abline(modele$coef[1], modele$coef[2], col = "red", lwd = 2)

# Valeurs ajustées (prédites) et résidus
head(modele$fitted.values)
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

# Prévisions pour de nouveaux âges
newx <- data.frame(Age = c(18, 22, 26))
prev <- predict(modele, newdata = newx)
print(cbind(newx, prev_Current_semester = prev))

plot(tab$Age, tab$Current_semester,
     main = "Prévisions pour de nouveaux âges",
     xlab = "Age",
     ylab = "Current_semester",
     pch = 19, cex = 0.5)
abline(modele, col = "red", lwd = 2)
points(newx$Age, prev, col = "green", pch = 19, cex = 1.5)

# --- Exemple de transformation log (comme dans l'ex4 de td2.R) ---
# On filtre les valeurs strictement positives pour éviter log(0)
sub_log <- subset(tab, Age > 0 & Cost_without_study > 0)
u <- log(sub_log$Age)
v <- log(sub_log$Cost_without_study)

cat("Coeff de corr r(log(Age), log(Cost_without_study)) :", cor(u, v), "\n")
mod_log <- lm(v ~ u)
summary(mod_log)
cat("R2 du modèle log-log (%) :", summary(mod_log)$r.squared * 100, "\n")

# Prévision d'une dépense pour un âge de 21 ans via le modèle log-log
u_new <- log(21)
v_pred <- predict(mod_log, newdata = data.frame(u = u_new))
cost_pred <- exp(v_pred)
cat("Coût prévu pour Age = 21 :", cost_pred, "\n")

