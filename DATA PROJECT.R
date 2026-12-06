Dataset=read.csv("Student_Depression_Dataset.csv", header=T)
Dataset
names(Dataset)
# Statistiques descriptives
mean(Dataset$CGPA)     # Valeur moyenne
sd(Dataset$CGPA)       # Ecart-type (Standard Deviation)
median(Dataset$CGPA)   # Médiane
quantile(Dataset$CGPA) # Quantiles

Q1 = quantile(Dataset$CGPA)[2] # Premier quartile
Q3 = quantile(Dataset$CGPA)[4] # Troisième quartile

mean(Dataset$Cost_without_study)     # Valeur moyenne
sd(Dataset$Cost_without_study)       # Ecart-type (Standard Deviation)
median(Dataset$Cost_without_study)   # Médiane
quantile(Dataset$Cost_without_study) # Quantiles

Q1 = quantile(Dataset$Cost_without_study)[2] # Premier quartile
Q3 = quantile(Dataset$Cost_without_study)[4] # Troisième quartile

# Histogramme
hist(Dataset$CGPA, main = "Historigramme du CGPA", xlab = "CGPA", col = "blue")
hist(Dataset$Cost_without_study, main = "Historigramme du coût de la vie hors étude", xlab = "Coût de la vie hors étude", col = "red")

# Boxplot (boîte de Tukey)
boxplot(Dataset$CGPA, main = "Boxplot of CGPA", ylab = "CGPA", col = "grey")
boxplot(Dataset$Cost_without_study, main = "Cout de la vie hors étude", ylab = "Cout de la vie hors étude", col = "grey")

#Variable qualitative

# Etude de la variable Depression

Eff = table(Dataset$Depression) # Effectifs
Eff

prop.table(Eff) # Frequencies

pie(Eff, main = "Distribution of Depression")
Eff = table(Dataset$Gender)
Eff
prop.table(Eff)
pie(Eff, main = "Distribution of Gender")

#transformation quanti ->quali
Hist=hist(Dataset$Age,breaks=c(16,20,23,26,29), main = "Distribution of Age")
SUN=Hist$counts
barplot(SUN,names.arg=c("JEUNE","INTERMEDIAIRE","AGE","TRES AGE"),main = "Distribution of Age", 
        col = "blue")

###Analyse bivariée, croissement quanti/quali###
summary(Dataset)
boxplot(CGPA ~ Depression,
        data = Dataset,
        main = "CGPA selon la dépression",
        xlab = "Depression",
        ylab = "CGPA",
        col = "grey")
res = t.test(CGPA ~ Depression, data=Dataset)
res
boxplot(CGPA ~ Gender,
        data = Dataset,
        main = "CGPA selon le genre",
        xlab = "Gender",
        ylab = "CGPA",
        col = "grey")
boxplot(Age ~ Depression,
        data = Dataset,
        main = "Age selon la dépression",
        xlab = "Depression",
        ylab = "Age",
        col = "grey")

boxplot(Cost_without_study ~ Depression,
        data = Dataset,
        main = "Cout de la vie selon la dépression",
        xlab = "Depression",
        ylab = "Cost_without_study",
        col = "grey")
res = t.test(Cost_without_study ~ Depression, data=Dataset)
res
boxplot(Cost_without_study ~ friend_circle,
        data = Dataset,
        main = "Cost_without_study selon le cercle d'ami",
        xlab = "friend_circle",
        ylab = "Cost_without_study",
        col = "grey")
res = t.test(Cost_without_study ~ friend_circle, data=Dataset)
res
boxplot(Age ~ Health_condition,
        data = Dataset,
        main = "Santé selon l'age",
        xlab = "Health_condition",
        ylab = "Age",
        col = "grey")

boxplot(Cost_without_study ~ Health_condition ,
        data = Dataset,
        main = "Santé selon le cout de la vie",
        xlab = "Health_condition",
        ylab = "Cost_without_study",
        col = "grey")

boxplot(Cost_without_study ~ Family_background ,
        data = Dataset,
        main = "Classe social à partir du cout de la vie",
        xlab = "Classe social",
        ylab = "Cout de la vie",
        col = "grey")

#####TEST####
# Transformation du CGPA en variable qualitative
Dataset$CGPA_cat = cut(Dataset$CGPA,
                       breaks = c(0, 3, 3.5, 4),
                       labels = c("Faible", "Moyen", "Eleve"),
                       include.lowest = TRUE)

# Tableau croisé
data = table(Dataset$CGPA_cat, Dataset$Depression)
data

# Effectifs marginaux
addmargins(data)

# Fréquences
prop.table(data)

# Profils lignes
Lin = prop.table(data, 1)
Lin

# Profil ligne moyen
LinMoy = colSums(data)/sum(data)

A = rbind(Lin, LinMoy)
A

# Représentation
mosaicplot(A, main = "Profils du CGPA selon la dépression")

# Test du Khi-deux
res = chisq.test(data)

res$statistic
res$parameter
res$expected
qchisq(0.95, res$parameter)

##################
# Transformation de l'âge en variable qualitative
Dataset$Age_cat = cut(Dataset$Age,
                      breaks = c(16, 20, 23, 26, 29),
                      labels = c("Jeune", "Intermediaire",
                                 "Age", "Tres_age"))

# Tableau croisé
data = table(Dataset$Age_cat, Dataset$Health_condition)
data

# Effectifs marginaux
addmargins(data)

# Fréquences globales
prop.table(data)

# Profils lignes
Lin = prop.table(data, 1)
Lin

# Profil ligne moyen
LinMoy = colSums(data)/sum(data)


A = rbind(Lin, LinMoy)
mosaicplot(A, main = "Etat de santé selon l'âge")

# Profils colonnes
Col = prop.table(data, 2)
Col

# Profil colonne moyen
ColMoy = rowSums(data)/sum(data)

B = cbind(Col, ColMoy)

mosaicplot(t(B), main = "Age selon l'état de santé")

# Test du Khi-deux
res = chisq.test(data)

res$statistic
res$parameter
res$expected
##################
# Transformation du coût en variable qualitative
Dataset$Cost_cat = cut(Dataset$Cost_without_study,
                       breaks = quantile(Dataset$Cost_without_study,
                                         probs = c(0, 0.25, 0.5, 0.75, 1)),
                       include.lowest = TRUE,
                       labels = c("Faible", "Modere",
                                  "Eleve", "Tres_eleve"))

# Tableau croisé
data = table(Dataset$Cost_cat, Dataset$Depression)
data

# Effectifs marginaux
addmargins(data)

# Profils lignes
Lin = prop.table(data, 1)
Lin

# Profil ligne moyen
LinMoy = colSums(data)/sum(data)

A = rbind(Lin, LinMoy)
mosaicplot(A, main = "Dépression selon le coût de la vie")

# Profils colonnes
Col = prop.table(data, 2)
ColMoy = rowSums(data)/sum(data)

B = cbind(Col, ColMoy)
mosaicplot(t(B))

# Test du Khi-deux
res = chisq.test(data)

res$statistic
res$parameter
res$expected

##########
# Transformation du semestre en variable qualitative
Dataset$Semester_cat = cut(Dataset$Current_semester,
                           breaks = c(-1, 4, 8, 13),
                           labels = c("Debut", "Milieu", "Fin"))

# Tableau croisé
data = table(Dataset$Semester_cat, Dataset$Depression)
data

# Effectifs marginaux
addmargins(data)

# Profils lignes
Lin = prop.table(data, 1)
Lin

# Profil moyen
LinMoy = colSums(data)/sum(data)

A = rbind(Lin, LinMoy)
mosaicplot(A, main = "Dépression selon le semestre")

# Test du Khi-deux
res = chisq.test(data)

res$statistic
res$parameter
res$expected

