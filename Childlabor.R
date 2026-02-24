# Charger le fichier "Childlabor.xlsx"
library(readxl)
Childlabor <- read_excel("Childlabor.xlsx")

# (a) Le nombre d'observations dans la base de données
n_observations <- nrow(Childlabor)

# (b) Calculer la moyenne d'âge
mean_age <- mean(Childlabor$age)

# (c) Calculer l'écart-type du nombre total d'heures de loisirs
sd_leisure <- sd(Childlabor$leisure)
mean_leisure <- mean(Childlabor$leisure)

# (d) Détecter l'observation avec des valeurs manquantes 

summary(Childlabor)

valeurs_manquantes_par_colonne <- colSums(is.na(Childlabor))
colonnes_avec_valeurs_manquantes <- names(valeurs_manquantes_par_colonne[valeurs_manquantes_par_colonne > 0])

 which(is.na(Childlabor$tot_work))

#traitement : supression de l'observation 

which(is.na(Childlabor$tot_work))
Childlabor_wo_na <- Childlabor[-2585,] #Na dans caste pas pris en compte car peu d'importance 
summary(Childlabor_wo_na)

#deuxième façon
for(i in 0:25){
  print(which(is.na(Childlabor[i]) == TRUE)) 
}

Childlabor_1 = Childlabor[complete.cases(Childlabor),]

# (e) Vérifier la présence de valeurs extrêmes. Si vous en détectez, quelle est/sont la/les meilleure(s) solution(s) pour résoudre ce(s) problème(s)? Résolvez-l

summary(Childlabor_wo_na)

boxplot(Childlabor_wo_na$house_work)
which.max(Childlabor_wo_na$house_work)
Childlabor_1 <- Childlabor_wo_na[-4108,]

boxplot(Childlabor_1$nadult)
which.max(Childlabor_1$nadult)
Childlabor_1 <- Childlabor_1[-345,]

summary(Childlabor_1)

##(f) Construire une nouvelle variable nmenage 

Childlabor_1$nmenage <- Childlabor_1$nkids + Childlabor_1$nadult
median_nmenage <- median(Childlabor_1$nmenage)
mean_nmenage <- mean(Childlabor_1$nmenage)


library(ggplot2)
ggplot(Childlabor_1, aes(x = nmenage)) +
  geom_histogram(binwidth = 1, fill = "lightblue", color = "black") +
  geom_vline(aes(xintercept = median(nmenage), color = "Médiane"), linetype = "dashed", size = 1) +
  geom_vline(aes(xintercept = mean(nmenage), color = "Moyenne"), linetype = "dashed", size = 1) +
  labs(x = "Taille des ménages", y = "Fréquence") +
  scale_color_manual(values = c("Médiane" = "red", "Moyenne" = "blue")) +
  theme_minimal()

##(g)
max_work <- max(Childlabor_1$tot_work)
n_max_work <- sum(Childlabor_1$tot_work == max_work)
(n_max_work)
##(h)
boys <- Childlabor_1[Childlabor_1$girl == 0,]
girls <- Childlabor_1[Childlabor_1$girl == 1,]

par(mfrow=c(1,2)) 
hist(boys$tot_work, main="Garçons", xlab="Heures travaillées")
hist(girls$tot_work, main="Filles", xlab="Heures travaillées")

par(mfrow=c(1,1)) 
hist(boys$tot_work, col = "blue", xlim = c(0, 16), ylim = c(0, 600), xlab = "Temps de travail quotidien total", ylab = "Fréquence", main = "Comparaison du temps de travail garçons/filles")
hist(girls$tot_work, col = "pink", add = TRUE)



#(i)
prop_work_more_school <- sum(Childlabor_1$tot_work > Childlabor_1$sch) / nrow(Childlabor_1)
(prop_work_more_school)



##2 


#(b)

plot(Childlabor_1$nkids, Childlabor_1$tot_work, xlab = "Nombre d'enfants dans le ménage", ylab = "Temps de travail des enfants")

#(c)
RLS <- lm(tot_work ~ nkids, data = Childlabor_1)
summary(RLS)

par(mfrow=c(1,1))
plot(Childlabor_1$nkids, Childlabor_1$tot_work, xlab = "Nombre d'enfants dans le ménage", ylab = "Heures de travail des enfants")
abline(RLS, col = "salmon")

#(d)

summary(RLS) 
r_squared_RLS <- summary(RLS)$r.squared
print(r_squared_RLS)

#(f)

Reg <- lm(tot_work ~ nkids + edu_head, data = Childlabor_1)
summary(Reg)


cor(Childlabor_1$edu_head, Childlabor_1$tot_work)
plot(x=Childlabor_1$edu_head, y=Childlabor_1$tot_work)

##3
#(a)
RLM <- lm(tot_work ~ girl + age + town + nkids + nadult + head_fem + land + edu_head, data = Childlabor_1)
summary(RLM)
## (b)


##(e) 
confint(RLM, "girl", level=0.9)



beta_1_test = 1-0.9

n <-  4226
p <- 9
df <-  n-p
t_crit = qt(1 -(beta_1_test)/2,df) 
(t_crit)

beta_girl = RLM$coefficients["girl"]
(beta_girl)
sig_girl = coefficients(summary(RLM))["girl","Std. Error"]
(sig_girl)

borne_basse <- beta_girl - t_crit * sig_girl
(borne_basse)
borne_haute <- beta_girl + t_crit * sig_girl

intervalle = data.frame(cbind(borne_basse,borne_haute))
colnames(intervalle) = c("borne basse","borne haute")
(intervalle)


##(f) 

library(car)
vif <- vif(RLM)
print(vif)


#4 

Childlabor_1$land_sq <- Childlabor_1$land^2
model <- lm(tot_work ~ girl + age + town + nkids + nadult + head_fem + land + land_sq + edu_head, data = Childlabor_1)
summary(model)

#5 
reg_5 <- lm(tot_work ~ girl * town, data=Childlabor_1)
summary(reg_5)

#6
which.min(Childlabor_1$tot_work)

print(Childlabor_1[14,"tot_work"])

min_work <- min(Childlabor_1$tot_work)
n_min_work <- sum(Childlabor_1$tot_work == min_work)
(n_min_work)

Childlabor_1$work <- ifelse(Childlabor_1$tot_work > 0,1,0)
Childlabor_work <- subset(Childlabor_1, work == 1)

reg_6 <- lm(tot_work ~ edu_head, data = Childlabor_work)
summary(reg_6)

#7 

which(is.na(Childlabor_1$caste))
Childlabor_caste <- Childlabor_1[-1042,]
Childlabor_caste <- Childlabor_caste[-1042,]
Childlabor_caste <- Childlabor_caste[-1042,]
which(is.na(Childlabor_caste$caste))

mean_work_caste <- aggregate(cbind(tot_work)~caste, Childlabor_caste, mean)
mean_work_caste <- mean_work_caste[order(mean_work_caste$tot_work),]

library(ggplot2)
avg_work_time_caste <- aggregate(tot_work ~ caste, data = Childlabor_caste, FUN = mean)
plot <- ggplot(data = avg_work_time_caste, aes(x = caste, y = tot_work)) +
  geom_bar(stat = "identity", fill = "salmon") +
  geom_text(aes(label = round(tot_work, 2)), vjust = -0.5) +
  xlab("Caste") +
  ylab("Moyenne du temps de travail") +
  ggtitle("Moyenne du temps de travail par caste") +
  theme_minimal()
print(plot)

#8

reg_8 <- glm(tot_work > 5 ~ nkids, data = Childlabor_1, family = binomial(link="logit"))
summary(reg_8)
  
