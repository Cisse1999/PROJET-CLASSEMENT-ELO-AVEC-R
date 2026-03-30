
####################################################################
################# PROJET OUTILS NUMERIQUES #######################
################# CLASSEMENT ELO DES EQUIPES ###################
#######fait PAR CISSE KARIM     ###############################
###### RADJI DJIMAN             #############################
###### DIALLO CHEICK HAMED     ############################

#IMPORTATION DE LA BASE DE DONNEES
rm(list = ls())
library(readxl)
Copie_de_football_results_International2_2_ <- read_excel("~/AIMAF/outils numerique/import R/Copie de football_results_International2(2).xlsx")
View(Copie_de_football_results_International2_2_)
attach(Copie_de_football_results_International2_2_)
confontations<-Copie_de_football_results_International2_2_

#visionner la base des données, statistique descriptives des donnees

summary(confontations)
#install.packages("Hmisc") pour installer
library(Hmisc)
describe(confontations)
###CHOIX DES VARIABLES A UTILISER POUR LA PREDICTION


library(dplyr)
confontations %>%
  select(date, home_team, away_team, home_score, away_score) %>%
  mutate(total_buts = home_score + away_score) %>%
  arrange(-total_buts) %>%
  head(10)


##Préparation de nos données .Nos données historiques 
#sont stockées dans , mais nous devrons créer un autre data.frame 
# séparément, pour stocker le classement Elo de chaque équipe, 
#et Mettez-le à jour après chaque match
#soustrationn des repetition des equipes et les placées dans un vecteur equipes
###

#nous conservons que les variables home_team away_team
equipes <- data.frame(equipe = unique(c(confontations$home_team, confontations$away_team)))
data.frame(equipes)
summary(equipes)

equipes <- equipes %>%
mutate(elo_score = 1500)


confontations <- confontations %>%
  mutate(resultat = if_else(home_score > away_score, 1,
                          if_else(home_score == away_score, 0.5, 0)))
#1 pour la victoire de l'equipe a domicile, 0 pour l'equipe en deplacement, 0.5
#pour un match nul entre les deux equipes 

#se débarrasser  des
#variables dont nous n’aurons pas besoin, et s'assurer que 
#nous conservons que les variables home_team, away_team, resultat, date et aussi
#que nos données historiques sont classées par date.


confontations <- confontations %>%
  select(date, home_team, away_team, resultat) %>%
  arrange(date)

#nous visionnons nos données a present
head(confontations)
print.data.frame(confontations)
head(confontations)

#utilisation du package elo pour le calcul des scores elo 
#nous presentons d'abord le processus de calcul utilisé dans cette librairie

#description du package elo


# Fonction pour calculer les nouveaux scores Elo en fonction du résultat du match
calculate_new_elo <- function(elo_a, elo_b, result, k,DifferenceDeButs) {
  # Calcul des probabilités de victoire pour chaque équipe
  prob_a <- 1 / (1 + 10 ^ (-(elo_b - elo_a) / 400))
  prob_b <- 1 - prob_a
  k_factor = k + 1/3 + (DifferenceDeButs-3)/8
  # Mise à jour des scores Elo en fonction du résultat du match
  new_elo_a <- elo_a + k_factor * (result - prob_a)
  new_elo_b <- elo_b + k_factor * ((1 - result) - prob_b)
  
  return(list(new_elo_a, new_elo_b))
}
# Exemple d'utilisation de la fonction avec des scores Elo initiaux
elo_team_a <- 1500
elo_team_b <- 1600
result <- 1  # 1 pour la victoire de l'équipe A, 0.5 pour un match nul, 0 pour la victoire de l'équipe B
k <- 32  # K, qui détermine la sensibilité de la mise à jour du score Elo
differenceBUTS<-4 #la difference de but du match
new_elos <- calculate_new_elo(elo_team_a, elo_team_b, result, k,differenceBUTS)
cat("Nouveaux scores Elo pour l'équipe A:", new_elos[[1]], "\n")
cat("Nouveaux scores Elo pour l'équipe B:", new_elos[[2]], "\n")

###pour une base de données ,il existe deja un package pour le classement ELo
#que nous allons nous en servir pour effectuer ce classement demandé.
## importation de la bibliotheque deja installé
#
#pour l'instalation
#install.packages("elo")
require(elo)

#####
 for (i in seq_len(nrow(confontations))) {
  match <- confontations[i, ]
  
  # score elo avant le match
  equipeA_elo <- subset(equipes, equipe == match$home_team)$elo_score
  equipeB_elo <- subset(equipes, equipe == match$away_team)$elo_score
  
  # mise a jour des score par equipe
  nouveau_elo <- elo.calc(wins.A = match$resultat,
                      elo.A = equipeA_elo,
                      elo.B = equipeB_elo,
                      k = 50)
  
  
  # Les résultats reviennent sous la forme d’un data.frame
  # avec la nouvelle cote de l’équipe A dans la ligne 1  colonne 1
  # et la nouvelle cote de l’équipe B en ligne 1 colonne 2
  equipeA_nouveau_elo <- nouveau_elo[1, 1]
  equipeB_nouveau_elo <- nouveau_elo[1, 2]
  
  # Nous mettons ensuite à jour les SCORES des équipes A et B
  # et laisser LES SCORES DES autres équipes telles qu’ILS étaient
  equipes <- equipes %>%
    mutate(elo_score = if_else(equipe == match$home_team, equipeA_nouveau_elo,
                         if_else(equipe == match$away_team, equipeB_nouveau_elo, elo_score)))
 }

#NOUS POUVONS VOIR LES SCORES
equipes %>%
  arrange(-elo_score) %>%
  head


#facteur K (qui détermine la sensibilité de la mise à jour du score Elo). La fonction
#retourne les nouveaux scores Elo pour les deux équipes.

###############


#classement des equipes de la coupe du monde 2022
#groupe A
Groupe_A=c("Équateur","Netherlands","Qatar","Senegal")
#Groupe B
Groupe_B=c("England","Iran","United States","Wales")
#Groupe C
Groupe_C=c("Argentina","Mexico","Poland","Saudi Arabia")
#Groupe D
Groupe_D=c("Australia","Denmark","France","Tunisia")
#Groupe E
Groupe_E=c("Costa Rica","Germany","Japan","Spain")
#GroupeF
Groupe_F=c("Belgium","Canada","Croatia","Morocco")
#Groupe G
Groupe_G=c("Brazil","Cameroon","Serbia","Switzerland")
#Groupe H
Groupe_H=c( "Ghana", "Portugal", "South", "Korea", "Uruguay")

equipes_coupe_monde2022=c(Groupe_H,Groupe_G,Groupe_F,Groupe_E,Groupe_D,Groupe_C,Groupe_B,Groupe_A)


classement<-equipes %>%
  filter(equipe %in% equipes_coupe_monde2022   ) %>%
  arrange(-elo_score)
##affichage du classement des equipes de la coupe du monde 2022 avant la competition
print.data.frame(classement)
###########################

#autre procedure
classement_equipeMonde2022<-equipes %>%
  filter(equipe %in% c( "Ghana", "Portugal", "South", "Korea", "Uruguay","Brazil","Cameroon","Serbia","Switzerland",
                         
                         "Belgium","Canada","Croatia","Morocco","Costa Rica","Germany","Japan","Spain",
                         "Australia","Denmark","France","Tunisia","Argentina","Mexico","Poland","Saudi Arabia",
                         "England","Iran","United States","Wales","Équateur","Netherlands","Qatar","Senegal"
    )) %>%
  arrange(-elo_score)

print.data.frame(classement_equipeMonde2022)



  describe(equipes)
summary(equipes)  

  library(graphics)
par(mfrow=c(1,2))
hist(equipes)


#etude de la normalite
#test de normalité de shapiro 
shapiro.test(equipes$elo_score)


# transformation de nos données en serie temporelle
temp<-ts(equipes$elo_score,start = c(1960, 1),end=c(2022,12), frequency = 12)
plot(temp,col = "blue",main = "Evolution du score elo ")
