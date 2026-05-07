
#-------------------------------------------------- Simulation ------------------------------------------------------

# Ce fichier prend comme entrees :
## - la base individus 
## - la table de mortalite corrigee
## - la base final (qui contient pour chaque individu les heritiers et le patrimoine de l'individu)

# 1) Chargement des packages et de l'environnement de travail ####

library(XML)
library(haven)
library(dplyr)
library(DataCombine)
library(data.table)
library(ggplot2)
# library(plyr)

setwd("D:/Fipu3/Cellule_menages/2025/10 - Chiffrages amendements")
data_path="//casd/casdfs/Projets/POLSOC1/Data/Actifs Financiers - Patrimoine_EHVP_2017"

source("Programmes05_2417.R",encoding = "UTF8")


set.seed(1)


# 2) Chargement des tables ####

indiv <- read_sas(paste0(data_path,"/individu_casd.sas7bdat"))
indiv_modi <- indiv[,c('IDENT', 'IDENTIND17', 'AGE', 'SEXE','POND_TRANS','LIENPREF','DIPDET')]
rm(indiv)
# LIENPREF = lien avec la personne de reference
# DIPDET = diplome detaille le plus eleve

# Variable simplifie EDU:
# 00 Diplome non identifie
# 01 superieur au BAC
# 02 BAC
# 03 BEP/CAP
# 04 Brevet 
# 05 Inferieur au brevet

indiv_modi$EDU <- "00"
indiv_modi$EDU[indiv_modi$DIPDET%in%c("00","")] <- "00"
indiv_modi$EDU[as.numeric(as.character(indiv_modi$DIPDET)) < 42 & as.numeric(as.character(indiv_modi$DIPDET)) > 0]<-"01"
indiv_modi$EDU[as.numeric(as.character(indiv_modi$DIPDET)) < 45 & as.numeric(as.character(indiv_modi$DIPDET)) > 41]<-"02"
indiv_modi$EDU[as.numeric(as.character(indiv_modi$DIPDET)) < 60 & as.numeric(as.character(indiv_modi$DIPDET)) > 44]<-"03"
indiv_modi$EDU[as.numeric(as.character(indiv_modi$DIPDET)) < 71 & as.numeric(as.character(indiv_modi$DIPDET)) > 59]<-"04"
indiv_modi$EDU[as.numeric(as.character(indiv_modi$DIPDET))==71] <- "05"
table(indiv_modi$EDU)

# Creation d'une variable age (< a l'age)
age <- c(0,1,5,10,15,20,25,30,35,40,45,50,55,60,65,70,80,90,110)
indiv_modi$AGE5 <- 0
for(i in 1:(length(age) - 1)){
  indiv_modi$AGE5[indiv_modi$AGE >= age[i] & indiv_modi$AGE < age[i+1]] <- age[i+1]
}

# Table de mortalite par CSP pour des tranches d'age de 5 ans, 00 corresPOND_TRANS a la population dans son ensemble
tab_mort<-read.csv("D:/Fipu3/Cellule_menages/Microsimulations successions/Data/mortalite/mortalite_final_24.csv")
tab_mort$EDU<-paste0("0",tab_mort$EDU)
indiv_modi<-merge(indiv_modi,tab_mort,by=c("EDU","SEXE","AGE5"),all.x=T)
final<-read.csv("table_herit2417_v2.csv")
indiv_modi<-merge(indiv_modi,final,by=c("IDENTIND17","IDENT","SEXE","POND_TRANS","AGE"))

# Vieillissement des assiettes

macro <- read.csv("D:/Fipu3/Cellule_menages/Microsimulations successions/Data/vieillissement24.csv",sep=";",dec=",")
c_immo <- (1+macro$X2018[2])*(1+macro$X2019[2])*(1+macro$X2020[2])*(1+macro$X2021[2])*(1+macro$X2022[2])*(1+macro$X2023[2])*(1+macro$X2024[2])
c_fin <- (macro$X2018[4]+1)*(1+macro$X2019[4])*(1+macro$X2020[4])*(1+macro$X2021[4])*(1+macro$X2022[4])*(1+macro$X2023[4])*(1+macro$X2024[4])
c_av <- (macro$X2018[6]+1)*(1+macro$X2019[6])*(macro$X2020[6]+1)*(1+macro$X2021[6])*(macro$X2022[6]+1)*(macro$X2023[6]+1)*(macro$X2024[6]+1)
c_patri_pro <- (1+macro$X2018[8])*(1+macro$X2019[8])*(1+macro$X2020[8])*(1+macro$X2021[8])*(1+macro$X2022[8])*(1+macro$X2023[8])*(1+macro$X2024[8])
c_patri_pro_exo <- (1+macro$X2018[10])*(1+macro$X2019[10])*(1+macro$X2020[10])*(1+macro$X2021[10])*(1+macro$X2022[10])*(1+macro$X2023[10])*(1+macro$X2024[10])


indiv_modi$patri_au <- (indiv_modi$patri_au-indiv_modi$val_immo)*c_fin+(indiv_modi$val_immo)*c_immo
indiv_modi$patri_av <- indiv_modi$patri_av*c_av
indiv_modi$patri_net_pro <- indiv_modi$patri_net_pro*c_patri_pro
indiv_modi$patri_net_exo <- indiv_modi$patri_net_exo*c_patri_pro_exo

# Calage sur le patrimoine pro et sur la valeur du bien immo
# indiv_modi$patri_net_pro<-indiv_modi$patri_net_pro

indiv_modi$patri_au <- indiv_modi$patri_au-indiv_modi$val_immo*0

# Simulation avec av
# indiv_modi$patri_au<-indiv_modi$patri_au

# Calage sur les masses de l'échantillon 2014
# indiv_modi$patri_net_pro<-indiv_modi$patri_net_pro*(1+0.05)
# indiv_modi$val_immo<-indiv_modi$val_immo*(1-0.039)
# indiv_modi$patri_au<-indiv_modi$patri_au*(1-0.025)


# Calcul elasticite
elasticite_immo <- 0.0
indiv_modi$patri_au<-indiv_modi$patri_au+indiv_modi$val_immo*elasticite_immo
# indiv_modi$patri_net_pro<-indiv_modi$patri_net_pro

elasticite_fin<-0.0
indiv_modi$patri_au<-indiv_modi$patri_au+(indiv_modi$patri_au-indiv_modi$val_immo)*elasticite_fin

elasticite_av<-0.0
indiv_modi$patri_av<-indiv_modi$patri_av*(1+elasticite_av)

elasticite_pat_pro<-0.0
indiv_modi$patri_net_pro<-indiv_modi$patri_net_pro*(1+elasticite_pat_pro)

# Correction taux de mortalite
indiv_modi$taux_mort[indiv_modi$AGE<25]<-0

####### RECALAGE MASSE ASSURANCE-VIE --------------------------------------

sum(indiv_modi$POND_TRANS*indiv_modi$patri_av)/1e9

# Augmentation du patrimoine d'av de 100 % en raison de la sous-declaration
indiv_modi$patri_av<-(indiv_modi$patri_av*(1+1.0))*1.0
sum(indiv_modi$POND_TRANS*indiv_modi$patri_av)/1e9

# test <- indiv_modi %>%
#   mutate(patri_av2 = case_when(patri_av <= 15000 ~ patri_av*2.66,
#                                patri_av > 15000 & patri_av <= 50000 ~ patri_av*2.26,
#                                patri_av > 50000 & patri_av <= 100000 ~ patri_av*2.44,
#                                patri_av > 100000 & patri_av <= 150000 ~ patri_av*2.6,
#                                patri_av > 150000 & patri_av <= 500000 ~ patri_av*2.05,
#                                patri_av > 500000 ~ patri_av*1.54))
# sum(test$patri_av2*test$POND_TRANS)
# sum(test$patri_av*test$POND_TRANS)
# 
# test <- indiv_modi %>% mutate(patri_av2 = patri_av)
# intervals <- c(-Inf, 15000, 50000, 100000, 150000, 500000, Inf)
# test2 <- as.data.table(test)
# test2 <- test2[!is.na(patri_av2) & patri_av2 != 0]
# test2[, tranche_encours := cut(patri_av2,
#                                          breaks = intervals, 
#                                          labels = c("1. Moins de 15 000???",
#                                                     "2. De 15 000 ??? à moins de 50 000 ???",
#                                                     "3. De 50 000 ??? à 100 000 ???",
#                                                     "4. De 100 000 ??? à moins de 150 000 ???", 
#                                                     "5. De 150 000 ??? à moins de 500 000 ???", 
#                                                     "6. 500 000 ??? et plus"),
#                                          right = FALSE)]
# 
# part_tranche <- test2[, .(nombre_individus = sum(POND_TRANS)), by = tranche_encours]
# part_tranche[, part := nombre_individus / sum(test2$POND_TRANS)]
# 
# part_encours <- test2[, .(encours_total = sum(patri_av2*POND_TRANS)/1e9), by = tranche_encours]
# part_encours[, part := encours_total*1e9 / sum(test2$patri_av2*test2$POND_TRANS)]
# sum(part_encours$encours_total)
# ok check encours total = 531 Md???



# Reforme assurance vie
#indiv_modi$patri_av<-indiv_modi$patri_av-152500
#indiv_modi$patri_av[indiv_modi$patri_av<0]<-0
#indiv_modi$patri_au<-indiv_modi$patri_au+indiv_modi$patri_av
#indiv_modi$patri_av<-0



# 3) Calculs des successions pour tous les indvidus ####

# On cree une table qui contient tous les heritiers issus des simulations avec le montant recu et les DMTG payes
temp<-data.frame()

for(j in indiv_modi$IDENTIND17){
    
    # Pour chaque personne decedee on cree un individu de la classe individu et une succession
    cas1<-indiv_modi[indiv_modi$IDENTIND17==j,]
    ind1 <-
      new(
        "Individu",
        id = as.numeric(cas1$IDENTIND17),
        role = "parent",
        actif_propre = cas1$patri_au,
        patrimoine_pro=cas1$patri_net_pro,
        patri_net_exo=cas1$patri_net_exo,
        assurance_vie=cas1$patri_av
      )
    
    succ1 <-
      new(
        "Succession",
        idsuc = as.numeric(cas1$IDENTIND17),
        date_deces = as.Date("2024-02-01"),
        decede = ind1,
        epoux=as.numeric(cas1$conjoint),
        nb_enf = cas1$Nb_enfants_total,
        nb_fs=cas1$Nb_fs_total
      )

    
    # On ajoute l'output de la fonction succession
    temp<-rbind(temp,dmtg_suc(succ1))
    
}

temp$IDENTIND17<-as.character(temp$IDENTIND17)


#On ajoute les donnees de la base individus
final<-merge(temp,indiv_modi[,c(1:10,30:35)],by="IDENTIND17",all.x=T,all.y=F)
final$rate<-final$dmtg/final$transmission
colnames(final)[1:2]<-c("ID_deces","ID_heritier")


# 4) Resultats ######

## a. Recettes de DMTG successions ######
sum(final$dmtg*final$POND_TRANS*final$taux_mort/1000)

## b. Assiette totale du patrimoine transmis (avant abattements) #####
sum(final$transmission*final$POND_TRANS*final$taux_mort/1000)



final$dmtgpaye<-final$dmtg*final$POND_TRANS*final$taux_mort/1000

stat_byherit <- final %>%
  group_by(herit) %>%
  summarise(dmtg_tot = sum(dmtgpaye), 
            .groups = "drop"
  )

# check que la variable transmission somme bien avec les variables de patrimoine : ok 
final_unique <- final %>%
  group_by(ID_deces) %>%
  summarise(POND_TRANS = first(POND_TRANS),
            taux_mort = first(taux_mort),
            transmission_tot = sum(transmission), 
            patri_net_pro = first(patri_net_pro),
            patri_av = first(patri_av),
            patri_au = first(patri_au),
            .groups = "drop"
            ) %>%
  mutate(patrimoine_transmis = ifelse(patri_net_pro + patri_av + patri_au - 1500 > 0, patri_net_pro + patri_av + patri_au - 1500, 0),
         ecart = transmission_tot - patrimoine_transmis)

assiette_totale <- sum(final_unique$transmission_tot*final_unique$POND_TRANS*final_unique$taux_mort/1000)/1e9
assiette_totale

assurance_vie <- sum(final_unique$patri_av*final_unique$POND_TRANS*final_unique$taux_mort/1000)/1e9
assurance_vie

patrimoine_pro <- sum(final_unique$patri_net_pro*final_unique$POND_TRANS*final_unique$taux_mort/1000)/1e9
patrimoine_pro

patrimoine_immo_fin <- sum(final_unique$patri_au*final_unique$POND_TRANS*final_unique$taux_mort/1000)/1e9
patrimoine_immo_fin


## c. Masses d'assurance-vie par décile ######

table_heritier <- read.csv("D:/Fipu3/Cellule_menages/Microsimulations successions/Data/table_herit2417.csv")
sum(table_heritier$POND_TRANS*table_heritier$patri_av)/1e9

table_heritier2 <- table_heritier %>% select(POND_TRANS, patri_av)
table_heritier2 <- as.data.table(table_heritier2)
table_heritier2 <- table_heritier2[order(patri_av)]

table_heritier2[, poids_total := sum(POND_TRANS)]
table_heritier2[, poids_cum := cumsum(POND_TRANS)]
table_heritier2[, poids_cum_pct := poids_cum/poids_total]

table_heritier2[, decile_av := cut(poids_cum_pct,
                                   breaks = seq(0, 1, 0.1),
                                   include.lowest = TRUE,
                                   labels = 1:10)]

table_heritier2[, .(population = sum(POND_TRANS)), by = decile_av]
table_heritier2[, .(masse_av = sum(POND_TRANS*patri_av)), by = decile_av]
table_heritier2[patri_av != 0, sum(POND_TRANS)]

# avant recalage des masses d'AV
intervals <- c(-Inf, 15000, 50000, 100000, 150000, 500000, Inf)
table_heritier3 <- table_heritier2[!is.na(patri_av) & patri_av != 0]
table_heritier3[, tranche_encours := cut(patri_av,
                                         breaks = intervals, 
                                         labels = c("Moins de 15 000???",
                                                    "De 15 000 ??? à moins de 50 000 ???",
                                                    "De 50 000 ??? à 100 000 ???",
                                                    "De 100 000 ??? à moins de 150 000 ???", 
                                                    "De 150 000 ??? à moins de 500 000 ???", 
                                                    "500 000 ??? et plus"),
                                         right = FALSE)]

part_tranche <- table_heritier3[, .(nombre_individus = sum(POND_TRANS)), by = tranche_encours]
part_tranche[, part := nombre_individus / sum(table_heritier3$POND_TRANS)]

part_encours <- table_heritier3[, .(encours_total = sum(patri_av*POND_TRANS)/1e9), by = tranche_encours]
part_encours[, part := encours_total / sum(table_heritier3$patri_av*table_heritier3$POND_TRANS)]
sum(part_encours$encours_total)
# ok check encours total = 531 Md???

# après recalage des masses d'AV
final_unique2 <- final_unique %>% select(POND_TRANS, patri_av)
final_unique2 <- as.data.table(final_unique2)
final_unique3 <- final_unique2[!is.na(patri_av) & patri_av != 0]
final_unique3 <- final_unique3[order(patri_av)]

final_unique3[, tranche_encours := cut(patri_av,
                                         breaks = intervals, 
                                         labels = c("Moins de 15 000???",
                                                    "De 15 000 ??? à moins de 50 000 ???",
                                                    "De 50 000 ??? à 100 000 ???",
                                                    "De 100 000 ??? à moins de 150 000 ???", 
                                                    "De 150 000 ??? à moins de 500 000 ???", 
                                                    "500 000 ??? et plus"),
                                         right = FALSE)]

part_tranche2 <- final_unique3[, .(nombre_individus = sum(POND_TRANS)), by = tranche_encours]
part_tranche2[, part := nombre_individus / sum(final_unique3$POND_TRANS)]

install.packages("openxlsx")
library(openxlsx)
write.xlsx(part_tranche, "part_tranche.xlsx")
write.xlsx(part_tranche2, "part_tranche_ap_recalage.xlsx")

## d. AV supérieures à l'abattement --------

assurance_vie <- final %>%
  group_by(ID_deces) %>%
  mutate(assurance_vie_transmise = patri_av / n()) %>%
  filter(assurance_vie_transmise > 152500)
sum(assurance_vie$POND_TRANS*assurance_vie$taux_mort/1000)
# 42 283 individus recoivent une AV supérieure à l'abattement de 152 500 ???

## e. Montant total d'AV transmise par tranche ---------------

# montant total reçu par bénéficiaire pour les transmisssions inférieures à 152 k???
tranche0 <- final %>%
  group_by(ID_deces) %>%
  mutate(assurance_vie_transmise = patri_av / n()) %>%
  filter(assurance_vie_transmise <= 152500)
sum(tranche0$assurance_vie_transmise*tranche0$POND_TRANS*tranche0$taux_mort/1000)/1e9
# 12,9 Md??? (contre 21 Md??? dans CAE)

# montant total reçu par bénéficiaire pour les transmisssions entre 152 k??? et 852 k???
tranche1 <- final %>%
  group_by(ID_deces) %>%
  mutate(assurance_vie_transmise = patri_av / n()) %>%
  filter(assurance_vie_transmise > 152500 & assurance_vie_transmise <= 852500) 
sum(tranche1$assurance_vie_transmise*tranche1$POND_TRANS*tranche1$taux_mort/1000)/1e9
# 12,2 Md??? (contre 12 Md??? dans CAE)

# montant total reçu par bénéficiaire pour les transmisssions supérieures à 852 k???
tranche2 <- final %>%
  group_by(ID_deces) %>%
  mutate(assurance_vie_transmise = patri_av / n()) %>%
  filter(assurance_vie_transmise > 852500) 
sum(tranche2$assurance_vie_transmise*tranche2$POND_TRANS*tranche2$taux_mort/1000)/1e9
# 14,6 Md??? (contre 4 Md??? dans CAE)

total <- final %>%
  group_by(ID_deces) %>%
  mutate(assurance_vie_transmise = patri_av / n())
sum(total$assurance_vie_transmise*total$POND_TRANS*total$taux_mort/1000)/1e9
# 39,7 Md??? d'assurance-vie transmise au total 

sum(total$POND_TRANS*total$taux_mort/1000)/1e6
# 1,75 M de bénéficiaires au total 

nombre_contrats <- final_unique %>% filter(patri_av > 0)
sum(nombre_contrats$POND_TRANS)/1e6


## f. Stats desc assurance-vie -------------------------------------------

# calcul des deciles dans la table menages 

menage <- read_sas(paste0(data_path,"/menage_casd.sas7bdat"))

menage_dec<- menage %>%
  filter(!is.na(ZREVDEC))%>%
  mutate(decile_revenu = cut(ZREVDEC,
                             breaks=unique(wtd.quantile(ZREVDEC,weights=POND_TRANS,probs=seq(0,1,0.1), na.rm=TRUE)),
                             include.lowest = TRUE,
                             labels=FALSE,
                             right=TRUE), 
         decile_patrimoine = cut(PATRI_NET,
                                 breaks=unique(wtd.quantile(PATRI_NET,weights=POND_TRANS,probs=seq(0,1,0.1), na.rm=TRUE)),
                                 include.lowest = TRUE,
                                 labels=FALSE,
                                 right=TRUE)) %>%
  select(IDENT, ZREVDEC, decile_revenu, PATRI_NET, decile_patrimoine)

# faire tourner deux fois selon le scénario souhaité
final_post_reforme <- final
sum(final_post_reforme$dmtg*final_post_reforme$POND_TRANS*final_post_reforme$taux_mort/1000)/1e9

final_reference <- final 
sum(final_reference$dmtg*final_reference$POND_TRANS*final_reference$taux_mort/1000)/1e9

final_post_reforme2 <- final_post_reforme %>% 
  mutate(dmtg_post_reforme = dmtg) %>% 
  select(dmtg_post_reforme, ID_heritier, ID_deces, patri_av)

final_reference2 <- final_reference %>% 
  mutate(dmtg_reference = dmtg) %>%
  select(dmtg_reference, ID_heritier, IDENT, POND_TRANS, taux_mort, herit, transmission)

final_reference2 <- final_reference2 %>% left_join(menage_dec, by = "IDENT")

final_join <- final_reference2 %>% left_join(final_post_reforme2, by = "ID_heritier")

final_join2 <- final_join %>% 
  mutate(surplus_dmtg = dmtg_post_reforme - dmtg_reference) %>%
  filter(!is.na(surplus_dmtg) & surplus_dmtg > 0)

sum(final_join2$surplus_dmtg*final_join2$POND_TRANS*final_join2$taux_mort/1000)/1e9
# 4,99 Md euros : regime derogatoire de l'assurance vie
sum(final_join2$dmtg_post_reforme*final_join2$POND_TRANS*final_join2$taux_mort/1000)/1e9
sum(final_join2$dmtg_reference*final_join2$POND_TRANS*final_join2$taux_mort/1000)/1e9

sum(final_join2$POND_TRANS*final_join2$taux_mort/1000)
# 200 k de perdants
# scenario 2 : 3 490 perdants

sum(final_join2$surplus_dmtg*final_join2$POND_TRANS*final_join2$taux_mort/1000)/sum(final_join2$POND_TRANS*final_join2$taux_mort/1000)
# surplus moyen de DMTG a payer par heritier

# decile de revenu
decile_revenu <- final_join2 %>% 
  group_by(decile_revenu) %>%
  summarise(perdants = sum(POND_TRANS*taux_mort/1000),
            perte_moyenne = sum(surplus_dmtg*POND_TRANS*taux_mort/1000)/perdants)

# decile de patrimoine
decile_patrimoine <- final_join2 %>% 
  group_by(decile_patrimoine) %>%
  summarise(perdants = sum(POND_TRANS*taux_mort/1000),
            perte_moyenne = sum(surplus_dmtg*POND_TRANS*taux_mort/1000)/perdants)
#write.xlsx(decile_patrimoine, "decile_patrimoine.xlsx")

# type de lien de parente que ca impacte
type_heritiers2 <- final_join2 %>% 
  group_by(herit) %>%
  summarise(nombre = sum(POND_TRANS*taux_mort/1000)) %>%
  mutate(part = nombre/sum(nombre))
write.xlsx(type_heritiers2, "type_heritiers2.xlsx")

write.xlsx(list("decile_revenu" = decile_revenu, 
                "decile_patrimoine" = decile_patrimoine,
                "type_heritier" = type_heritiers2),
                 file = "scenario_2.xlsx")


check <- final_post_reforme %>% select(ID_heritier, patri_av)
check2 <- final_join2 %>% left_join(check, by = "ID_heritier")

check3 <- final_join2 %>%
  group_by(ID_deces) %>%
  summarise(POND_TRANS = first(POND_TRANS),
            taux_mort = first(taux_mort),
            PATRI_NET = first(PATRI_NET),
            patri_av = first(patri_av),
            surplus_dmtg = sum(surplus_dmtg),
            dmtg_post_reforme = sum(dmtg_post_reforme),
            dmtg_reference = sum(dmtg_reference),
            transmission = sum(transmission),
            .groups = "drop") %>%
  mutate(tmi_reference = dmtg_reference / transmission, 
         tmi_post_reforme  = dmtg_post_reforme / transmission)

patrimoine_moyen <- sum(check3$PATRI_NET*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)
surplus_dmtg_moyen_par_defunt <- sum(check3$surplus_dmtg*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)
assurance_vie_moyenne <- sum(check3$patri_av*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)

tmi_moyen_reference <- sum(check3$tmi_reference*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)
tmi_moyen_post_reforme <- sum(check3$tmi_post_reforme*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)

dmtg_moyen_reference<-sum(check3$dmtg_reference*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)
dmtg_moyen_post_reforme <- sum(check3$dmtg_post_reforme*check3$POND_TRANS*check3$taux_mort/1000, na.rm = TRUE)/sum(check3$POND_TRANS*check3$taux_mort/1000)

dmtg_moyen_reference_herit<-sum(final_join2$dmtg_reference*final_join2$POND_TRANS*final_join2$taux_mort/1000, na.rm = TRUE)/sum(final_join2$POND_TRANS*final_join2$taux_mort/1000)
dmtg_moyen_post_reforme_herit <- sum(final_join2$dmtg_post_reforme*final_join2$POND_TRANS*final_join2$taux_mort/1000, na.rm = TRUE)/sum(final_join2$POND_TRANS*final_join2$taux_mort/1000)

summary(check3$patri_av)

check4 <- final_join %>%
  group_by(ID_deces) %>%
  summarise(POND_TRANS = first(POND_TRANS),
            taux_mort = first(taux_mort),
            PATRI_NET = first(PATRI_NET),
            patri_av = first(patri_av),
            transmission = sum(transmission),
            .groups = "drop") 
sum(check4$transmission*check4$POND_TRANS*check4$taux_mort/1000, na.rm = TRUE)/sum(check4$POND_TRANS*check4$taux_mort/1000)


surplus_dmtg_moyen_par_defunt/assurance_vie_moyenne*100
sum(chck3)

sum(final_join$POND_TRANS*final_join$taux_mort/1000)

menage$PATIMM

demembrement <- menage %>%
  filter(!is.na(ZREVDEC))%>%
  mutate(decile_revenu = cut(ZREVDEC,
                             breaks=unique(wtd.quantile(ZREVDEC,weights=POND_TRANS,probs=seq(0,1,0.1), na.rm=TRUE)),
                             include.lowest = TRUE,
                             labels=FALSE,
                             right=TRUE), 
         decile_patrimoine_immo = cut(PATIMM,
                                 breaks=unique(wtd.quantile(PATIMM,weights=POND_TRANS,probs=seq(0,1,0.1), na.rm=TRUE)),
                                 include.lowest = TRUE,
                                 labels=FALSE,
                                 right=TRUE)) %>%
  select(IDENT, ZREVDEC, decile_revenu, PATIMM, decile_patrimoine_immo, STOC, STOCP, STOC_DECL, STOCP_DECL, POND_TRANS, R_RESPRIN, R_RESPRIN_HU)

proprio <- demembrement %>% filter(R_RESPRIN == "1")

proprio_hu <- demembrement %>% filter(R_RESPRIN_HU == "1")

sum(proprio$POND_TRANS) - sum(proprio_hu$POND_TRANS) 



propriete_partielle <- demembrement %>% filter(STOCP_DECL == "2")
  
propriete_partielle_usufruit <- propriete_partielle %>% filter(STOC == "3")
sum(propriete_partielle_usufruit$POND_TRANS)
# 247 354

install.packages("tidyr")
library(tidyr)

demembrement_long <- demembrement %>% 
  select(STOC, STOCP, STOC_DECL, STOCP_DECL, POND_TRANS) %>%
  pivot_longer(cols = c(STOC, STOCP, STOC_DECL, STOCP_DECL), 
               names_to = "Variable", values_to = "Réponse") %>%
  mutate(Réponse = ifelse(Réponse == "" | is.na(Réponse), "NA", Réponse)) 

demembrement_table <- demembrement_long %>%
  group_by(Variable, Réponse) %>%
  summarise(N_pondéré = sum(POND_TRANS, na.rm = TRUE), .groups = "drop") %>%
  group_by(Variable) %>%
  mutate(Pourcentage = round(100 * N_pondéré / sum(N_pondéré), 1)) %>%
  ungroup() 
write.xlsx(demembrement_table, "demembrement_table.xlsx")

usufruit <- demembrement %>% filter(STOC == "3")
usufruit4 <- usufruit %>% 
  group_by(decile_revenu) %>%
  summarise(effectif_pondéré = sum(POND_TRANS), 
            revenu_moyen_pondéré = sum(ZREVDEC * POND_TRANS, na.rm = TRUE) / sum(POND_TRANS, na.rm = TRUE)) %>%
  arrange(decile_revenu)
write.xlsx(usufruit4, "usufruit4.xlsx")
   

################################

final_filtered<-final%>%
  filter(transmission!=0, herit=="enfant")

ggplot(final_filtered, aes(x=transmission, weight=POND_TRANS))+
  geom_histogram(binwidth=3000,fill="skyblue",color="black")+
  labs(title="Distribution des masses transmises", x="Masse transmise", y="Fréquence")

final_filtered$class<-cut(final_filtered$transmission, breaks = c(0,8072,15932,31865,522324,902838,1805677,100000000000),right=FALSE, labels=c("Tranche 5%","Tranche 10%","Tranche 15%","Tranche 20%","Tranche 30 %","Tranche 40%","Tranche 45%"))

final_classes<-final_filtered%>%
  group_by(class)%>%
  summarise(freq=sum(POND_TRANS))%>%
  ungroup()


ggplot(final_classes, aes(x=class, y=freq))+
  geom_col(fill="skyblue", color="black")+
  labs(title="Distribution des masses transmises", x="Masse transmise", y="Fréquence")
