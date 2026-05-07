#Legislation

#Ce programme construit les tables avec les différents abattements et barèmes à partir du XML qui contient toute la législation au format xml

library(XML)
library( ggplot2)
#setwd("D:/Fipu3/Cellule_menages/2025/10 - Chiffrages amendements")

#loi<-xmlParse("param_succession_24.xml",encoding = "UTF8")
#loi<-xmlParse("param_succession_24_abat200.xml",encoding = "UTF8")
#loi<-xmlParse("param_succession_24_av_t45.xml",encoding = "latin1")
loi<-xmlParse("param_succession_24.xml",encoding = "UTF8")


loi<-xmlToList(loi)

#Abattements successions/donations en ligne direct
abat_ld<-unlist(loi[[3]][[1]])
abat_ld<-abat_ld[!grepl(".attrs",names(abat_ld))]
abat_ld<-data.frame(cbind(abat_ld[grepl("deb",names(abat_ld))],abat_ld[grepl("fin",names(abat_ld))],abat_ld[grepl("valeur",names(abat_ld))]))
colnames(abat_ld)<-c("deb","fin","valeur")
abat_ld$deb<-as.Date(abat_ld$deb)
abat_ld$fin<-as.Date(abat_ld$fin)
abat_ld$valeur<-as.numeric(as.character(abat_ld$valeur))

#Abattements successions pour frere et soeur
abat_fs<-unlist(loi[[8]][[1]])
abat_fs<-abat_fs[!grepl(".attrs",names(abat_fs))]
abat_fs<-data.frame(cbind(abat_fs[grepl("deb",names(abat_fs))],abat_fs[grepl("fin",names(abat_fs))],abat_fs[grepl("valeur",names(abat_fs))]))
colnames(abat_fs)<-c("deb","fin","valeur")
abat_fs$deb<-as.Date(abat_fs$deb)
abat_fs$fin<-as.Date(abat_fs$fin)
abat_fs$valeur<-as.numeric(as.character(abat_fs$valeur))

#Abattements neveu niece
abat_neveu<-unlist(loi[[9]][[1]])
abat_neveu<-abat_neveu[!grepl(".attrs",names(abat_neveu))]
abat_neveu<-data.frame(cbind(abat_neveu[grepl("deb",names(abat_neveu))],abat_neveu[grepl("fin",names(abat_neveu))],abat_neveu[grepl("valeur",names(abat_neveu))]))
colnames(abat_neveu)<-c("deb","fin","valeur")
abat_neveu$deb<-as.Date(abat_neveu$deb)
abat_neveu$fin<-as.Date(abat_neveu$fin)
abat_neveu$valeur<-as.numeric(as.character(abat_neveu$valeur))

#Abattements non parent
abat_autre<-unlist(loi[[11]][[1]])
abat_autre<-abat_autre[!grepl(".attrs",names(abat_autre))]
abat_autre<-data.frame(cbind(abat_autre[grepl("deb",names(abat_autre))],abat_autre[grepl("fin",names(abat_autre))],abat_autre[grepl("valeur",names(abat_autre))]))
colnames(abat_autre)<-c("deb","fin","valeur")
abat_autre$deb<-as.Date(abat_autre$deb)
abat_autre$fin<-as.Date(abat_autre$fin)
abat_autre$valeur<-as.numeric(as.character(abat_autre$valeur))

#Abattements successions petits-enfants
abat_succ_pe<-unlist(loi[[4]])
abat_succ_pe<-abat_succ_pe[!grepl(".attrs",names(abat_succ_pe))]
abat_succ_pe<-data.frame(cbind(abat_succ_pe[grepl("deb",names(abat_succ_pe))],abat_succ_pe[grepl("fin",names(abat_succ_pe))],abat_succ_pe[grepl("valeur",names(abat_succ_pe))]))
colnames(abat_succ_pe)<-c("deb","fin","valeur")

#Abattements donations petits-enfants
abat_don_pe<-unlist(loi[[5]])
abat_don_pe<-abat_don_pe[!grepl(".attrs",names(abat_don_pe))]
abat_don_pe<-data.frame(cbind(abat_don_pe[grepl("deb",names(abat_don_pe))],abat_don_pe[grepl("fin",names(abat_don_pe))],abat_don_pe[grepl("valeur",names(abat_don_pe))]),stringsAsFactors = F)
colnames(abat_don_pe)<-c("deb","fin","valeur")
abat_don_pe$deb<-as.Date(abat_don_pe$deb)
abat_don_pe$fin<-as.Date(abat_don_pe$fin)
abat_don_pe$valeur<-as.numeric(abat_don_pe$valeur)

#Abattements pour personnes handicapés (cumulatifs)
abat_hand<-unlist(loi[[7]])
abat_hand<-abat_hand[!grepl(".attrs",names(abat_hand))]
abat_hand<-data.frame(cbind(abat_hand[grepl("deb",names(abat_hand))],abat_hand[grepl("fin",names(abat_hand))],abat_hand[grepl("valeur",names(abat_hand))]),stringsAsFactors = F)
colnames(abat_hand)<-c("deb","fin","valeur")
abat_hand$valeur<-as.numeric(abat_hand$valeur)


#Bareme général 
bareme_ld<-data.frame()

nb_tranche<-length(loi[[3]][[2]])-1
for(i in 1:nb_tranche){
  temp<-data.frame(t(as.data.frame(loi[[3]][[2]][[i]]$SEUIL)),stringsAsFactors = F)
  temp$tranche<-i
  bareme_ld<-rbind(bareme_ld,temp)
}
bareme_ld$valeur<-as.numeric(bareme_ld$valeur)
bareme_ld$taux<-as.numeric(bareme_ld$taux)

#Bareme frere et soeur
bareme_fs<-data.frame()

nb_tranche_fs<-length(loi[[10]])-1
for(i in 1:nb_tranche_fs){
  temp<-data.frame(t(as.data.frame(loi[[10]][[i]]$SEUIL)),stringsAsFactors = F)
  temp$tranche<-i
  bareme_fs<-rbind(bareme_fs,temp)
}
bareme_fs$valeur<-as.numeric(bareme_fs$valeur)
bareme_fs$taux<-as.numeric(bareme_fs$taux)

#Assurance vie

#Abattement
abat_av<-unlist(loi[[2]][[1]])
abat_av<-abat_av[!grepl(".attrs",names(abat_av))]
abat_av<-data.frame(cbind(abat_av[grepl("deb",names(abat_av))],abat_av[grepl("fin",names(abat_av))],abat_av[grepl("valeur",names(abat_av))]),stringsAsFactors = F)
colnames(abat_av)<-c("deb","fin","valeur")
abat_av$deb<-as.Date(abat_av$deb)
abat_av$fin<-as.Date(abat_av$fin)
abat_av$valeur<-as.numeric(abat_av$valeur)


#Bareme
bareme_av<-data.frame()
nb_tranche_av<-length(loi[[2]][[2]])-1
for(i in 1:nb_tranche_av){
  temp<-data.frame(t(as.data.frame(loi[[2]][[2]][[i]]$SEUIL)),stringsAsFactors = F)
  temp_bis<-data.frame(t(as.data.frame(loi[[2]][[2]][[i]]$TAUX)),stringsAsFactors = F)
  temp$taux<-temp_bis$valeur
  temp$tranche<-i
  bareme_av<-rbind(bareme_av,temp)
}

bareme_av$valeur<-as.numeric(bareme_av$valeur)
bareme_av$taux<-as.numeric(bareme_av$taux)




print("La législation est chargée")


#PLot bareme succession ligne directe
# bareme_plot<-data.frame()
# for(i in 2000:2019){
#   date<-paste0(i,'-01-02')
#   bareme<-bareme_ld[bareme_ld$deb<date&bareme_ld$fin>date,]
#   abat<-abat_ld[abat_ld$deb<date&abat_ld$fin>date,]
#   bareme$valeur<-bareme$valeur+abat$valeur
#   bareme$year<-i
#   bareme<-rbind(bareme,bareme[1,])
#   bareme[nrow(bareme),3:4]<-0
#   
#   temp<-bareme[order(bareme$valeur),]
# 
#   for(j in 2:nrow(temp)){
#     bareme<-rbind(bareme,temp[j,])
#     bareme$taux[nrow(bareme)]<-temp$taux[j-1]
#     bareme$valeur[nrow(bareme)]<-temp$valeur[j]-1
#   }
#   
#   bareme<-bareme[order(bareme$valeur),]
#   bareme<-rbind(bareme,bareme[nrow(bareme),])
#   bareme$valeur[nrow(bareme)]<-2100000
#   
#   bareme_plot<-rbind(bareme_plot,bareme)
# }
# 
# bareme_plot<-bareme_plot[order(bareme_plot$valeur),]
# bareme_plot$year<-as.character(bareme_plot$year)
# 
# p<-ggplot(data=bareme_plot[bareme_plot$year%in%c(2006,2008,2018),], aes(x=valeur, y=taux)) +
#   geom_line(aes(linetype = year,colour=year),size=1.5)+theme_bw()+ scale_y_continuous(labels = scales::percent)
# p


