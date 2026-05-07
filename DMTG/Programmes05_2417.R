#Programmes

#Ce programme définit les principales fonctions et classes pour calculer des successions

#I) Définition de classes: on crée deux classes; individu avec toutes les caractéristiques d'un individu, et la classe succession/donation avec toutes
#les caractéristiques d'un succession
#II) Programmes: deux principaux programmes: dmtg_ld-> pour un type de relation, une date et un montant donné d'héritage, calcule les DMTG à payer.
# dmtg_suc: prend pour input un objet de classe succession et donne en output une table avec contenant sur chaque ligne un héritier avec le patrimoine recu, les dmtg, le lien de parenté




setwd("C:/Users/surien/Documents/Travail DMTG/DMTG")

source("Legislation_2417.R")


####I) Définition des différentes classes####

#a) La classe individu
# défini par un id, un role parmi parent, epoux,enfant et petit-enfant, l'actif propre, passif propre, et l'assurance vie de l'individu, et également si il est handicapé ou pas (handi)
Individu <-
  setClass(
    Class = "Individu",
    slots = c(
      id = "numeric",
      role = "character",
      actif_propre = "numeric",
      passif_propre = "numeric",
      assurance_vie = "numeric",
      patrimoine_pro = "numeric",
      patri_net_exo="numeric",
      handi = "logical"
    ),
    prototype = prototype(
      handi = F,
      actif_propre = 0,
      passif_propre = 0,
      assurance_vie = 0,
      patri_net_exo=0,
      patrimoine_pro = 0
    )
  )
#Test
#ind1<-new("Individu",id=12,role="parent",actif_propre=1000,passif_propre=100)

#b) La classe ménage (classe pas utilisé dans le code final)
#Un ménage est composé de deux individus et de leur patrimoine en commun. On défini également les variables actif et passif total comme la somme des actifs du couple
Menage <-
  setClass(
    Class = "Menage",
    slots = c(
      idm = "numeric",
      Individu1 = "Individu",
      Individu2 = "Individu"
      ,
      actif_de_communaute = "numeric",
      passif_de_communaute = "numeric",
      assurance_vie = "numeric",
      actif_tot = "numeric",
      passif_tot = "numeric"
    )
  )


setMethod("initialize", "Menage",
          function(.Object, ...) {
            if (length(.Object@Individu2) == 0) {
              .Object@actif_tot <-
                .Object@actif_de_communaute + .Object@Individu1@actif_propre + .Object@Individu2@actif_propre +
                .Object@assurance_vie
              .Object@passif_tot <-
                .Object@passif_de_communaute + .Object@Individu1@passif_propre + .Object@Individu2@passif_propre
            } else{
              .Object@actif_tot <-
                .Object@Individu1@actif_propre + .Object@assurance_vie
              .Object@passif_tot <- .Object@Individu1@passif_propre
            }
            return(.Object)
          })

# Wrapper function SummaryData.
Menage <- function(...) {
  initialize(new("Menage"), ...)
}

#Test
# Menage1<-new("Menage",id=1, Individu1=ind1,Individu2=ind2,actif_de_communaute=50,passif_de_communaute=50, assurance_vie=50)

#c) Succession
#Une succession se définit par une personne décédée et sa date de décès, les enfants (max 7), ou l'enfant

Succession <-
  setClass(
    Class = "Succession",
    slots = c(
      idsuc = "numeric",
      date_deces = "Date",
      decede = "Individu",
      epoux = "numeric",
      nb_enf = "numeric",
      nb_fs = "numeric"
    )
  )

#d) Donation (classe pas utilisée dans le code finalement)
#Une donation se définit par un don entre d'un donateur à un donataire à une date donnée

Donation <-
  setClass(
    Class = "Donation",
    slots = c(
      idsuc = "numeric",
      date_donation = "Date",
      donateur = "Individu",
      donataire = "Individu",
      montant = "numeric"
    )
  )


####II) Définition des différentes fonctions####



#a) Calcul des DMTG sur succession/donation (excepté assurance vie)
#La fonction dmtg prend pour input un montant de don ou d'héritage reçu, une date qui permet de définir la loi au moment de la succession/décès,
#un role (différence d'abattement si enfant ou petit enfant) et si la personne est handicapée. Tous les paramètres légaux viennent de explore_legislation

#Création d'une fonction indicatrice pour le barème
ind <- function(x, A)
  ifelse(x >= A, 1, 0)


dmtg_ld <- function(succ_imp,
                    date,
                    role = "enfant",
                    handicap = F) {
  if (role == "enfant") {
    #On calcule l'abattement et le barème en fonction de la date
    abat <- abat_ld[abat_ld$deb < date & abat_ld$fin >= date,]
    bareme <-
      bareme_ld[bareme_ld$deb < date & bareme_ld$fin >= date,]
  }
  else if (role == "petit-enfant") {
    #On calcule l'abattement et le barème en fonction de la date
    abat <- abat_don_pe[abat_don_pe$deb < date &
                          abat_don_pe$fin >= date,]
    bareme <-
      bareme_ld[bareme_ld$deb < date & bareme_ld$fin >= date,]
  } else if (role == "fs") {
  #cas frere et soeur
    abat <- abat_fs[abat_fs$deb < date &
                      abat_fs$fin >= date,]
    bareme <-
      bareme_fs[bareme_fs$deb < date & bareme_fs$fin >= date,]
  } else if (role == "neveu") {
    #cas neveu
    #avec proba 0.5, les parents du neveu renoncent à la succession ou sont morts. L'abattement comme le bareme est alors celui des parents (qui sont frères et soeurs du défunt)
    p <- runif(1, 0, 1)
    if (p < 0.6) {
      abat <- abat_neveu[abat_neveu$deb < date &
                           abat_neveu$fin >= date,]
      if (succ_imp > abat$valeur) {
        assiette <- succ_imp - abat$valeur
        montant <- (assiette) * 0.55
        return(montant)
      } else{
        return(0)
      }
    }
    else{
      abat <- abat_fs[abat_fs$deb < date &
                        abat_fs$fin >= date,]
      bareme <-
        bareme_fs[bareme_fs$deb < date & bareme_fs$fin >= date,]
    }
    
  } else if (role == "autre") {
    abat <- abat_autre[abat_autre$deb < date &
                         abat_autre$fin >= date,]
    if (succ_imp > abat$valeur) {
      assiette <- succ_imp - abat$valeur
      montant <- (assiette) * 0.60
      return(montant)
    } else{
      return(0)
    }
  }
  else if (role == "autre_famille") {
    #Autre mais lien de parenté (inférieur au quatrième degré) avec la personne
    abat <- abat_autre[abat_autre$deb < date &
                         abat_autre$fin >= date,]
    if (succ_imp > abat$valeur) {
      assiette <- succ_imp - abat$valeur
      montant <- (assiette) * 0.55
      return(montant)
    } else{
      return(0)
    }
  }
  else{
    return('Role mal renseigné')
  }
  if (handicap) {
    hand <-
      abat_hand$valeur[abat_hand$deb < date & abat_hand$fin >= date]
  } else{
    hand <- 0
  }
  abat$valeur <- abat$valeur + hand
  
  #On calcule l'impôt de manière itérative
  if (succ_imp > abat$valeur) {
    assiette <- succ_imp - abat$valeur
    montant <- (assiette) * bareme$taux[1]
    for (i in 2:nrow(bareme)) {
      montant <-
        montant + ind(assiette, bareme$valeur[i]) * (assiette - bareme$valeur[i]) *
        (bareme$taux[i] - bareme$taux[i - 1])
    }
    return(montant)
  } else{
    return(0)
  }
  
}
#Test function dmtg_ld
dmtg_ld(10000000, role = "autre" , as.Date("2019-01-01"))
dmtg_ld(10000000, role = "neveu" , as.Date("2019-01-01"))


#a) Calcul des DMTG sur succession/donation (excepté assurance pour assurance vie)
#Pour assuranc vie, les DMTG ne dépende que du montant donné/transmis et de la date (législation)

dmtg_av <- function(av, date) {
  #On calcule l'abattement et le barème en fonction de la date
  abat <- abat_av[abat_av$deb < date & abat_av$fin >= date,]
  bareme <-
    bareme_av[bareme_av$deb < date & bareme_av$fin >= date,]
  
  #On calcule l'impôt de manière itérative
  if (av > abat$valeur) {
    assiette <- av - abat$valeur
    montant <- (assiette) * bareme$taux[1]
    for (i in 2:nrow(bareme)) {
      montant <-
        montant + ind(assiette, bareme$valeur[i]) * (assiette - bareme$valeur[i]) *
        (bareme$taux[i] - bareme$taux[i - 1])
    }
    return(montant)
  } else{
    return(0)
  }
  
}

#Test function dmtg_av
dmtg_av(200000, as.Date("2019-01-01"))



#c) dmtg_suc: calcul pour une succession les dmtg de chaque individu
#Prend pour input un objet de classe succession

dmtg_suc <- function(succ) {
  #Hyp général: si l'héritage est inférieur à 0 l'héritier renonce à l'héritage
  #On regarde si présence d'un epoux ou d'enfants
  
  if ((succ@nb_enf + succ@epoux) > 0) {
    #Tableau de sortie avec comme nb d'obs le nb d'enf et comme variable le montant transmis, les dmtg, et le montant net de dmtg
    id <- paste(succ@decede@id, 1:(succ@nb_enf + succ@epoux), sep = "_")
    dmtg <- data.frame(id)
    dmtg$dmtg <- 0
    dmtg$IDENTIND17 <- succ@decede@id
    dmtg$transmission <- 0
    dmtg$transmission_net <- 0
    dmtg$herit <- ""

  }
  

  if (succ@epoux == 1) {
    dmtg$herit[1] <- "conjoint"
    
    #Cas 1: un conjoint mais pas d'enfants: on lègue tout au conjoint
    if (succ@nb_enf == 0) {
      dmtg$transmission[1] <-
        succ@decede@actif_propre - succ@decede@passif_propre + succ@decede@assurance_vie +succ@decede@patri_net_exo+
        succ@decede@patrimoine_pro - 1500
      #si actif net négatif renonce à la succession
      if (dmtg$transmission[1] < 0) {
        dmtg$transmission[1] = 0
      }
      dmtg$transmission_net <- dmtg$transmission - dmtg$dmtg
      return(dmtg)
    }
    #Cas 2: un conjoint et des enfants: on lègue 40% au conjoint et 60% aux enfants
    else{
      dmtg$transmission[1] <-
        (
          succ@decede@actif_propre - succ@decede@passif_propre + succ@decede@assurance_vie +succ@decede@patri_net_exo+
            succ@decede@patrimoine_pro - 1500
        ) * 0.40
      #si actif net négatif renonce à la succession
      if (dmtg$transmission[1] < 0) {
        dmtg$transmission[1] = 0
      }
    }
    
  }
  
  if(succ@nb_enf>0){
    #On suppose que tous les enfants recoivent la même part
    #On suppsoe que les frais d'obseques sont de 1500 (montant déductible de l'actif net)
    if (succ@epoux == 1) {
      #Cas 2: un conjoint et des enfants: on lègue 1/4 au conjoint et 3/4 aux enfants
      m <- 2
    } else{
      #Cas 3: pas de conjoint mais des enfants: on lègue 1/4 au conjoint et 3/4 aux enfants
      m <- 1
    }
  
    dmtg$transmission[m:nrow(dmtg)] <-
      (succ@decede@patri_net_exo+succ@decede@actif_propre - succ@decede@passif_propre + succ@decede@assurance_vie -
          1500 + succ@decede@patrimoine_pro
      )*(1 - 0.40 * (m - 1)) / succ@nb_enf

    
    #Pour le calcul des droits, on applique le pacte Dutreil (abattement de 75% sur le patrimoine pro sauf si négatif)
    temp <-
      (
        succ@decede@actif_propre - succ@decede@passif_propre - 1500 + (1-0.75 *(succ@decede@patrimoine_pro>0))*succ@decede@patrimoine_pro
      )*(1 - 0.40 * (m - 1)) / succ@nb_enf
    if (temp < 0) {
      temp <- 0
    }
    dmtg$herit[m:nrow(dmtg)] <- "enfant"
    if (dmtg$transmission[m] < 0) {
      dmtg$transmission[m:nrow(dmtg)] <- 0
    } else{
      #on calcule les dmtg sur tous l'actif et sur l'assurance vie séparément
      dmtg$dmtg[m:nrow(dmtg)] <-
        dmtg_ld(temp, as.Date(succ@date_deces))+dmtg_av(
          succ@decede@assurance_vie * (1 - 0.40 * (m - 1)) / succ@nb_enf,
          as.Date(succ@date_deces))
      #dmtg$dmtg[hand_vec] <- dmtg_ld((succ@decede@actif_propre - succ@decede@passif_propre - 1500) / succ@nb_enf,as.Date(succ@date_deces),handicap = T)

    
    }
      dmtg$transmission_net <-dmtg$transmission - dmtg$dmtg
    return(dmtg)
  }
  else{
    #CAS 4: pas d'enfants ni de conjoint mais des frères et soeusrs
      if (succ@nb_fs != 0) {
        id <- paste(succ@decede@id, 1:succ@nb_fs, sep = "_")
        dmtg <- data.frame(id)
        dmtg$dmtg<-0
        dmtg$IDENTIND17 <- succ@decede@id
        dmtg$transmission <- 0
        dmtg$transmission_net <- 0
        dmtg$herit <- "fs"
        #Comme d'Herbecourt, avec proba 1/2 ce sont que des neveux qui héritent avec proba 1/2 que des freres et soeur
        dmtg$transmission <-
          (
            succ@decede@actif_propre - succ@decede@passif_propre + succ@decede@assurance_vie +succ@decede@patri_net_exo+
              succ@decede@patrimoine_pro - 1500
          ) / succ@nb_fs
        
        #Le pacte Dutreil s'applique également dans ce cas
        p<-runif(1, 0, 1)
        temp <-
          (
            succ@decede@actif_propre - succ@decede@passif_propre + (1-0.75 *(succ@decede@patrimoine_pro>0))*succ@decede@patrimoine_pro -
              1500
          ) / succ@nb_fs
        if (temp < 0) {
          temp <- 0
        }
        
        if (dmtg$transmission[1] < 0) {
          dmtg$transmission <- 0
          if(p<0.4){
            dmtg$herit <- "neveu"
          }
        } else{
          if (p< 0.4) {
            dmtg<-rbind(dmtg,dmtg)
            dmtg$id[(succ@nb_fs+1):nrow(dmtg)] <- paste(dmtg$id[(succ@nb_fs+1):nrow(dmtg)],"bis", sep = "_")
            dmtg$dmtg <-
              dmtg_ld(temp/2, role = "neveu" , as.Date(succ@date_deces)) + dmtg_av(succ@decede@assurance_vie /(succ@nb_fs*2),
                                                                                 as.Date(succ@date_deces))
            dmtg$transmission<-dmtg$transmission/2  
            dmtg$herit <- "neveu"
          } else{
            dmtg$dmtg <-
              dmtg_ld(temp, role = "fs" , as.Date(succ@date_deces))+dmtg_av(succ@decede@assurance_vie /
                                                                               succ@nb_fs,
                                                                             as.Date(succ@date_deces))
            dmtg$herit <- "fs"
          }
          
        }
        dmtg$transmission_net <- dmtg$transmission - dmtg$dmtg
        return(dmtg)
      } else{
        #CAS 5: Si pas de conjoint, pas de frere soeur et pas d'enfant. Avec proba 1/3 à un membre de la famille jusqu'au 4 eme degré, 1/3 un autre membre
        # Dans 1/3 des cas leg à une association d'utilité générale
        id <- paste(succ@decede@id, 1:3, sep = "_")
        dmtg <- data.frame(id)
        dmtg$dmtg<-0
        dmtg$IDENTIND17 <- succ@decede@id
        dmtg$transmission <- 0
        dmtg$transmission_net <- 0
        dmtg$herit <-c("autre","association","autre_famille")
        dmtg$transmission <-rep(0.333333*(succ@decede@actif_propre - succ@decede@passif_propre + succ@decede@assurance_vie +succ@decede@patri_net_exo+
              succ@decede@patrimoine_pro - 1500),3)
        
        
        temp <-
          (
            succ@decede@actif_propre - succ@decede@passif_propre + (1-0.75 *(succ@decede@patrimoine_pro>0))*succ@decede@patrimoine_pro -
              1500
          )
        if (temp < 0) {
          temp <- 0
        }
        if (dmtg$transmission[1] < 0) {
          dmtg$transmission<-0
        }else{
      
            dmtg$dmtg[1] <-
              dmtg_ld(temp*0.33333, role = "autre" , as.Date(succ@date_deces)) + dmtg_av(succ@decede@assurance_vie*0.3333,
                                                                                 as.Date(succ@date_deces))
     
            #Pour les associations d'utilité général, même fiscalité que pour les frères et soeurs
            dmtg$dmtg[2] <-dmtg_ld(temp*0.15, role = "fs" , as.Date(succ@date_deces)) + dmtg_av(succ@decede@assurance_vie*0.15,
                                                                                         as.Date(succ@date_deces))

            #Pour les associations d'utilité général avec exonération, exonération (on considère que 15% va vers asso avec dmtg
            #et 18.3% vers asso avec exo)

 
            dmtg$dmtg[3] <-
              dmtg_ld(temp*0.33333, role = "autre_famille" , as.Date(succ@date_deces)) + dmtg_av(succ@decede@assurance_vie*0.333333,
                                                                                         as.Date(succ@date_deces))
          
        }
        dmtg$transmission_net <- dmtg$transmission - dmtg$dmtg
        return(dmtg)
      }
    }
}

#Test de la fonction dmtg_suc
ind1 <-
  new(
    "Individu",
    id = 12,
    role = "parent",
    actif_propre = 350400,
    patrimoine_pro=-200000,
    assurance_vie=00000
  )

succ1 <-
  new(
    "Succession",
    idsuc = 1,
    date_deces = as.Date("2019-02-01"),
    decede = ind1,
    epoux=0,
    nb_enf = 1,
    nb_fs=0
  )
dmtg_suc(succ1)

print("Tous les programmes ont été chargés")


# d) dmtg_don (programme provisoire pour les donations)
#Creation d'une fonction dmtg_don qui calcule le montant de dmtg pour un objet don

# 
# 
# dmtg_don <- function(don) {
#   dmtg <- 0
#   don_net_dmtg <- 0
#   
#   dmtg <-
#     dmtg_ld(
#       succ_imp = don@montant,
#       date = don@date_donation,
#       role = don@donataire@role,
#       handicap = don@donataire@handi
#     )
#   don_net_dmtg <- don@montant - dmtg
#   return(list(dmtg = dmtg, don_net_dmtg = don_net_dmtg))
# }
# 
# #Test de la fonction dmtg_don
# Donation1 <-
#   new(
#     "Donation",
#     date_donation = as.Date("2019-02-01"),
#     idsuc = 1,
#     donateur = ind1,
#     donataire = ind2,
#     montant = 150000
#   )
# don <- Donation1
# dmtg_don(don)
