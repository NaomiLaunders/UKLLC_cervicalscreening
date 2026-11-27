########################################################################################
# Title: Sort final variables
# 
# 
# Date: # Fri Aug  8 09:31:30 2025 ------------------------------
#######################################################################################
source("../syntax/R/1a_SetUp.R")

#load consorts and combine####

load("../data/RawCohorts/ConsortGDPPR.Rdata")
load("../data/RawCohorts/ConsortHES.Rdata")
load("../data/RawCohorts/ConsortMHSDS.Rdata")
load("../data/RawCohorts/Final_consort.Rdata")
load("../data/RawCohorts/Cerv_consort.Rdata")

load("../data/RawCohorts/CervExp.Rdata")

#Create consort
Consort<-rbind(ConsortGDPPR, ConsortHES, ConsortMHSDS, Consort, CervConsort)

write.csv(Consort, "../outputs/FinalConsortcervical.csv")

#sort out missing cohorts and rename
table(Cerv$cohort, Cerv$Cohort)

Cerv$Wave<-case_when(is.na(Cerv$Cohort) ~ 0,
                     TRUE ~ 1)

Cerv$Cohort<-case_when(Cerv$Cohort=="AM0" ~ "ALSPAC_M",
                       Cerv$Cohort=="AY0" ~ "ALSPAC_Y",
                       is.na(Cerv$Cohort) & Cerv$cohort=="ALSPAC"~ "ALSPAC_Y",
                       TRUE ~ Cerv$cohort)


Cerv<-select(Cerv, -cohort)

# Table 1

#### Main exposure variables before imputation#####

#Complete
Cerv$CompSupportedPreImp<-case_when(Cerv$living=="not alone" & Cerv$partner=="relationship" ~ "Supported",
                                Cerv$living=="alone" & Cerv$partner == "none" ~ "Unsupported",
                                Cerv$living=="alone" & Cerv$partner == "relationship" ~ "Unsupported",
                                Cerv$living=="not alone" & Cerv$partner == "none" ~ "Unsupported",
                                Cerv$living=="Not a question" |Cerv$partner=="Not a question" ~ "Not a question",
                                TRUE ~ NA)
Cerv$CompSupportedPreImp<-factor(Cerv$CompSupportedPreImp, levels = c("Supported", "Unsupported", "Not a question"))


#Any
Cerv$AnyhardshipPreImp <- case_when(Cerv$work=="sick" | Cerv$work=="unemployed" | Cerv$hardship=="hardship" | Cerv$benefits=="yes"~ "Hardship",
                                     Cerv$work=="Not a question" & Cerv$hardship=="Not a question" & Cerv$benefits=="Not a question" ~ "Not a question", 
                                    (!is.na(Cerv$work) &  Cerv$work!="Not a question") | (!is.na(Cerv$hardship) & Cerv$hardship!="Not a question") | (!is.na(Cerv$benefits) & Cerv$benefits!="Not a question") ~ "None",
                                     TRUE ~ NA)

Cerv$AnyhardshipPreImp<-factor(Cerv$AnyhardshipPreImp, levels = c("None", "Hardship", "Not a question"))

#### Formatting ######
Cerv$benefits[Cerv$benefits=="yes"]<-"Yes"
Cerv$benefits[Cerv$benefits=="no"]<-"No"

Cerv$AnyBP[Cerv$AnyBP=="yes"]<-"Yes"
Cerv$AnyBP[Cerv$AnyBP=="no"]<-"No"
Cerv$AnyBP<-factor(Cerv$AnyBP, levels = c("Yes", "No"))

Cerv$CovidVacc[Cerv$CovidVacc=="yes"]<-"Yes"
Cerv$CovidVacc[Cerv$CovidVacc=="no"]<-"No"
Cerv$CovidVacc<-factor(Cerv$CovidVacc, levels = c("Yes", "No"))

Cerv$FinalDiag<-factor(Cerv$FinalDiag, levels = c("Schizophrenia", "Bipolar", "Psychosis", "Complex depression", "Other", "Antipsychotics", "MHSDS"))

Cerv$EthnGroup[Cerv$EthnGroup=="Other/Mixed/non-white"]<-"Other/Mixed"

Cerv$hardship[Cerv$hardship=="hardship"]<-"Yes"
Cerv$hardship[Cerv$hardship=="no hardship"]<-"No"

Cerv$living[Cerv$living=="alone"]<-"Alone"
Cerv$living[Cerv$living=="not alone"]<-"Not alone"

Cerv$partner[Cerv$partner=="relationship"]<-"Yes"
Cerv$partner[Cerv$partner=="none"]<-"No"

Cerv$finaledu[Cerv$finaledu=="higher"]<-"Higher"
Cerv$finaledu[Cerv$finaledu=="school"]<-"School"
Cerv$finaledu[Cerv$finaledu=="other"]<-"Other"
Cerv$finaledu[Cerv$finaledu=="none"]<-"None"

Cerv$work2[Cerv$work2=="at home/retired"]<-"At home/retired"
Cerv$work2[Cerv$work2=="in work"]<-"In work"
Cerv$work2[Cerv$work2=="student"]<-"Student"
Cerv$work2[Cerv$work2=="sick"]<-"Sick"
Cerv$work2[Cerv$work2=="unemployed"]<-"Unemployed"
Cerv$work2[Cerv$work2=="other"]<-"Other"

Cerv$IMD<-as.factor(Cerv$IMD)
#Clean up exposures
table(Cerv$work)
table(Cerv$work2)

save(Cerv, file = "../data/RawCohorts/CervAnalysis.Rdata")
       
table(Cerv$Cohort)
