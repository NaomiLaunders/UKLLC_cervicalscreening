########################################################################################
# Title: Analysis 3: Sensitivity
# 1. Complete case analysis 
# 
# 
#
#
# Date: #  ------------------------------
#
#######################################################################################

source("../syntax/R/1a_SetUp.R")

#load data who have GP records

library(broom)
library(meta)
library(metafor)

load("../data/RawCohorts/CervAnalysis.Rdata")
Elig<-filter(Cerv, F_Elig3Mar2024==1)

Elig<-rename(Elig, Complete3Mar2024 = Complete3Mar2024_b)

table(Elig$Cohort)
#Also drop ELSA as low numbers
Elig<-filter(Elig, Cohort!="ELSA")

## Look up of available fields ####

Fields<-data.frame(Cohort = c("ALSPAC_Y", "BIB", "EXCEED", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS"))

Fields<-Fields%>%
  mutate(qual = case_when(Cohort != "EXCEED" &  Cohort !="ALSPAC_Y" ~ "finaledu",
                          TRUE ~ NA),  
         living = case_when(Cohort !="GLAD" & Cohort!= "NIHRBIO_COPING" & Cohort!= "TWINSUK" ~ "living",
                            TRUE ~ NA),
         partner = case_when(Cohort !="ALSPAC_Y" & Cohort!="GLAD" & Cohort!="NIHRBIO_COPING" ~ "partner",
                             TRUE ~ NA),
         benefits = case_when(Cohort !="ALSPAC_Y" & Cohort!="BIB" & Cohort!="EXCEED" ~ "benefits",
                              TRUE ~ NA),
         work = case_when(Cohort !="MCS" ~ "work",
                          TRUE ~ NA),
         hardship = case_when(Cohort!="GLAD" & Cohort!="NIHRBIO_COPING" & Cohort!="TWINSUK" ~ "hardship",
                              TRUE ~ NA),
         IMD = case_when(Cohort!="MCS" & Cohort!="NEXTSTEP" & Cohort!="UKHLS" & Cohort!="TEDS" ~ "IMD",
                         TRUE ~ NA),
         region = case_when(Cohort!="MCS" & Cohort!="NEXTSTEP" & Cohort!="UKHLS" & Cohort!="TEDS" ~ "region",
                            TRUE ~ NA))

## Descriptive tables ####

#Need to code "not a question" for IMD and region
Elig$IMD<-case_when(Elig$Cohort == "MCS"|Elig$Cohort == "NEXTSTEP"|Elig$Cohort == "UKHLS" ~ "Not a question",
                        TRUE ~ Elig$IMD)
Elig$region<-case_when(Elig$Cohort == "MCS"|Elig$Cohort == "NEXTSTEP"|Elig$Cohort == "UKHLS" ~ "Not a question",
                           TRUE ~ Elig$region)

EligC<-filter(Elig, !is.na(living) & !is.na(partner) & !is.na(finaledu) & !is.na(EthnGroup) & !is.na(region) & !is.na(IMD) & 
                (!is.na(work) & work!="Not a question"|!is.na(hardship) & hardship!="Not a question" | !is.na(benefits) & benefits!="Not a question"))

EligC$complete<-case_when(!is.na(EligC$work)&!is.na(EligC$hardship) & !is.na(EligC$benefits) ~ 1,
                          TRUE ~ 0)
EligC$complete<-factor(EligC$complete)

MyVars <-c("AgeAtFU", "AgeAtDiagnosis", "AgeGroup", "Sex", "Ethnicity", "EthnGroup", "Deceased", "region", "IMD", "FinalDiag", "Cohort", "AnyBP", "CovidVacc", "CompSupportedPreImp", "AnyhardshipPreImp","finaledu", "work", "benefits", "hardship", "living", "partner", "AnyCervElig3", "F_Elig3Mar2024", "complete")

Table1<-CreateTableOne(vars = MyVars, data = EligC, includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_EligMar2024_completecase.csv")

EligC<-select(EligC, llc_0037_stud_id, Cohort, EthnGroup, FinalDiag, IMD, region, AgeAtFU, CovidVacc, AnyBP, Complete3Mar2024, finaledu, work, benefits, partner, living, hardship)
#Split the three data sets for analysis

AnalysisList<-split(EligC, EligC$Cohort)

## Combine some fields ####
AnalysisList$ALSPAC_Y<-AnalysisList$ALSPAC_Y%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           region = case_when(region!="South West" ~ "Other",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           region = factor(region),
           EthnGroup = factor(EthnGroup))

AnalysisList$BIB<-AnalysisList$BIB%>%
    mutate(FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           region = case_when(region=="East Midlands" |region=="East of England" | region =="West Midlands" |region=="London" | region=="South East" | region =="South West"~ "Other",
                              region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           region = factor(region))

AnalysisList$MCS<-AnalysisList$MCS%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed" ~ "Other/Mixed/Black", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz", TRUE ~ FinalDiag),
           work = case_when(work =="other"  | work =="student" ~ "other/student", TRUE ~ work))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           work = factor(work))

AnalysisList$NEXTSTEP<-AnalysisList$NEXTSTEP%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           work = case_when(work =="other"  | work =="student" ~ "other/student", TRUE ~ work))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           work = factor(work))

AnalysisList$NIHRBIO_COPING<-AnalysisList$NIHRBIO_COPING%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP", 
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag),
           region = case_when(region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           region = factor(region))

AnalysisList$TEDS<-AnalysisList$TEDS%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP", 
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag))%>%
    mutate(FinalDiag =factor(FinalDiag),
           EthnGroup = factor(EthnGroup))

AnalysisList$TWINSUK<-AnalysisList$TWINSUK%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP", 
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag),
           region = case_when(region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           region = factor(region))

AnalysisList$UKHLS<-AnalysisList$UKHLS%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" |FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "other",
                                 TRUE ~ FinalDiag),
           region = case_when(region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           region = factor(region))

## Qualifications ####
#Remove ALSPAC - strange classification, and EXCEED - not reported. And TEDS for small numbers
QualList<-AnalysisList[!names(AnalysisList) %in% c("EXCEED", "ALSPAC_Y", "MCS", "TEDS", "TWINSUK")]
QualCohort<-list("BIB", "GLAD", "NEXTSTEP", "NIHRBIO_COPING", "UKHLS")

Cohort<-data.frame(cohort = unlist(QualCohort),
                   data = c(1:5))

### Adjusted ####

M1_imp<-with(AnalysisList$BIB, glm(Complete3Mar2024 ~ finaledu+EthnGroup+FinalDiag+AgeAtFU+region,  family=binomial))
M1<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

#Create the formula based on what is available
base<-c("finaledu", "EthnGroup", "FinalDiag", "AgeAtFU")

frm<- lapply(seq_along(QualCohort), function(i){
  cohort<-QualCohort[[i]]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  terms<-c(base, region)
  paste0("Complete3Mar2024 ~ ", paste(terms, collapse = "+"))}
)

adj<-lapply(seq_along(QualList), function(i){
  cohort<-QualList[[i]]
  frm<-frm[[i]]
  with(data = cohort, expr = glm(formula = as.formula(frm),  family=binomial))
})

for (i in seq_along(adj)){
  M1_imp<-adj[[i]]
  M1_new<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/AdjQual_completecase.csv")

School<-filter(M1Result, term=="finaleduSchool")

MetaSchool<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=School)

pdf("../outputs/HighervsSchool_completecase.pdf", width=8, height=10)
forest(MetaSchool)
dev.off()
forest(MetaSchool)

None<-filter(M1Result, term=="finaleduNone")
MetaNone<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=None)

pdf("../outputs/HighervsNone_completecase.pdf", width=8, height=10)
forest(MetaNone)
dev.off()
forest(MetaNone)

## Hardship ####
#Remove ALSPAC_Y, as doesn't converge
FinanceList<-AnalysisList[!names(AnalysisList) %in% c("ALSPAC_Y", "EXCEED" , "TEDS", "TWINSUK",  "MCS")]
FinanceCohort<-list("BIB",  "GLAD", "NEXTSTEP", "NIHRBIO_COPING",   "UKHLS")


Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:5))

### Adjusted ####

M1_imp<-with(AnalysisList$BIB, glm(Complete3Mar2024 ~ hardship,  family=binomial))
M1<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

#Create the formula based on what is available
base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
exposure<-'factor(case_when(work=="sick" | work=="unemployed" | hardship=="Yes" | benefits=="Yes"~
                                                          "hardship",
                                                        TRUE ~ "none"), 
                                              levels = c("none", "hardship"))'

frm<- lapply(seq_along(FinanceCohort), function(i){
  cohort<-FinanceCohort[[i]]
  qual<-Fields$qual[Fields$Cohort %in% cohort & !is.na(Fields$qual)]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  IMD<-Fields$IMD[Fields$Cohort %in% cohort & !is.na(Fields$IMD)]
  terms<-c(base, qual, region, IMD)
  frm<-paste0("Complete3Mar2024 ~ ", paste(exposure, collapse = "+"), "+", paste(terms, collapse = "+"))
}
)

adj<-lapply(seq_along(FinanceList), function(i){
  cohort<-FinanceList[[i]]
  frm<-frm[[i]]
  with(data = cohort, expr = glm(formula = as.formula(frm),  family=binomial))
})

for (i in seq_along(adj)){
  M1_imp<-adj[[i]]
  M1_new<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/Adjhardship_completecase.csv")

hardship<-filter(M1Result, startsWith(term, "factor"))

Metahardship<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=hardship)

pdf("../outputs/Hardship_completecase.pdf", width=8, height=10)
forest(Metahardship)
dev.off()
forest(Metahardship)

## Living ####
# remove MCS as only one answer

LivingList<-AnalysisList[!names(AnalysisList) %in% c("ALSPAC_Y",  "GLAD", "NIHRBIO_COPING", "TEDS", "TWINSUK", "BIB", "MCS", "EXCEED")]
#

LivingList$NEXTSTEP<-filter(LivingList$NEXTSTEP, !is.na(hardship) & !is.na(benefits) & !is.na(work))
LivingList$UKHLS<-filter(LivingList$UKHLS, !is.na(hardship) & !is.na(benefits) & !is.na(work))

LivingCohort<-list( "NEXTSTEP",  "UKHLS")

Cohort<-data.frame(cohort = unlist(LivingCohort),
                   data = c(1:2))

### Adjusted ####
M1_imp<-with(LivingList$NEXTSTEP, glm(Complete3Mar2024 ~ partner,  family=binomial))
M1<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]


#Create the formula based on what is available
base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
exposure<-'factor(case_when(living=="Not alone" & partner=="Yes" ~
                                 "supported",
                               living=="Alone" & partner=="Yes" ~
                                 "unsupported",
                               living=="Not alone" & partner=="No" ~
                                 "unsupported",
                               living=="Alone" & partner=="No" ~
                                 "unsupported"), 
                     levels = c("supported", "unsupported"))'

frm<- lapply(seq_along(LivingCohort), function(i){
  cohort<-LivingCohort[[i]]
  hardship<-Fields$hardship[Fields$Cohort %in% cohort & !is.na(Fields$hardship)]
  work<-Fields$work[Fields$Cohort %in% cohort & !is.na(Fields$work)]
  benefits<-Fields$benefits[Fields$Cohort %in% cohort & !is.na(Fields$benefits)]
  qual<-Fields$qual[Fields$Cohort %in% cohort & !is.na(Fields$qual)]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  IMD<-Fields$IMD[Fields$Cohort %in% cohort & !is.na(Fields$IMD)]
  terms<-c(base, hardship, work, benefits, qual, region, IMD)
  frm<-paste0("Complete3Mar2024 ~ ", paste(exposure, collapse = "+"), "+", paste(terms, collapse = "+"))
}
)

adj<-lapply(seq_along(LivingList), function(i){
  cohort<-LivingList[[i]]
  frm<-frm[[i]]
  with(data = cohort, expr = glm(formula = as.formula(frm),  family=binomial))
})

for (i in seq_along(adj)){
  M1_imp<-adj[[i]]
  M1_new<-tidy(M1_imp, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/Adjlivepartner_completecase.csv")

Unsupported<-filter(M1Result, startsWith(term, "factor"))
MetaUnsupported<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=Unsupported)

pdf("../outputs/Support_completecase.pdf", width=8, height=10)
forest(MetaUnsupported)
dev.off()
forest(MetaUnsupported)