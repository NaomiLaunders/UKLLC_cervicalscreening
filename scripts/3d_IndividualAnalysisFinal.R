########################################################################################
# Title: Analysis 1: 
# 1. MI in each cohort separately
# 2. Loop with GLM for each exposure
# 3. Meta-analyse
#
#
# Date: #  ------------------------------
#
#######################################################################################


source("../syntax/R/1a_SetUp.R")

#load data who have GP records


library(mice)
library(miceadds)
library(broom)
library(meta)
#library(metafor)

load("../data/RawCohorts/CervAnalysis.Rdata")
Elig<-filter(Cerv, F_Elig3Mar2024==1)

Elig<-rename(Elig, Complete3Mar2024 = Complete3Mar2024_b)

table(Elig$Cohort)

#Also drop ELSA as low numbers means it won't converge
Elig<-filter(Elig, Cohort!="ELSA")

MyVars <-c("AgeAtFU", "AgeAtDiagnosis", "AgeGroup", "Sex", "Ethnicity", "EthnGroup", "Deceased", "region", "IMD", "FinalDiag", "Cohort", "AnyBP", "CovidVacc", "CompSupportedPreImp", "AnyhardshipPreImp","finaledu", "work", "benefits", "hardship", "living", "partner", "AnyCervElig3", "F_Elig3Mar2024")

Table1<-CreateTableOne(vars = MyVars, data = Elig, strata = "Cohort", includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_EligMar2024_byCohort.csv")

Table1<-CreateTableOne(vars = MyVars, data = Elig, includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_EligMar2024.csv")

#NSHD has dropped anyway as none eligible
#All others OK

Analysis<-select(Elig, llc_0037_stud_id, Cohort, EthnGroup, FinalDiag, IMD, region, AgeAtFU, CovidVacc, AnyBP, Complete3Mar2024, finaledu, work, benefits, partner, living, hardship)

#Need to code "not a question" for IMD and region
Analysis$IMD<-case_when(Analysis$Cohort == "MCS"|Analysis$Cohort == "NEXTSTEP"|Analysis$Cohort == "UKHLS" ~ "not a question",
                        TRUE ~ Analysis$IMD)
Analysis$region<-case_when(Analysis$Cohort == "MCS"|Analysis$Cohort == "NEXTSTEP"|Analysis$Cohort == "UKHLS" ~ "not a question",
                        TRUE ~ Analysis$region)

AnalysisList<-split(Analysis, Analysis$Cohort)

## MI function####

result<-lapply(names(AnalysisList), function(name){
  df<-AnalysisList[[name]]
  print(name)
  ToImpute<-select(df, llc_0037_stud_id, AgeAtFU, EthnGroup, FinalDiag, IMD, region, CovidVacc, AnyBP, Complete3Mar2024, work, benefits, finaledu, living, partner, hardship)
  ToImpute[,c(3:15)]<-lapply(ToImpute[,c(3:15)], as.factor)
  Basic<-mice(data=ToImpute, m=1, seed=500)
  pred<-Basic$predictorMatrix
  pred[,"llc_0037_stud_id"]<-0
  Impute<-mice(data=ToImpute, predictorMatrix = pred, m=60, maxit = 20, seed=500)
  assign(paste0(name, "_imp"), Impute, envir=.GlobalEnv)
})

## Combine some fields ####
Adatlist<-mids2datlist(ALSPAC_Y_imp)
Adatlist<-lapply(Adatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           region = case_when(region!="South West" ~ "Other",
                              TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           region = factor(region),
           EthnGroup = factor(EthnGroup))
})
ALSPAC_Y_imp<-datlist2mids(Adatlist)

BIBdatlist<-mids2datlist(BIB_imp)
BIBdatlist<-lapply(BIBdatlist, function(data) {
  data<-data%>%
    mutate(FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           region = case_when(region=="East Midlands" |region=="East of England" | region =="West Midlands" |region=="London" | region =="South West" | region =="South East"~ "Other",
                              region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region))%>%
  mutate(FinalDiag = factor(FinalDiag),
         region = factor(region))
})
BIB_imp<-datlist2mids(BIBdatlist)

MCSdatlist<-mids2datlist(MCS_imp)
MCSdatlist<-lapply(MCSdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed" ~ "Other/Mixed/Black", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz", 
                                 FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP", 
                                 TRUE ~ FinalDiag),
           work = case_when(work =="other"  | work =="student" ~ "other/student", TRUE ~ work))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           work = factor(work))
})
MCS_imp<-datlist2mids(MCSdatlist)

NSdatlist<-mids2datlist(NEXTSTEP_imp)
NSdatlist<-lapply(NSdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP", TRUE ~ FinalDiag),
           work = case_when(work =="other"  | work =="student" ~ "other/student", TRUE ~ work))%>%
             mutate(FinalDiag = factor(FinalDiag),
                    EthnGroup = factor(EthnGroup),
                    work = factor(work))
})
NEXTSTEP_imp<-datlist2mids(NSdatlist)

NIHRdatlist<-mids2datlist(NIHRBIO_COPING_imp)
NIHRdatlist<-lapply(NIHRdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP",
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag),
           region = case_when(region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                     TRUE ~ region))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           region = factor(region))
})

NIHRBIO_COPING_imp<-datlist2mids(NIHRdatlist)

TEDSdatlist<-mids2datlist(TEDS_imp)
TEDSdatlist<-lapply(TEDSdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics" | FinalDiag =="Other" ~ "Other/AP",
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag))%>%
    mutate(FinalDiag =factor(FinalDiag),
           EthnGroup = factor(EthnGroup))
})
TEDS_imp<-datlist2mids(TEDSdatlist)

TWINSdatlist<-mids2datlist(TWINSUK_imp)
TWINSdatlist<-lapply(TWINSdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other" ~ "Other/AP",
                                 FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis"  ~ "Psychosis/Schiz",
                                 TRUE ~ FinalDiag),
           region = case_when(region == "North East" |region == "North West" |region == "Yorkshire and The Humber" ~ "North",
                              TRUE ~ region),
           hardship = "excl")%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup),
           region = factor(region),
           hardship = factor(hardship))
})
TWINSUK_imp<-datlist2mids(TWINSdatlist)

UKdatlist<-mids2datlist(UKHLS_imp)
UKdatlist<-lapply(UKdatlist, function(data) {
  data<-data%>%
    mutate(EthnGroup = case_when(EthnGroup =="Black" | EthnGroup=="Other/Mixed"| EthnGroup=="Asian" ~ "Non White", TRUE ~ EthnGroup),
           FinalDiag = case_when(FinalDiag =="Antipsychotics"  | FinalDiag =="Other"|FinalDiag=="Schizophrenia" |FinalDiag=="Psychosis" ~ "Other/AP",
                                 TRUE ~ FinalDiag))%>%
    mutate(FinalDiag = factor(FinalDiag),
           EthnGroup = factor(EthnGroup))
})
UKHLS_imp<-datlist2mids(UKdatlist)

save(ALSPAC_Y_imp, BIB_imp, EXCEED_imp, GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp, file = "../data/RawCohorts/imputedData.Rdata")

## Look up of available fields ####
load("../data/RawCohorts/imputedData.Rdata")

Fields<-data.frame(Cohort = c("ALSPAC_Y", "BIB", "EXCEED", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS"))

Fields<-Fields%>%
  mutate(qual = case_when(Cohort != "ALSPAC_Y" & Cohort != "EXCEED" ~ "finaledu",
                          TRUE ~ NA),  
         living = case_when(Cohort !="GLAD" & Cohort!= "NIHRBIO_COPING" & Cohort!= "TWINSUK" ~ "living",
                          TRUE ~ NA),
         partner = case_when(Cohort !="ALSPAC_Y" & Cohort!="GLAD" & Cohort!="NIHRBIO_COPING" ~ "partner",
                          TRUE ~ NA),
         benefits = case_when(Cohort !="ALSPAC_Y" & Cohort!="BIB" & Cohort != "EXCEED" ~ "benefits",
                          TRUE ~ NA),
         work = case_when(Cohort !="" ~ "work",
                             TRUE ~ NA),
         hardship = case_when(Cohort!="GLAD" & Cohort!="NIHRBIO_COPING" & Cohort!="TWINSUK"~ "hardship",
                             TRUE ~ NA),
         IMD = case_when(Cohort!="MCS" & Cohort!="NEXTSTEP" & Cohort!="UKHLS"~ "IMD",
                              TRUE ~ NA),
         region = case_when(Cohort!="MCS" & Cohort!="NEXTSTEP" & Cohort!="UKHLS" ~ "region",
                              TRUE ~ NA))

## Qualifications ####

### Unadjusted ####
M0_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ finaledu,  family=binomial))
pooledM0<-pool(M0_imp)
M0<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
M0$data<-NULL
M0<-M0[NULL,]

#Remove ALSPAC - strange classification - and EXCEED as not reported.
QualList<-list(BIB_imp, GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
QualCohort<-list("BIB", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

unadj<-lapply(QualList, function(cohort){
  with(cohort, glm(Complete3Mar2024 ~ finaledu,  family=binomial))
})

for (i in seq_along(unadj)){
  M0_imp<-unadj[[i]]
  pooledM0<-pool(M0_imp)
  M0_new<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
  M0_new$data<-i
  M0<-rbind(M0, M0_new)
}

M0Result<-select(M0, data, term, estimate, conf.low, conf.high)
M0Result<-filter(M0Result, term!="(Intercept)")

Cohort<-data.frame(cohort = unlist(QualCohort),
                   data = c(1:8))

M0Result<-merge(x=M0Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M0Result, file = "../outputs/UnadjQual.csv")

### Adjusted ####
QualList<-list(BIB_imp, GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
QualCohort<-list("BIB", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(QualCohort),
                   data = c(1:8))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ finaledu+EthnGroup+FinalDiag+AgeAtFU+region,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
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
  pooledM1<-pool(M1_imp)
  M1_new<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/AdjQual.csv")

School<-filter(M1Result, term=="finaleduSchool")
MetaSchool<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=School)
forest(MetaSchool)

pdf("../outputs/HighervsSchool.pdf", width=8, height=10)
forest(MetaSchool)
dev.off()
forest(MetaSchool)

None<-filter(M1Result, term=="finaleduNone")
MetaNone<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=None)
or<-exp(MetaNone$TE)
or_lab<-if_else(or>100, ">100", sprintf('%.2f', or))

pdf("../outputs/HighervsNone.pdf", width=8, height=10)
forest(MetaNone)
dev.off()
forest(MetaNone)

## LIVING ######
#Remove GLAD, ALSPAC_Y and NIHR as not reported.
#Also remove TWINSUK as small numbers in exposure
#Drop exceed as doesn't converge

LivingList<-list(BIB_imp,  EXCEED_imp, MCS_imp, NEXTSTEP_imp, TEDS_imp,TWINSUK_imp, UKHLS_imp)
LivingCohort<-list("BIB", "EXCEED", "MCS", "NEXTSTEP", "TEDS", "TWINSUK", "UKHLS")

### Unadjusted ####
M0_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM0<-pool(M0_imp)
M0<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
M0$data<-NULL
M0<-M0[NULL,]

unadj<-lapply(LivingList, function(cohort){
  with(cohort, {glm(Complete3Mar2024 ~ factor(case_when(living=="Not alone" & partner=="Yes" ~
                                                          "supported",
                                                        living=="Alone" & partner=="Yes" ~
                                                          "unsupported",
                                                        living=="Not alone" & partner=="No" ~
                                                          "unsupported",
                                                        living=="Alone" & partner=="No" ~
                                                          "unsupported"), 
                                              levels = c("supported", "unsupported")),
                    family =binomial)})})

for (i in seq_along(unadj)){
  M0_imp<-unadj[[i]]
  pooledM0<-pool(M0_imp)
  M0_new<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
  M0_new$data<-i
  M0<-rbind(M0, M0_new)
}

M0Result<-select(M0, data, term, estimate, conf.low, conf.high)
M0Result<-filter(M0Result, term!="(Intercept)")

Cohort<-data.frame(cohort = unlist(LivingCohort),
                   data = c(1:7))

M0Result<-merge(x=M0Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M0Result, file = "../outputs/Unadjlivepartner.csv")

### Adjusted ####
#Remove EXCEED and TWINSUK as didn't converge
LivingList<-list(BIB_imp,   MCS_imp, NEXTSTEP_imp, TEDS_imp, UKHLS_imp)
LivingCohort<-list("BIB",  "MCS", "NEXTSTEP", "TEDS",  "UKHLS")

Cohort<-data.frame(cohort = unlist(LivingCohort),
                   data = c(1:5))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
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

frm<-lapply(frm, function(z) gsub("work", 'relevel(work, ref = "in work")', z))


adj<-lapply(seq_along(LivingList), function(i){
  cohort<-LivingList[[i]]
  frm<-frm[[i]]
  with(data = cohort, expr = glm(formula = as.formula(frm),  family=binomial))
})

for (i in seq_along(adj)){
  M1_imp<-adj[[i]]
  pooledM1<-pool(M1_imp)
  M1_new<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/Adjlivepartner.csv")

Unsupported<-filter(M1Result, startsWith(term, "factor"))
MetaUnsupported<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=Unsupported)

pdf("../outputs/Unsupported.pdf", width=8, height=10)
forest(x=MetaUnsupported)
dev.off()
forest(MetaUnsupported)

## FINANCE#####
#Any measure of hardship

FinanceList<-list(ALSPAC_Y_imp, BIB_imp, EXCEED_imp, GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
FinanceCohort<-list("ALSPAC_Y", "BIB", "EXCEED", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:10))

M0_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ hardship,  family=binomial))
pooledM0<-pool(M0_imp)
M0<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
M0$data<-NULL
M0<-M0[NULL,]

unadj<-lapply(FinanceList, function(cohort){
  with(cohort, {glm(Complete3Mar2024 ~ factor(case_when(work=="sick" | work=="unemployed" | hardship=="Yes" | benefits=="Yes"~
                                                          "hardship",
                                                        TRUE ~ "none"), 
                                              levels = c("none", "hardship")),
                    family =binomial)})})

for (i in seq_along(unadj)){
  M0_imp<-unadj[[i]]
  pooledM0<-pool(M0_imp)
  M0_new<-tidy(pooledM0, conf.int=TRUE, exponentiate=TRUE)
  M0_new$data<-i
  M0<-rbind(M0, M0_new)
}

M0Result<-select(M0, data, term, estimate, conf.low, conf.high)
M0Result<-filter(M0Result, term!="(Intercept)")

M0Result<-merge(x=M0Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M0Result, file = "../outputs/Unadjhardship.csv")

#Adjusted
#EXCEED doesn't converge

FinanceList<-list(ALSPAC_Y_imp, BIB_imp, GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
FinanceCohort<-list("ALSPAC_Y", "BIB", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:9))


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



M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ work,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

adj<-lapply(seq_along(FinanceList), function(i){
  cohort<-FinanceList[[i]]
  frm<-frm[[i]]
  with(data = cohort, expr = glm(formula = as.formula(frm),  family=binomial))
})

for (i in seq_along(adj)){
  M1_imp<-adj[[i]]
  pooledM1<-pool(M1_imp)
  M1_new<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/Adjhardship.csv")

hardship<-filter(M1Result, startsWith(term, "factor"))

Metahardship<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=hardship)

pdf("../outputs/AnyHardship.pdf", width=8, height=10)
forest(Metahardship)
dev.off()
forest(Metahardship)





