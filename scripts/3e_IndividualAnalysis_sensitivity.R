########################################################################################
# Title: Analysis 2: Sensitivity
# 1. Complete hardship
# 2. Each of the six components individually
# 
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
library(metafor)

load("../data/RawCohorts/imputedData.Rdata")

## Look up of available fields ####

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

## Sensitivity 1: Including only those that have the component parts ####

### Hardship ####
#Remove ALSPAC_Y, BIB, GLAD, NIHR, EXCEED as not reported. 
FinanceList<-list(MCS_imp, NEXTSTEP_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
FinanceCohort<-list("MCS", "NEXTSTEP", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:5))

### Adjusted ####

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ hardship,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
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

pdf("../outputs/CompleteHardship.pdf", width=8, height=10)
forest(Metahardship)
dev.off()
forest(Metahardship)


##Sensitivity 2: Each component individually####

###LIVING####
#Remove GLAD and NIHR as don't ask it
#Remove TWINSUK - only one category
#Remove Exceed as small numbers
#Remove UKHLS, doesnt converge

LivingList<-list(ALSPAC_Y_imp, BIB_imp,  MCS_imp, NEXTSTEP_imp, TEDS_imp)
LivingCohort<-list("ALSPAC_Y", "BIB",  "MCS", "NEXTSTEP", "TEDS")

Cohort<-data.frame(cohort = unlist(LivingCohort),
                   data = c(1:5))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
exposure<-'relevel(living, ref = "Not alone")'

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
write.csv(M1Result, file = "../outputs/Adjlive_sens.csv")

live<-filter(M1Result, startsWith(term, "relevel(living"))

Metalive<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=live)

pdf("../outputs/Living.pdf", width=8, height=10)
forest(Metalive)
dev.off()
forest(Metalive)

####Partner####
#Exclude ALSPAC_Y, GLAD and NIHR as don't ask, Exceed and twins doesn't converge
#Need to relevel

PartnerList<-list(BIB_imp,   MCS_imp, NEXTSTEP_imp, TEDS_imp, UKHLS_imp)
PartnerCohort<-list("BIB", "MCS", "NEXTSTEP", "TEDS",  "UKHLS")

Cohort<-data.frame(cohort = unlist(PartnerCohort),
                   data = c(1:5))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

base<-c("EthnGroup", "FinalDiag", "AgeAtFU")

frm<- lapply(seq_along(PartnerCohort), function(i){
  cohort<-PartnerCohort[[i]]
  hardship<-Fields$hardship[Fields$Cohort %in% cohort & !is.na(Fields$hardship)]
  work<-Fields$work[Fields$Cohort %in% cohort & !is.na(Fields$work)]
  benefits<-Fields$benefits[Fields$Cohort %in% cohort & !is.na(Fields$benefits)]
  qual<-Fields$qual[Fields$Cohort %in% cohort & !is.na(Fields$qual)]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  IMD<-Fields$IMD[Fields$Cohort %in% cohort & !is.na(Fields$IMD)]
  terms<-c(base, hardship, work, benefits, qual, region, IMD)
  frm<-paste0("Complete3Mar2024 ~ partner +", paste(terms, collapse = "+"))
}
)

frm<-lapply(frm, function(z) gsub("work", 'relevel(work, ref = "in work")', z))
frm<-lapply(frm, function(z) gsub("partner", 'relevel(partner, ref = "Yes")', z))

adj<-lapply(seq_along(PartnerList), function(i){
  cohort<-PartnerList[[i]]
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
write.csv(M1Result, file = "../outputs/Adjpartner_sens.csv")

partner<-filter(M1Result, startsWith(term, "relevel(partner"))

Metapartner<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=partner)

pdf("../outputs/Partner.pdf", width=8, height=10)
forest(Metapartner)
dev.off()
forest(Metapartner)

####Work#####
#Remove EXCEED - didn't converge
workList<-list(ALSPAC_Y_imp, BIB_imp,  GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
WorkCohort<-list("ALSPAC_Y", "BIB", "GLAD", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(WorkCohort),
                   data = c(1:9))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
exposure<-'factor(case_when(work=="at home"  ~ "other",
                          work=="in work"  ~ "in work",  
                          work=="retired"  ~ "other",  
                          work=="other"  ~ "other",
                          work=="sick"  ~ "out of work",   
                          work=="student"  ~ "other",
                          work=="unemployed"  ~ "out of work"), 
                     levels = c("in work", "out of work", "other"))'


frm<- lapply(seq_along(WorkCohort), function(i){
  cohort<-WorkCohort[[i]]
  qual<-Fields$qual[Fields$Cohort %in% cohort & !is.na(Fields$qual)]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  IMD<-Fields$IMD[Fields$Cohort %in% cohort & !is.na(Fields$IMD)]
  terms<-c(base, qual, region, IMD)
  frm<-paste0("Complete3Mar2024 ~ ", paste(exposure, collapse = "+"), "+", paste(terms, collapse = "+"))
}
)

adj<-lapply(seq_along(workList), function(i){
  cohort<-workList[[i]]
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
write.csv(M1Result, file = "../outputs/Adjwork_sens.csv")

Outofwork<-filter(M1Result, endsWith(term, "out of work"))

MetaOutofwork<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=Outofwork)

pdf("../outputs/OutofWork.pdf", width=8, height=10)
forest(MetaOutofwork)
dev.off()
forest(MetaOutofwork)

####Benefits####
#Remove ALSPAC, BIB, EXCEED as don't ask question
BenefitList<-list(GLAD_imp, MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
BenefitCohort<-list("GLAD",  "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(BenefitCohort),
                   data = c(1:7))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

exposure<-'relevel(benefits, ref = "No")'

base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
frm<- lapply(seq_along(BenefitCohort), function(i){
  cohort<-BenefitCohort[[i]]
  qual<-Fields$qual[Fields$Cohort %in% cohort & !is.na(Fields$qual)]
  region<-Fields$region[Fields$Cohort %in% cohort & !is.na(Fields$region)]
  IMD<-Fields$IMD[Fields$Cohort %in% cohort & !is.na(Fields$IMD)]
  terms<-c(base, qual, region, IMD)
  frm<-paste0("Complete3Mar2024 ~ ", paste(exposure, collapse = "+"), "+", paste(terms, collapse = "+"))
}
)

adj<-lapply(seq_along(BenefitList), function(i){
  cohort<-BenefitList[[i]]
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
write.csv(M1Result, file = "../outputs/Adjben_sens.csv")

Ben<-filter(M1Result, startsWith(term, "relevel"))
MetaBen<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=Ben)

pdf("../outputs/Benefits.pdf", width=8, height=10)
forest(MetaBen)
dev.off()
forest(MetaBen)

####Finance####
#Exclude GLAD and NIHR as not asked, exclude TWINS as only one level and exceed as didn't converge
FinanceList<-list(ALSPAC_Y_imp, BIB_imp, MCS_imp, NEXTSTEP_imp, TEDS_imp, UKHLS_imp)
FinanceCohort<-list("ALSPAC_Y", "BIB", "MCS", "NEXTSTEP", "TEDS", "UKHLS")

Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:6))

M1_imp<-with(BIB_imp, glm(Complete3Mar2024 ~ living,  family=binomial))
pooledM1<-pool(M1_imp)
M1<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
M1$data<-NULL
M1<-M1[NULL,]

base<-c("EthnGroup", "FinalDiag", "AgeAtFU")
exposure<-'relevel(hardship, ref = "No")'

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
  pooledM1<-pool(M1_imp)
  M1_new<-tidy(pooledM1, conf.int=TRUE, exponentiate=TRUE)
  M1_new$data<-i
  M1<-rbind(M1, M1_new)
}

M1Result<-select(M1, data, term, estimate, conf.low, conf.high)
M1Result<-filter(M1Result, term!="(Intercept)")

M1Result<-merge(x=M1Result, y=Cohort, by="data", all.x=TRUE, all.y=FALSE)
write.csv(M1Result, file = "../outputs/Adjfinance_sens.csv")

hard<-filter(M1Result, startsWith(term, "relevel"))
Metahard<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=hard)

pdf("../outputs/Finance.pdf", width=8, height=10)
forest(Metahard)
dev.off()
forest(Metahard)
