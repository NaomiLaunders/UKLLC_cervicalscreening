########################################################################################
# Title: Analysis 5: Sensitivity removing the GLAD study 

#
#
# Date: #  ------------------------------
#
#######################################################################################


source("../syntax/R/1a_SetUp.R")

#load data who have GP records

library(broom)
library(meta)

## Look up of available fields ####
load("../data/RawCohorts/imputedData.Rdata")

Fields<-data.frame(Cohort = c("ALSPAC_Y", "BIB", "EXCEED", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS"))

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

### Adjusted ####
#Remove TWINS as did not converge
QualList<-list(BIB_imp,  MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
QualCohort<-list("BIB", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(QualCohort),
                   data = c(1:7))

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

School<-filter(M1Result, term=="finaleduSchool")
MetaSchool<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=School)
forest(MetaSchool)

pdf("../outputs/HighervsSchool_noGLAD.pdf", width=8, height=10)
forest(MetaSchool)
dev.off()
forest(MetaSchool)

None<-filter(M1Result, term=="finaleduNone")
MetaNone<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=None)
or<-exp(MetaNone$TE)
or_lab<-if_else(or>100, ">100", sprintf('%.2f', or))

pdf("../outputs/HighervsNone_noGLAD.pdf", width=8, height=10)
forest(MetaNone)
dev.off()
forest(MetaNone)

## FINANCE#####
#Any measure of hardship

#Adjusted
#EXCEED doesn't converge

FinanceList<-list(ALSPAC_Y_imp, BIB_imp,MCS_imp, NEXTSTEP_imp, NIHRBIO_COPING_imp, TEDS_imp, TWINSUK_imp, UKHLS_imp)
FinanceCohort<-list("ALSPAC_Y", "BIB", "MCS", "NEXTSTEP", "NIHRBIO_COPING", "TEDS", "TWINSUK", "UKHLS")

Cohort<-data.frame(cohort = unlist(FinanceCohort),
                   data = c(1:8))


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

hardship<-filter(M1Result, startsWith(term, "factor"))

Metahardship<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=hardship)

pdf("../outputs/AnyHardship_noGLAD.pdf", width=8, height=10)
forest(Metahardship)
dev.off()
forest(Metahardship)
