########################################################################################
# Title: Analysis 4: Sensitivity removing IMD
#
#
# Date: #  ------------------------------
#
#######################################################################################


source("../syntax/R/1a_SetUp.R")

#load data who have GP records

library(broom)
library(meta)
#library(metafor)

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
         region = case_when(Cohort!="MCS" & Cohort!="NEXTSTEP" & Cohort!="UKHLS" ~ "region",
                            TRUE ~ NA))

## LIVING ######
#Remove GLAD, ALSPAC_Y and NIHR as not reported.
#Also remove TWINSUK as small numbers in exposure
#Drop exceed as doesn't converge


### Adjusted ####
#Remove EXCEED as didn't converge
LivingList<-list(BIB_imp,  MCS_imp, NEXTSTEP_imp, TEDS_imp, UKHLS_imp)
LivingCohort<-list("BIB", "MCS", "NEXTSTEP", "TEDS", "UKHLS")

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
  terms<-c(base, hardship, work, benefits, qual, region)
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
write.csv(M1Result, file = "../outputs/Adjlivepartner_noIMD.csv")

Unsupported<-filter(M1Result, startsWith(term, "factor"))
MetaUnsupported<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=Unsupported)

pdf("../outputs/Unsupported_noIMD.pdf", width=8, height=10)
forest(x=MetaUnsupported)
dev.off()
forest(MetaUnsupported)

## FINANCE#####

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
  terms<-c(base, qual, region)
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
write.csv(M1Result, file = "../outputs/Adjhardship_noIMD.csv")

hardship<-filter(M1Result, startsWith(term, "factor"))

Metahardship<-metagen(log(estimate), lower=log(conf.low), upper=log(conf.high), studlab=cohort, common=FALSE, sm="OR", random=TRUE,data=hardship)

pdf("../outputs/AnyHardship_noIMD.pdf", width=8, height=10)
forest(Metahardship)
dev.off()
forest(Metahardship)
