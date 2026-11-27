########################################################################################
# Title: Clean exposure variables
# 
# 
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")

load("../data/RawCohorts/RawExposures.Rdata")
load("../data/RawCohorts/Cerv.Rdata")
load("../data/RawCohorts/Denom.Rdata")

library(tableone)
library(expss)

#load labels
conn <- odbcConnect(dsn="LLC_DB") 
# Get all table/viewnames avail in connection
allviews <- sqlTables(conn)

values<-sqlQuery(conn, "SELECT * FROM VALUE.all_values", as.is=TRUE)

#Focus on housing, education, income and ethnicity
#Limit to those, with a time point field

#Labels for the cohorts####

labels<-sqlQuery(conn, "SELECT * FROM DESCS.all_descriptions", as.is=TRUE)

length(unique(RawExposures$llc_0037_stud_id))
length(which(RawExposures$llc_0037_stud_id %in% Cerv$llc_0037_stud_id))
length(which(Cerv$llc_0037_stud_id %in% RawExposures$llc_0037_stud_id))

#One patient is duplicated in ALSPAC - appears in both Y and M. Remove from Y.
Dup<-RawExposures%>%
  group_by(llc_0037_stud_id)%>%
  mutate(n=n())%>%
  filter(n>1)

RawExposures<-RawExposures%>%
  filter(!(llc_0037_stud_id %in% Dup$llc_0037_stud_id) | ((llc_0037_stud_id %in% Dup$llc_0037_stud_id) & Cohort=="AM0"))

#tabulate to check missing
Vars<-c(names(RawExposures))
Vars<-c(Vars[c(2:10, 12:26)])

table1<-CreateTableOne(data = RawExposures, vars=Vars, factorVars=Vars,  strata = "Cohort", includeNA = TRUE)
table1<-print(table1, quote=FALSE, noSpaces = TRUE, catDigits=2, showAllLevels = TRUE)
write.csv(table1, "../Outputs/CohortVars.csv")

####Precovidwork####
#Combine all "in work"

table(RawExposures$precovidwork)
table(RawExposures$workcov)
table(RawExposures$precovidqual)
table(RawExposures$qualcov)
table(RawExposures$precovidpartner)
table(RawExposures$partnercov)
table(RawExposures$postcovidwork)
table(RawExposures$postcovidqual)
table(RawExposures$postcovidpartner)

RawExposures<-RawExposures%>%
  mutate(precovidwork = case_when(precovidwork == "employed"|precovidwork == "self employed" ~ "in work",
                                  precovidwork=="volunteer"  ~ "other",
                                  precovidwork =="apprentice" ~ "in work",
                                  TRUE ~ precovidwork),
         workcov = case_when(workcov == "employed"| workcov == "self employed" ~ "in work",
                             workcov=="volunteer"  ~ "other",
                             workcov =="apprentice" ~ "in work",
                             TRUE ~ workcov),
                  precovidqual = case_when(precovidqual == "a-level" | precovidqual == "gcse" |precovidqual == "other school" ~ "school",
                                  precovidqual =="degree"|precovidqual =="higher ed below degree" ~ "higher",
                                  TRUE ~ precovidqual),
         qualcov = case_when(qualcov == "a-level"|qualcov == "gcse"|qualcov == "other school"  ~ "school",
                             qualcov == "degree" ~ "higher",
                             qualcov == "no qualification" ~ "none",
                             TRUE ~ qualcov),
         precovidpartner = case_when(precovidpartner == "civil partner"| precovidpartner == "cohabit"|precovidpartner == "cohabiting"|precovidpartner == "married"|precovidpartner == "married/civil partner" |precovidpartner == "married/cohab" | precovidpartner == "dating" ~ "relationship",
                                     precovidpartner == "single"| precovidpartner == "divorced"| precovidpartner == "divorced/widowed/separated"| precovidpartner == "never married"|precovidpartner == "separated"|precovidpartner == "widowed" ~ "none",
                                     precovidpartner == "no cohabiting partner" ~ NA,
                                     TRUE ~ precovidpartner),
         partnercov = case_when(partnercov == "civil partnership"| partnercov == "cohabit/married"|partnercov == "cohabiting"|partnercov == "married"|partnercov == "dating" |partnercov == "relationship" ~ "relationship",
                                partnercov == "single"| partnercov == "divorced"| partnercov == "divorced/widowed"| partnercov == "separated"|partnercov == "widowed" ~ "none",
                                partnercov == "unknown" ~ NA,
                                  TRUE ~ partnercov),
         precovidfinance = case_when(precovidfinance == "comfortable" |precovidfinance == "alright" |precovidfinance == "plenty" ~ "OK",
                                     precovidfinance == "quite difficult" | precovidfinance =="very difficult" | precovidfinance == "not enough" ~ "hardship",
                                     precovidfinance == "enough" | precovidfinance == "getting by" ~ "getting by",
                                     TRUE ~ precovidfinance),
         financecov = case_when(financecov == "comfortable"| financecov == "alright" ~ "OK",
                                financecov == "quite difficult"|financecov == "difficult" | financecov =="very difficult" ~ "hardship",
                                TRUE ~ financecov),
         postcovidwork = case_when(postcovidwork == "employed"|postcovidwork == "self employed" ~ "in work",
                                   postcovidwork=="volunteer"  ~ "other",
                                   TRUE ~ postcovidwork),
         postcovidqual = case_when(postcovidqual == "a-level"|postcovidqual == "gcse" ~ "school",
                                   postcovidqual == "degree" ~ "higher",
                                   TRUE ~ postcovidqual),
         postcovidpartner = case_when(postcovidpartner=="cohabiting"|postcovidpartner=="dating"|postcovidpartner=="married" ~ "relationship",
                                      postcovidpartner=="divorced/widowed/separated"|postcovidpartner=="single" ~ "none",
                                      TRUE~ postcovidpartner))

table2<-CreateTableOne(data = RawExposures, vars=Vars, factorVars=Vars,  strata = "Cohort", includeNA = TRUE)
table2<-print(table2, quote=FALSE, noSpaces = TRUE, catDigits=2, showAllLevels = TRUE)
write.csv(table2, "../Outputs/CohortVars2.csv")

#Sort out household composition
RawExposures<-RawExposures%>%
  mutate(precovidliving = case_when(precovidhhsize=="0" | precovidhhsize=="Alone" | 
                                      (precovidhhsize=="1" & Cohort!="TWINS" & Cohort!="EPICN")|
                                      ((precovidChildrenAtHome==0 | precovidChildrenAtHome == "no") & precovidAdultsAtHome ==1) ~ "Alone",
                                    precovidhhsize == "Not a question" & (precovidChildrenAtHome=="Not a question"|precovidAdultsAtHome =="Not a question") ~ "Not a question",
                                    is.na(precovidhhsize) & (is.na(precovidChildrenAtHome)| is.na(precovidAdultsAtHome)) ~ NA,
                                    TRUE ~ "Not alone"),
         livingcov = case_when(hhsizecov=="0" |  
                                   (hhsizecov=="1" & Cohort!="AM0" & Cohort!="AY0"& Cohort!="TWINS" & Cohort!="teds")|
                                   ((ChildrenAtHomecov==0 | ChildrenAtHomecov == "no") & AdultsAtHomecov ==0) ~ "Alone",
                                 hhsizecov == "Not a question" & (ChildrenAtHomecov=="Not a question"|AdultsAtHomecov =="Not a question") ~ "Not a question",
                                 is.na(hhsizecov) & (is.na(ChildrenAtHomecov)| is.na(AdultsAtHomecov)) ~ NA,
                                 TRUE ~ "Not alone"),
         postcovidliving = case_when(postcovidhhsize=="1" ~ "Alone",
                                    postcovidhhsize == "Not a question" ~ "Not a question",
                                    is.na(postcovidhhsize)  ~ NA,
                                    TRUE ~ "Not alone"))


#Sort out financial hardship
RawExposures<-RawExposures%>%
  mutate(precovidhardship = case_when(precovidfinance =="hardship" ~ "hardship",
                                      precovidfinance =="getting by" | precovidfinance=="OK" ~ "no hardship",
                                      TRUE ~ precovidfinance),
         hardshipcov = case_when(financecov =="hardship" | financeworrycov =="extremely worried"|financeworrycov =="very worried" | feelfinancecov == "much worse" | financediffcov == "moderate" |financediffcov == "severe" ~ "hardship",
                                 financecov=="Not a question" & financeworrycov=="Not a question" & feelfinancecov=="Not a question" & financediffcov=="Not a question" ~ "Not a question",
                                 financecov=="getting by" | financecov=="OK" |financeworrycov =="not very worried" | financeworrycov =="not worried" | financeworrycov =="somewhat worried" | feelfinancecov=="a little better" | feelfinancecov=="a little worse" | feelfinancecov=="much better" | feelfinancecov=="the same" | financediffcov =="mild"|financediffcov =="no"| financediffcov =="no effect" ~ "no hardship",
                                 TRUE ~ NA))

#export table
Vars<-c(names(RawExposures))
Vars<-c(Vars[c(2, 4, 6, 10, 13:15, 17,22:25, 27:31 )])

table3<-CreateTableOne(data = RawExposures, vars=Vars, factorVars=Vars,  strata = "Cohort", includeNA = TRUE)
table3<-print(table3, quote=FALSE, noSpaces = TRUE, catDigits=2, showAllLevels = TRUE)
write.csv(table3, "../Outputs/CohortVars3.csv")

#Combine across periods###
Exposures<-RawExposures%>%
  mutate(work = case_when(precovidwork== "Not a question" & workcov == "Not a question" ~ postcovidwork,
                              precovidwork== "Not a question" & postcovidwork == "Not a question" ~ workcov,
                              postcovidwork== "Not a question" & workcov == "Not a question" ~ precovidwork,
                              precovidwork== "Not a question" ~ coalesce (workcov, postcovidwork),
                              postcovidwork== "Not a question" ~ coalesce (precovidwork, workcov),
                              workcov== "Not a question" ~ coalesce (precovidwork, postcovidwork),
                              TRUE ~ coalesce(precovidwork, workcov, postcovidwork)),
         benefits = case_when(precovidbenefit== "Not a question" & benefitcov == "Not a question" ~ postcovidbenefit,
                              precovidbenefit== "Not a question" & postcovidbenefit == "Not a question" ~ benefitcov,
                             postcovidbenefit== "Not a question" & benefitcov == "Not a question" ~ precovidbenefit,
                              precovidbenefit== "Not a question" ~ coalesce (benefitcov, postcovidbenefit),
                             postcovidbenefit== "Not a question" ~ coalesce (precovidbenefit, benefitcov),
                             benefitcov== "Not a question" ~ coalesce (precovidbenefit, postcovidbenefit),
                              TRUE ~ coalesce(precovidbenefit, benefitcov, postcovidbenefit)),
         qualifications = case_when(precovidqual== "Not a question" & qualcov == "Not a question" ~ postcovidqual,
                              precovidqual== "Not a question" & postcovidqual == "Not a question" ~ qualcov,
                              postcovidqual== "Not a question" & qualcov == "Not a question" ~ precovidqual,
                              precovidqual== "Not a question" ~ coalesce (qualcov, postcovidqual),
                              postcovidqual== "Not a question" ~ coalesce (precovidqual, qualcov),
                              qualcov== "Not a question" ~ coalesce (precovidqual, postcovidqual),
                              TRUE ~ coalesce(precovidqual, qualcov, postcovidqual)),
         living = case_when(precovidliving== "Not a question" & livingcov == "Not a question" ~ postcovidliving,
                              precovidliving== "Not a question" & postcovidliving == "Not a question" ~ livingcov,
                              postcovidliving== "Not a question" & livingcov == "Not a question" ~ precovidliving,
                              precovidliving== "Not a question" ~ coalesce (livingcov, postcovidliving),
                              postcovidliving== "Not a question" ~ coalesce (precovidliving, livingcov),
                              livingcov== "Not a question" ~ coalesce (precovidliving, postcovidliving),
                              TRUE ~ coalesce(precovidliving, livingcov, postcovidliving)),
         partner = case_when(precovidpartner== "Not a question" & partnercov == "Not a question" ~ postcovidpartner,
                              precovidpartner== "Not a question" & postcovidpartner == "Not a question" ~ partnercov,
                              postcovidpartner== "Not a question" & partnercov == "Not a question" ~ precovidpartner,
                              precovidpartner== "Not a question" ~ coalesce (partnercov, postcovidpartner),
                              postcovidpartner== "Not a question" ~ coalesce (precovidpartner, partnercov),
                              partnercov== "Not a question" ~ coalesce (precovidpartner, postcovidpartner),
                              TRUE ~ coalesce(precovidpartner, partnercov, postcovidpartner)),
         hardship = case_when(precovidhardship== "Not a question" ~ hardshipcov,
                              hardshipcov== "Not a question" ~ precovidhardship,
                          TRUE ~ coalesce(precovidhardship, hardshipcov)))%>%
  select(c(1, 11, 32:37))
         
Vars<-c(names(Exposures))
Vars<-c(Vars[c(3:8)])

table4<-CreateTableOne(data = Exposures, vars=Vars, factorVars=Vars,  strata = "Cohort", includeNA = TRUE)
table4<-print(table4, quote=FALSE, noSpaces = TRUE, catDigits=2, showAllLevels = TRUE)
write.csv(table4, "../Outputs/CohortVars4.csv")  

####How many are in the main data?####

Check<-filter(Cerv, !(llc_0037_stud_id %in% RawExposures$llc_0037_stud_id))
         
Cerv<-merge(x=Cerv, y=Exposures, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

table(Cerv$Cohort, Cerv$cohort, useNA="ifany")


Cerv$work2<-case_when(Cerv$work=="at home"| Cerv$work == "retired" ~ "at home/retired",
                      TRUE ~ Cerv$work)

Cerv$qualifications<-case_when(Cerv$qualifications=="unknown" ~ NA,
                      TRUE ~ Cerv$qualifications)

Cerv$CovidVacc<-case_when(Cerv$CovidVacc==0 ~ "no",
                               TRUE ~ "yes")

Cerv$EthnGroup<-case_when(Cerv$EthnGroup=="Unknown" ~ NA,
                          TRUE ~ Cerv$EthnGroup)


Cerv$living<-case_when(Cerv$living=="Alone" ~ "alone",
                       Cerv$living=="Not alone" ~ "not alone",
                       TRUE ~ Cerv$living)

Cerv$AgeGroup<-cut(Cerv$AgeAtFU, breaks = c(0, 18, 25, 35, 45, 55, 65, 100))
Cerv$AnyCervElig3<-as.factor(Cerv$AnyCervElig3)
Cerv$F_Elig3Mar2024<-as.factor(Cerv$Elig3Mar2024_b)


####Compare to education table####

Edu<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_rtn_lps_education_harmonised_v0001_20250811", as.is=TRUE)

Edu<-Edu%>%
  filter(llc_0037_stud_id %in% Cerv$llc_0037_stud_id)

table(Edu$cohort, Edu$object)
table(Edu$label, Edu$object)
#ALSPAC, BiB - M1/M2
#BCS, MCS, NextSteps 1-4
#ELSA, EPIC, GLAD, TEDS, UKHLS 2-4

Edu1<-Edu%>%
  filter(cohort!="ALSPAC" & cohort!="BIB")%>%
  filter(object=="llc_educ_2")%>%
  select(llc_0037_stud_id, llc_qual = value)

length(unique(Edu1$llc_0037_stud_id))

table(Edu1$llc_qual, useNA = "ifany")

Edu1<-Edu1%>%
  mutate(llc_qual = case_when(llc_qual == 13 ~ "higher",
                              llc_qual == 6 ~ "school",
                              llc_qual == 7 ~ "school",
                              llc_qual == 15 ~ "other",
                              llc_qual == 0 ~ "none",
                              TRUE ~ NA))

table(Edu1$llc_qual, useNA = "ifany")

Cerv<- merge(x=Cerv, y=Edu1, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

Edu2<-Edu%>%
  filter(cohort=="ALSPAC" | cohort=="BIB")%>%
  filter(object=="llc_educ_M2")%>%
  select(llc_0037_stud_id, llc_qual = value)

Edu2<-Edu2%>%
  mutate(llc_qual = case_when(llc_qual == 13 ~ "higher",
                              llc_qual == 8 ~ "school",
                              TRUE ~ NA))

Cerv<- merge(x=Cerv, y=Edu2, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)
Cerv$llc_qual<-coalesce(Cerv$llc_qual.x, Cerv$llc_qual.y)
Cerv<-select(Cerv, -llc_qual.x, -llc_qual.y)

table(Cerv$qualifications, Cerv$llc_qual, useNA="ifany")
table(Cerv$qualifications, Cerv$cohort, useNA="ifany")
table(Cerv$llc_qual, Cerv$cohort, useNA="ifany")

#Flag those that don't match and check cohort

Check<-Cerv%>%
  filter(cohort!="EXCEED" & cohort!="NIHRBIO_COPING" &  cohort!="TWINSUK")

table(Check$qualifications, Check$llc_qual, useNA="ifany")
table(Check$qualifications, Check$cohort, useNA="ifany")
table(Check$llc_qual, Check$cohort, useNA="ifany")

Check<-Check%>%
  mutate(flag = case_when(qualifications == "higher" & llc_qual!="higher" ~ 1,
                          qualifications == "none" & llc_qual!="none" ~ 1,
                          qualifications == "school" & llc_qual!="school" ~ 1,
                          qualifications == "other" & llc_qual!="other" ~ 1,
                          is.na(qualifications) & !is.na(llc_qual) ~ 1,
                          TRUE ~ 0))

table(Check$flag, Check$cohort)
Check<-filter(Check, flag==1)
Check<-filter(Check, !is.na(qualifications))

table(Check$qualifications, Check$llc_qual, useNA="ifany")

table(Check$flag, Check$cohort)
table(Check$qualifications[Check$cohort=="GLAD"], Check$llc_qual[Check$cohort=="GLAD"], useNA="ifany")
table(Check$qualifications[Check$cohort=="MCS"], Check$llc_qual[Check$cohort=="MCS"], useNA="ifany")

CheckExp<-filter(RawExposures, llc_0037_stud_id %in% Check$llc_0037_stud_id)
CheckExp<-select(CheckExp, llc_0037_stud_id, Cohort, qualcov, precovidqual, postcovidqual)
LLC<-select(Cerv, llc_0037_stud_id, llc_qual)
CheckExp<-merge(x=CheckExp, y=LLC, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

load("../data/RawCohorts/AllCohorts.Rdata")
glad<-all_dfs_w_labs$glad_file2_v0001_20231107
gladLabels<-filter(labels, TABLE_SCHEMA == "GLAD" & table_name =="FILE2_v0001_20231107")
gladvalues<-filter(values, TABLE_SCHEMA == "GLAD" & table_name=="FILE2_v0001_20231107")

glad<-select(glad, llc_0037_stud_id = LLC_0037_stud_id, alevel = demographics_a_levelsas_levels_or_equivalent, degree = demographics_college_or_university_degree, cse = demographics_cses_or_equivalent, nvq = demographics_nvq_or_hnd_or_hnc_or_equivalent, gcse = demographics_o_levelsgcses_or_equivalent, starts_with("employ"), starts_with("highest"))
glad<-glad[,c(1:10, 23, 24, 37, 38, 41:44, 49:52, 75:79)]
GladHarmonised<-merge(x=glad, y=CheckExp, by="llc_0037_stud_id", all.x=FALSE, all.y=FALSE)
GladHarmonised<-select(GladHarmonised, -qualcov, -postcovidqual)
write.csv(GladHarmonised, file = "../GladHarmonised.csv")

#For the inconsistencies
#For TEDS take LLC as the pre-exposure is working towards rather than attained.
#For MCS also take LLC, assume they have information from somewhere else.
#For ALSPAC youth keep mine as theirs is mothers education.
#For GLAD use mine at the moment

Cerv<-Cerv%>%
  mutate(finaledu = case_when(Cohort == "AY0" ~ qualifications,   
                              cohort=="TEDS" & qualifications!=llc_qual & !is.na(llc_qual) ~ llc_qual,
                              cohort=="MCS" & qualifications!=llc_qual & !is.na(llc_qual)~ llc_qual,
                              cohort=="GLAD" & qualifications!=llc_qual & !is.na(qualifications)~ qualifications,
                              TRUE ~ coalesce(qualifications, llc_qual))
                              )

#Sort those who didn't respond to any so are missing in the data

table(Cerv$cohort, Cerv$hardship, useNA="ifany")
Cerv$hardship[Cerv$cohort=="GLAD"|Cerv$cohort=="NIHRBIO_COPING"]<-"Not a question"

table(Cerv$cohort, Cerv$benefits, useNA="ifany")
Cerv$benefits[Cerv$cohort=="ALSPAC"|Cerv$cohort=="BIB" |Cerv$cohort=="EPICN"|Cerv$cohort=="EXCEED" ]<-"Not a question"

table(Cerv$cohort, Cerv$work, useNA="ifany")

table(Cerv$cohort, Cerv$partner, useNA="ifany")
Cerv$partner[Cerv$cohort=="ALSPAC"|Cerv$cohort=="GLAD" |Cerv$cohort=="NIHRBIO_COPING"]<-"Not a question"

table(Cerv$cohort, Cerv$living, useNA="ifany")
Cerv$living[Cerv$cohort=="GLAD" |Cerv$cohort=="NIHRBIO_COPING"]<-"Not a question"

table(Cerv$cohort, Cerv$finaledu, useNA="ifany")
Cerv$finaledu[Cerv$cohort=="EXCEED"]<-"Not a question"

save(Cerv, file = "../data/RawCohorts/CervExp.Rdata")

table(Cerv$finaledu, useNA = "ifany")
