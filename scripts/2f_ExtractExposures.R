########################################################################################
# Title: Extract exposure variables from cohort files
# 
# 
# Date: # Tue Sep 23 11:41:43 2025 ------------------------------
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")

load("../data/RawCohorts/AllCohorts.Rdata")
load("../data/RawCohorts/Cerv.Rdata")
load("../data/RawCohorts/Denom.Rdata")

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

#Alspac####

##Mothers wave 0####
ALSPACLabels1<-filter(labels, TABLE_SCHEMA == "ALSPAC" & table_name =="wave0m_v0002_20230928")
ALSPACValues<-filter(values, TABLE_SCHEMA == "ALSPAC")

AM0<-all_dfs_w_labs$alspac_wave0m_v0002_20230928

AM0<-select(AM0, llc_0037_stud_id = LLC_0037_stud_id, child1=covid1m_5015, child2=covid1m_5016, adults1=covid1m_5017, adults2=covid1m_5018,  precovidwork = covid2m_6000, feelfinancecov = covid2m_6100, workcov = covid2m_6020, financediffcov = covid4m_4406, precovidqual = c645a)

AM0<-AM0%>%
  mutate(ChildrenAtHomecov = child1+child2,
         AdultsAtHomecov = adults1+adults2,
         hhsizecov = ChildrenAtHomecov+AdultsAtHomecov)%>%
  select(-child1, -child2, -adults1, -adults2)%>%
  mutate(precovidqual = case_when(precovidqual == 5 ~ "degree",
                                  precovidqual == 4 ~ "a-level",
                                  precovidqual == 3 ~ "gcse",
                                  precovidqual == 2 ~ "other",
                                  precovidqual == 1 ~ "gcse",
                                  precovidqual ==0 ~ "none",
                              TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "in work",
                                        TRUE ~ NA),
         financediffcov = case_when(financediffcov ==0 ~ "no",
                                    financediffcov ==1 ~ "no effect",
                                    financediffcov ==2 ~ "mild",
                                    financediffcov ==3 ~ "moderate",
                                    financediffcov ==4 ~ "severe"),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 5 ~ "much better",
                                    feelfinancecov == 4 ~ "a little better",
                                     TRUE ~ NA),
         workcov= case_when(workcov == 7 ~ "volunteer",
                            workcov == 5 ~ "employed",
                            workcov == 4 ~ "employed",
                            workcov == 3|workcov == 2|workcov == 1 ~ "employed",
                            workcov == 12 ~ "at home",
                            workcov == 13 ~ "student",
                            workcov == 10 ~ "unemployed",
                            workcov == 11 ~ "sick",
                            workcov == 9 ~ "self employed",
                            workcov == 8 ~ "self employed",
                             TRUE ~ NA))


ALSPACLabels2<-filter(labels, TABLE_SCHEMA == "ALSPAC" & table_name =="wave0y_v0001_20220531")

AY0<-all_dfs_w_labs$alspac_wave0y_v0001_20220531

AY0<-select(AY0, llc_0037_stud_id = LLC_0037_stud_id, child1=covid1yp_5015, child2=covid1yp_5016, adults1=covid1yp_5017, adults2=covid1yp_5018, precovidwork = covid2yp_6000, feelfinancecov = covid2yp_6100, workcov = covid2yp_6020, financediffcov = covid4yp_4406, qualcov = ypf7510)

###Check each variable#
AY0<-AY0%>%
  mutate(ChildrenAtHomecov = child1+child2,
         AdultsAtHomecov = adults1+adults2,
         hhsizecov = ChildrenAtHomecov+AdultsAtHomecov)%>%
         select(-child1, -child2, -adults1, -adults2)%>%
  mutate(precovidwork = case_when(precovidwork == 1 ~ "in work",
                                        TRUE ~ NA),
         financediffcov = case_when(financediffcov ==0 ~ "no",
                                    financediffcov ==1 ~ "no effect",
                                    financediffcov ==2 ~ "mild",
                                    financediffcov ==3 ~ "moderate",
                                    financediffcov ==4 ~ "severe"),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 5 ~ "much better",
                                    feelfinancecov == 4 ~ "a little better",
                                     TRUE ~ NA),
         workcov= case_when(workcov == 7 ~ "volunteer",
                            workcov == 5 ~ "employed",
                            workcov == 4 ~ "employed",
                            workcov == 3|workcov == 2|workcov == 1 ~ "employed",
                            workcov == 12 ~ "at home",
                            workcov == 13 ~ "student",
                            workcov == 10 ~ "unemployed",
                            workcov == 11 ~ "sick",
                            workcov == 9 ~ "self employed",
                            workcov == 8 ~ "self employed",
                                     TRUE ~ NA),
         qualcov = case_when(qualcov == 1 ~ "none",
                             qualcov == 0 ~ "unknown",
                                   TRUE ~ NA))

rm(ALSPACLabels1, ALSPACLabels2)

#BIND THEM TO ONE
AY0$precovidqual<-"Not a question"
AY0$Cohort<-"AY0"


AM0$qualcov<-"Not a question"
AM0$Cohort<-"AM0"
Cohort<-rbind(AM0, AY0)

#BCS70####
BCSDem<-all_dfs_w_labs$bcs70_basic_demographic_v0001_20211101
BCSLabels<-filter(labels, TABLE_SCHEMA == "BCS70" & table_name =="basic_demographic_v0001_20211101")
BCSValues<-filter(values, TABLE_SCHEMA == "BCS70")

BCSDem<-select(BCSDem, llc_0037_stud_id = LLC_0037_stud_id, precovidwork = bd10ecact, precovidqual=bd10hnvq, precovidhhsize = bd10hsize, precovidpartner =bd10partp)

BCSDem<-drop_val_labs(BCSDem)

BCSDem<-BCSDem%>%
  mutate(precovidwork = case_when(precovidwork == 1 |precovidwork == 2 ~ "employed",
                                  precovidwork == 3 | precovidwork == 4 ~ "self employed",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "student",
                                  precovidwork == 7 ~ "apprentice",
                                  precovidwork == 9 |precovidwork == 8 ~ "sick",
                                  precovidwork == 10 ~ "at home",
                                  precovidwork == 11 ~ "retired",
                                  precovidwork == 12 ~ "other",
                              TRUE ~ NA ),
         precovidqual = case_when(precovidqual == 7|precovidqual == 6 ~ "degree", #These are NVQ levels converted
                              precovidqual == 5 | precovidqual == 4 ~ "degree", #More like foundation degree...
                              precovidqual == 3 ~ "a-level",
                              precovidqual == 2|precovidqual == 1 ~ "gcse",
                              precovidqual == 0 ~ "none",
                             TRUE ~ NA),
         precovidpartner = case_when(precovidpartner == 2 ~ "civil partner",
                                     precovidpartner == 1 ~ "married",
                                     precovidpartner == 3 ~ "cohabiting",
                                     precovidpartner == -1 ~ "no cohabiting partner",
                                 TRUE ~ NA))

BCSC1<-all_dfs_w_labs$bcs70_covid_w1_v0001_20211101
BCSLabels1<-filter(labels, TABLE_SCHEMA == "BCS70" & table_name =="COVID_w1_v0001_20211101")

BCSC1<-select(BCSC1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit= cw1_benefitb_13, benefitcov = cw1_benefitd_8, precovidwork = cw1_econactivityb, workcov = cw1_econactivityd, qualcov = cw1_eduqualdv, precovidfinance = cw1_financialmanb, feelfinancecov = cw1_financialmand, hhsizecov = cw1_hhnum, partnercov = cw1_hhnumwh_1, partnercov1 = cw1_othrela, ChildrenAtHomecov = cw1_numchil)

BCSC2<-all_dfs_w_labs$bcs70_covid_w2_v0001_20211101
BCSLabels2<-filter(labels, TABLE_SCHEMA == "BCS70" & table_name =="COVID_w2_v0001_20211101")

BCSC2<-select(BCSC2, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit2= cw2_benefitb_13, benefitcov2 = cw2_benefitd_8, precovidwork2 = cw2_econactivityb, workcov2 = cw2_econactivityd, precovidfinance2 = cw2_financialmanb, feelfinancecov2 = cw2_financialmand, hhsizecov2 = cw2_hhnum, partnercov2 = cw2_hhnumwh_1, partnercov12 = cw2_othrela, ChildrenAtHomecov2 = cw2_numchil)

BCSC3<-all_dfs_w_labs$bcs70_covid_w3_v0001_20211101
BCSLabels3<-filter(labels, TABLE_SCHEMA == "BCS70" & table_name =="COVID_w3_v0001_20211101")

BCSC3<-select(BCSC3, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3= cw3_benefitb_13, benefitcov3 = cw3_benefitd_8,  workcov3 = cw3_econactivityd, precovidfinance3 = cw3_financialmanb, feelfinancecov3 = cw3_financialmand, hhsizecov3 = cw3_hhnum, partnercov3 = cw3_hhnumwh_1, partnercov13 = cw3_othrela, ChildrenAtHomecov3 = cw3_numchil)

BCS<-merge(x=BCSC1, y=BCSC2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
BCS<-merge(x=BCS, y=BCSC3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

BCS<-drop_val_labs(BCS)

#Take point at beginning of Covid if poss
#set any  minus numbers to NA

BCS<-BCS%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:30), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3) ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, na.rm=TRUE),
                                       TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3),
         partnercov1 = coalesce(partnercov1,partnercov12, partnercov13),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefit2, precovidbenefit3),
         benefitcov= case_when(!is.na(benefitcov) | !is.na(benefitcov2)|!is.na(benefitcov3) ~ max(benefitcov,benefitcov2, benefitcov3, na.rm=TRUE),
                               TRUE ~ NA),
         precovidwork = coalesce(precovidwork, precovidwork2),
         workcov = coalesce(workcov, workcov2, workcov3),
         precovidfinance = coalesce(precovidfinance, precovidfinance2, precovidfinance3),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3) ~ max(hhsizecov,hhsizecov2, hhsizecov3, na.rm=TRUE),
                               TRUE ~ NA),
         feelfinancecov =coalesce(feelfinancecov, feelfinancecov2, feelfinancecov3) )

BCS<-select(BCS, c(1:12 ))

BCS<-BCS%>%
  mutate(precovidbenefit = case_when(precovidbenefit == 2 ~ "yes",
                                     precovidbenefit == 1 ~ "no",
                                     TRUE ~ NA),
         benefitcov = case_when(benefitcov == 2 ~ "yes",
                                benefitcov == 1 ~ "no",
                                TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  precovidwork == 10 ~ "other",
                                  TRUE ~ NA),
         workcov = case_when(workcov == 1 | workcov == 2 | workcov == 3  ~ "employed",
                             workcov == 4 ~ "apprentice",
                             workcov == 6 |workcov == 7 ~ "self employed",
                             workcov == 5 ~ "volunteer",
                             workcov == 8 ~ "unemployed",
                             workcov == 9 ~ "sick",
                             workcov == 10 ~ "at home",
                             workcov == 11 ~ "student",
                             workcov == 12 ~ "retired",
                             workcov == 13 ~ "other",
                             TRUE ~ NA),
         qualcov = case_when(qualcov == 1 ~ "degree",
                             qualcov == 2 ~ "a-level",
                             qualcov == 3 ~ "other school",
                             qualcov == 4 ~ "unknown school",
                             TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                    TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                partnercov1 == 1 ~ "dating",
                                partnercov1==2 &  partnercov == 2 ~ "single",
                                TRUE ~ NA))%>%
  select(-partnercov1)

BCS<-merge(x=BCS, y=BCSDem, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE) 

BCS<-BCS%>%
  mutate(precovidwork = coalesce(precovidwork.x, precovidwork.y))%>%
  select(-precovidwork.x, -precovidwork.y)

rm(BCSLabels, BCSLabels1, BCSLabels2, BCSC1, BCSC2, BCSC3)

#merge on to cohort
Cohort$precovidhhsize<-"Not a question"
Cohort$precovidpartner<-"Not a question"
Cohort$partnercov<-"Not a question"
Cohort$precovidbenefit<-"Not a question"
Cohort$precovidfinance<-"Not a question"
Cohort$benefitcov<-"Not a question"

BCS$financediffcov<-"Not a question"
BCS$AdultsAtHomecov<-"Not a question"

BCS$Cohort<-"BCS"

Cohort<-rbind(Cohort, BCS)

#Bib####
BIB<-all_dfs_w_labs$bib_sociodemo_v0006_20221025
BIBLabels<-filter(labels, TABLE_SCHEMA == "BIB" & table_name =="SOCIODEMO_v0006_20221025")

table(BIB$bib_age_y)

BIB<-select(BIB, llc_0037_stud_id = LLC_0037_stud_id, precovidChildrenAtHome = bib_child_count, ChildrenAtHome2020  = bib_cv1_child_count, mainempstatus2020 = bib_cv1_emp_status, finance2020 = bib_cv1_finance_current, hhsize2020 = bib_cv1_occ_count, partner2020 = bib_cv1_partnership_status, ChildrenAtHome2020_Oct  = bib_cv2_child_count, mainempstatus2020_Oct = bib_cv2_emp_status, finance2020_Oct = bib_cv2_finance_current, hhsize2020_Oct = bib_cv2_occ_count, partner2020_Oct = bib_cv2_partnership_status,emptype2007 = bib_employment_type, finance2007 = bib_finance_current, mainempstatus2017 = bib_gu_emp_status, emptype2017 = bib_gu_employment_type, finance2017 = bib_gu_finance_current, partner2017 = bib_gu_partnership_status, qual2007 = bib_highest_qual, precovidhhsize = bib_occ_count, partner2007 = bib_partnership_status)

BIB<-drop_val_labs(BIB)

BIB<-BIB%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:20), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
         mutate(hhsizecov = case_when(!is.na(hhsize2020) | !is.na(hhsize2020_Oct) ~ max(hhsize2020,hhsize2020_Oct, na.rm=TRUE),
                                                   TRUE ~ NA),
         ChildrenAtHomecov = case_when(!is.na(ChildrenAtHome2020) | !is.na(ChildrenAtHome2020_Oct) ~ max(ChildrenAtHome2020,ChildrenAtHome2020_Oct, na.rm=TRUE),
                                       TRUE ~ NA),
         mainearnerempcov = case_when(!is.na(mainempstatus2020) ~ as.double(as.character(mainempstatus2020)), 
                                      mainempstatus2020_Oct==1 |mainempstatus2020_Oct==3 ~ 1,
                                      mainempstatus2020_Oct==2 ~ 2,
                                      mainempstatus2020_Oct==4 ~ 3,
                                      mainempstatus2020_Oct==5 ~ 4,
                                      mainempstatus2020_Oct==6 ~ 5,
                                      TRUE ~ NA),
         financecov = coalesce(finance2020, finance2020_Oct),
         partnercov = coalesce(partner2020, partner2020_Oct))

BIB<-select(BIB, llc_0037_stud_id, (ends_with("2017")|ends_with("2007")|ends_with("cov")|starts_with("precovid")))

BIB<-BIB%>%
  mutate(precovidwork = case_when(mainempstatus2017 == 1 ~ "unemployed",
                                  emptype2017 == 1 ~ "employed",
                                  emptype2017 == 2|emptype2017 == 3 ~ "self employed",
                                  emptype2017 == 4 ~ "apprentice",
                                  mainempstatus2017 == 2 ~ "employed",
                                  emptype2007 == 1|emptype2007 == 2 ~ "employed",
                                  emptype2007 == 3 ~ "self employed",
                                  emptype2007 == 4 ~ "student",
                                  emptype2007 == 5 ~ "unemployed",
                                  TRUE ~ NA),
         precovidfinance = case_when(finance2017==5 ~ "very difficult",
                                 finance2017==4 ~ "quite difficult",
                                 finance2017==3 ~ "getting by",
                                 finance2017==2 ~ "alright",
                                 finance2017==1 ~ "comfortable",
                                 finance2007==5 ~ "very difficult",
                                 finance2007==4 ~ "quite difficult",
                                 finance2007==3 ~ "getting by",
                                 finance2007==2 ~ "alright",
                                 finance2007==1 ~ "comfortable",
                                 TRUE ~ NA),
         precovidpartner = case_when(partner2017 == 2 ~ "cohabiting",
                                 partner2017 == 1 ~ "married",
                                 partner2017 == 3 ~ "no cohabiting partner",
                                 partner2007 == 2 ~ "cohabiting",
                                 partner2007 == 1 ~ "married",
                                 partner2007 == 3 ~ "no cohabiting partner",
                                 TRUE ~ NA),
        precovidqual = case_when(qual2007 ==1|qual2007 ==2 ~ "gcse", #These are NVQ levels converted
                              qual2007 == 3 ~ "a-level",
                              qual2007 == 4 ~ "degree",
                              qual2007 == 5 |qual2007 == 7 ~ "other",
                              TRUE ~ NA),
         workcov = case_when(mainearnerempcov==5 ~ "unemployed",
                             mainearnerempcov==4 ~ "self employed",
                             mainearnerempcov==3 ~ "self employed",
                             mainearnerempcov==2 ~ "employed",
                             mainearnerempcov==1 ~ "employed",
                                   TRUE ~ NA),
         financecov = case_when(financecov==5 ~ "very difficult",
                                financecov==4 ~ "quite difficult",
                                financecov==3 ~ "getting by",
                                financecov==2 ~ "alright",
                                financecov==1 ~ "comfortable",
                                 TRUE ~ NA),
         partnercov = case_when(partnercov == 2 ~ "married",
                                partnercov == 1 ~ "single",
                                partnercov == 3 ~ "relationship",
                                 TRUE ~ NA))
BIB<-select(BIB, 1,10:11, 13:21)         

rm(BIBLabels)
#Bind cohort
names(Cohort)
names(BIB)

BIB$feelfinancecov<-"Not a question"
BIB$financediffcov<-"Not a question"
BIB$qualcov<-"Not a question"
BIB$precovidbenefit<-"Not a question"
BIB$benefitcov<-"Not a question"
BIB$AdultsAtHomecov<-"Not a question"

Cohort$precovidChildrenAtHome<-"Not a question"
Cohort$financecov<-"Not a question"

BIB$Cohort<-"BIB"

Cohort<-rbind(Cohort, BIB)
         
#ELSA####
ELSAC1<-all_dfs_w_labs$elsa_elsa_covid_w1_eul_v0001_20211101
ELSAC1Labels<-filter(labels, TABLE_SCHEMA == "ELSA" & table_name =="elsa_covid_w1_eul_v0001_20211101")
ELSAC1values<-filter(values, TABLE_SCHEMA == "ELSA" & table_name=="elsa_covid_w1_eul_v0001_20211101")

ELSAC1<-select(ELSAC1, llc_0037_stud_id = LLC_0037_stud_id, financeworry2020 =  cvfins_cvfins1_q, hhsize2020 = cvnump, feelfinance2020 = cvpostfn, precovidjob = cvpred, precovidfinance = cvprefn, job2020 = cvpstd, partner2020 = relstat) 

ELSAC2<-all_dfs_w_labs$elsa_elsa_covid_w2_eul_v0001_20211101
ELSAC2Labels<-filter(labels, TABLE_SCHEMA == "ELSA" & table_name =="elsa_covid_w2_eul_v0001_20211101")

ELSAC2<-select(ELSAC2, llc_0037_stud_id = LLC_0037_stud_id, financeworry2020_Oct =  cvfins_cvfins1_q, hhsize2020_Oct = cvnump, feelfinance2020_Oct = cvpostfn, precovidjob_oct = cvpred, precovidfinance_oct = cvprefn, job2020_Oct = cvpstd, partner2020_Oct = relstat) 

ELSA_C<-merge(x=ELSAC1, y=ELSAC2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

ELSA_C<-ELSA_C%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:14), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(financeworrycov = coalesce(financeworry2020, financeworry2020_Oct),
         feelfinancecov = coalesce(feelfinance2020, feelfinance2020_Oct),
         precovidwork = coalesce(precovidjob, precovidjob_oct),
         precovidfinance = coalesce(precovidfinance, precovidfinance_oct),
         workcov = coalesce(job2020, job2020_Oct),
         partnercov = coalesce(partner2020, partner2020_Oct),
         hhsizecov = case_when(!is.na(hhsize2020) | !is.na(hhsize2020_Oct) ~ max(hhsize2020,hhsize2020_Oct,  na.rm=TRUE),
                               TRUE ~ NA))

ELSA_C<-select(ELSA_C, llc_0037_stud_id, (!ends_with("Oct")&!ends_with("oct")&!ends_with("2020")))
ELSA_C<-drop_val_labs(ELSA_C)

ELSA_C<-ELSA_C%>%
  mutate(precovidwork = case_when(precovidwork == 1 ~ "retired",
                                 precovidwork == 2 ~ "employed",
                                 precovidwork == 3 ~ "self employed",
                                 precovidwork == 4 ~ "unemployed",
                                 precovidwork == 5 ~ "sick",
                                 precovidwork == 6 ~ "at home",
                                 TRUE ~ NA),
         precovidfinance  = case_when (precovidfinance  == 1 ~ "comfortable",
                                       precovidfinance  == 2 ~ "alright",
                                       precovidfinance == 3 ~ "getting by",
                                       precovidfinance  == 4 ~ "quite difficult",
                                       precovidfinance  == 5 ~ "very difficult",
                                  TRUE ~ NA),
        financeworrycov  = case_when(financeworrycov ==1 ~ "not worried",
                                      financeworrycov == 2 ~ "not very worried",
                                      financeworrycov == 3 ~ "somewhat worried",
                                      financeworrycov == 4 ~ "very worried",
                                      financeworrycov == 5 ~ "extremely worried",
                                TRUE ~ NA),
        feelfinancecov  = case_when(feelfinancecov ==1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                 TRUE ~ NA),
        workcov  = case_when(workcov == 1 ~ "retired",
                              workcov == 2 |workcov == 3 ~ "employed",
                              workcov == 4 |workcov == 5 ~ "self employed",
                              workcov == 6 ~ "unemployed",
                              workcov == 7 ~ "sick",
                              workcov == 7 ~ "at home",
                             TRUE ~ NA),
         partnercov  = case_when(partnercov == 8 ~ "single",
                                 partnercov == 7 ~ "widowed",
                                 partnercov == 6 ~ "divorced",
                                 partnercov == 5 ~ "separated",
                                 partnercov == 4 ~ "dating",
                                 partnercov == 3 ~ "cohabiting",
                                 partnercov == 2 ~ "civil partnership",
                                 partnercov == 1 ~ "married",
                                 TRUE ~ NA))

#Other waves - 2018/2019
ELSA1<-all_dfs_w_labs$elsa_wave_9_financial_derived_variables_v0001_20211101
ELSA1Labels<-filter(labels, TABLE_SCHEMA == "ELSA" & table_name =="wave_9_financial_derived_variables_v0001_20211101")
ELSA1values<-filter(values, TABLE_SCHEMA == "ELSA" & table_name=="wave_9_financial_derived_variables_v0001_20211101")

ELSA1<-select(ELSA1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit = beninc_r_s)

ELSA2<-all_dfs_w_labs$elsa_wave_9_ifs_derived_variables_v0001_20211101
ELSA2Labels<-filter(labels, TABLE_SCHEMA == "ELSA" & table_name =="wave_9_ifs_derived_variables_v0001_20211101")
ELSA2values<-filter(values, TABLE_SCHEMA == "ELSA" & table_name=="wave_9_ifs_derived_variables_v0001_20211101")

ELSA2<-select(ELSA2, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner = couple, precovidwork1 = ecpos, precovidqual = edqual, precovidFam = famtype,precovidfinance1 = findiff, precovidhhsize = npeople, precovidChildrenAtHome = numhhkid, precovidAdultsAtHome = numhhad, precovidwork2 = wselfd)

ELSA3<-merge(x=ELSA1, y=ELSA2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

ELSA3<-ELSA3%>%
  mutate(across(c(1:11), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(precovidbenefit  = case_when(precovidbenefit >0 ~ "yes",
                               precovidbenefit ==0 ~ "no",
                          TRUE ~ NA),
         precovidpartner= case_when(precovidFam >5 & precovidFam <11 ~ "cohabit" ,
                                    precovidpartner ==1 ~ "married",
                                    precovidpartner ==2 ~ "cohabit",
                                    precovidFam >0 & precovidFam <6 ~ "single",
                                    precovidpartner ==3 ~ "no cohabiting partner",
                                    TRUE ~ NA),
         precovidwork1 = case_when(precovidwork1 == 2 | precovidwork2 == 1 ~ "employed",
                                   precovidwork1 == 3 | precovidwork2 == 2 ~ "self employed",
                                   precovidwork1 == 5 | precovidwork1 == 6 | precovidwork2 == 5 ~ "sick",
                                   precovidwork1 == 7| precovidwork2 == 3  ~ "retired",
                                   precovidwork1 == 8 |precovidwork2 ==4 |precovidwork1 == 4 ~ "unemployed",
                                   precovidwork2 == 6 ~ "other",
                                   TRUE ~ NA),
         precovidqual = case_when(precovidqual == 1 ~ "degree",
                                  precovidqual == 2 ~ "higher ed below degree",
                                  precovidqual == 3 ~ "a-level",
                                  precovidqual == 4 |precovidqual == 5 ~ "gcse",
                                  precovidqual == 6  ~ "other",
                                  precovidqual == 7 ~ "none",
                                  TRUE ~ NA),
         precovidfinance1 = case_when(precovidfinance1 == 1|precovidfinance1 == 2 ~ "comfortable",
                                      precovidfinance1 == 3 ~ "alright",
                                      precovidfinance1 == 4 ~ "getting by",
                                      precovidfinance1 == 5 ~ "quite difficult",
                                      precovidfinance1 == 6 ~ "very difficult",
                                      TRUE ~ NA))
ELSA<-merge(x=ELSA_C, y=ELSA3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)         
         
ELSA<-ELSA%>%
  mutate(precovidwork = case_when(!is.na(precovidwork) ~ precovidwork,
                                  TRUE ~ precovidwork1),
         precovidfinance = case_when(!is.na(precovidfinance) ~ precovidfinance,
                                            TRUE ~ precovidfinance1))%>%
  select(-precovidwork1, -precovidwork1, -precovidwork2, -precovidjob, -precovidFam, -precovidfinance1)

#Bind onto cohort
sort(names(ELSA))
sort(names(Cohort))

ELSA$Cohort<-"ELSA"
ELSA$financediffcov<-"Not a question"
ELSA$ChildrenAtHomecov<-"Not a question"
ELSA$AdultsAtHomecov<-"Not a question"
ELSA$qualcov<-"Not a question"
ELSA$financecov<-"Not a question"
ELSA$benefitcov<-"Not a question"

Cohort$financeworrycov <-"Not a question"
Cohort$precovidAdultsAtHome <-"Not a question"

Cohort<-rbind(Cohort, ELSA)

rm(ELSA1, ELSA3, ELSA2, ELSA2values, ELSA2Labels, ELSA1values, ELSA1Labels, ELSAC1, ELSA_C, ELSAC1Labels, ELSAC2, ELSAC2Labels)

#epicn####
epicn1<-all_dfs_w_labs$epicn_fu3_v0001_20220405
epicn1Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="FU3_v0001_20220405")
epicn1values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="FU3_v0001_20220405")

epicn1<-select(epicn1, llc_0037_stud_id = LLC_0037_stud_id, hhsize1 = household_no_fu3, ChildrenAtHome1 = household_young_fu3, work1 = job_now_fu3, partner1 = marital_status_fu3, retired1 = retired_fu3) 

epicn2<-all_dfs_w_labs$epicn_fu4_v0001_20220405
epicn2Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="FU4_v0001_20220405")
epicn2values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="FU4_v0001_20220405")

epicn2<-select(epicn2, llc_0037_stud_id = LLC_0037_stud_id, work2 = job_now_fu4, partner2 = marital_status_fu4, retired2 = retired_fu4, finance2 = money_fu4) 


epicn3<-all_dfs_w_labs$epicn_fu5_v0001_20220405
epicn3Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="FU5_v0001_20220405")
epicn3values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="FU5_v0001_20220405")

epicn3<-select(epicn3, llc_0037_stud_id = LLC_0037_stud_id, work3 = job_now_fu5, partner3 = marital_status_fu5, retired3 = retired_fu5, finance3 = money_fu5) 

epicn4<-all_dfs_w_labs$epicn_fu7_v0001_20220405
epicn4Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="FU7_v0001_20220405")
epicn4values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="FU7_v0001_20220405")

epicn4<-select(epicn4, llc_0037_stud_id = LLC_0037_stud_id, work4 = job_now_fu7, partner4 = marital_status_fu7, retired4 = retired_fu7, finance4 = money_fu7) 

epicn5<-all_dfs_w_labs$epicn_hleq1_v0001_20220405
epicn5Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="HLEQ1_v0001_20220405")
epicn5values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="HLEQ1_v0001_20220405")

epicn5<-select(epicn5, llc_0037_stud_id = LLC_0037_stud_id, work5 = job_hleq1, finance5 = money_hleq1) 

epicn6<-all_dfs_w_labs$epicn_hlq_v0001_20220405
epicn6Labels<-filter(labels, TABLE_SCHEMA == "EPICN" & table_name =="HLQ_v0001_20220405")
epicn6values<-filter(values, TABLE_SCHEMA == "EPICN" & table_name=="HLQ_v0001_20220405")

epicn6<-select(epicn6, llc_0037_stud_id = LLC_0037_stud_id, work6 = job_now_hlq, partner6 = marital_status_hlq, precovidqual = edlevel09_hlq, notemp = not_emp_hlq) 

EPICN<-merge(x=epicn6, y=epicn5, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
EPICN<-merge(x=EPICN, y=epicn4, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
EPICN<-merge(x=EPICN, y=epicn3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
EPICN<-merge(x=EPICN, y=epicn2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
EPICN<-merge(x=EPICN, y=epicn1, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

EPICN<-EPICN%>%
  mutate(precovidwork = case_when(work4 == 1 ~ "in work",
                         retired4 == 1 ~ "retired",
                         work4 == 2 ~ "unemployed",
                         work3 == 1 ~ "in work",
                         retired3 == 1 ~ "retired",
                         work3 == 2 ~ "unemployed",
                         work2 == 1 ~ "in work",
                         retired2 == 1 ~ "retired",
                         work2 == 2 ~ "unemployed",
                         work1 == 1 ~ "in work",
                         retired1 == 1 ~ "retired",
                         work1 == 2 ~ "unemployed",
                         work5 == 1 ~ "in work",
                         work5 == 2 ~ "unemployed",
                         work6 == 1 ~ "in work",
                         notemp == 1 ~ "at home",
                         notemp == 2 ~ "retired",
                         notemp == 4 ~ "student",
                         work6 == 2 |notemp == 3 |notemp == 5 ~ "unemployed",
                         notemp == 4 ~ "other",
                         TRUE ~ NA),
         precovidpartner = case_when(partner4 == 1 ~ "single",
                            partner4 == 2 ~ "married/cohab",
                            partner4 == 3 ~ "widowed",
                            partner4 == 4 ~ "separated",
                            partner4 == 5 ~ "divorced",
                            partner3 == 1 ~ "single",
                            partner3 == 2 ~ "married/cohab",
                            partner3 == 3 ~ "widowed",
                            partner3 == 4 ~ "separated",
                            partner3 == 5 ~ "divorced",
                            partner2 == 1 ~ "single",
                            partner2 == 2 ~ "married/cohab",
                            partner2 == 3 ~ "widowed",
                            partner2 == 4 ~ "separated",
                            partner2 == 5 ~ "divorced",
                            partner1 == 1 ~ "single",
                            partner1 == 2 ~ "married/cohab",
                            partner1 == 3 ~ "widowed",
                            partner1 == 4 ~ "separated",
                            partner1 == 5 ~ "divorced",
                            partner6 == 1 ~ "single",
                            partner6 == 2 ~ "married/cohab",
                            partner6 == 3 ~ "widowed",
                            partner6 == 4 ~ "separated",
                            partner6 == 5 ~ "divorced",
                            TRUE ~ NA),
         precovidfinance = case_when(finance4 == 1 ~ "plenty",
                            finance4 == 2 ~ "enough",
                            finance4 == 3 ~ "not enough",
                            finance3 == 1 ~ "plenty",
                            finance3 == 2 ~ "enough",
                            finance3 == 3 ~ "not enough",
                            finance2 == 1 ~ "plenty",
                            finance2 == 2 ~ "enough",
                            finance2 == 3 ~ "not enough",
                            finance5 == 1 ~ "plenty",
                            finance5 == 2 ~ "enough",
                            finance5 == 3 ~ "not enough",
                            TRUE ~ NA),
         precovidqual = case_when(precovidqual == 1 ~ "gcse",
                                  precovidqual == 2 ~ "a-level",
                                  precovidqual == 3 ~ "degree",
                                  precovidqual == 0 ~ "none",
                                  TRUE ~ NA))%>%
  select(llc_0037_stud_id, precovidwork, precovidfinance, precovidpartner, precovidqual, precovidhhsize= hhsize1, precovidChildrenAtHome= ChildrenAtHome1)

#Bind it on

sort(names(Cohort))
sort(names(EPICN))

EPICN$Cohort<-"EPICN"
EPICN$feelfinancecov<-"Not a question"
EPICN$workcov<-"Not a question"
EPICN$financediffcov<-"Not a question"
EPICN$ChildrenAtHomecov<-"Not a question"
EPICN$AdultsAtHomecov<-"Not a question"
EPICN$hhsizecov<-"Not a question"
EPICN$qualcov<-"Not a question"
EPICN$partnercov<-"Not a question"
EPICN$precovidbenefit<-"Not a question"
EPICN$financecov<-"Not a question"
EPICN$financeworrycov<-"Not a question"
EPICN$benefitcov<-"Not a question"
EPICN$precovidAdultsAtHome<-"Not a question"

Cohort<-rbind(Cohort, EPICN)

rm(epicn1, epicn1Labels, epicn1values, epicn2, epicn2Labels, epicn2values, epicn3, epicn3Labels, epicn3values, epicn4, epicn4Labels, epicn4values, epicn5, epicn5Labels, epicn5values, epicn6, epicn6Labels, epicn6values)

#Exceed####
exceed1<-all_dfs_w_labs$exceed_demographiccore_v0002_20231024
exceed1Labels<-filter(labels, TABLE_SCHEMA == "EXCEED" & table_name =="DemographicCore_v0002_20231024")
exceed1values<-filter(values, TABLE_SCHEMA == "EXCEED" & table_name=="DemographicCore_v0002_20231024")

exceed1<-select(exceed1, llc_0037_stud_id = LLC_0037_stud_id, ChildrenAtHomecov = s2_4a_exceed, precovidfinance = s3_1, feelfinancecov = s3_2, financeworrycov = s3_3, precovidwork = s3_7, workcov = s3_8)

exceed2<-all_dfs_w_labs$exceed_covid19survey_v0003_20231024
exceed2Labels<-filter(labels, TABLE_SCHEMA == "EXCEED" & table_name =="covid19survey_v0003_20231024")
exceed2values<-filter(values, TABLE_SCHEMA == "EXCEED" & table_name=="covid19survey_v0003_20231024")

exceed2<-select(exceed2, llc_0037_stud_id = LLC_0037_stud_id, hhsize2= s4_7exceed_n1, hhsize3= s4_7exceed_n2, hhsize4= s4_7exceed_n3, hhsize5= s4_7exceed_n4, hhsize6= s4_7exceed_n5, partner1 = s3_13, partner2 = s3_14)

exceed3<-all_dfs_w_labs$exceed_covid19_q2_v0002_20231024
exceed3Labels<-filter(labels, TABLE_SCHEMA == "EXCEED" & table_name =="covid19_q2_v0002_20231024")
exceed3values<-filter(values, TABLE_SCHEMA == "EXCEED" & table_name=="covid19_q2_v0002_20231024")

exceed3<-select(exceed3, llc_0037_stud_id = LLC_0037_stud_id, workcov1 = empstatusnnow, livingwith = livingwith)

exceed<-merge(x=exceed1, y=exceed2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
exceed<-merge(x=exceed, y=exceed3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

exceed<-exceed%>%
  mutate(hhsizecov = case_when(hhsize6==1 ~ 6,
                               hhsize5==1 ~ 5,
                               hhsize4==1 ~ 4,
                               hhsize3==1 ~ 3,
                               hhsize2==1 ~ 2,
                               hhsize2==0 ~ 1,
                               livingwith==1 ~ 2,
                               TRUE ~ NA),
         ChildrenAtHomecov = case_when(ChildrenAtHomecov==0 ~ "no",
                                       ChildrenAtHomecov==1 ~ "yes",
                               TRUE ~ NA),
         partnercov = case_when(partner2 == 14 ~ "single",
                                !is.na(partner2) & partner2<99 ~ "relationship",
                                TRUE ~ NA),
         precovidpartner = case_when(partner1 == 10 ~ "single",
                                !is.na(partner1) & partner1<99 ~ "relationship",
                                TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                    TRUE ~ NA),
         financeworrycov = case_when(financeworrycov == 1 ~ "extremely worried",
                                     financeworrycov == 2 ~ "very worried",
                                     financeworrycov == 3 ~ "somewhat worried",
                                     financeworrycov == 4 ~ "not very worried",
                                     financeworrycov == 5 ~ "not worried",
                                     TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  TRUE ~ NA),
         workcov = case_when(workcov1 == 1 |workcov1 == 2 ~ "self employed",
                             workcov1 == 3 |workcov1 == 4 ~ "employed",
                             workcov1 == 5 ~ "volunteer",
                             workcov1 == 6 ~ "student",
                             workcov1 == 7 ~ "retired",
                             workcov1 == 8 ~ "sick",
                             workcov1 == 9 ~ "at home",
                             workcov1 == 10 ~ "unemployed",
                             workcov1 == 11 ~ "other",
                             workcov == 1|workcov == 2 |workcov == 3 |workcov == 4 ~ "employed",
                             workcov == 5 ~ "apprentice",
                             workcov == 6 ~ "volunteer",
                             workcov == 7 |workcov == 8 ~ "self employed",
                             workcov == 9 ~ "unemployed",
                             workcov == 10 ~ "sick",
                             workcov == 11 ~ "at home",
                             workcov == 12 ~ "student",
                             workcov == 13 ~ "retired",
                             TRUE ~ NA))%>%
         select(-partner1, -partner2, -hhsize2, -hhsize3, -hhsize4, -hhsize5, -hhsize6, -livingwith, -workcov1)
                               
#Bind on
names(Cohort)
names(exceed)

exceed$Cohort<-"Exceed"

exceed$financediffcov<-"Not a question"
exceed$precovidqual<-"Not a question"
exceed$AdultsAtHomecov<-"Not a question"
exceed$qualcov<-"Not a question"
exceed$precovidhhsize<-"Not a question"
exceed$precovidbenefit<-"Not a question"
exceed$precovidAdultsAtHome<-"Not a question"
exceed$precovidChildrenAtHome<-"Not a question"
exceed$financecov<-"Not a question"
exceed$benefitcov<-"Not a question"

Cohort<-rbind(Cohort, exceed)

rm(exceed1, exceed2, exceed3, exceed1Labels, exceed2Labels, exceed3Labels, exceed1values, exceed2values, exceed3values)

#glad####
glad<-all_dfs_w_labs$glad_file2_v0001_20231107
gladLabels<-filter(labels, TABLE_SCHEMA == "GLAD" & table_name =="FILE2_v0001_20231107")
gladvalues<-filter(values, TABLE_SCHEMA == "GLAD" & table_name=="FILE2_v0001_20231107")

glad<-select(glad, llc_0037_stud_id = LLC_0037_stud_id, alevel = demographics_a_levelsas_levels_or_equivalent, degree = demographics_college_or_university_degree, cse = demographics_cses_or_equivalent, nvq = demographics_nvq_or_hnd_or_hnc_or_equivalent, gcse = demographics_o_levelsgcses_or_equivalent, starts_with("employ"), starts_with("highest"))

glad<-glad%>%
  mutate(precovidqual = case_when(degree=="College or university degree"|employment_bachelors_degree_or_equivalent_numeric==1|employment_masters_degree_or_equivalent_numeric==1 |employment_phd_numeric ==1 | employment_postgraduate_degree_or_equivalent_numeric ==1 |highest_education_prepan == "University" | highest_education_x == "University" | highest_education_y == "University/Other professional qualifications" ~ "degree",
                                 alevel=="A levels/AS levels or equivalent"| employment_a_levelsas_levels_or_equivalent_numeric==1 | highest_education_prepan=="A-levels"|highest_education_x == "A-levels" | highest_education_y =="A-levels" ~ "a-level",
                                 nvq =="NVQ or HND or HNC or equivalent" |employment_nvq_or_hnd_or_hnc_or_equivalent_numeric==1|highest_education_prepan == "NVQ"  | highest_education_x == "NVQ" | highest_education_y == "NVQ" ~ "other school",
                                  gcse == "O levels/GCSEs or equivalent" |employment_o_levelsgcses_or_equivalent_numeric==1 |cse == "CSEs or equivalent" |employment_cses_or_equivalent_numeric==1 | highest_education_prepan == "GCSE/CSE"  | highest_education_x == "GCSE/CSE" | highest_education_y == "GCSE/CSE"~ "gcse",
                                  highest_education_y == "No formal qualifications" ~ "none",
                                  TRUE ~ NA),
         precovidbenefit = case_when(employment_receiving_state_income_numeric==1 ~ "yes",
                                     employment_receiving_state_income_numeric==0 ~ "no",
                                     TRUE ~ NA),
         precovidwork = case_when(employment_contract_or_freelance_work_numeric==1 ~ "self employed",
                                  employment_fulltime_employed_numeric == 1 ~ "employed",
                                  employment_parttime_employed_numeric ==1 ~ "employed",
                                  employment_selfemployed_numeric==1 |employment_small_business_owner_numeric ==1 ~ "self employed",
                                  employment_zerohours_contract_numeric == 1 ~ "employed",
                                  employment_unemployed_numeric == 1 ~ "unemployed",
                                  employment_student_gcse_or_a_level_numeric == 1 | employment_student_university_numeric == 1 ~ "student",
                                  employment_stayathome_parent_or_carer_numeric == 1 ~ "at home",
                                  employment_retired_numeric == 1 ~ "retired",
                                  TRUE ~ NA),                                
         workcov = case_when(employment_became_employed_numeric==1 ~ "employed",
                               employment_became_unemployed_numeric == 1 ~ "unemployed",
                               employment_change_numeric == 0  ~ precovidwork,
                               employment_change_numeric == 0  ~ precovidwork,
                             employment_furloughed_or_paid_leave_company_funded_numeric==1 |employment_furloughed_or_paid_leave_government_funded_numeric==1 |employment_paid_leave_furloughed_numeric==1 ~ "employed",
                             TRUE ~ NA))%>%
  select(llc_0037_stud_id, precovidqual, precovidbenefit, precovidwork, workcov)

#Bind on
glad$Cohort<-"GLAD"
glad$feelfinancecov<-"Not a question"
glad$financediffcov<-"Not a question"
glad$ChildrenAtHomecov<-"Not a question"
glad$AdultsAtHomecov<-"Not a question"
glad$hhsizecov<-"Not a question"
glad$qualcov<-"Not a question"
glad$precovidpartner<-"Not a question"
glad$precovidhhsize<-"Not a question"
glad$partnercov<-"Not a question"
glad$precovidfinance<-"Not a question"
glad$precovidAdultsAtHome<-"Not a question"
glad$precovidChildrenAtHome<-"Not a question"
glad$financecov<-"Not a question"
glad$financeworrycov<-"Not a question"
glad$benefitcov<-"Not a question"

Cohort<-rbind(Cohort, glad)

rm(gladLabels, gladvalues)

#mcs####
mcsc1<-all_dfs_w_labs$mcs_covid_w1_v0001_20211101
mcsc1Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="COVID_w1_v0001_20211101")
mcsc1values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="COVID_w1_v0001_20211101")

mcsc1<-select(mcsc1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit= cw1_benefitb_13, benefitcov = cw1_benefitd_8, precovidwork = cw1_econactivityb, workcov = cw1_econactivityd, qualcov = cw1_eduqualdv, precovidfinance = cw1_financialmanb, feelfinancecov = cw1_financialmand, hhsizecov = cw1_hhnum, partnercov = cw1_hhnumwh_1, partnercov1 = cw1_othrela, ChildrenAtHomecov = cw1_numchil)

mcsc2<-all_dfs_w_labs$mcs_covid_w2_v0001_20211101
mcsc2Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="COVID_w2_v0001_20211101")
mcsc2values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="COVID_w2_v0001_20211101")

mcsc2<-select(mcsc2, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit2= cw2_benefitb_13, benefitcov2 = cw2_benefitd_8, precovidwork2 = cw2_econactivityb, workcov2 = cw2_econactivityd, precovidfinance2 = cw2_financialmanb, feelfinancecov2 = cw2_financialmand, hhsizecov2 = cw2_hhnum, partnercov2 = cw2_hhnumwh_1, partnercov21 = cw2_othrela, ChildrenAtHomecov2 = cw2_numchil) 

mcsc3<-all_dfs_w_labs$mcs_covid_w3_v0001_20211101
mcsc3Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="COVID_w3_v0001_20211101")
mcsc3values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="COVID_w3_v0001_20211101")

mcsc3<-select(mcsc3, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3= cw3_benefitb_13, benefitcov3 = cw3_benefitd_8, precovidwork3 = cw3_econactivityb2, workcov3 = cw3_econactivityd, precovidfinance3 = cw3_financialmanb, feelfinancecov3 = cw3_financialmand, hhsizecov3 = cw3_hhnum, partnercov3 = cw3_hhnumwh_1, partnercov31 = cw3_othrela, ChildrenAtHomecov3 = cw3_numchil) 

mcsc<-merge(x=mcsc1, y=mcsc2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
mcsc<-merge(x=mcsc, y=mcsc3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

mcsc<-mcsc%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:31), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3) ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, na.rm=TRUE),
                                       TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3),
         partnercov1 = coalesce(partnercov1,partnercov21, partnercov31),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefit2, precovidbenefit3),
         benefitcov= case_when(!is.na(benefitcov) | !is.na(benefitcov2)|!is.na(benefitcov3) ~ max(benefitcov,benefitcov2, benefitcov3, na.rm=TRUE),
                               TRUE ~ NA),
         precovidwork = coalesce(precovidwork, precovidwork2, precovidwork3),
         workcov = coalesce(workcov, workcov2, workcov3),
         precovidfinance = coalesce(precovidfinance, precovidfinance2, precovidfinance3),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3) ~ max(hhsizecov,hhsizecov2, hhsizecov3, na.rm=TRUE),
                               TRUE ~ NA),
         feelfinancecov =coalesce(feelfinancecov, feelfinancecov2, feelfinancecov3) )

mcsc<-select(mcsc, c(1:12 ))

mcsc<-mcsc%>%
  mutate(precovidbenefit = case_when(precovidbenefit == 2 ~ "yes",
                                     precovidbenefit == 1 ~ "no",
                                     TRUE ~ NA),
         benefitcov = case_when(benefitcov == 2 ~ "yes",
                                benefitcov == 1 ~ "no",
                                TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  precovidwork == 10 ~ "other",
                                  TRUE ~ NA),
         workcov = case_when(workcov == 1 | workcov == 2 | workcov == 3  ~ "employed",
                             workcov == 4 ~ "apprentice",
                             workcov == 6 |workcov == 7 ~ "self employed",
                             workcov == 5 ~ "volunteer",
                             workcov == 8 ~ "unemployed",
                             workcov == 9 ~ "sick",
                             workcov == 10 ~ "at home",
                             workcov == 11 ~ "student",
                             workcov == 12 ~ "retired",
                             workcov == 13 ~ "other",
                             TRUE ~ NA),
         qualcov = case_when(qualcov == 1 ~ "degree",
                             qualcov == 2 ~ "a-level",
                             qualcov == 3 ~ "other school",
                             qualcov == 4 ~ "unknown school",
                             TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                     TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                partnercov1 == 1 ~ "dating",
                                partnercov1==2 &  partnercov == 2 ~ "single",
                                TRUE ~ NA))%>%
  select(-partnercov1)
         
         
mcs7<-all_dfs_w_labs$mcs_mcs7_parent_interview_v0001_20211101
mcs7Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="mcs7_parent_interview_v0001_20211101")
mcs7values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="mcs7_parent_interview_v0001_20211101") 

mcs7<-select(mcs7, llc_0037_stud_id = LLC_0037_stud_id, precovidwork = gpcom100, precovidpartner = gpfcin00, precovidfinance = gpmafi00)
         
mcs6<-all_dfs_w_labs$mcs_mcs6_parent_interview_v0001_2_20211101
mcs6Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="mcs6_parent_interview_v0001_2_20211101")
mcs6values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="mcs6_parent_interview_v0001_2_20211101") 

mcs6<-all_dfs_w_labs$mcs_mcs6_parent_interview_v0001_1_20211101
mcs6Labels<-filter(labels, TABLE_SCHEMA == "MCS" & table_name =="mcs6_parent_interview_v0001_1_20211101")
mcs6values<-filter(values, TABLE_SCHEMA == "MCS" & table_name=="mcs6_parent_interview_v0001_1_20211101") 

mcs6<-select(mcs6, llc_0037_stud_id = LLC_0037_stud_id, degree = fpacqu0a, degree1 = fpacqu0b, degree2 = fpacqu0c, degree3 = fpacqu0d, degree4 = fpacqu0e, alevel = fpacqu0f, gcse = fpacqu0g, cse=fpacqu0h, other = fpacqu0i, precovidbenefit = fpbenh1i, precovidwork1 = fpemps00, precovidpartner1 = fpfcin00, precovidfinance1 = fpmafi00, precovidwork3 = fpnwrk00)  

mcs<-merge(x=mcs7, y=mcs6, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

mcs<-mcs%>%
  mutate(precovidwork = case_when(precovidwork == 1|precovidwork == 4 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "at home",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7|precovidwork == 8 ~ "apprentice",
                                  precovidwork == 9 ~ "student",
                                  precovidwork == 10 ~ "retired",
                                  precovidwork1 == 1 ~ "employed",
                                  precovidwork1 == 2 ~ "self employed",
                                  precovidwork3 == 1 ~ "at home",
                                  precovidwork3 == 2 ~ "employed",
                                  precovidwork3 == 3 ~ "unemployed",
                                  precovidwork3 == 4 ~ "sick",
                                  precovidwork3 == 5| precovidwork3 == 6 | precovidwork3 == 7 ~ "apprentice",
                                  precovidwork3 == 8 ~ "student",
                                  precovidwork3 == 9 ~ "retired",
                                  precovidwork3 == 10 ~ "other",
                                  TRUE ~ NA),
         precovidpartner = case_when(precovidpartner == 1 ~ "separated",
                                     precovidpartner == 2|precovidpartner == 3 ~ "married",
                                     precovidpartner == 4 ~ "single",
                                     precovidpartner == 5|precovidpartner == 8 ~ "divorced",
                                     precovidpartner == 6|precovidpartner == 9 ~ "widowed",
                                     precovidpartner == 7 ~ "civil partner",
                                     precovidpartner1 == 1 ~ "separated",
                                     precovidpartner1 == 2|precovidpartner1 == 3 ~ "married",
                                     precovidpartner1 == 4 ~ "single",
                                     precovidpartner1 == 5|precovidpartner1 == 8 ~ "divorced",
                                     precovidpartner1 == 6|precovidpartner1 == 9 ~ "widowed",
                                     precovidpartner1 == 7 ~ "civil partner",
                                     TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     precovidfinance1 == 1 ~ "comfortable",
                                     precovidfinance1 == 2 ~ "alright",
                                     precovidfinance1 == 3 ~ "getting by",
                                     precovidfinance1 == 4 ~ "quite difficult",
                                     precovidfinance1 == 5 ~ "very difficult",
                                     TRUE ~ NA),
         precovidbenefit = case_when(precovidbenefit == 1 ~ "no",
                                     precovidbenefit == 0 ~ "yes",
                                     TRUE ~ NA),
         precovidqual = case_when(degree == 1 | degree1 == 1|degree2 == 1 |degree3 == 1 |degree4 == 1  ~ "degree",
                                  alevel == 1 ~ "a-level",
                                  gcse== 1 ~ "gcse",
                                  cse==1 ~ "gcse",
                                  other ==1 ~ "other",
                                  TRUE ~ NA))%>%
           select(-precovidwork1, -precovidwork3, -precovidpartner1, -precovidfinance1, -degree, -degree1, -degree2, -degree3, -degree4, -alevel, -gcse, -cse, -other)

mcs<-merge(x=mcsc, y=mcs, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)  
mcs<-mcs%>%
  mutate(precovidbenefit = coalesce(precovidbenefit.x, precovidbenefit.y),
         precovidwork = coalesce(precovidwork.x, precovidwork.y),
         precovidfinance = coalesce(precovidfinance.x, precovidfinance.y))%>%
  select(-precovidbenefit.x, -precovidbenefit.y, -precovidwork.x, -precovidwork.y, -precovidfinance.x, -precovidfinance.y)

#bind on
mcs$Cohort<-"mcs"
mcs$financediffcov<-"Not a question"
mcs$precovidhhsize<-"Not a question"
mcs$precovidAdultsAtHome<-"Not a question"
mcs$AdultsAtHomecov<-"Not a question"
mcs$precovidChildrenAtHome<-"Not a question"
mcs$financecov<-"Not a question"
mcs$financeworrycov<-"Not a question"

names(mcs)
names(Cohort)

Cohort<-rbind(Cohort, mcs)

rm(mcs1, mcs6, mcs7, mcsc1, mcsc2, mcsc3, mcsc1Labels, mcsc2Labels,mcsc3Labels,mcs1Labels,mcs6Labels,mcs7Labels, mcsc1values, mcsc2values, mcsc3values, mcs1values, mcs6values, mcs7values)

#ncds58####
ncdsc1<-all_dfs_w_labs$ncds58_covid_w1_v0001_20211101
ncdsc1Labels<-filter(labels, TABLE_SCHEMA == "NCDS58" & table_name =="COVID_w1_v0001_20211101")
ncdsc1values<-filter(values, TABLE_SCHEMA == "NCDS58" & table_name=="COVID_w1_v0001_20211101") 

ncdsc1<-select(ncdsc1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit= cw1_benefitb_13, benefitcov = cw1_benefitd_8, precovidwork = cw1_econactivityb, workcov = cw1_econactivityd, qualcov = cw1_eduqualdv, precovidfinance = cw1_financialmanb, feelfinancecov = cw1_financialmand, hhsizecov = cw1_hhnum, partnercov = cw1_hhnumwh_1, partnercov1 = cw1_othrela, ChildrenAtHomecov = cw1_numchil)

ncdsc2<-all_dfs_w_labs$ncds58_covid_w2_v0001_20211101
ncdsc2Labels<-filter(labels, TABLE_SCHEMA == "NCDS58" & table_name =="COVID_w2_v0001_20211101")
ncdsc2values<-filter(values, TABLE_SCHEMA == "NCDS58" & table_name=="COVID_w2_v0001_20211101") 

ncdsc2<-select(ncdsc2, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit2= cw2_benefitb_13, benefitcov2 = cw2_benefitd_8, precovidwork2 = cw2_econactivityb, workcov2 = cw2_econactivityd, precovidfinance2 = cw2_financialmanb, feelfinancecov2 = cw2_financialmand, hhsizecov2 = cw2_hhnum, partnercov2 = cw2_hhnumwh_1, partnercov12 = cw2_othrela, ChildrenAtHomecov2 = cw2_numchil)

ncdsc3<-all_dfs_w_labs$ncds58_covid_w3_v0001_20211101
ncdsc3Labels<-filter(labels, TABLE_SCHEMA == "NCDS58" & table_name =="COVID_w3_v0001_20211101")
ncdsc3values<-filter(values, TABLE_SCHEMA == "NCDS58" & table_name=="COVID_w3_v0001_20211101") 

ncdsc3<-select(ncdsc3, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3= cw3_benefitb_13, benefitcov3 = cw3_benefitd_8, workcov3 = cw3_econactivityd, precovidfinance3 = cw3_financialmanb, feelfinancecov3 = cw3_financialmand, hhsizecov3 = cw3_hhnum, partnercov3 = cw3_hhnumwh_1, partnercov13 = cw3_othrela, ChildrenAtHomecov3 = cw3_numchil)

ncdsc<-merge(x=ncdsc1, y=ncdsc2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
ncdsc<-merge(x=ncdsc, y=ncdsc3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

ncdsc<-ncdsc%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:30), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3) ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, na.rm=TRUE),
                                       TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3),
         partnercov1 = coalesce(partnercov1,partnercov12, partnercov13),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefit2, precovidbenefit3),
         benefitcov= case_when(!is.na(benefitcov) | !is.na(benefitcov2)|!is.na(benefitcov3) ~ max(benefitcov,benefitcov2, benefitcov3, na.rm=TRUE),
                               TRUE ~ NA),
         precovidwork = coalesce(precovidwork, precovidwork2),
         workcov = coalesce(workcov, workcov2, workcov3),
         precovidfinance = coalesce(precovidfinance, precovidfinance2, precovidfinance3),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3) ~ max(hhsizecov,hhsizecov2, hhsizecov3, na.rm=TRUE),
                               TRUE ~ NA),
         feelfinancecov =coalesce(feelfinancecov, feelfinancecov2, feelfinancecov3))

ncdsc<-select(ncdsc, c(1:12 ))

ncdsc<-ncdsc%>%
  mutate(precovidbenefit = case_when(precovidbenefit == 2 ~ "yes",
                                     precovidbenefit == 1 ~ "no",
                                     TRUE ~ NA),
         benefitcov = case_when(benefitcov == 2 ~ "yes",
                                benefitcov == 1 ~ "no",
                                TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  precovidwork == 10 ~ "other",
                                  TRUE ~ NA),
         workcov = case_when(workcov == 1 | workcov == 2 | workcov == 3  ~ "employed",
                             workcov == 4 ~ "apprentice",
                             workcov == 6 |workcov == 7 ~ "self employed",
                             workcov == 5 ~ "volunteer",
                             workcov == 8 ~ "unemployed",
                             workcov == 9 ~ "sick",
                             workcov == 10 ~ "at home",
                             workcov == 11 ~ "student",
                             workcov == 12 ~ "retired",
                             workcov == 13 ~ "other",
                             TRUE ~ NA),
         qualcov = case_when(qualcov == 1 ~ "degree",
                             qualcov == 2 ~ "a-level",
                             qualcov == 3 ~ "other school",
                             qualcov == 4 ~ "unknown school",
                             TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                    TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                partnercov1 == 1 ~ "dating",
                                partnercov1==2 &  partnercov == 2 ~ "single",
                                TRUE ~ NA))%>%
  select(-partnercov1)

ncdsdem<-all_dfs_w_labs$ncds58_basic_demographic_v0001_20211101
ncdsdemLabels<-filter(labels, TABLE_SCHEMA == "NCDS58" & table_name =="basic_demographic_v0001_20211101")
ncdsdemvalues<-filter(values, TABLE_SCHEMA == "NCDS58" & table_name=="basic_demographic_v0001_20211101") 

ncdsdem<-select(ncdsdem, llc_0037_stud_id = LLC_0037_stud_id, precovidwork = nd9ecact, precovidqual = nd9hnvq, precovidhhsize = nd9hsize, precovidpartner = nd9partp)

ncdsdem<-ncdsdem%>%
  mutate(precovidwork = case_when(precovidwork == 1|precovidwork == 2 ~ "employed",
                                  precovidwork == 3 | precovidwork == 4~ "self employed",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "student",
                                  precovidwork == 7 ~ "apprentice",
                                  precovidwork == 8|precovidwork == 9 ~ "sick",
                                  precovidwork == 10 ~ "at home",
                                  precovidwork == 11~ "retired",
                                  precovidwork == 12 ~ "other",
                                  TRUE ~ NA),
         precovidqual = case_when(precovidqual == 0~ "none",
                                  precovidqual == 1 |precovidqual == 2~ "gcse",
                                  precovidqual == 3~ "a-level",
                                  precovidqual == 4|precovidqual == 5~ "degree",
                                  TRUE ~ NA),
         precovidpartner = case_when(precovidpartner == 1 ~ "married",
                                     precovidpartner == 2 ~ "civil partner",
                                     precovidpartner == 3 ~ "cohabiting",
                                     precovidpartner == -1 ~ "no cohabiting partner",
                                     TRUE ~ NA))

ncds<-merge(x=ncdsc, y=ncdsdem, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
names(ncds)

ncds<-ncds%>%
  mutate(precovidwork = coalesce(precovidwork.x, precovidwork.y))%>%
  select(-precovidwork.x, -precovidwork.y)

ncds$Cohort<-"ncds"
sort(names(Cohort))
sort(names(ncds))

ncds$financecov<-"Not a question"
ncds$financediffcov<-"Not a question"
ncds$financeworrycov<-"Not a question"
ncds$precovidAdultsAtHome<-"Not a question"
ncds$precovidChildrenAtHome<-"Not a question"
ncds$precovidAdultsAtHome<-"Not a question"
ncds$AdultsAtHomecov<-"Not a question"

Cohort<-rbind(Cohort, ncds)

rm(ncdsc, ncdsc2, ncdsc3, ncdsdem, ncdsc1Labels, ncdsc2Labels, ncdsc3Labels, ncdsdemLabels, ncdsc1values, ncdsc2values, ncdsc3values, ncdsdemvalues)

#nextsteps####
nextc1<-all_dfs_w_labs$nextstep_covid_w1_v0001_20211101
nextc1Labels<-filter(labels, TABLE_SCHEMA == "NEXTSTEP" & table_name =="COVID_w1_v0001_20211101")
nextc1values<-filter(values, TABLE_SCHEMA == "NEXTSTEP" & table_name=="COVID_w1_v0001_20211101") 

nextc1<-select(nextc1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit= cw1_benefitb_13, benefitcov = cw1_benefitd_8, precovidwork = cw1_econactivityb, workcov = cw1_econactivityd, qualcov = cw1_eduqualdv, precovidfinance = cw1_financialmanb, feelfinancecov = cw1_financialmand, hhsizecov = cw1_hhnum, partnercov = cw1_hhnumwh_1, partnercov1 = cw1_othrela, ChildrenAtHomecov = cw1_numchil)

nextc2<-all_dfs_w_labs$nextstep_covid_w2_v0001_20211101
nextc2Labels<-filter(labels, TABLE_SCHEMA == "NEXTSTEP" & table_name =="COVID_w2_v0001_20211101")
nextc2values<-filter(values, TABLE_SCHEMA == "NEXTSTEP" & table_name=="COVID_w2_v0001_20211101") 

nextc2<-select(nextc2, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit2= cw2_benefitb_13, benefitcov2 = cw2_benefitd_8, precovidwork2 = cw2_econactivityb, workcov2 = cw2_econactivityd, precovidfinance2 = cw2_financialmanb, feelfinancecov2 = cw2_financialmand, hhsizecov2 = cw2_hhnum, partnercov2 = cw2_hhnumwh_1, partnercov12 = cw2_othrela, ChildrenAtHomecov2 = cw2_numchil)

nextc3<-all_dfs_w_labs$nextstep_covid_w3_v0001_20211101
nextc3Labels<-filter(labels, TABLE_SCHEMA == "NEXTSTEP" & table_name =="COVID_w3_v0001_20211101")
nextc3values<-filter(values, TABLE_SCHEMA == "NEXTSTEP" & table_name=="COVID_w3_v0001_20211101") 

nextc3<-select(nextc3, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3= cw3_benefitb_13, benefitcov3 = cw3_benefitd_8, workcov3 = cw3_econactivityd, precovidfinance3 = cw3_financialmanb, feelfinancecov3 = cw3_financialmand, hhsizecov3 = cw3_hhnum, partnercov3 = cw3_hhnumwh_1, partnercov13 = cw3_othrela, ChildrenAtHomecov3 = cw3_numchil)

nextc<-merge(x=nextc1, y=nextc2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
nextc<-merge(x=nextc, y=nextc3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

nextc<-nextc%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:30), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3) ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, na.rm=TRUE),
                                       TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3),
         partnercov1 = coalesce(partnercov1,partnercov12, partnercov13),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefit2, precovidbenefit3),
         benefitcov= case_when(!is.na(benefitcov) | !is.na(benefitcov2)|!is.na(benefitcov3) ~ max(benefitcov,benefitcov2, benefitcov3, na.rm=TRUE),
                               TRUE ~ NA),
         precovidwork = coalesce(precovidwork, precovidwork2),
         workcov = coalesce(workcov, workcov2, workcov3),
         precovidfinance = coalesce(precovidfinance, precovidfinance2, precovidfinance3),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3) ~ max(hhsizecov,hhsizecov2, hhsizecov3, na.rm=TRUE),
                               TRUE ~ NA),
         feelfinancecov =coalesce(feelfinancecov, feelfinancecov2, feelfinancecov3))

nextc<-select(nextc, c(1:12 ))

nextc<-nextc%>%
  mutate(precovidbenefit = case_when(precovidbenefit == 2 ~ "yes",
                                     precovidbenefit == 1 ~ "no",
                                     TRUE ~ NA),
         benefitcov = case_when(benefitcov == 2 ~ "yes",
                                benefitcov == 1 ~ "no",
                                TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  precovidwork == 10 ~ "other",
                                  TRUE ~ NA),
         workcov = case_when(workcov == 1 | workcov == 2 | workcov == 3  ~ "employed",
                             workcov == 4 ~ "apprentice",
                             workcov == 6 |workcov == 7 ~ "self employed",
                             workcov == 5 ~ "volunteer",
                             workcov == 8 ~ "unemployed",
                             workcov == 9 ~ "sick",
                             workcov == 10 ~ "at home",
                             workcov == 11 ~ "student",
                             workcov == 12 ~ "retired",
                             workcov == 13 ~ "other",
                             TRUE ~ NA),
         qualcov = case_when(qualcov == 1 ~ "degree",
                             qualcov == 2 ~ "a-level",
                             qualcov == 3 ~ "other school",
                             qualcov == 4 ~ "unknown school",
                             TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                    TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                partnercov1 == 1 ~ "dating",
                                partnercov1==2 &  partnercov == 2 ~ "single",
                                TRUE ~ NA))%>%
  select(-partnercov1)

nextdem<-all_dfs_w_labs$nextstep_basic_demographic_data_v0001_20211101
nextdemLabels<-filter(labels, TABLE_SCHEMA == "NEXTSTEP" & table_name =="basic_demographic_data_v0001_20211101")
nextdemvalues<-filter(values, TABLE_SCHEMA == "NEXTSTEP" & table_name=="basic_demographic_data_v0001_20211101") 

nextdem<-select(nextdem, llc_0037_stud_id = LLC_0037_stud_id, precovidwork = w8dactivityc, precovidChildrenAtHome = w8anychpres, precovidpartner = w8crnowma, precovidqual = w8dhanvqh, precovidhhsize = w8dhsize, precovidwork1 = w8dwrk, precovidpartner1 = w8nrany, precovidfinance = w8qmafi)

nextdem<-nextdem%>%
  mutate(precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "unemployed",
                                  precovidwork == 5 ~ "student",
                                  precovidwork == 6 | precovidwork == 7 ~ "apprentice",
                                  precovidwork == 8 ~ "sick",
                                  precovidwork == 9 ~ "at home",
                                  precovidwork == 10 ~ "other",
                                  precovidwork1 == 1 ~ "employed",
                                  precovidwork1 == 2 ~ "unemployed",
                                  TRUE ~ NA),
         precovidChildrenAtHome = case_when(precovidChildrenAtHome == 0 ~ "no",
                                            precovidChildrenAtHome == 1 ~ "yes",
                                            TRUE ~ NA),
         precovidpartner = case_when(precovidpartner == 1 ~ "married",
                                     precovidpartner == 2 ~ "civil partner",
                                     precovidpartner == 3 | precovidpartner1 == 1 ~ "cohabiting",
                                     precovidpartner == -1 ~ "no cohabiting partner",
                                     precovidpartner1 == 2 ~ "no cohabiting partner",
                                     TRUE ~ NA),
         precovidqual = case_when(precovidqual == 96~ "none",
                                  precovidqual == 95~ "other",
                                  precovidqual == 1 |precovidqual == 2~ "gcse",
                                  precovidqual == 3~ "a-level",
                                  precovidqual == 4|precovidqual == 5~ "degree",
                                  TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA))%>%
  select(-precovidwork1, -precovidpartner1)

nextstep<-merge(x=nextc, y=nextdem, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
nextstep<-nextstep%>%
  mutate(precovidfinance = coalesce(precovidfinance.x, precovidfinance.y),
         precovidwork = coalesce(precovidwork.x, precovidwork.y))%>%
  select(-precovidwork.x, -precovidwork.y, -precovidfinance.x, -precovidfinance.y)

#bind on
sort(names(Cohort))
sort(names(nextstep))

nextstep$Cohort<-"Nextstep"
nextstep$financecov<-"Not a question"
nextstep$financediffcov<-"Not a question"
nextstep$financeworrycov<-"Not a question"
nextstep$financecov<-"Not a question"
nextstep$financecov<-"Not a question"
nextstep$AdultsAtHomecov<-"Not a question"
nextstep$precovidAdultsAtHome<-"Not a question"

Cohort<-rbind(Cohort, nextstep)

rm(nextc, nextc1, nextc2, nextc3, nextdem, nextc1Labels, nextc2Labels, nextc3Labels, nextdemLabels, nextc1values, nextc2values, nextc3values, nextdemvalues)

#nihrbio####
nihr<-all_dfs_w_labs$nihrbio_coping_bioresource_v0001_20210719
nihrLabels<-filter(labels, TABLE_SCHEMA == "NIHRBIO_COPING" & table_name =="Bioresource_v0001_20210719")
nihrvalues<-filter(values, TABLE_SCHEMA == "NIHRBIO_COPING" & table_name=="Bioresource_v0001_20210719") 

nihr<-select(nihr, llc_0037_stud_id = LLC_0037_stud_id, alevel = demographics_a_levelsas_levels_or_equivalent, degree = demographics_college_or_university_degree, cse = demographics_cses_or_equivalent, nvq = demographics_nvq_or_hnd_or_hnc_or_equivalent, gcse = demographics_o_levelsgcses_or_equivalent, starts_with("employ"), starts_with("highest"))

nihr<-nihr%>%
  mutate(precovidqual = case_when(degree=="College or university degree"|employment_bachelors_degree_or_equivalent_numeric==1|employment_masters_degree_or_equivalent_numeric==1 |employment_phd_numeric ==1 | employment_postgraduate_degree_or_equivalent_numeric ==1 |highest_education_prepan == "University" | highest_education == "University"  ~ "degree",
                                  alevel=="A levels/AS levels or equivalent"| employment_a_levelsas_levels_or_equivalent_numeric==1 | highest_education_prepan=="A-levels"|highest_education == "A-levels"  ~ "a-level",
                                  nvq =="NVQ or HND or HNC or equivalent" |employment_nvq_or_hnd_or_hnc_or_equivalent_numeric==1|highest_education_prepan == "NVQ"  | highest_education == "NVQ" ~ "other school",
                                  gcse == "O levels/GCSEs or equivalent" |employment_o_levelsgcses_or_equivalent_numeric==1 |cse == "CSEs or equivalent" |employment_cses_or_equivalent_numeric==1 | highest_education_prepan == "GCSE/CSE"  | highest_education == "GCSE/CSE"~ "gcse",
                                  TRUE ~ NA),
         precovidbenefit = case_when(employment_receiving_state_income_numeric==1 ~ "yes",
                                     employment_receiving_state_income_numeric==0 ~ "no",
                                     TRUE ~ NA),
         precovidwork = case_when(employment_contract_or_freelance_work_numeric==1 ~ "self employed",
                                  employment_fulltime_employed_numeric == 1 ~ "employed",
                                  employment_parttime_employed_numeric ==1 ~ "employed",
                                  employment_retired_numeric == 1 ~ "retired",
                                  employment_selfemployed_numeric==1 |employment_small_business_owner_numeric ==1 ~ "self employed",
                                  employment_stayathome_parent_or_carer_numeric == 1 ~ "at home",
                                  employment_student_gcse_or_a_level_numeric == 1 | employment_student_university_numeric == 1 ~ "student",
                                  employment_unemployed_numeric == 1 ~ "unemployed",
                                  employment_zerohours_contract_numeric == 1 ~ "employed",
                                  TRUE ~ NA),                                
         workcov = case_when(employment_became_employed_numeric==1 ~ "employed",
                             employment_became_unemployed_numeric == 1 ~ "unemployed",
                             employment_change_numeric == 0 & precovidwork=="unemployed" ~ "unemployed",
                             employment_change_numeric == 0 & precovidwork=="employed" ~ "employed",
                             employment_furloughed_or_paid_leave_company_funded_numeric==1 |employment_furloughed_or_paid_leave_government_funded_numeric==1 |employment_paid_leave_furloughed_numeric==1 ~ "employed",
                             TRUE ~ NA))%>%
  select(llc_0037_stud_id, precovidqual, precovidbenefit, precovidwork, workcov)

#Bind on
nihr$Cohort<-"nihr"
nihr$feelfinancecov<-"Not a question"
nihr$financediffcov<-"Not a question"
nihr$ChildrenAtHomecov<-"Not a question"
nihr$AdultsAtHomecov<-"Not a question"
nihr$hhsizecov<-"Not a question"
nihr$qualcov<-"Not a question"
nihr$precovidpartner<-"Not a question"
nihr$precovidhhsize<-"Not a question"
nihr$partnercov<-"Not a question"
nihr$precovidfinance<-"Not a question"
nihr$precovidAdultsAtHome<-"Not a question"
nihr$precovidChildrenAtHome<-"Not a question"
nihr$financecov<-"Not a question"
nihr$financeworrycov<-"Not a question"
nihr$benefitcov<-"Not a question"

Cohort<-rbind(Cohort, nihr)

rm(nihrLabels, nihrvalues)

#nhsds46####
NSHDC1<-all_dfs_w_labs$nshd46_covidw1webpostal_v0001_20211101
NSHDC1Labels<-filter(labels, TABLE_SCHEMA == "NSHD46" & table_name =="COVIDW1WEBPOSTAL_v0001_20211101")
NSHDC1values<-filter(values, TABLE_SCHEMA == "NSHD46" & table_name=="COVIDW1WEBPOSTAL_v0001_20211101") 

NSHDC1<-select(NSHDC1, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit= cw1_benefitb_13, benefitcov = cw1_benefitd_8, precovidwork = cw1_econactivityb, workcov = cw1_econactivityd, precovidfinance = cw1_financialmanb, feelfinancecov = cw1_financialmand, hhsizecov = cw1_hhnum, partnercov = cw1_hhnumwh_1, partnercov1 = cw1_othrela, ChildrenAtHomecov = cw1_numchil)

NSHDC2<-all_dfs_w_labs$nshd46_covidw2webpostal_v0001_20211101
NSHDC2Labels<-filter(labels, TABLE_SCHEMA == "NSHD46" & table_name =="COVIDW2WEBPOSTAL_v0001_20211101")
NSHDC2values<-filter(values, TABLE_SCHEMA == "NSHD46" & table_name=="COVIDW2WEBPOSTAL_v0001_20211101") 

NSHDC2<-select(NSHDC2, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit2= cw2_benefitb_13, benefitcov2 = cw2_benefitd_8, precovidwork2 = cw2_econactivityb, workcov2 = cw2_econactivityd, precovidfinance2 = cw2_financialmanb, feelfinancecov2 = cw2_financialmand, hhsizecov2 = cw2_hhnum, partnercov2 = cw2_hhnumwh_1, partnercov12 = cw2_othrela, ChildrenAtHomecov2 = cw2_numchil)

NSHDC3<-all_dfs_w_labs$nshd46_covidw3web_v0001_20211101
NSHDC3Labels<-filter(labels, TABLE_SCHEMA == "NSHD46" & table_name =="COVIDW3WEB_v0001_20211101")
NSHDC3values<-filter(values, TABLE_SCHEMA == "NSHD46" & table_name=="COVIDW3WEB_v0001_20211101") 

NSHDC3<-select(NSHDC3, llc_0037_stud_id = LLC_0037_stud_id, benefitcov3 = cw3_benefitd_8, workcov3 = cw3_econactivityd, precovidfinance3 = cw3_financialmanb, feelfinancecov3 = cw3_financialmand, hhsizecov3 = cw3_hhnum, partnercov3 = cw3_hhnumwh_1, partnercov13 = cw3_othrela, ChildrenAtHomecov3 = cw3_numchil)

NSHDC<-merge(x=NSHDC1, y=NSHDC2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
NSHDC<-merge(x=NSHDC, y=NSHDC3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

NSHDC<-NSHDC%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:28), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3) ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, na.rm=TRUE),
                                       TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3),
         partnercov1 = coalesce(partnercov1,partnercov12, partnercov13),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefit2),
         benefitcov= case_when(!is.na(benefitcov) | !is.na(benefitcov2)|!is.na(benefitcov3) ~ max(benefitcov,benefitcov2, benefitcov3, na.rm=TRUE),
                               TRUE ~ NA),
         precovidwork = coalesce(precovidwork, precovidwork2),
         workcov = coalesce(workcov, workcov2, workcov3),
         precovidfinance = coalesce(precovidfinance, precovidfinance2),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3) ~ max(hhsizecov,hhsizecov2, hhsizecov3, na.rm=TRUE),
                               TRUE ~ NA),
         feelfinancecov =coalesce(feelfinancecov, feelfinancecov2, feelfinancecov3))

NSHDC<-select(NSHDC, c(1:11))

NSHDC<-NSHDC%>%
  mutate(precovidbenefit = case_when(precovidbenefit ==2 ~ "yes",
                                     precovidbenefit == 1 ~ "no",
                                     TRUE ~ NA),
         benefitcov = case_when(benefitcov == 2 ~ "yes",
                                benefitcov == 1 ~ "no",
                                TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "employed",
                                  precovidwork == 2 ~ "self employed",
                                  precovidwork == 3 ~ "volunteer",
                                  precovidwork == 4 ~ "apprentice",
                                  precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "sick",
                                  precovidwork == 7 ~ "at home",
                                  precovidwork == 8 ~ "student",
                                  precovidwork == 9 ~ "retired",
                                  precovidwork == 10 ~ "other",
                                  TRUE ~ NA),
         workcov = case_when(workcov == 1 | workcov == 2 | workcov == 3  ~ "employed",
                             workcov == 4 ~ "apprentice",
                             workcov == 6 |workcov == 7 ~ "self employed",
                             workcov == 5 ~ "volunteer",
                             workcov == 8 ~ "unemployed",
                             workcov == 9 ~ "sick",
                             workcov == 10 ~ "at home",
                             workcov == 11 ~ "student",
                             workcov == 12 ~ "retired",
                             workcov == 13 ~ "other",
                             TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov == 1 ~ "much worse",
                                    feelfinancecov == 2 ~ "a little worse",
                                    feelfinancecov == 3 ~ "the same",
                                    feelfinancecov == 4 ~ "a little better",
                                    feelfinancecov == 5 ~ "much better",
                                    TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                partnercov1 == 1 ~ "dating",
                                partnercov==2 & partnercov1==2 ~ "single",
                                TRUE ~ NA))%>%
  select(-partnercov1)

NSHDdem<-all_dfs_w_labs$nshd46_sociodemographics_v0001_20211101
NSHDdemLabels<-filter(labels, TABLE_SCHEMA == "NSHD46" & table_name =="SOCIODEMOGRAPHICS_v0001_20211101")
NSHDdemvalues<-filter(values, TABLE_SCHEMA == "NSHD46" & table_name=="SOCIODEMOGRAPHICS_v0001_20211101") 

NSHDdem<-select(NSHDdem, llc_0037_stud_id = LLC_0037_stud_id, precovidqual = lhqr)
NSHDdem<-NSHDdem%>%
  mutate(precovidqual = case_when(precovidqual == 0 ~ "none",
                                  precovidqual == 1~ "other", 
                                  precovidqual == 2 ~ "other school",
                                  precovidqual == 3 ~ "gcse",
                                  precovidqual == 4 | precovidqual == 5 ~ "a-level",
                                 precovidqual == 6 |precovidqual == 7 |precovidqual == 8  ~ "degree",
                                  TRUE ~ NA))

NSHD<-merge(x=NSHDC, y=NSHDdem, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

#bind on
NSHD$Cohort<-"NSHD"
NSHD$financecov<-"Not a question"
NSHD$financediffcov<-"Not a question"
NSHD$financeworrycov<-"Not a question"
NSHD$precovidAdultsAtHome<-"Not a question"
NSHD$precovidChildrenAtHome<-"Not a question"
NSHD$precovidhhsize<-"Not a question"
NSHD$precovidpartner<-"Not a question"
NSHD$qualcov<-"Not a question"
NSHD$AdultsAtHomecov<-"Not a question"

sort(names(NSHD))
sort(names(Cohort))

Cohort<-rbind(Cohort, NSHD)

rm(NSHDC, NSHDC1, NSHDC2, NSHDC3, NSHDdem, NSHDC1Labels, NSHDC2Labels, NSHDC3Labels, NSHDdemLabels, NSHDC1values, NSHDC2values, NSHDC3values, NSHDdemvalues)

#sabre####
sabre<-all_dfs_w_labs$sabre_sociodemographic_visit3_v0001_20211101
sabreLabels<-filter(labels, TABLE_SCHEMA == "SABRE" & table_name =="sociodemographic_visit3_v0001_20211101")
sabrevalues<-filter(values, TABLE_SCHEMA == "SABRE" & table_name=="sociodemographic_visit3_v0001_20211101") 

#teds####
tedsC1<-all_dfs_w_labs$teds_teds_21yr_twin_covid_phase1_v0002_20250206
tedsC1Labels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_21yr_twin_covid_phase1_v0002_20250206")
tedsC1values<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_21yr_twin_covid_phase1_v0002_20250206") 

tedsC1<-select(tedsC1, llc_0037_stud_id = LLC_0037_stud_id, hhsizecov = ucv1back11, partnercov = ucv1back2a1, ChildrenAtHomecov = ucv1back2f1, student = ucv1edu11, employed = ucv1emp11, financeworrycov = ucv1lfst121)

tedsC2<-all_dfs_w_labs$teds_teds_21yr_twin_covid_phase2_v0002_20250206
tedsC2Labels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_21yr_twin_covid_phase2_v0002_20250206")
tedsC2values<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_21yr_twin_covid_phase2_v0002_20250206") 

tedsC2<-select(tedsC2, llc_0037_stud_id = LLC_0037_stud_id, hhsizecov2 = ucv2back11, partnercov2 = ucv2back2a1, ChildrenAtHomecov2 = ucv2back2f1, student2 = ucv2edu11, workcov2 = ucv2emp1a1, financeworrycov2 = ucv2lfst121)

tedsC3<-all_dfs_w_labs$teds_teds_21yr_twin_covid_phase3_v0002_20250206
tedsC3Labels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_21yr_twin_covid_phase3_v0002_20250206")
tedsC3values<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_21yr_twin_covid_phase3_v0002_20250206") 

tedsC3<-select(tedsC3, llc_0037_stud_id = LLC_0037_stud_id, hhsizecov3 = ucv3back11, partnercov3 = ucv3back2a1, ChildrenAtHomecov3 = ucv3back2f1, student3 = ucv3edu11, workcov3 = ucv3emp1a1, financeworrycov3 = ucv3lfst121)

tedsC4<-all_dfs_w_labs$teds_teds_21yr_twin_covid_phase4_v0002_20250206
tedsC4Labels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_21yr_twin_covid_phase4_v0002_20250206")
tedsC4values<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_21yr_twin_covid_phase4_v0002_20250206") 

tedsC4<-select(tedsC4, llc_0037_stud_id = LLC_0037_stud_id, hhsizecov4 = ucv4back11, partnercov4 = ucv4back2a1, ChildrenAtHomecov4 = ucv4back2f1, student4 = ucv4edu11, workcov4 = ucv4emp1a1, financeworrycov4 = ucv4lfst121)

tedsc<-merge(x=tedsC1, y=tedsC2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
tedsc<-merge(x=tedsc, y=tedsC3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
tedsc<-merge(x=tedsc, y=tedsC4, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

tedsc<-tedsc%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:24), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(!is.na(ChildrenAtHomecov) | !is.na(ChildrenAtHomecov2)|!is.na(ChildrenAtHomecov3)|!is.na(ChildrenAtHomecov4)  ~ max(ChildrenAtHomecov,ChildrenAtHomecov2, ChildrenAtHomecov3, ChildrenAtHomecov4, na.rm=TRUE),
                                       TRUE ~ NA),
         hhsizecov = case_when(!is.na(hhsizecov) | !is.na(hhsizecov2)|!is.na(hhsizecov3)|!is.na(hhsizecov4) ~ max(hhsizecov,hhsizecov2, hhsizecov3, hhsizecov4, na.rm=TRUE),
                               TRUE ~ NA),
         partnercov = coalesce(partnercov,partnercov2, partnercov3, partnercov4),
         workcov = case_when(employed == 1 ~ "employed",
                              employed == 0 ~ "unemployed",
                             student == 1 ~ "student",
                             workcov2 == 1|workcov2 == 2|workcov2 == 3|workcov2 == 5|workcov2 == 6 ~ "in work",
                             workcov2 == 4 | workcov2 == 7 ~ "unemployed",
                             student2 == 1 ~ "student",
                             workcov3 == 1|workcov3 == 2|workcov3 == 3|workcov3 == 5|workcov3 == 6 ~ "in work",
                             workcov3 == 4 | workcov3 == 7 ~ "unemployed",
                             student3 == 1 ~ "student",
                             workcov4 == 1|workcov4 == 2|workcov4 == 3|workcov4 == 5|workcov4 == 6 ~ "in work",
                             workcov4 == 4 | workcov4 == 7 ~ "unemployed",
                             student4 == 1 ~ "student",
                             TRUE ~ NA),
         financeworrycov = coalesce(financeworrycov,financeworrycov2, financeworrycov3, financeworrycov4),
         financeworrycov = case_when(financeworrycov == 0 ~ "not worried",
                                     financeworrycov == 1 ~ "not very worried",
                                     financeworrycov == 2 ~ "somewhat worried",
                                     financeworrycov == 3 ~ "very worried",
                                     financeworrycov == 4 ~ "extremely worried",
                                     TRUE ~ NA),
         ChildrenAtHomecov = case_when(ChildrenAtHomecov ==1 ~ "yes",
                                       ChildrenAtHomecov ==0 ~ "no",
                                       TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~ "cohabit/married",
                                TRUE ~ NA))%>%
  select(-ChildrenAtHomecov2, -ChildrenAtHomecov3, -ChildrenAtHomecov4, -financeworrycov2, -financeworrycov3, -financeworrycov4, -hhsizecov2, -hhsizecov3, -hhsizecov4, -partnercov2, -partnercov3, -partnercov4, -student, -student2, -student3, -student4, -workcov2, -workcov3, -workcov4, -employed)

tedsbase<-all_dfs_w_labs$teds_teds_background_v0002_20250206
tedsbaseLabels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_background_v0002_20250206")
tedsbasevalues<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_background_v0002_20250206") 

tedsphase1<-all_dfs_w_labs$teds_teds_21yr_twin_phase1_qnr_v0002_20250206
tedsphase1Labels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_21yr_twin_phase1_qnr_v0002_20250206")
tedsphase1values<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_21yr_twin_phase1_qnr_v0002_20250206") 

tedsphase1<-select(tedsphase1, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner = u1crelst1, precovidhhsize = u1clivs11, precovidqual = u1ccqual1, precovidwork = u1cstatus1, precovidfinance = u1cfina21)

tedsmhq<-all_dfs_w_labs$teds_teds_26yr_mhq_v0002_20250206
tedsmhqLabels<-filter(labels, TABLE_SCHEMA == "TEDS" & table_name =="TEDS_26yr_mhq_v0002_20250206")
tedsmhqvalues<-filter(values, TABLE_SCHEMA == "TEDS" & table_name=="TEDS_26yr_mhq_v0002_20250206") 

tedsmhq<-select(tedsmhq, llc_0037_stud_id = LLC_0037_stud_id, postcovidbenefit = zmhbenf1, postcovidwork = zmhempst1, postcovidqual = zmhhqual1, postcovidpartner = zmhrelst1)

tedsphase1<-tedsphase1%>%
  mutate(precovidpartner = case_when(precovidpartner ==1 ~ "single",
                                     precovidpartner ==2 |precovidpartner ==3 ~ "dating",
                                     precovidpartner ==4 ~ "cohabiting",
                                     precovidpartner ==5 ~ "married",
                                     precovidpartner ==6 ~ "divorced/widowed/separated",
                                     precovidhhsize == 1 ~ "cohabiting", 
                                     TRUE ~ NA),
         precovidhhsize = case_when(precovidhhsize == 4 ~ "Alone",
                                    precovidhhsize == 1|precovidhhsize == 2|precovidhhsize == 3|precovidhhsize == 5 ~ "not alone",
                                    TRUE ~ NA),
         precovidqual = case_when(precovidqual == 1 ~ "none",
                                  precovidqual == 2|precovidqual == 3|precovidqual == 4 ~ "gcse",
                                  precovidqual == 5|precovidqual == 6 ~ "a-level",
                                  precovidqual == 7|precovidqual == 8|precovidqual == 9|precovidqual == 10|precovidqual == 11 ~ "degree",
                                  TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "student",
                                  precovidwork == 2 ~ "in work",
                                  precovidwork == 1 ~ "apprentice",
                                  precovidwork == 4|precovidwork == 5 ~ "unemployed",
                                  precovidwork == 6 ~ "at home",
                                  TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 5~ "comfortable",
                                     precovidfinance == 4 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 2 ~ "quite difficult",
                                     precovidfinance == 1 ~ "very difficult",
                                     TRUE ~ NA))
tedsmhq <- tedsmhq%>%
  mutate(postcovidbenefit = case_when(postcovidbenefit==1 ~ "yes",
                                      postcovidbenefit==0 ~ "no",
                                      TRUE ~ NA),
    postcovidwork = case_when(postcovidwork == 1| postcovidwork == 2 ~ "employed",
                              postcovidwork == 3 ~ "self employed",
                              postcovidwork == 4~ "unemployed",
                              postcovidwork == 5~ "at home",
                              postcovidwork == 6~ "sick",
                              postcovidwork == 7~ "volunteer",
                              postcovidwork == 8~ "student",
                               TRUE ~ NA),
    postcovidqual = case_when(postcovidqual == 1 ~ "none",
                              postcovidqual == 2|postcovidqual == 3|postcovidqual == 4 ~ "gcse",
                              postcovidqual == 5|postcovidqual == 6 ~ "a-level",
                              postcovidqual == 7|postcovidqual == 8|postcovidqual == 9|postcovidqual == 10|postcovidqual == 11 ~ "degree",
                              TRUE ~ NA),
    postcovidpartner = case_when(postcovidpartner ==1 ~ "single",
                                 postcovidpartner ==2 ~ "dating",
                                 postcovidpartner ==3 ~ "cohabiting",
                                 postcovidpartner ==4 ~ "married",
                                 postcovidpartner ==5 ~ "divorced/widowed/separated",
                                 postcovidpartner ==6 ~ "other",
                                 TRUE ~ NA))

teds<-merge(x=tedsc, y=tedsphase1, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
teds<-merge(x=teds, y=tedsmhq, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

#bind them on
teds$Cohort<-"teds"
teds$AdultsAtHomecov <-"Not a question"
teds$benefitcov <-"Not a question"
teds$feelfinancecov <-"Not a question"
teds$financecov <-"Not a question"
teds$financediffcov <-"Not a question"
teds$precovidAdultsAtHome <-"Not a question"
teds$precovidbenefit <-"Not a question"
teds$precovidChildrenAtHome <-"Not a question"
teds$qualcov <-"Not a question"

Cohort$postcovidbenefit <-"Not a question"
Cohort$postcovidwork <-"Not a question"
Cohort$postcovidqual <-"Not a question"
Cohort$postcovidpartner <-"Not a question"

sort(names(teds))
sort(names(Cohort))

Cohort<-rbind(Cohort, teds)

rm(tedsbase, tedsc, tedsC1, tedsC2, tedsC3,tedsC4, tedsmhq, tedsphase1, tedsbaseLabels, tedsC1Labels, tedsC2Labels, tedsC3Labels, tedsC4Labels, tedsmhqLabels, tedsphase1Labels,tedsbasevalues, tedsC1values, tedsC2values, tedsC3values,tedsC4values, tedsmhqvalues, tedsphase1values )

#twins####
twc1<-all_dfs_w_labs$twinsuk_cope1_v0001_20211101
twc1Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE1_v0001_20211101")
twc1values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE1_v0001_20211101") 

twc1<-select(twc1, llc_0037_stud_id = LLC_0037_stud_id, ChildrenAtHomecov1 = b34_4, feelfinancecov = c66, hhsizecov1 = d79, hhsizecov2 = d80, benefitscov2 = e100_2,benefitscov3 = e100_3,benefitscov4 = e100_4,benefitscov5 = e100_5,benefitscov6 = e100_6,benefitscov7 = e100_7, partnercov1 = e101, qualcov = e104, precovidwork = e97, precovidbenefit1 = e99_1,precovidbenefit2 = e99_2,precovidbenefit3 = e99_3,precovidbenefit4 = e99_4,precovidbenefit5 = e99_5,precovidbenefit6 = e99_6)

twc2<-all_dfs_w_labs$twinsuk_cope2_v0002_20220302
twc2Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE2_v0002_20220302")
twc2values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE2_v0002_20220302") 

twc2<-select(twc2, llc_0037_stud_id = LLC_0037_stud_id, benefitscov12 = g100_1, benefitscov22 = g100_2,benefitscov32 = g100_3,benefitscov42 = g100_4,benefitscov52 = g100_5,benefitscov62 = g100_6,benefitscov72 = g100_7, partnercov2 = g101)

twc3<-all_dfs_w_labs$twinsuk_cope3_v0001_20220531
twc3Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE3_v0001_20220531")
twc3values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE3_v0001_20220531") 

twc3<-select(twc3, llc_0037_stud_id = LLC_0037_stud_id, benefitscov13 = e89_1,benefitscov23 = e89_2,benefitscov33 = e89_3,benefitscov43 = e89_4,benefitscov53 = e89_5,benefitscov63 = e89_6, benefitscov73 = e89_7, partnercov3 = e90)

twc4<-all_dfs_w_labs$twinsuk_cope4_v0001_20230221
twc4Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE4_v0001_20230221")
twc4values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE4_v0001_20230221") 

twc5<-all_dfs_w_labs$twinsuk_cope5_v0001_20221025
twc5Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE5_v0001_20221025")
twc5values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE5_v0001_20221025") 

twc6<-all_dfs_w_labs$twinsuk_cope6_v0001_20220810
twc6Labels<-filter(labels, TABLE_SCHEMA == "TWINSUK" & table_name =="COPE6_v0001_20220810")
twc6values<-filter(values, TABLE_SCHEMA == "TWINSUK" & table_name=="COPE6_v0001_20220810") 

twc6<-select(twc6, llc_0037_stud_id = LLC_0037_stud_id, precovidChildrenAtHome = b3, precovidhhsize =b1, postcovidhhsize = b2, precovidbenefit16 = c17a, precovidbenefit26 = c17b, precovidbenefit36 = c17c, precovidbenefit46 = c17d, precovidbenefit56 = c17e, precovidbenefit66 = c17f, postcovidbenefit1 = c18a, postcovidbenefit2 = c18b, postcovidbenefit3 = c18c, postcovidbenefit4 = c18d, postcovidbenefit5 = c18e, postcovidbenefit6 = c18f, postcovidbenefit7 = c18g, postcovidpartner = c4, postcovidwork = c7)
               
twc<-merge(x=twc1, y=twc2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)               
twc<-merge(x=twc, y=twc3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)  
twc<-merge(x=twc, y=twc6, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)  
twc<-drop_val_labs(twc)

twc<-twc%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:53), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(across(c(1:53), ~ case_when (. > 9999 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(ChildrenAtHomecov = case_when(ChildrenAtHomecov1== 0 ~ "no",
                                       ChildrenAtHomecov1== 1 ~ "yes",
                                       TRUE ~ NA),
         precovidChildrenAtHome = case_when(precovidChildrenAtHome== 0 ~ 0,
                                            precovidChildrenAtHome== 1 ~ 1,
                                            precovidChildrenAtHome== 2 ~ 2,
                                            precovidChildrenAtHome== 3 ~ 3,
                                            precovidChildrenAtHome== 4 ~ 4,
                                            TRUE ~ NA),
         hhsizecov = case_when(hhsizecov2== 1 ~ 1,
                               hhsizecov2== 2 ~ 2,
                               hhsizecov2== 3 ~ 3,
                               hhsizecov2== 4 ~ 4,
                               hhsizecov1== 2 ~ 0,
                               hhsizecov1== 1 ~ 999,
                               TRUE ~ NA),
         precovidhhsize = case_when(precovidhhsize== 0 ~ 0,
                                       precovidhhsize== 1 ~ 999,
                               TRUE ~ NA),
         postcovidhhsize = case_when(postcovidhhsize== 0 ~ 0,
                                     postcovidhhsize== 1 ~ 1,
                                     postcovidhhsize== 2 ~ 2,
                                     postcovidhhsize== 3 ~ 3,
                                     postcovidhhsize== 4 ~ 4,
                               TRUE ~ NA),
         sumna = all(across(starts_with("benefitcov"), is.na)),
         benefitsum = sum(across(starts_with("benefitcov")), na.rm=TRUE),
         sumnaprecov = all(across(starts_with("precovidbenefit"), is.na)),
         precovidbensum = sum(across(starts_with("precovidbenefit")), na.rm=TRUE),
         sumnapostcov = all(across(starts_with("postcovidbenefit"), is.na)),
         postcovidbensum = sum(across(starts_with("postcovidbenefit")), na.rm=TRUE),
         benefitcov = case_when(benefitsum > 0 ~ "yes",
                                sumna == TRUE ~ NA,
                                benefitsum==0 ~ "no",
                                TRUE ~ NA),
         precovidbenefit = case_when(precovidbensum > 0 ~ "yes",
                                     sumnaprecov == TRUE ~ NA,
                                     precovidbensum==0 ~ "no",
                                     TRUE ~ NA),
         postcovidbenefit = case_when(postcovidbensum > 0 ~ "yes",
                                      sumnapostcov == TRUE ~ NA,
                                      postcovidbensum==0 ~ "no",
                                     TRUE ~ NA),
         partnercov = coalesce(partnercov1, partnercov2, partnercov3))%>%
  select(llc_0037_stud_id, benefitcov, ChildrenAtHomecov, feelfinancecov, postcovidhhsize, partnercov, precovidhhsize, precovidbenefit, hhsizecov, qualcov, precovidwork, postcovidbenefit, postcovidpartner, postcovidwork, precovidChildrenAtHome, precovidhhsize)

twc<-twc%>%
  mutate(partnercov = case_when(partnercov == 1 ~"single",
                                partnercov == 2 ~"divorced/widowed",
                                partnercov == 3 ~"dating",
                                partnercov == 4 ~"cohabiting",
                                TRUE ~ NA),
         postcovidpartner = case_when(partnercov == 1 ~"single",
                                partnercov == 2 ~"divorced/widowed",
                                partnercov == 3 ~"dating",
                                partnercov == 4 ~"cohabiting",
                                TRUE ~ NA),
         precovidwork= case_when(precovidwork == 1 ~  "employed",
                                 precovidwork == 2 ~  "self employed",
                                 precovidwork == 3 ~  "volunteer",
                                 precovidwork == 4 ~  "student",
                                 precovidwork == 5 ~  "unemployed",
                                 precovidwork == 6 ~  "sick",
                                 precovidwork == 7 ~  "at home",
                                 precovidwork == 8 ~  "retired",
                                 precovidwork == 9 ~  "other",
                            TRUE ~ NA),
         postcovidwork = case_when(postcovidwork == 1 ~  "employed",
                                   postcovidwork == 2 ~  "self employed",
                                   postcovidwork == 3 ~  "volunteer",
                                   postcovidwork == 5 ~  "unemployed",
                                   postcovidwork == 6 ~  "sick",
                                   postcovidwork == 7 ~  "at home",
                                   postcovidwork == 8 ~  "student",
                                   postcovidwork == 9 ~  "retired",
                                   postcovidwork == 10 ~  "other",
                            TRUE ~ NA),
         feelfinancecov = case_when(feelfinancecov==1 ~ "much worse",
                                    feelfinancecov==1 ~ "a little worse",
                                    feelfinancecov==1 ~ "the same",
                                    feelfinancecov==1 ~ "a little better",
                                    feelfinancecov==1 ~ "much better",),
         qualcov = case_when(qualcov == 1 ~ "none",
                             qualcov == 2 |qualcov == 3|qualcov == 4~ "gcse",
                             qualcov == 5 ~ "a-level",
                             qualcov ==6| qualcov ==7| qualcov ==8 ~ "degree"))


#Bind them on
twc$Cohort<-"TWINS"
twc$AdultsAtHomecov<-"Not a question"
twc$financecov<-"Not a question"
twc$financediffcov<-"Not a question"
twc$financeworrycov<-"Not a question"
twc$postcovidqual<-"Not a question"
twc$precovidAdultsAtHome<-"Not a question"
twc$precovidfinance<-"Not a question"
twc$precovidpartner<-"Not a question"
twc$precovidqual<-"Not a question"
twc$workcov<-"Not a question"

Cohort$postcovidhhsize<-"Not a question"

sort(names(twc))
sort(names(Cohort))

Cohort<-rbind(Cohort, twc)

rm(twc1, twc2, twc3, twc4, twc5, twc6, twc1Labels, twc2Labels, twc3Labels, twc4Labels, twc5Labels, twc6Labels, twc1values, twc2values, twc3values, twc4values,twc5values, twc6values)

#ukhls#### 
#Need to check employment is correct - unemployed vs. na
#Need to check education

UK1<-all_dfs_w_labs$ukhls_a_indresp_v0006_2_20230614
UK1Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="a_indresp_v0006_2_20230614")
UK1values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="a_indresp_v0006_2_20230614") 

UK1<-select(UK1, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner1=a_marstat_dv, precovidChildrenAtHome1 = a_nchild_dv, precovidqual1 = 	
               a_hiqual_dv, precovidhhsize1 = a_hhsize, precovidbenefit3a = a_pbnft3,precovidbenefit4a = a_pbnft4,precovidbenefit5a= a_pbnft5, precovidbenefit7a = a_pbnft7, precovidbenefit8a = a_pbnft8, precovidbenefit9a = a_pbnft9,precovidbenefit10a = a_pbnft10, precovidbenefit11a = a_pbnft11, precovidbenefit12a = a_pbnft12, noprecovidbenefita = a_pbnft96)

UK1a<-all_dfs_w_labs$ukhls_a_indresp_v0006_1_20230614
UK1aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="a_indresp_v0006_1_20230614")
UK1avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="a_indresp_v0006_1_20230614") 

UK1a<-select(UK1a, llc_0037_stud_id = LLC_0037_stud_id, precovidwork1 = a_jbstat, precovidfinance1 = a_finnow)

UK2<-all_dfs_w_labs$ukhls_b_indresp_v0006_2_20230614
UK2Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="b_indresp_v0006_2_20230614")
UK2values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="b_indresp_v0006_2_20230614") 

UK2<-select(UK2, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner2=b_marstat_dv, precovidChildrenAtHome2 = b_nchild_dv, precovidqual2 = 	
              b_hiqual_dv, precovidhhsize2 = b_hhsize, precovidbenefit3b = b_pbnft3,precovidbenefit4b = b_pbnft4,precovidbenefit5b= b_pbnft5, precovidbenefit7b = b_pbnft7, precovidbenefit8b = b_pbnft8, precovidbenefit9b = b_pbnft9,precovidbenefit10b = b_pbnft10, precovidbenefit11b = b_pbnft11, precovidbenefit12b = b_pbnft12, noprecovidbenefitb = b_pbnft96, precovidwork2 = b_ff_jbstat, precovidfinance2 = b_finnow)

UK3<-all_dfs_w_labs$ukhls_c_indresp_v0006_4_20230614
UK3Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="c_indresp_v0006_4_20230614")
UK3values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="c_indresp_v0006_4_20230614") 

UK3<-select(UK3, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner3=c_marstat_dv, precovidChildrenAtHome3 = c_nchild_dv, precovidqual3 = 	
              c_hiqual_dv, precovidhhsize3 = c_hhsize, precovidbenefit3c = c_pbnft3,precovidbenefit4c = c_pbnft4,precovidbenefit5c = c_pbnft5, precovidbenefit7c = c_pbnft7, precovidbenefit8c = c_pbnft8, precovidbenefit9c = c_pbnft9,precovidbenefit10c = c_pbnft10, precovidbenefit11c = c_pbnft11, precovidbenefit12c = c_pbnft12, noprecovidbenefitc = c_pbnft96, precovidwork3 = c_ff_jbstat)

UK3a<-all_dfs_w_labs$ukhls_c_indresp_v0006_3_20230614
UK3aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="c_indresp_v0006_3_20230614")
UK3avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="c_indresp_v0006_3_20230614") 

UK3a<-select(UK3a, llc_0037_stud_id = LLC_0037_stud_id, precovidfinance3 = c_finnow)

UK4<-all_dfs_w_labs$ukhls_d_indresp_v0006_3_20230614
UK4Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="d_indresp_v0006_3_20230614")
UK4values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="d_indresp_v0006_3_20230614") 

UK4<-select(UK4, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner4=d_marstat_dv, precovidChildrenAtHome4 = d_nchild_dv, precovidqual4 = 	
              d_hiqual_dv, precovidhhsize4 = d_hhsize,  precovidwork4 = d_ff_jbstat)

UK4a<-all_dfs_w_labs$ukhls_d_indresp_v0006_2_20230614
UK4aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="d_indresp_v0006_2_20230614")
UK4avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="d_indresp_v0006_2_20230614") 

UK4a<-select(UK4a, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3d = d_pbnft3,precovidbenefit4d = d_pbnft4,precovidbenefit5d= d_pbnft5, precovidbenefit7d = d_pbnft7, precovidbenefit8d = d_pbnft8, precovidbenefit9d = d_pbnft9,precovidbenefit10d = d_pbnft10, precovidbenefit11d = d_pbnft11, precovidbenefit12d = d_pbnft12, noprecovidbenefitd = d_pbnft96, precovidfinance4 = d_finnow)

UK5<-all_dfs_w_labs$ukhls_e_indresp_v0006_3_20230614
UK5Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="e_indresp_v0006_3_20230614")
UK5values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="e_indresp_v0006_3_20230614") 

UK5<-select(UK5, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner5=e_marstat_dv, precovidChildrenAtHome5 = e_nchild_dv, precovidqual5 = 	
              e_hiqual_dv, precovidhhsize5 = e_hhsize, precovidbenefit3e = e_pbnft3,precovidbenefit4e = e_pbnft4,precovidbenefit5e= e_pbnft5,precovidbenefit7e = e_pbnft7, precovidbenefit8e = e_pbnft8, precovidbenefit9e = e_pbnft9,precovidbenefit10e = e_pbnft10, precovidbenefit11e = e_pbnft11, precovidbenefit12e = e_pbnft12, noprecovidbenefite = e_pbnft96, precovidwork5 = e_ff_jbstat)

UK5a<-all_dfs_w_labs$ukhls_e_indresp_v0006_2_20230614
UK5aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="e_indresp_v0006_2_20230614")
UK5avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="e_indresp_v0006_2_20230614") 

UK5a<-select(UK5a, llc_0037_stud_id = LLC_0037_stud_id, precovidfinance5 = e_finnow)

UK6<-all_dfs_w_labs$ukhls_f_indresp_v0006_3_20230614
UK6Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="f_indresp_v0006_3_20230614")
UK6values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="f_indresp_v0006_3_20230614") 

UK6<-select(UK6, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner6=f_marstat_dv, precovidChildrenAtHome6 = f_nchild_dv, precovidqual6 = 	
              f_hiqual_dv, precovidhhsize6 = f_hhsize, precovidwork6 = f_ff_jbstat)

UK6a<-all_dfs_w_labs$ukhls_f_indresp_v0006_2_20230614
UK6aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="f_indresp_v0006_2_20230614")
UK6avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="f_indresp_v0006_2_20230614") 

UK6a<-select(UK6a, llc_0037_stud_id = LLC_0037_stud_id, precovidbenefit3f = f_pbnft3,precovidbenefit4f = f_pbnft4,precovidbenefit5f= f_pbnft5, precovidbenefit7f = f_pbnft7, precovidbenefit8f = f_pbnft8, precovidbenefit9f = f_pbnft9,precovidbenefit10f = f_pbnft10, precovidbenefit11f = f_pbnft11, precovidbenefit12f = f_pbnft12, noprecovidbenefitf = f_pbnft96, precovidfinance6 = f_finnow)

UK7<-all_dfs_w_labs$ukhls_g_indresp_v0006_4_20230614
UK7Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="g_indresp_v0006_4_20230614")
UK7values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="g_indresp_v0006_4_20230614") 

UK7<-select(UK7, llc_0037_stud_id = LLC_0037_stud_id, precovidChildrenAtHome7 = g_nchild_dv, precovidqual7 = g_hiqual_dv)

UK8<-all_dfs_w_labs$ukhls_h_indresp_v0006_3_20230614
UK8Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="h_indresp_v0006_3_20230614")
UK8values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="h_indresp_v0006_3_20230614") 

UK8<-select(UK8, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner8=h_marstat_dv, precovidChildrenAtHome8 = h_nchild_dv, precovidqual8 = 	
              h_hiqual_dv, precovidhhsize8 = h_hhsize, precovidbenefit3h = h_pbnft3,precovidbenefit4h = h_pbnft4,precovidbenefit5h= h_pbnft5,precovidbenefit7h = h_pbnft7, precovidbenefit8h = h_pbnft8, precovidbenefit9h = h_pbnft9,precovidbenefit10h = h_pbnft10, precovidbenefit11h = h_pbnft11, precovidbenefit12h = h_pbnft12, noprecovidbenefith = h_pbnft96, precovidwork8 = h_ff_jbstat)

UK8a<-all_dfs_w_labs$ukhls_h_indresp_v0006_2_20230614
UK8aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="h_indresp_v0006_2_20230614")
UK8avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="h_indresp_v0006_2_20230614") 

UK8a<-select(UK8a, llc_0037_stud_id = LLC_0037_stud_id,precovidfinance8 = h_finnow)

UK9<-all_dfs_w_labs$ukhls_i_indresp_v0006_4_20230614
UK9Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="i_indresp_v0006_4_20230614")
UK9values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="i_indresp_v0006_4_20230614")

UK9<-select(UK9, llc_0037_stud_id = LLC_0037_stud_id, precovidpartner9=i_marstat_dv, precovidChildrenAtHome9 = i_nchild_dv, precovidqual9 = 	
              i_hiqual_dv, precovidhhsize9 = i_hhsize, precovidbenefit3i = i_pbnft3,precovidbenefit4i = i_pbnft4,precovidbenefit5i= i_pbnft5,precovidbenefit7i = i_pbnft7, precovidbenefit8i = i_pbnft8, precovidbenefit9i = i_pbnft9,precovidbenefit10i = i_pbnft10, precovidbenefit11i = i_pbnft11, precovidbenefit12i = i_pbnft12, noprecovidbenefiti = i_pbnft96, precovidwork9 = i_ff_jbstat)

UK9a<-all_dfs_w_labs$ukhls_i_indresp_v0006_3_20230614
UK9aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="i_indresp_v0006_3_20230614")
UK9avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="i_indresp_v0006_3_20230614")

UK9a<-select(UK9a, llc_0037_stud_id = LLC_0037_stud_id, precovidfinance9 = i_finnow)

UKPre<-merge(x=UK1, y=UK1a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK3a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK4, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK4a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK5, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK5a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK6, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK6a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK7, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK8, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK8a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK9, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKPre<-merge(x=UKPre, y=UK9a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

UKPre<-UKPre%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:130), ~ case_when (. < 0 ~ NA,
                                      TRUE ~ .)))%>%
  mutate(precovidpartner= coalesce(precovidpartner9, precovidpartner8, precovidpartner6, precovidpartner5, precovidpartner4, precovidpartner3, precovidpartner2, precovidpartner1),
         precovidChildrenAtHome = max(precovidChildrenAtHome9, precovidChildrenAtHome8, precovidChildrenAtHome7, precovidChildrenAtHome6, precovidChildrenAtHome5, precovidChildrenAtHome4, precovidChildrenAtHome3, precovidChildrenAtHome2, precovidChildrenAtHome1, na.rm=TRUE),
         precovidqual = coalesce(precovidqual9, precovidqual8, precovidqual7, precovidqual6, precovidqual5, precovidqual4, precovidqual3, precovidqual2, precovidqual1),
         precovidhhsize = coalesce(precovidhhsize9, precovidhhsize8, precovidhhsize6, precovidhhsize5, precovidhhsize4, precovidhhsize3, precovidhhsize2, precovidhhsize1),
         sumnaprecovid = all(across(starts_with("precovidbenefit"), is.na)),
         precovidbenefitsum = sum(across(starts_with("precovidbenefit")), na.rm=TRUE),
         precovidbenefit = case_when(precovidbenefitsum > 0 ~ "yes",
                                     noprecovidbenefita == 1 |noprecovidbenefitb == 1|noprecovidbenefitc == 1|noprecovidbenefitd == 1|noprecovidbenefite == 1|noprecovidbenefitf == 1|noprecovidbenefith == 1|noprecovidbenefiti == 1 ~ "no",
                                     sumnaprecovid == TRUE ~ NA,
                                     precovidbenefitsum==0 ~ "no",
                                     TRUE ~ NA),
         precovidwork= coalesce(precovidwork9, precovidwork8, precovidwork6, precovidwork5, precovidwork4, precovidwork3, precovidwork2, precovidwork1),
         precovidfinance= coalesce(precovidfinance9, precovidfinance8, precovidfinance6, precovidfinance5, precovidfinance4, precovidfinance3, precovidfinance2, precovidfinance1))%>%
  select(1, 132:135, 138:140)

UKPre<-UKPre%>%
  mutate(precovidpartner = case_when(precovidpartner == 1 ~ "married/civil partner",
                                     precovidpartner == 2 ~ "cohabiting",
                                     precovidpartner == 3 ~ "widowed",
                                     precovidpartner == 4 ~ "divorced",
                                     precovidpartner == 5 ~ "separated",
                                     precovidpartner == 6 ~ "never married",
                                     TRUE ~ NA),
         precovidqual = case_when(precovidqual == 1 ~ "degree",
                                  precovidqual == 2 ~ "degree",
                                  precovidqual == 3 ~ "a-level",
                                  precovidqual == 4 ~ "gcse",
                                  precovidqual == 5 ~ "other school",
                                  precovidqual == 9 ~ "none",
                                  TRUE ~ NA),
         precovidwork = case_when(precovidwork == 1 ~ "self employed",
                                  precovidwork == 2 ~ "employed",
                                  precovidwork == 3 ~ "unemployed",
                                  precovidwork == 4 ~ "retired",
                                  precovidwork == 5 ~ "employed",
                                  precovidwork == 6 ~ "at home",
                                  precovidwork == 7 ~ "student",
                                  precovidwork == 8 ~ "sick",
                                  precovidwork == 9 ~ "apprentice",
                                  precovidwork == 10 ~ "unemployed",
                                  precovidwork == 11 ~ "apprentice",
                                  precovidwork == 12 ~ "employed",
                                  precovidwork == 13 ~ "unemployed",
                                  precovidwork == 14 ~ "employed",
                                  precovidwork == 15 ~ "employed",
                                  precovidwork == 97 ~ "other",
                                  TRUE ~ NA),
         precovidfinance = case_when(precovidfinance == 1 ~ "comfortable",
                                     precovidfinance == 2 ~ "alright",
                                     precovidfinance == 3 ~ "getting by",
                                     precovidfinance == 4 ~ "quite difficult",
                                     precovidfinance == 5 ~ "very difficult",
                                     TRUE ~ NA))

rm(UK1, UK1a, UK2, UK3, UK3a, UK4, UK4a, UK5, UK5a, UK6, UK6a, UK7, UK8, UK8a, UK9, UK9a, UK1Labels, UK1aLabels, UK2Labels, UK3Labels, UK3aLabels, UK4Labels, UK4aLabels, UK5Labels, UK5aLabels, UK6Labels, UK6aLabels,UK7Labels,  UK8Labels, UK8aLabels, UK9Labels, UK9aLabels,UK1values, UK1avalues, UK2values, UK3values, UK3avalues, UK4values, UK4avalues, UK5values, UK5avalues, UK6values, UK6avalues,UK7values, UK8values, UK8avalues, UK9values, UK9avalues)

#Covid qs
UKC1<-all_dfs_w_labs$ukhls_ca_indresp_w_v0006_20230614
UKC1Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="ca_indresp_w_v0006_20230614")
UKC1values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="ca_indresp_w_v0006_20230614")

UKC1<-select(UKC1, llc_0037_stud_id = LLC_0037_stud_id, Partnercov1 = ca_couple, ChildrenAtHomecova1 = ca_hhcompa, ChildrenAtHomecova2 = ca_hhcompb, ChildrenAtHomecova3 = ca_hhcompc, AdultsAtHomecova1 = ca_hhcompd, AdultsAtHomecova2 = ca_hhcompe, workcov1 = ca_sempderived, precovidworkC1 = ca_blwork, precovidbenefitC1a = ca_blbenefits1, precovidbenefitC2a = ca_blbenefits2,precovidbenefitC3a = ca_blbenefits3, precovidbenefitC4a = ca_blbenefits4,precovidbenefitC5a = ca_blbenefits5,noprecovidbenefitC1a = ca_blbenefits6, financecov1 = ca_finnow)

UKC2<-all_dfs_w_labs$ukhls_cb_indresp_w_v0006_20230614
UKC2Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cb_indresp_w_v0006_20230614")
UKC2values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cb_indresp_w_v0006_20230614")

UKC2<-select(UKC2, llc_0037_stud_id = LLC_0037_stud_id, Partnercov2 = cb_couple, ChildrenAtHomecovb1 = cb_hhcompa, ChildrenAtHomecovb2 = cb_hhcompb, ChildrenAtHomecovb3 = cb_hhcompc, AdultsAtHomecovb1 = cb_hhcompd, AdultsAtHomecovb2 = cb_hhcompe, workcov2 = cb_sempderived, precovidworkC2 = cb_blwork, precovidbenefitC1b = cb_blbenefits1, precovidbenefitC2b = cb_blbenefits2,precovidbenefitC3b = cb_blbenefits3, precovidbenefitC4b = cb_blbenefits4,precovidbenefitC5b = cb_blbenefits5,noprecovidbenefitC2 = cb_blbenefits6, financecov2 = cb_finnow, hhsizecov2 = cb_hhnum)

UKC3<-all_dfs_w_labs$ukhls_cc_indresp_w_v0006_20230614
UKC3Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cc_indresp_w_v0006_20230614")
UKC3values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cc_indresp_w_v0006_20230614")

UKC3<-select(UKC3, llc_0037_stud_id = LLC_0037_stud_id, Partnercov3 = cc_couple, ChildrenAtHomecovc1 = cc_hhcompa, ChildrenAtHomecovc2 = cc_hhcompb, ChildrenAtHomecovc3 = cc_hhcompc, AdultsAtHomecovc1 = cc_hhcompd, AdultsAtHomecovc2 = cc_hhcompe, workcov3 = cc_sempderived, precovidworkC3 = cc_blwork, hhsizecov3 = cc_hhnum)

UKC4<-all_dfs_w_labs$ukhls_cd_indresp_w_v0006_20230614
UKC4Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cd_indresp_w_v0006_20230614")
UKC4values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cd_indresp_w_v0006_20230614")

UKC4<-select(UKC4, llc_0037_stud_id = LLC_0037_stud_id, Partnercov4 = cd_couple, ChildrenAtHomecovd1 = cd_hhcompa, ChildrenAtHomecovd2 = cd_hhcompb, ChildrenAtHomecovd3 = cd_hhcompc, AdultsAtHomecovd1 = cd_hhcompd, AdultsAtHomecovd2 = cd_hhcompe, workcov4 = cd_sempderived, precovidworkC4 = cd_blwork, precovidbenefitC1d = cd_blbenefitsb651, precovidbenefitC2d = cd_blbenefitsb652,precovidbenefitC3d = cd_blbenefitsb653, precovidbenefitC4d = cd_blbenefitsb654,precovidbenefitC5d = cd_blbenefitsb655,noprecovidbenefitC4 = cd_blbenefitsb656, financecov4 = cd_finnow, hhsizecov4 = cd_hhnum)

UKC5<-all_dfs_w_labs$ukhls_ce_indresp_w_v0006_1_20230614
UKC5Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="ce_indresp_w_v0006_1_20230614")
UKC5values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="ce_indresp_w_v0006_1_20230614")

UKC5<-select(UKC5, llc_0037_stud_id = LLC_0037_stud_id, Partnercov5 = ce_couple, ChildrenAtHomecove1 = ce_hhcompa, ChildrenAtHomecove2 = ce_hhcompb, ChildrenAtHomecove3 = ce_hhcompc, AdultsAtHomecove1 = ce_hhcompd, AdultsAtHomecove2 = ce_hhcompe, workcov5 = ce_sempderived, precovidworkC5 = ce_blwork,   hhsizecov5 = ce_hhnum)

UKC5a<-all_dfs_w_labs$ukhls_ce_indresp_w_v0006_2_20230614
UKC5aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="ce_indresp_w_v0006_2_20230614")
UKC5avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="ce_indresp_w_v0006_2_20230614")

UKC6<-all_dfs_w_labs$ukhls_cf_indresp_w_v0003_20220531
UKC6Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cf_indresp_w_v0003_20220531")
UKC6values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cf_indresp_w_v0003_20220531")

UKC6<-select(UKC6, llc_0037_stud_id = LLC_0037_stud_id, Partnercov6 = cf_couple, ChildrenAtHomecovf1 = cf_hhcompa, ChildrenAtHomecovf2 = cf_hhcompb, ChildrenAtHomecovf3 = cf_hhcompc, AdultsAtHomecovf1 = cf_hhcompd, AdultsAtHomecovf2 = cf_hhcompe, workcov6 = cf_sempderived,   precovidworkC6 = cf_ff_blwork, financecov6 = cf_finnow, hhsizecov6 = cf_hhnum)

UKC6a<-all_dfs_w_labs$ukhls_cf_indresp_w_v0006_1_20230614
UKC6aLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cf_indresp_w_v0006_1_20230614")
UKC6avalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cf_indresp_w_v0006_1_20230614")

UKC6a<-select(UKC6a, llc_0037_stud_id = LLC_0037_stud_id, Bemamt6=cf_benefitsamt65)

UKC6b<-all_dfs_w_labs$ukhls_cf_indresp_w_v0006_2_20230614
UKC6bLabels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cf_indresp_w_v0006_2_20230614")
UKC6bvalues<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cf_indresp_w_v0006_2_20230614")

UKC7<-all_dfs_w_labs$ukhls_cg_indresp_w_v0006_20230614
UKC7Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="cg_indresp_w_v0006_20230614")
UKC7values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="cg_indresp_w_v0006_20230614")

UKC7<-select(UKC7, llc_0037_stud_id = LLC_0037_stud_id, Partnercov7 = cg_couple, ChildrenAtHomecovg1 = cg_hhcompa, ChildrenAtHomecovg2 = cg_hhcompb, ChildrenAtHomecovg3 = cg_hhcompc, AdultsAtHomecovg1 = cg_hhcompd, AdultsAtHomecovg2 = cg_hhcompe, workcov7 = cg_sempderived, hhsizecov7 = cg_hhnum, precovidworkC7 = cg_ff_blwork)

UKC8<-all_dfs_w_labs$ukhls_ch_indresp_w_v0006_20230614
UKC8Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="ch_indresp_w_v0006_20230614")
UKC8values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="ch_indresp_w_v0006_20230614")

UKC8<-select(UKC8, llc_0037_stud_id = LLC_0037_stud_id, Partnercov8 = ch_couple, ChildrenAtHomecovh1 = ch_hhcompa, ChildrenAtHomecovh2 = ch_hhcompb, ChildrenAtHomecovh3 = ch_hhcompc, AdultsAtHomecovh1 = ch_hhcompd, AdultsAtHomecovh2 = ch_hhcompe, workcov8 = ch_sempderived,financecov8 = ch_finnow, hhsizecov8 = ch_hhnum, precovidworkC8 = ch_ff_blwork, Bemamt8 = ch_benefitsamt65)

UKC9<-all_dfs_w_labs$ukhls_ci_indresp_w_v0006_20230614
UKC9Labels<-filter(labels, TABLE_SCHEMA == "UKHLS" & table_name =="ci_indresp_w_v0006_20230614")
UKC9values<-filter(values, TABLE_SCHEMA == "UKHLS" & table_name=="ci_indresp_w_v0006_20230614")

UKC9<-select(UKC9, llc_0037_stud_id = LLC_0037_stud_id, Partnercov9 = ci_couple, ChildrenAtHomecovi1 = ci_hhcompa, ChildrenAtHomecovi2 = ci_hhcompb, ChildrenAtHomecovi3 = ci_hhcompc, AdultsAtHomecovi1 = ci_hhcompd, AdultsAtHomecovi2 = ci_hhcompe, workcov9 = ci_sempderived,financecov9 = ci_finnow, hhsizecov9 = ci_hhnum, precovidworkC9 = ci_ff_blwork, Bemamt9 = ci_benefitsamt65)

UKCov<-merge(x=UKC1, y=UKC2, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC3, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC4, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC5, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC6, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC6a, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC7, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC8, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
UKCov<-merge(x=UKCov, y=UKC9, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

UKCov<-UKCov%>%
  group_by(llc_0037_stud_id)%>%
  mutate(across(c(1:107), ~ case_when (. < 0 ~ NA,
                                       TRUE ~ .)))%>%
  mutate(AdultsAtHomecov1 = AdultsAtHomecova1+AdultsAtHomecova2,
         AdultsAtHomecov2 = AdultsAtHomecovb1+AdultsAtHomecovb2,
         AdultsAtHomecov3 = AdultsAtHomecovc1+AdultsAtHomecovc2,
         AdultsAtHomecov4 = AdultsAtHomecovd1+AdultsAtHomecovd2,
         AdultsAtHomecov5 = AdultsAtHomecove1+AdultsAtHomecove2,
         AdultsAtHomecov6 = AdultsAtHomecovf1+AdultsAtHomecovf2,
         AdultsAtHomecov7 = AdultsAtHomecovg1+AdultsAtHomecovg2,
         AdultsAtHomecov8 = AdultsAtHomecovh1+AdultsAtHomecovh2,
         AdultsAtHomecov9 = AdultsAtHomecovi1+AdultsAtHomecovi2,
         ChildrenAtHomecov1 = ChildrenAtHomecova1+ChildrenAtHomecova2+ChildrenAtHomecova3,
         ChildrenAtHomecov2 = ChildrenAtHomecovb1+ChildrenAtHomecovb2+ChildrenAtHomecovb3,
         ChildrenAtHomecov3 = ChildrenAtHomecovc1+ChildrenAtHomecovc2+ChildrenAtHomecovc3,
         ChildrenAtHomecov4 = ChildrenAtHomecovd1+ChildrenAtHomecovd2+ChildrenAtHomecovd3,
         ChildrenAtHomecov5 = ChildrenAtHomecove1+ChildrenAtHomecove2+ChildrenAtHomecove3,
         ChildrenAtHomecov6 = ChildrenAtHomecovf1+ChildrenAtHomecovf2+ChildrenAtHomecovf3,
         ChildrenAtHomecov7 = ChildrenAtHomecovg1+ChildrenAtHomecovg2+ChildrenAtHomecovg3,
         ChildrenAtHomecov8 = ChildrenAtHomecovh1+ChildrenAtHomecovh2+ChildrenAtHomecovh3,
         ChildrenAtHomecov9 = ChildrenAtHomecovi1+ChildrenAtHomecovi2+ChildrenAtHomecovi3,
         AdultsAtHomecov = max(AdultsAtHomecov1, AdultsAtHomecov2, AdultsAtHomecov3, AdultsAtHomecov4, AdultsAtHomecov5, AdultsAtHomecov6, AdultsAtHomecov7, AdultsAtHomecov8, AdultsAtHomecov9, na.rm=TRUE),
         ChildrenAtHomecov = max(ChildrenAtHomecov1, ChildrenAtHomecov2, ChildrenAtHomecov3, ChildrenAtHomecov4, ChildrenAtHomecov5, ChildrenAtHomecov6, ChildrenAtHomecov7, ChildrenAtHomecov8, ChildrenAtHomecov9, na.rm=TRUE),
         sumnaprecovid = all(across(starts_with("precovidbenefit"), is.na)),
         precovidbenefitsum = sum(across(starts_with("precovidbenefit")), na.rm=TRUE),
         precovidbenefitC = case_when(precovidbenefitsum > 0 ~ "yes",
                                      noprecovidbenefitC1a == 1 |noprecovidbenefitC2 == 1|noprecovidbenefitC4 == 1 ~ "no",
                                    sumnaprecovid == TRUE ~ NA,
                                     precovidbenefitsum==0 ~ "no",
                                      TRUE ~ NA), 
         benefitcov = case_when(Bemamt6>0 |Bemamt8 > 0|Bemamt9 > 0 ~ "yes",
                                Bemamt6==0 |Bemamt8 == 0|Bemamt9 == 0 ~ "no",
                                TRUE ~ NA),
         financecov = coalesce(financecov1, financecov2, financecov4, financecov6, financecov8, financecov9),
         hhsizecov = max(hhsizecov2, hhsizecov3, hhsizecov4, hhsizecov5, hhsizecov6, hhsizecov7, hhsizecov8, hhsizecov9, na.rm=TRUE),
         partnercov = coalesce(Partnercov1, Partnercov2, Partnercov3, Partnercov4, Partnercov5, Partnercov6, Partnercov7, Partnercov8, Partnercov9),
         precovidworkC = coalesce(precovidworkC1, precovidworkC2, precovidworkC3, precovidworkC4, precovidworkC5, precovidworkC6, precovidworkC7, precovidworkC8, precovidworkC9),
         workcov = coalesce(workcov1, workcov2, workcov3, workcov4, workcov5, workcov6, workcov7, workcov8, workcov9))%>%
  select(1, 127,128,131:137)
         
UKCov<-UKCov%>%
  mutate(financecov = case_when(financecov == 1 ~ "comfortable",
                                 financecov == 2 ~ "alright",
                                 financecov == 3 ~ "getting by",
                                 financecov == 4 ~ "quite difficult",
                                 financecov == 5 ~ "very difficult",
                                 TRUE ~ NA),
         partnercov = case_when(partnercov == 1 ~"cohabiting",
                                partnercov == 2 ~"unknown",
                                TRUE ~ NA),
         workcov = case_when(workcov == 1 ~"employed",
                             workcov == 2 ~"self employed",
                             workcov == 3 ~"employed", #if 4 don't know if employed or not
                             TRUE ~ NA),
         precovidworkC = case_when(precovidworkC == 1 ~"employed",
                                   precovidworkC == 2 ~"self employed",
                                   precovidworkC == 3 ~"employed",
                                   TRUE ~ NA))

UKH<-merge(x=UKPre, y=UKCov, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

UKH<-UKH%>%
  mutate(precovidwork = coalesce(precovidwork, precovidworkC),
         precovidbenefit = coalesce(precovidbenefit, precovidbenefitC))%>%
  select(-precovidbenefitC, -precovidworkC)

#bind on
UKH$Cohort<-"UKHLS"
UKH$feelfinancecov<-"Not a question"
UKH$financediffcov<-"Not a question"
UKH$financeworrycov<-"Not a question"
UKH$precovidAdultsAtHome<-"Not a question"
UKH$postcovidqual<-"Not a question"
UKH$postcovidbenefit<-"Not a question"
UKH$postcovidhhsize<-"Not a question"
UKH$postcovidpartner<-"Not a question"
UKH$postcovidwork<-"Not a question"
UKH$qualcov<-"Not a question"

sort(names(UKH))
sort(names(Cohort))

Cohort<-rbind(Cohort, UKH)

RawExposures<-Cohort

save(RawExposures, file = "../data/RawCohorts/RawExposures.Rdata")
