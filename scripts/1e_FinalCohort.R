########################################################################################
# Title: Combine final cohort and check 
# 
# 
# Date: # Fri Aug  8 09:31:30 2025 ------------------------------
#######################################################################################
source("../syntax/R/1a_SetUp.R")

# setup connection
conn <- odbcConnect(dsn="LLC_DB") 

#load three cohorts####
load("../data/RawCohorts/MHGDPPR_Cohort.Rdata")
load("../data/RawCohorts/MHSDSMH_Cohort.Rdata")
load("../data/RawCohorts/HESMH_Cohort.Rdata")
load("../data/RawCohorts/Denom.Rdata")

MHSDSMH<-rename(MHSDSMH, MHSDSRef = RefType)

AllMH<-merge(x=MHGDPPR, y=HESMH, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
AllMH<-merge(x=AllMH, y=MHSDSMH, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

AllMH$GDPPRSMI<-0
AllMH$GDPPRSMI[AllMH$GDPPRDiagnosis=="Schizophrenia"|AllMH$GDPPRDiagnosis=="Bipolar"|AllMH$GDPPRDiagnosis=="Psychosis"]<-1

AllMH$HESSMI<-0
AllMH$HESSMI[AllMH$HESDiagnosis=="Schizophrenia"|AllMH$HESDiagnosis=="Bipolar"|AllMH$HESDiagnosis=="Psychosis"]<-1

AllMH$InHES<-0
AllMH$InHES[!is.na(AllMH$HESDiagnosis)]<-1

AllMH$InGDPPR<-0
AllMH$InGDPPR[!is.na(AllMH$GDPPRDiagnosis)]<-1

AllMH$InMHSDS<-0
AllMH$InMHSDS[!is.na(AllMH$MHSDSRef)]<-1

save(AllMH, file = "../data/RawCohorts/AllMH_Cohort.Rdata")

#Create consort
Consort<-data.frame("Count" = length(unique(AllMH$llc_0037_stud_id)), "Description" = c("Final merged cohort"))

#Sort final diagnosis####

FinalCohort<-AllMH%>%
  mutate(FinalDiag = case_when(GDPPRDiagnosis== "Schizophrenia" & HESDiagnosis =="Bipolar" & LastGDPPRDiagnosisDate>=LastHESDiagnosisDate ~ "Schizophrenia",
                               GDPPRDiagnosis== "Schizophrenia" & HESDiagnosis =="Bipolar" & LastGDPPRDiagnosisDate<LastHESDiagnosisDate ~ "Bipolar",
                               GDPPRDiagnosis== "Bipolar" & HESDiagnosis =="Schizophrenia" & LastGDPPRDiagnosisDate<LastHESDiagnosisDate ~ "Schizophrenia",
                               GDPPRDiagnosis== "Bipolar" & HESDiagnosis =="Schizophrenia" & LastGDPPRDiagnosisDate>=LastHESDiagnosisDate ~ "Bipolar",
                               GDPPRDiagnosis=="Schizophrenia" | HESDiagnosis =="Schizophrenia" ~ "Schizophrenia",
                               GDPPRDiagnosis=="Bipolar" | HESDiagnosis =="Bipolar" ~ "Bipolar",
                               GDPPRDiagnosis=="Psychosis" | HESDiagnosis =="Psychosis" ~ "Psychosis",
                               GDPPRDiagnosis=="Depression" & RecentSHAnxMood==1 ~ "Complex depression",
                               GDPPRDiagnosis=="Depression" & (MHSDSRef == "MH"|MHSDSRef == "Unknown")~ "Complex depression",
                               HESDiagnosis=="Recent depression" ~ "Complex depression",
                               HESDiagnosis=="Historic depression" & RecentSHAnxMood==1 ~ "Complex depression",
                               HESDiagnosis=="Historic depression" &  (MHSDSRef == "MH"|MHSDSRef == "Unknown") ~ "Complex depression",
                               HESDiagnosis=="Recent other" ~ "Other",
                               GDPPRDiagnosis =="Antipsychotics" ~ "Antipsychotics",
                               MHSDSRef == "MH"|MHSDSRef == "Unknown" ~ "MHSDS",
                               HESDiagnosis =="SHAnxMood" & is.na(GDPPRDiagnosis) ~ "AnxDrop",
                               is.na(HESDiagnosis) & is.na(GDPPRDiagnosis) & !is.na(MHSDSRef) ~ "Drop MHSDS vague",
                               HESDiagnosis=="Historic depression" ~ "Non-complex depression",
                               GDPPRDiagnosis=="Depression" ~ "Non-complex depression",
                               HESDiagnosis=="Historic other" ~ "Historic other",
                               TRUE ~ "Check"))

FinalCohort<-filter(FinalCohort, FinalDiag!="AnxDrop")

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("Not limited to Anxiety, self harm or vague HES codes"))
Consort<-rbind(Consort, Consort1)  

FinalCohort<-filter(FinalCohort, FinalDiag!="Drop MHSDS vague")

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("Not only MHSDS referral not for MH"))
Consort<-rbind(Consort, Consort1) 
                              
FinalCohort<-filter(FinalCohort, FinalDiag!="Non-complex depression")

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("Removed simple depression"))
Consort<-rbind(Consort, Consort1) 

FinalCohort<-filter(FinalCohort, FinalDiag!="Historic other")

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("Removed historic other"))
Consort<-rbind(Consort, Consort1) 

#Sort date of diagnosis
FinalCohort<-FinalCohort%>%
  mutate(DateofDiagnosis = case_when(FinalDiag == HESDiagnosis & FinalDiag == GDPPRDiagnosis ~ pmin(GDPPRDiagnosisDate, HESDiagnosisDate, na.rm=TRUE),
                                     FinalDiag == HESDiagnosis ~ HESDiagnosisDate,
                                     FinalDiag ==GDPPRDiagnosis ~ GDPPRDiagnosisDate,
                                     FinalDiag =="Complex depression" ~ pmin(HESDiagnosisDate,MHSDSRefDate, na.rm = TRUE),
                                     FinalDiag == "Other" ~ HESDiagnosisDate,
                                     FinalDiag == "MHSDS" ~ pmin(HESDiagnosisDate,MHSDSRefDate, na.rm = TRUE),
         TRUE ~ NA))

#Age at diagnosis####
Age<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_nhse_patient_demo_mortality_v0008_20250807", as.is=TRUE)

Age<-Age%>%
  filter(llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)%>%
  select(llc_0037_stud_id, dob_year_month)%>%
  mutate(dob = paste0(dob_year_month, "01"))%>%
  mutate(dob = as.Date(dob, format = "%Y%m%d"))

FinalCohort<-merge(x=FinalCohort, y=Age, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

summary(FinalCohort$dob, useNA="ifany")

#Note - patients don't have DOB, pull in from cohorts.
MissAge<-filter(FinalCohort, is.na(dob))
CohortDem<-sqlQuery(conn, "SELECT * FROM LLC_0037.RETURNED_sociodemo_harmonised_selfreport_v0007_20250108", as.is=TRUE)
CohortDem<-filter(CohortDem, object=="llc_age" & llc_0037_stud_id %in% MissAge$llc_0037_stud_id)
length(unique(CohortDem$llc_0037_stud_id))

#LLC have confirmed age is calculated on 01-01-2025
CohortDem$Newdob<-as.Date("2025-01-01") - (as.numeric(CohortDem$value)*365.25)

CohortDem<-select(CohortDem, llc_0037_stud_id, Newdob)
FinalCohort<-merge(x=FinalCohort, y=CohortDem, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)
FinalCohort$dob[is.na(FinalCohort$dob)]<-FinalCohort$Newdob[is.na(FinalCohort$dob)]

summary(FinalCohort$dob, useNA="ifany")

FinalCohort<-select(FinalCohort, -Newdob)

FinalCohort$AgeAtFU<-as.numeric(as.Date(FUDate)-FinalCohort$dob) /365.25

# Age at diagnosis - for SMI must be 18, for all others must be 18 at 3 years before start
FinalCohort<-FinalCohort%>%
  mutate(AgeAtDiagnosis = as.numeric(DateofDiagnosis-dob) /365.25)

summary(FinalCohort$AgeAtDiagnosis)
summary(FinalCohort$AgeAtFU)

FinalCohort<-filter(FinalCohort, !is.na(FinalCohort$AgeAtFU))

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("Has a DoB recorded"))
Consort<-rbind(Consort, Consort1)  

FinalCohort<-filter(FinalCohort, AgeAtDiagnosis>=18 | is.na(AgeAtDiagnosis))

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("At least 18 at diagnosis"))
Consort<-rbind(Consort, Consort1)  

FinalCohort<-FinalCohort%>%
  mutate(Source = case_when(GDPPRDiagnosis == HESDiagnosis ~ "GDPPR+HES",
                            GDPPRDiagnosis == "Depression" & (HESDiagnosis =="Historic depression" | HESDiagnosis =="Recent depression") ~ "GDPPR+HES",
                            ((GDPPRDiagnosis=="Schizophrenia" & HESDiagnosis =="Bipolar")|(GDPPRDiagnosis=="Bipolar" & HESDiagnosis =="Schizophrenia")) & LastGDPPRDiagnosisDate>=LastHESDiagnosisDate ~ "GDPPR",
                            ((GDPPRDiagnosis=="Schizophrenia" & HESDiagnosis =="Bipolar")|(GDPPRDiagnosis=="Bipolar" & HESDiagnosis =="Schizophrenia")) & LastGDPPRDiagnosisDate<LastHESDiagnosisDate ~ "HES",
                            GDPPRDiagnosis=="Schizophrenia" ~ "GDPPR",
                            HESDiagnosis=="Schizophrenia" ~ "HES",
                            GDPPRDiagnosis=="Bipolar" ~ "GDPPR",
                            HESDiagnosis=="Bipolar" ~ "HES",
                            GDPPRDiagnosis=="Psychosis" ~ "GDPPR",
                            HESDiagnosis=="Psychosis" ~ "HES",
                            GDPPRDiagnosis=="Depression" & FinalDiag=="Complex depression" ~ "GDPPR",
                            (HESDiagnosis=="Recent depression"|HESDiagnosis=="Historic depression") & FinalDiag=="Complex depression" ~ "HES",
                            HESDiagnosis=="Recent other" ~ "HES",
                            GDPPRDiagnosis=="Antipsychotics" ~ "GDPPR",
                            (is.na(HESDiagnosis)|HESDiagnosis =="SHAnxMood"|HESDiagnosis =="Depression") & is.na(GDPPRDiagnosis) ~ "MHSDS",
                            FinalDiag =="MHSDS" ~ "MHSDS",
                            TRUE ~ "Check"))

table(FinalCohort$FinalDiag, FinalCohort$Source, useNA="ifany") 


GDPPRCohort<-select(Denom, llc_0037_stud_id, cohort)
FinalCohort<-merge(x=FinalCohort, y=GDPPRCohort, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

## Sort out follow up ####
NHS<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_nhse_patient_demo_mortality_v0008_20250807", as.is=TRUE)
NHS<-filter(NHS, llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)
#Died
Died<-select(NHS, llc_0037_stud_id, Deceased, DateOfDeath = reg_date_of_death)
Died<-Died%>%
  mutate(DateOfDeath = str_replace(DateOfDeath, "\\.0", ""),
         DateOfDeath = as.Date(DateOfDeath, format="%Y%m%d"))

FinalCohort<-merge(x=FinalCohort, y=Died, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

# Define active cohort####
## Some key assumptions
#regstart = current GP practice
#end = leaving the NHS completely, but people can come back
StartEnd<-sqlQuery(conn, "SELECT * FROM LLC_0037.nhsd_DEMOGRAPHICS_v0002_20240523", as.is=TRUE)
StartEnd$regstart<-as.Date(StartEnd$gp_pds_bus_eff_from, format= "%d%b%Y")
StartEnd$extract<-as.Date(StartEnd$extract_date, format= "%Y-%m-%d")
StartEnd$regend<-as.Date(StartEnd$rfr_pds_bus_eff_from, format= "%d%b%Y")
StartEnd<-filter(StartEnd, llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)

StartEnd1<-select(StartEnd, llc_0037_stud_id, regstart, regend)

length(which(StartEnd$regend<StartEnd$regstart))

FinalCohort<-merge(x=FinalCohort, y=StartEnd1, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

#If end is after current registration, end when it ends because they probably truly left the system
#Otherwise, they probably registered with a new GP so can ignore
FinalCohort$currentEnd<-case_when(FinalCohort$regend>=FinalCohort$regstart ~ FinalCohort$regend,
                                  TRUE ~ NA)

#If end is before current registration, don't start until regstart
FinalCohort$currentStart<-case_when(FinalCohort$regend<FinalCohort$regstart ~ FinalCohort$regstart,
                                    TRUE ~ NA)

#Start date is the earliest of date of diagnosis+6 months, and 01/11/2019 (for those without a diagnosis date)
FinalCohort$start<-pmin(FinalCohort$DateofDiagnosis+182.5, as.Date("2019-11-01"),na.rm=TRUE)
#Then the latest of this and currentStart
FinalCohort$start<-pmax(FinalCohort$start, FinalCohort$currentStart, na.rm=TRUE)

#End is the first of death, end of follow up or deregister from NHS
FinalCohort$end<-pmin(FinalCohort$DateOfDeath, as.Date("2024-04-01"), FinalCohort$currentEnd, na.rm=TRUE)

Check<-filter(FinalCohort, start>=end)

FinalCohort<-filter(FinalCohort, end>as.Date("2019-11-01"))

Consort1<-data.frame("Count" = length(unique(FinalCohort$llc_0037_stud_id)), "Description" = c("At least one day of follow up from 1 November 2019"))

Consort<-rbind(Consort, Consort1)  
  
FinalCohort<-FinalCohort%>%
  mutate(Act1819 = case_when(end>="2019-03-31" & as.Date("2019-03-31") - start>=90 ~ 1,
                             TRUE ~ 0),
         Act1920 = case_when(end>="2020-03-31" & as.Date("2020-03-31") - start>=90 ~ 1,
                             TRUE ~ 0),
         Act2021 = case_when(end>="2021-03-31" & as.Date("2021-03-31") - start>=90 ~ 1,
                             TRUE ~ 0),
         Act2122 = case_when(end>="2022-03-31" & as.Date("2022-03-31") - start>=90 ~ 1,
                             TRUE ~ 0),
         Act2223 = case_when(end>="2023-03-31" & as.Date("2023-03-31") - start>=90 ~ 1,
                             TRUE ~ 0),
         Act2324 = case_when(end>="2024-03-31" & as.Date("2024-03-31") - start>=90 ~ 1,
                             TRUE ~ 0))

#Drop if only ever self harm or anxiety

Consort<-Consort%>%
  mutate(Lag = lag(Count), Diff = Lag - Count)%>%
  select(-Lag)%>%
  mutate(Diff = case_when(Description == "Final merged cohort" ~ NA,
                          TRUE ~ Diff))

FinalCohort$Deceased[is.na(FinalCohort$Deceased)]<-0

save(Consort, file = "../data/RawCohorts/Final_consort.Rdata")
save(FinalCohort, file = "../data/RawCohorts/FinalCohortEHR.Rdata")

