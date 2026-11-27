########################################################################################
# Title: Creating a cohort of patients with severe or complex mental illness recorded in HES data
# 
# Definition taken on or before 01/11/2019:
#       1. SMI: schizophrenia, bipolar disorder or other psychosis recorded in GDPPR
#       2. Complex depression: Depression recorded in GDPPR with at least one hospital record for
#         mental health or contact with mental health services in the three years before 01/11/2019
#       3. Complex mental illness: HES-recorded mental health condition or contact with mental health
#         services
# 
# Date: # Fri Aug  8 09:31:30 2025 ------------------------------
#######################################################################################
source("../syntax/R/1a_SetUp.R")

#DB connection and project information####

# setup connection
conn <- odbcConnect(dsn="LLC_DB") 
# Get all table/viewnames avail in connection
allviews <- sqlTables(conn)
# just take ones attached to project schema
viewnames <- allviews[allviews$TABLE_SCHEM %in% "LLC_0037","TABLE_NAME"]
# and print to sense-check
print(viewnames) 

#Denominator for eligible patients###
load("../data/RawCohorts/NHSPresence.Rdata")

##Limit to those who have some presence in GDPPR####
GDPPRPresence<-subset(NHSPresence, GDPPR_count>0)
Consort<-data.frame("Count" = length(unique(GDPPRPresence$llc_0037_stud_id)), "Description" = c("Has GDPPR data"))

#HES APC diagnoses####
#Just bring in all F-codes for cleaning in R
HESMH<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_hesapc_v0003 WHERE LLC_0037.nhsd_hesapc_v0003.diag_3_concat LIKE '%F%' OR LLC_0037.nhsd_hesapc_v0003.diag_4_concat LIKE '%F%'", as.is=TRUE)

HESMH<-filter(HESMH, llc_0037_stud_id %in% GDPPRPresence$llc_0037_stud_id)

##Code up diagnoses####
#Use concat field for ever diagnosed and _01 for primary diagnosis

HESMH<-HESMH%>%
  mutate(HESDiagnosis = case_when(grepl("F20", diag_3_concat) |grepl("F20", diag_4_concat) ~ "Schizophrenia",
                                  grepl("F30|F31", diag_3_concat) | grepl("F30|F31", diag_4_concat) ~ "Bipolar",
                                  grepl("F21|F22|F23|F24|F25|F28|F29", diag_3_concat) |grepl("F21|F22|F23|F24|F25|F28|F29", diag_4_concat) ~ "Psychosis",
                                  grepl("F32|F33", diag_3_01) | grepl("F32|F33|F341", diag_4_01) ~ "Depression",
                                  grepl("F60|F61", diag_3_concat) |grepl("F60|F61", diag_4_concat) ~ "Personality disorder",
                                  grepl("F44", diag_3_concat) | grepl("F44", diag_4_concat) ~ "Dissociative disorders",
                                  grepl("F50", diag_3_concat) | grepl("F50", diag_4_concat) ~ "Eating disorders",
                                  grepl("F42", diag_3_concat) | grepl("F42", diag_4_concat) ~ "OCD",
                                  grepl("F431", diag_4_concat) ~ "PTSD",
                                  grepl("F40|F41", diag_3_01) | grepl("F40|F1", diag_4_01) ~ "Anxiety",
                                  grepl("F38|F39", diag_3_01) |grepl("F340|F348|F349|F38|F39", diag_4_01) ~ "Other mood",
                                  grepl("Y1|Y2|Y30|Y31|Y32|Y33|Y34|X6|X7|X80|X81|X82|X83|X84", diag_3_concat) |grepl("Y1|Y2|Y30|Y31|Y32|Y33|Y34|X6|X7|X80|X81|X82|X83|X84|Y870|Y872", diag_4_concat) ~ "Self harm",
                                  TRUE ~ "Check"))

table(HESMH$HESDiagnosis)

#Just check those uncoded
Check<-filter(HESMH, HESDiagnosis=="Check")
#Remove Dementia out of period or other organic come in as a comorbidty of cancer
Check<-filter(Check, !(grepl("F0|F01|F02|F03|G30", diag_3_concat))&!(grepl("F0|F01|F02|F03|G30", diag_4_concat)))
#Random ones
Check<-filter(Check, !(grepl("F43|F51|F52|F68|F7|F8|F9", diag_3_concat)))

HESMH<-filter(HESMH, HESDiagnosis!="Check")

Consort1<-data.frame("Count" = length(unique(HESMH$llc_0037_stud_id)), "Description" = c("HES MH Ever"))

##Limit to admissions on or before 1 May 2019####
HESMH<-HESMH%>%
  mutate(admidate = as.Date(admidate, format="%Y-%m-%d"))%>%
  filter(admidate >= as.Date ("1900-01-01"))%>%
  filter(admidate <= ExposureDate)

summary(HESMH$admidate, useNA="ifany")

Consort1<-data.frame("Count" = length(unique(HESMH$llc_0037_stud_id)), "Description" = c(paste0("Limited to ", ExposureDate, " or earlier")))
Consort<-rbind(Consort, Consort1)

##limit to those who are no dementia in GDDPR or HES####
load("../data/RawCohorts/Dem_GDPPRHES.Rdata")
HESMH<-filter(HESMH, !(llc_0037_stud_id %in% ExclDementia$llc_0037_stud_id))

Consort1<-data.frame("Count" = length(unique(HESMH$llc_0037_stud_id)), "Description" = c("Not diagnosed with dementia in GDPPR or HES"))
Consort<-rbind(Consort, Consort1)

#Format one record per patient
HESMH<-HESMH%>%
  select(llc_0037_stud_id, HESDiagnosis, admidate)%>%
  distinct()%>%
  group_by(llc_0037_stud_id, HESDiagnosis)%>%
  mutate(FirstDiag = min(admidate), LastDiag = max(admidate))%>%
  ungroup()%>%
  group_by(llc_0037_stud_id)%>%
  select(-admidate)%>%
  mutate(FirstEver = min(FirstDiag), LastEver = max(LastDiag))%>%
  distinct()%>%
  pivot_wider(names_from = HESDiagnosis, values_from = c(FirstDiag, LastDiag))

#Create diagnosis
HESMH<-HESMH%>%  
  mutate(HESDiagnosis = case_when(!is.na(LastDiag_Schizophrenia) &!is.na(LastDiag_Bipolar) & LastDiag_Schizophrenia>=LastDiag_Bipolar ~ "Schizophrenia",
                                    !is.na(LastDiag_Schizophrenia) &!is.na(LastDiag_Bipolar) & LastDiag_Schizophrenia<LastDiag_Bipolar ~ "Bipolar",
                                    !is.na(LastDiag_Schizophrenia) ~ "Schizophrenia",
                                    !is.na(LastDiag_Bipolar) ~ "Bipolar",
                                    !is.na(`LastDiag_Psychosis`) ~ "Psychosis",
                                    !is.na(LastDiag_Depression) &  LastDiag_Depression >=(ExposureDate-(365.25*3))~ "Recent depression",
                                    !is.na(`LastDiag_Dissociative disorders`) & `LastDiag_Dissociative disorders` >=(ExposureDate-(365.25*3))|!is.na(`LastDiag_Eating disorders`) & `LastDiag_Eating disorders` >=(ExposureDate-(365.25*3)) |!is.na(`LastDiag_OCD`) & `LastDiag_OCD` >=(ExposureDate-(365.25*3)) | !is.na(`LastDiag_Personality disorder`) & `LastDiag_Personality disorder` >=(ExposureDate-(365.25*3)) |!is.na(`LastDiag_PTSD`) & `LastDiag_PTSD` >=(ExposureDate-(365.25*3)) ~ "Recent other",
                          !is.na(LastDiag_Depression) ~ "Historic depression",
                          !is.na(`LastDiag_Dissociative disorders`)|!is.na(`LastDiag_Eating disorders`)|!is.na(`LastDiag_OCD`) | !is.na(`LastDiag_Personality disorder`)|!is.na(`LastDiag_PTSD`) ~ "Historic other",
                          !is.na(`LastDiag_Anxiety`)|!is.na(`LastDiag_Other mood`)| !is.na(`LastDiag_Self harm`) ~ "SHAnxMood",
                                    TRUE ~ "CHECK"),
         RecentSHAnxMood = case_when(!is.na(`LastDiag_Anxiety`) & `LastDiag_Anxiety` >=(ExposureDate-(365.25*3)) |!is.na(`LastDiag_Other mood`)  & `LastDiag_Other mood` >=(ExposureDate-(365.25*3))| !is.na(`LastDiag_Self harm`)  & `LastDiag_Self harm` >=(ExposureDate-(365.25*3)) ~ 1,
                                    TRUE ~ 0))%>%
  mutate(HESDiagnosisDate = case_when(HESDiagnosis=="Schizophrenia" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                      HESDiagnosis=="Bipolar" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                      HESDiagnosis=="Psychosis" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                      HESDiagnosis=="Recent depression" | HESDiagnosis=="Historic depression" ~ FirstDiag_Depression,
                                      HESDiagnosis=="Recent other" | HESDiagnosis=="Historic other" ~ pmin(`FirstDiag_Dissociative disorders`, `FirstDiag_Eating disorders`, FirstDiag_OCD, `FirstDiag_Personality disorder`, FirstDiag_PTSD, na.rm=TRUE),
                                      HESDiagnosis=="SHAnxMood" ~ pmin(`FirstDiag_Other mood`, `FirstDiag_Self harm`, `FirstDiag_Anxiety`, na.rm=TRUE),
                                      TRUE ~ NA),
         LastHESDiagnosisDate = case_when(HESDiagnosis=="Schizophrenia" ~ LastDiag_Schizophrenia,
                                           HESDiagnosis=="Bipolar" ~ LastDiag_Bipolar,
                                           HESDiagnosis=="Psychosis" ~ LastDiag_Psychosis,
                                           HESDiagnosis=="Recent depression"|HESDiagnosis=="Historic depression" ~ LastDiag_Depression,
                                           HESDiagnosis=="Recent other" | HESDiagnosis=="Historic other"~ pmax(`LastDiag_Dissociative disorders`, `LastDiag_Eating disorders`, `LastDiag_OCD`, `LastDiag_Personality disorder`, `LastDiag_PTSD`, na.rm=TRUE),
                                           HESDiagnosis=="SHAnxMood" ~ pmax(`LastDiag_Other mood`, `LastDiag_Self harm`, `LastDiag_Anxiety`, na.rm=TRUE),
                                           TRUE ~ NA))%>%
  distinct()

table(HESMH$HESDiagnosis)
  
Consort<-Consort%>%
  mutate(Lag = lag(Count), Diff = Lag - Count)%>%
  select(-Lag)%>%
  mutate(Diff = case_when(Description == "HES MH ever" ~ NA,
                          TRUE ~ Diff))

HESMH<-select(HESMH,  llc_0037_stud_id, HESDiagnosis, HESDiagnosisDate, LastHESDiagnosisDate, RecentSHAnxMood)

ConsortHES<-Consort

save(ConsortHES, file = "../data/RawCohorts/ConsortHES.Rdata")
save(HESMH, file = "../data/RawCohorts/HESMH_Cohort.Rdata")






