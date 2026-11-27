########################################################################################
# Title: Creating a cohort of patients with severe mental illness recorded in GDPPR or HES data
# 
# Definition taken before 01/11/2019 with 6 month wash out:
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

#Denominator for eligible patients####
#Contains avail from, cohort, linkage to each external set, national opt out, join date and status
Denom<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_study_permissions_v0001_20250407", as.is=TRUE)

save(Denom, file = "../data/RawCohorts/Denom.Rdata")

Consort<-data.frame("Count" = length(unique(Denom$llc_0037_stud_id)), "Description" = c("Individuals in the TRE"))

#NHS presence - presence across all NHS data sets - we only want those who are in:
#GDPPR, HES or MHSDS
NHSPresence<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_nhse_patient_service_usage_v0009_20250806 WHERE
                      GDPPR_count>0 OR HES_count>0 OR MHSDS_count>0", as.is=TRUE)

save(NHSPresence, file = "../data/RawCohorts/NHSPresence.Rdata")

Consort1<-data.frame("Count" = length(unique(NHSPresence$llc_0037_stud_id)), "Description" = c("Has NHS data"))
Consort<-rbind(Consort, Consort1)

GDPPRPresence<-filter(NHSPresence, GDPPR_count>0)

Consort1<-data.frame("Count" = length(unique(GDPPRPresence$llc_0037_stud_id)), "Description" = c("Has GDPPR data"))
Consort<-rbind(Consort, Consort1)

#GDPPR####
#Pull in observations for SMI and depression

Bipolar<-sqlQuery(conn,"SELECT *  FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Bipolar_disorder_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Bipolar_disorder_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Lithium<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Lithium_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Lithium_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Psychosis<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_other_psychosis_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_other_psychosis_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Schizophrenia<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_schizophrenia_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_schizophrenia_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Dementia<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_dementia_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_dementia_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Depression<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Depression_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Depression_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

Antipsychotics<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Antipsychotics_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Antipsychotics_GDPPR_SNOMED_v0001.Code", as.is=TRUE)                 

Dementia$MH<-"Dementia"
Schizophrenia$MH<-"Schizophrenia"
Bipolar$MH<-"Bipolar"
Psychosis$MH<-"Psychosis"
Lithium$MH<-"Lithium"
Depression$MH<-"Depression"
Antipsychotics$MH<-"Antipsychotics"

MHGDPPR<-rbind(Schizophrenia, Bipolar, Psychosis, Lithium, Depression, Antipsychotics)

##Create a flow diagram to log exclusions
Consort1<-data.frame("Count" = length(unique(MHGDPPR$llc_0037_stud_id)), "Description" = c("GDPPR MH ever"))
Consort<-rbind(Consort, Consort1)

##Exclude those after exposure date####
MHGDPPR<-MHGDPPR%>%
  mutate(date = as.Date(date, format="%Y-%m-%d"),
         record_date = as.Date(record_date, format="%Y-%m-%d"),
         date = case_when(date<=as.Date("1900-01-01") ~ NA_Date_,
                          TRUE ~ date),
         record_date = case_when(record_date<=as.Date("1900-01-01") ~ NA_Date_,
                                 TRUE ~ record_date))%>%
  mutate(date = case_when(is.na(date) ~ record_date,
                          TRUE ~ date))%>%
  filter(date<=ExposureDate)%>%
  mutate(MH = case_when(MH == "Lithium" ~ "Bipolar",
                               TRUE ~ MH))%>%
  group_by(llc_0037_stud_id, MH)%>%
  mutate(FirstDiag = min(date, na.rm=TRUE), LastDiag = max(date, na.rm=TRUE))%>%
  select(llc_0037_stud_id, MH, FirstDiag, LastDiag)%>%
  distinct()%>%
  group_by(llc_0037_stud_id)%>%
  mutate(FirstEver = min(FirstDiag, na.rm=TRUE), LastEver = max(LastDiag, na.rm=TRUE))%>%
  pivot_wider(names_from = MH, values_from = c(FirstDiag, LastDiag))%>%
  ungroup()

length(unique(MHGDPPR$llc_0037_stud_id))
    
Consort1<-data.frame("Count" = length(unique(MHGDPPR$llc_0037_stud_id)), "Description" = c(paste0("Limited to ", ExposureDate, " or earlier")))
Consort<-rbind(Consort, Consort1)

##Exclude dementia on or in 6 months after diagnosis####
ExclDementia<-Dementia%>%
  mutate(date = as.Date(date, format="%Y-%m-%d"),
         record_date = as.Date(record_date, format="%Y-%m-%d"),
         date = case_when(date<=as.Date("1900-01-01") ~ NA_Date_,
                          TRUE ~ date),
         record_date = case_when(record_date<=as.Date("1900-01-01") ~ NA_Date_,
                                 TRUE ~ record_date))%>%
  mutate(date = case_when(is.na(date) ~ record_date,
                          TRUE ~ date))%>%
  filter(date<FUDate)%>%
  group_by(llc_0037_stud_id)%>%
  mutate(date=min(date, na.rm=TRUE))%>%
  select(llc_0037_stud_id, demdate=date)%>%
  distinct()

#Bring in HES APC and remove those with a HES diagnosis of dementia
HESDementia<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_hesapc_v0003 WHERE LLC_0037.nhsd_hesapc_v0003.diag_3_concat LIKE '%F%' OR LLC_0037.nhsd_hesapc_v0003.diag_4_concat LIKE '%F%'", as.is=TRUE)

HESDementia<-HESDementia%>%
  mutate(AnyDiagnosis = case_when(grepl("F00|F01|F02|F03|G30", diag_3_concat) |grepl("F00|F01|F02|F03|G30", diag_4_concat) ~ "Dementia",
                                  TRUE ~ "DROP"))%>%
  filter(AnyDiagnosis =="Dementia")%>%
  mutate(admidate = as.Date(admidate, format="%Y-%m-%d"))%>%
  filter(admidate != as.Date ("1800-01-01"))%>%
  filter(admidate < FUDate)%>%
  group_by(llc_0037_stud_id)%>%
  mutate(admidate=min(admidate, na.rm=TRUE))%>%
  select(llc_0037_stud_id, HESDemdate = admidate)%>%
  distinct()

ExclDementia<-merge(x=ExclDementia, y=HESDementia, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

ExclDementia<-ExclDementia%>%
  group_by(llc_0037_stud_id)%>%
  mutate(FinalDem = pmin(demdate, HESDemdate, na.rm=TRUE))%>%
  select(llc_0037_stud_id, FinalDem)

save(ExclDementia, file = "../data/RawCohorts/Dem_GDPPRHES.Rdata")

MHGDPPR<-merge(x=MHGDPPR, y=ExclDementia, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

MHGDPPR<-MHGDPPR%>%
  mutate(Dementia = case_when(as.numeric(FinalDem - FirstEver) <182.625 ~ 1,
                              TRUE ~ 0))%>%
  filter(Dementia==0)

Consort1<-data.frame("Count" = length(unique(MHGDPPR$llc_0037_stud_id)), "Description" = c("No dementia in HES or GDPPR"))
Consort<-rbind(Consort, Consort1)

##Define diagnosis step 1####

MHGDPPR<-MHGDPPR%>%  
  mutate(GDPPRDiagnosis = case_when(!is.na(LastDiag_Schizophrenia) &!is.na(LastDiag_Bipolar) & LastDiag_Schizophrenia>=LastDiag_Bipolar ~ "Schizophrenia",
                                    !is.na(LastDiag_Schizophrenia) &!is.na(LastDiag_Bipolar) & LastDiag_Schizophrenia<LastDiag_Bipolar ~ "Bipolar",
                                    !is.na(LastDiag_Schizophrenia) ~ "Schizophrenia",
                                    !is.na(LastDiag_Bipolar) ~ "Bipolar",
                                    !is.na(LastDiag_Psychosis) ~ "Psychosis",
                                    !is.na(LastDiag_Depression) ~ "Depression",
                                    !is.na(LastDiag_Antipsychotics) ~ "Antipsychotics",
                                    TRUE ~ "CHECK"))%>%
  mutate(GDPPRDiagnosisDate = case_when(GDPPRDiagnosis=="Schizophrenia" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                        GDPPRDiagnosis=="Bipolar" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                        GDPPRDiagnosis=="Psychosis" ~ pmin(FirstDiag_Schizophrenia,FirstDiag_Bipolar,FirstDiag_Psychosis, na.rm=TRUE),
                                        GDPPRDiagnosis=="Depression" ~ FirstDiag_Depression,
                                        GDPPRDiagnosis=="Antipsychotics" ~ FirstDiag_Antipsychotics,
                             TRUE ~ NA))%>%
  distinct()%>%
  mutate(Recent = case_when(LastEver>=(ExposureDate-(365.25*3)) ~ 1,
                                    TRUE ~ 0),
         LastGDPPRDiagnosisDate = case_when(GDPPRDiagnosis=="Schizophrenia" ~ LastDiag_Schizophrenia,
                                            GDPPRDiagnosis=="Bipolar" ~ LastDiag_Bipolar,
                                            GDPPRDiagnosis=="Psychosis" ~ LastDiag_Psychosis,
                                            GDPPRDiagnosis=="Depression" ~ LastDiag_Depression,
                                            GDPPRDiagnosis=="Antipsychotics" ~ LastDiag_Antipsychotics))

length(unique(MHGDPPR$llc_0037_stud_id))

table(MHGDPPR$GDPPRDiagnosis)

#Format tables and save####

MHGDPPR<-select(MHGDPPR,  llc_0037_stud_id, GDPPRDiagnosis, GDPPRDiagnosisDate, GDPPRRecent =  Recent,  LastGDPPRDiagnosisDate)

Consort<-Consort%>%
  mutate(Lag = lag(Count), Diff = Lag - Count)%>%
  select(-Lag)%>%
  mutate(Diff = case_when(Description == "Individuals in the TRE" ~ NA,
                          TRUE ~ Diff))

ConsortGDPPR<-Consort

save(ConsortGDPPR, file = "../data/RawCohorts/ConsortGDPPR.Rdata")
save(MHGDPPR, file = "../data/RawCohorts/MHGDPPR_Cohort.Rdata")
