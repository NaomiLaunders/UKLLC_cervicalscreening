########################################################################################
# Title: Creating a cohort of patients with severe or complex mental illness recorded in MHSDS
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

#Denominator for eligible patients####
#Contains avail from, cohort, linkage to each external set, national opt out, join date and status
load("../data/RawCohorts/Denom.Rdata")

#NHS presence - presence across all NHS data sets - we only want those who are in:
#GDPPR, HES or MHSDS
load("../data/RawCohorts/NHSPresence.Rdata")

#GDPPR and HES cohorts
load("../data/RawCohorts/HESMH_Cohort.Rdata")
load("../data/RawCohorts/MHGDPPR_Cohort.Rdata")

##Limit to those who have some presence in GDPPR####
GDPPRPresence<-subset(NHSPresence, GDPPR_count>0)
Consort<-data.frame("Count" = length(unique(GDPPRPresence$llc_0037_stud_id)), "Description" = c("Has GDPPR data"))

#Check for duplicates####
#View the tables
MHSDSTables<-filter(allviews, grepl("MHSDS", TABLE_NAME))

#Refer to MHSDS data model and ETOS and work through colour coded tables

#Patient tables (yellow)
#Just patient indicators and care coordinators that are of use
#Patient indicators does not include the fields in data dictionary that define LD/autism
MHSDSPatID<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS001MPI_v0003", as.is=TRUE)

#Chart of dates
Graph<-MHSDSPatID%>%
  mutate(Month= month(recordstartdate),
         Year = year(recordstartdate))%>%
  group_by(Month, Year)%>%
  arrange(Year, Month)%>%
  summarise(UniqueIDs = n_distinct(mhs001uniqid))

Graph1<-ggplot(data=Graph, aes(x=Month, y=UniqueIDs, group=Year))+
  geom_line()





Dups<-select(MHSDSPatID, llc_0037_stud_id, recordnumber, mhs001uniqid, uniqsubmissionid)
length(which(Dups$recordnumber != Dups$mhs001uniqid))

#Record id should be unique for combinations of submission id and patient id

Dups<-Dups%>%
  select(llc_0037_stud_id, recordnumber)%>%
  distinct()%>%
  group_by(llc_0037_stud_id)%>%
  mutate(RecordsPerPatSub= n())%>%
  ungroup%>%
  group_by(recordnumber)%>%
  mutate(PatSubsPerRecord= n())%>%
  ungroup

Check<-select(Dups, llc_0037_stud_id, PatSubsPerRecord)
Check<-filter(Check, PatSubsPerRecord>1)
Check<-distinct(Check)

#Its not because some patients occur in multiple cohorts. Therefore create patrecord and check it's unique
MHSDSPatID$PatRecord<-paste0(MHSDSPatID$llc_0037_stud_id, "-", MHSDSPatID$recordnumber)

length(unique(MHSDSPatID$PatRecord))

Dups<-MHSDSPatID%>%
  group_by(PatRecord)%>%
  mutate(n=n())

#Otherwise because start and end date are null and extract not the same across records
MHSDSPatID<-MHSDSPatID%>%
  group_by(PatRecord)%>%
  mutate(extract_date = as.Date(extract_date, format="%Y-%m-%d"),
           avail_from_dt = as.Date(avail_from_dt, format="%Y-%m-%d"))%>%
  mutate(extract_date= max(extract_date),
         avail_from_dt = min(avail_from_dt))%>%
  ungroup()%>%
  distinct()

#Use referrals to make broad exclusions####

##Referrals####
MHSDSRef<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS101Referral_v0003", as.is=TRUE)

##Limit to unique referral events (there may still be duplicate submissions)###
MHSDSRef<-MHSDSRef%>%
  filter(llc_0037_stud_id %in% GDPPRPresence$llc_0037_stud_id)%>%
  mutate(PatRecord = paste0(llc_0037_stud_id, "-", recordnumber))%>%
  mutate(UniqueRef = case_when(is.na(puniqservreqid) ~ uniqservreqid_deid,
                               TRUE ~ puniqservreqid))%>%
  mutate(UniquePatRef = paste0(PatRecord, "-", UniqueRef))%>%
  select(-nic_number, -avail_from_dt, -extract_date)%>%
  distinct()

length(unique(MHSDSRef$PatRecord))
length(unique(MHSDSRef$UniqueRef))
length(unique(MHSDSRef$UniquePatRef))

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c("Any referral to MHSDS"))
Consort<-rbind(Consort, Consort1)

Check<-MHSDSRef%>%
  group_by(PatRecord)%>%
  mutate(n=n())%>%
  filter(n>1)%>%
  arrange(PatRecord, n())


##Limit to referrals on or before Exposure date####
#Sort out referral time
MHSDSRef<-MHSDSRef%>%
  mutate(referralrequestreceiveddate = as.Date(referralrequestreceiveddate, format="%Y-%m-%d"),
         referralrequestreceivedtime = as.Date(referralrequestreceivedtime, format="%Y-%m-%d"),
         servdischdate = as.Date(servdischdate, format="%Y-%m-%d"), 
         servdischtime = as.Date(servdischtime, format="%Y-%m-%d"),
         recordstartdate = as.Date(recordstartdate, format="%Y-%m-%d"),
         recordenddate = as.Date(recordenddate, format="%Y-%m-%d"))%>%
  mutate(End = case_when(!is.na(servdischdate) & servdischdate>as.Date("2000-01-01") ~ servdischdate,
                         !is.na(servdischtime) & servdischtime>as.Date("2000-01-01") ~ servdischtime,
                         !is.na(recordenddate) & recordenddate>as.Date("2000-01-01") ~ recordenddate,
                         !is.na(servdischdate)  ~ servdischdate,
                         !is.na(servdischtime)  ~ servdischtime,
                         !is.na(recordenddate) ~ recordenddate,
                         TRUE ~ NA),
         Start = case_when(!is.na(referralrequestreceiveddate) & referralrequestreceiveddate>as.Date("2000-01-01")~ referralrequestreceiveddate,
                           !is.na(referralrequestreceivedtime) & referralrequestreceivedtime>as.Date("2000-01-01")~ referralrequestreceivedtime,
                           !is.na(recordstartdate) & recordstartdate>as.Date("2000-01-01")~ recordstartdate,
                           !is.na(referralrequestreceiveddate) ~ referralrequestreceiveddate,
                           !is.na(referralrequestreceivedtime) ~ referralrequestreceivedtime,
                           !is.na(recordstartdate) ~ recordstartdate,
                           TRUE ~ NA))

summary(MHSDSRef$End)
summary(MHSDSRef$Start)
summary(MHSDSRef$month_id)
Check<-filter(MHSDSRef, Start<as.Date("2000-01-01"))

#Keep referrals that are open in stud period, assume those before 2000 are old and ended before 2016 unless an end date is present. 

MHSDSRef<-filter(MHSDSRef, Start<=ExposureDate)

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c(paste0("Referral starts on or before ", ExposureDate)))
Consort<-rbind(Consort, Consort1)                            

#Doesn't end before three years before exposure date
MHSDSRef<-filter(MHSDSRef, End>=(ExposureDate - (365.25*3))|is.na(End)| End<=as.Date("1900-01-01"))

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c(paste0("Referral ends before 3 years before ", ExposureDate)))
Consort<-rbind(Consort, Consort1)
                            
#If Start or End is before 2000, make sure month is in range
#If dates are NA use month number. April 1900 = 0001, so April 2016 would be 1393 and Jan 2016 1390, 1430 = Nov 2019
#Create dates from month_id

MHSDSRef<-MHSDSRef%>%
  mutate(MonthDate = as.Date(((month_id*365.25)/12), origin = "1900-01-01"))


MHSDSRef<-filter(MHSDSRef, is.na(End) & MonthDate<=ExposureDate | End>=as.Date("1900-01-01") | End<=as.Date("1900-01-01") & MonthDate<=ExposureDate)

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c(paste0("Missing end date but record month is before ", ExposureDate)))
Consort<-rbind(Consort, Consort1)

#If start<=01-01-1900 then set to monthdate
MHSDSRef<-MHSDSRef%>%
  mutate(Start = case_when(Start<=as.Date("1900-01-01") ~ MonthDate,
                           TRUE ~ Start))

##limit to those who are no dementia in GDDPR or HES####
load("../data/RawCohorts/Dem_GDPPRHES.Rdata")

MHSDSRef<-filter(MHSDSRef, !(llc_0037_stud_id %in% ExclDementia$llc_0037_stud_id))

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c("Dementia diagnosis in GDPPR or HES on or before 2019"))
Consort<-rbind(Consort, Consort1)

##Limit to those over 18 on Follow up just to reduce numbers####

Age<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_nhse_patient_demo_mortality_v0008_20250807", as.is=TRUE)
MHSDSAge<-Age%>%
  filter(llc_0037_stud_id %in% MHSDSRef$llc_0037_stud_id)%>%
  select(llc_0037_stud_id, dob_year_month)%>%
  mutate(dob = paste0(dob_year_month, "01"))%>%
  mutate(dob = as.Date(dob, format = "%Y%m%d"))

MHSDSRef<-merge(x=MHSDSRef, y=MHSDSAge, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

#Sort missing age
MissAge<-filter(MHSDSRef, is.na(dob))
CohortDem<-sqlQuery(conn, "SELECT * FROM LLC_0037.RETURNED_sociodemo_harmonised_selfreport_v0007_20250108", as.is=TRUE)
CohortDem<-filter(CohortDem, object=="llc_age" & llc_0037_stud_id %in% MissAge$llc_0037_stud_id)
length(unique(CohortDem$llc_0037_stud_id))

#LLC have confirmed age is calculated on 01-01-2025
CohortDem$Newdob<-as.Date("2025-01-01") - (as.numeric(CohortDem$value)*365.25)

CohortDem<-select(CohortDem, llc_0037_stud_id, Newdob)
MHSDSRef<-merge(x=MHSDSRef, y=CohortDem, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)
MHSDSRef$dob[is.na(MHSDSRef$dob)]<-MHSDSRef$Newdob[is.na(MHSDSRef$dob)]

summary(MHSDSRef$dob, useNA="ifany")

MHSDSRef<-select(MHSDSRef, -Newdob)

MHSDSRef$AgeAtStart<-as.numeric(MHSDSRef$Start-MHSDSRef$dob) /365.25
MHSDSRef$AgeAtFU<-as.numeric(FUDate-MHSDSRef$dob) /365.25

MHSDSRef<-filter(MHSDSRef, AgeAtFU>=18 | is.na(dob)) #Keep NAs in and remove any with missing dob at the end

Consort1<-data.frame("Count" = length(unique(MHSDSRef$llc_0037_stud_id)), "Description" = c(paste0("Under 18 at start of follow up")))
Consort<-rbind(Consort, Consort1)

##Limit patient file####
MHSDSPatID<-filter(MHSDSPatID, PatRecord %in% MHSDSRef$PatRecord)

##Referral diagnosis####

#Pull in and limit to those referrals we are interested in
MHSDSRefDiag<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS604PrimDiag_v0003", as.is=TRUE)
MHSDSRefDiag<-MHSDSRefDiag%>%
  filter(llc_0037_stud_id %in% GDPPRPresence$llc_0037_stud_id)%>%
  mutate(PatRecord = paste0(llc_0037_stud_id, "-", recordnumber))%>%
  mutate(UniqueRef = case_when(is.na(puniqservreqid) ~ uniqservreqid_deid,
                               TRUE ~ puniqservreqid))%>%
  mutate(UniquePatRef = paste0(PatRecord, "-", UniqueRef))%>%
  select(-nic_number, -avail_from_dt, -extract_date)%>%
  distinct()%>%
  filter(UniquePatRef %in% MHSDSRef$UniquePatRef)

length(unique(MHSDSRefDiag$UniquePatRef))

#load code lists
BipolarCodes<-sqlQuery(conn,"SELECT *  FROM CODELIST.llc_0037_a_Bipolar_disorder_GDPPR_SNOMED_v0001", as.is=TRUE)
DepressionCodes<-sqlQuery(conn,"SELECT * FROM CODELIST.llc_0037_a_Depression_GDPPR_SNOMED_v0001", as.is=TRUE)
PsychosisCodes<-sqlQuery(conn,"SELECT * FROM CODELIST.llc_0037_a_other_psychosis_GDPPR_SNOMED_v0001", as.is=TRUE)
SchizophreniaCodes<-sqlQuery(conn,"SELECT * FROM CODELIST.llc_0037_a_schizophrenia_GDPPR_SNOMED_v0001", as.is=TRUE)
DementiaCodes<-sqlQuery(conn,"SELECT * FROM CODELIST.llc_0037_a_dementia_GDPPR_SNOMED_v0001", as.is=TRUE)
#OtherCodes<-read.table(file="../DataIn/BroadMHSDS_v2.txt", header=TRUE, colClasses=c("conceptId" = "character"))

SNOMED<-sqlQuery(conn,"SELECT *  FROM CODELIST.SCT_DESCRIPTION_41_UKLLC_TRUNCATED_v0001_20250925", as.is=TRUE)

MHSDSRefDiag<-MHSDSRefDiag%>%
  mutate(PrimaryDiagnosis = case_when(grepl("F50", primdiag)  ~ "MH",
                                           grepl("G30", primdiag) ~ "Exclude",
                                           grepl("F64|F65|F66", primdiag) ~ "Exclude",
                                      grepl("Y1|Y2|Y30|Y31|Y32|Y33|Y34|X6|X7|X80|X81|X82|X83|X84|Y870|Y872|Y87.0|Y87.2", primdiag) ~ "Selfharm",
                                      grepl("Z004|Z00.4|Z046|Z04.6|Z731|Z73.1|Z730|Z73.0|Z733|Z73.3", primdiag) ~ "MH",
                                      grepl("F0|F1|Z721|Z72.1|Z722|Z722.2|Z864|Z86.4", primdiag) ~ "Exclude",
                                      grepl("F2|F3|F4|F6|F99", primdiag) ~ "MH",
                                      grepl("F5", primdiag) ~ "Exclude",
                                      grepl("F7|F8|F9|Z61|Z62", primdiag) ~ "LD",
                                      grepl("R4", primdiag) ~ "Unknown",
                                      primdiag %in% BipolarCodes$Code ~ "MH",
                                      primdiag %in% SchizophreniaCodes$Code ~ "MH",
                                      primdiag %in% DepressionCodes$Code ~ "MH",
                                      primdiag %in% PsychosisCodes$Code ~ "MH",
                                      primdiag %in% DementiaCodes$Code ~ "Exclude",
                                      grepl("^[A-Z]", primdiag) ~ "Exclude",
                                      TRUE ~ "Check"))

CheckCodes<-filter(MHSDSRefDiag, PrimaryDiagnosis=="Check")
SNOMED<-select(SNOMED, conceptId, term)
CheckCodes<-merge(x=CheckCodes, y=SNOMED, by.x="primdiag", by.y="conceptId", all.x=FALSE, all.y=FALSE)

##Just double check there's nothing odd about synonyms####
SYN<-sqlQuery(conn,"SELECT *  FROM CODELIST.SCT_DESCRIPTION_41_v0001_20250925", as.is=TRUE)
SYN<-SYN%>%
  filter(conceptId %in% CheckCodes$primdiag)%>%
  select(conceptId, term)%>%
  group_by(conceptId)%>%
  mutate(n=n())%>%
  filter(n>1)

##Some examples SNOMED codes where we need to be careful#

#397940009: Child abuse - unclear whether perpetrator or victim unless look at synonyms
#406506008: hyperkinetic disorder: A very old term for ADHD that would be easy to drop from code lists for ADHD. Many of the other synonyms do say ADHD.
#1855002: Most suggest learning disability, but "altered mental state" doesn't. Luckily this isn't the term pulled into the truncated version.

#Group them

CheckCodes<-CheckCodes%>%
  select(primdiag, term)%>%
  distinct()%>%
  mutate(Diag= case_when(grepl("Bipolar|Dissociative|anx|depress|anorexia|personality|Bulimia|phobia|Mental health assessment|traumatic", term, ignore.case = TRUE) ~ "MH",
                         grepl("Asperger|Autism|Behav|attention|Pervasive|Developmental|Hyperkinetic|Learning", term, ignore.case = TRUE) ~ "LD",
                         grepl("medication|Blood|Compassion|Physical|Psychoeducation", term, ignore.case = TRUE) ~ "Unknown",
                         grepl("drug|Child", term, ignore.case = TRUE) ~ "Exclude",
                         TRUE ~ "Check"))

MHSDSRefDiag<-merge(x=MHSDSRefDiag, y=CheckCodes, by="primdiag", all.x=TRUE, all.y=FALSE)
MHSDSRefDiag<-MHSDSRefDiag%>%
  mutate(PrimaryDiagnosis = case_when(PrimaryDiagnosis=="Check" ~ Diag,
                                      TRUE ~ PrimaryDiagnosis))%>%
  select(-Diag)

table(MHSDSRefDiag$PrimaryDiagnosis, useNA="ifany")
table(MHSDSRefDiag$primdiag[is.na(MHSDSRefDiag$PrimaryDiagnosis)])

MHSDSRefDiag$PrimaryDiagnosis[is.na(MHSDSRefDiag$PrimaryDiagnosis)]<-"Unknown"

#Bind them back onto referrals
#Not always unique. If MH make it MH then apply in heirarchy
MHSDSRefDiag<-MHSDSRefDiag%>%
  select(UniquePatRef, PrimaryDiagnosis)%>%
  distinct()%>%
  group_by(UniquePatRef)%>%
  pivot_wider(names_from = PrimaryDiagnosis, values_from = PrimaryDiagnosis)

MHSDSRefDiag<-MHSDSRefDiag%>%  
  mutate(PrimDiag = case_when(MH == "MH" ~ "MH",
                              LD == "LD" ~ "LD",
                              Exclude == "Exclude" ~ "Exclude",
                              Selfharm == "Selfharm" ~ "Selfharm",
                              Unknown == "Unknown" ~ "Unknown",
                              TRUE ~ "Check"))%>%
  select(UniquePatRef, PrimDiag)%>%
  distinct()

table(MHSDSRefDiag$PrimDiag, useNA="ifany")

MHSDSRef<-merge(x=MHSDSRef, y=MHSDSRefDiag, by="UniquePatRef", all.x=TRUE, all.y=TRUE)
MHSDSRef$PrimDiag[is.na(MHSDSRef$PrimDiag)]<-"Unknown"

##Service team referred to####
Service<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS102ServiceTypeReferredTo_v0003", as.is=TRUE)

Service<-Service%>%
  filter(llc_0037_stud_id %in% GDPPRPresence$llc_0037_stud_id)%>%
  mutate(PatRecord = paste0(llc_0037_stud_id, "-", recordnumber))%>%
  mutate(UniqueRef = case_when(is.na(puniqservreqid) ~ uniqservreqid_deid,
                               TRUE ~ puniqservreqid))%>%
  mutate(UniquePatRef = paste0(PatRecord, "-", UniqueRef))%>%
  select(-nic_number, -avail_from_dt, -extract_date)%>%
  distinct()%>%
  filter(UniquePatRef %in% MHSDSRef$UniquePatRef)
  
length(unique(Service$PatRecord))
length(unique(Service$UniqueRef))
length(unique(Service$UniquePatRef))
  
#Ignore camhs tier as everyone is over 18 and could be mental health
table(Service$camhstier, useNA="ifany")
table(Service$servteamtypereftomh, useNA="ifany")  

Service<-Service%>%
  mutate(ServType = case_when(servteamtypereftomh == "B02"| servteamtypereftomh == "C01"|servteamtypereftomh == "C04"| servteamtypereftomh == "E01"|servteamtypereftomh == "E02"|servteamtypereftomh == "E03" ~ "LD",
                             servteamtypereftomh == "C05"|servteamtypereftomh == "C06"|servteamtypereftomh == "C07"|servteamtypereftomh == "CAM"|servteamtypereftomh == "D02"|servteamtypereftomh == "D08"|servteamtypereftomh == "E04"~ "Unknown",
                             servteamtypereftomh == "A15"|servteamtypereftomh == "A17"|servteamtypereftomh == "C08" |servteamtypereftomh == "D01"|servteamtypereftomh == "D07" ~ "Exclude",
                             startsWith(servteamtypereftomh, "A") | servteamtypereftomh=="B01" | servteamtypereftomh=="C02"|servteamtypereftomh=="C03"|servteamtypereftomh == "C09"|servteamtypereftomh == "C10"|servteamtypereftomh=="D03"|servteamtypereftomh=="D04"|servteamtypereftomh=="D05"|servteamtypereftomh=="D06"|startsWith(servteamtypereftomh, "F")|servteamtypereftomh=="Z01"|servteamtypereftomh=="Z02"~ "MH",
                             TRUE ~ "Unknown"))

table(Service$ServType, useNA="ifany")
table(Service$servteamtypereftomh[Service$ServType=="Unknown"], useNA="ifany")

#merge to referrals
Service<-select(Service, UniquePatRef, ServType)

MHSDSRef<-merge(x=MHSDSRef, y=Service, by="UniquePatRef", all.x=TRUE, all.y=TRUE)
MHSDSRef$ServType[is.na(MHSDSRef$ServType)]<-"Unknown"
table(MHSDSRef$ServType, useNA="ifany")

###Reason for referral##
#If primary reason for referral is neurodevelopmental (24), autism (25/26) or LD (30) then mark as LD. Also consider behavioural as LD
#So we are not considering secondary reason in other referral table
table(MHSDSRef$primreasonreferralmh)

MHSDSRef<-MHSDSRef%>%
  mutate(Reason = case_when(primreasonreferralmh=="24"|primreasonreferralmh=="25"|primreasonreferralmh=="26"|primreasonreferralmh=="30" ~ "LD",
                            primreasonreferralmh=="#N"|primreasonreferralmh=="0"|primreasonreferralmh=="54"|primreasonreferralmh=="99"|primreasonreferralmh=="F5"|primreasonreferralmh=="L1"|is.na(primreasonreferralmh) | primreasonreferralmh=="17" ~ "Unknown", 
                            primreasonreferralmh=="08"|primreasonreferralmh=="8" ~ "Exclude",
                            primreasonreferralmh=="09"|primreasonreferralmh=="9" ~ "Exclude",
                            primreasonreferralmh=="10" ~ "Unknown",
                            primreasonreferralmh=="16"~ "Exclude",
                            primreasonreferralmh=="15" ~ "Selfharm",
                            primreasonreferralmh=="19"|primreasonreferralmh=="21"|primreasonreferralmh=="22"|primreasonreferralmh=="23"|primreasonreferralmh=="31"~ "Unknown",
                            primreasonreferralmh=="20"|primreasonreferralmh=="28" ~ "Exclude",
                            TRUE ~ "MH"))

table(MHSDSRef$Reason, MHSDSRef$primreasonreferralmh)

##ReasonOAT####
table(MHSDSRef$reasonoat, useNA="ifany") 
MHSDSRef$OA_MH<-0
MHSDSRef$OA_MH[MHSDSRef$reasonoat>9 & MHSDSRef$reasonoat<16]<-1

###Referal service code####
#LD = learning disability, ASD = Autism, YPHTT - young person home treatment team
#MI = mental illness, ED = eating disorder, ABI = acute brain injury

MHSDSRef<-MHSDSRef%>%
  mutate(SpecialisedCode = case_when(grepl("LD|ASD", specialisedmhservicecode, ignore.case=TRUE) ~ "LD",
                                     grepl("MI|ED", specialisedmhservicecode, ignore.case=TRUE) ~ "MH",
                                     grepl("ABI", specialisedmhservicecode, ignore.case=TRUE) ~ "Exclude",
                                     grepl("YPHTT", specialisedmhservicecode, ignore.case=TRUE) ~ "Unknown",
                                     grepl("NCBPS22B|NCBP22C", specialisedmhservicecode, ignore.case=TRUE) ~ "Unknown",
                                     grepl("NCBPS22U|NCBP22U", specialisedmhservicecode, ignore.case=TRUE) ~ "Unknown",
                                     grepl("NCBPS22V|NCBP22V", specialisedmhservicecode, ignore.case=TRUE) ~ "MH",
                                     grepl("NCBPS23K|NCBP23K", specialisedmhservicecode, ignore.case=TRUE) ~ "Unknown",
                                     grepl("NCBPS08Y|NCBP08Y", specialisedmhservicecode, ignore.case=TRUE) ~ "Exclude", #neuropsych
                                     grepl("NCBP22E|NCBPS22E", specialisedmhservicecode, ignore.case=TRUE) ~ "MH", #eatingdisorder
                                     grepl("NCBP22A|NCBPS22A|NCBP22Z|NCBPS22Z|NCBP42D|NCBPS42D", specialisedmhservicecode, ignore.case=TRUE) ~ "Exclude", #gender
                                     grepl("NCBP22F|NCBPS22F|NCBP22H|NCBPS22H|NCBP22O|NCBPS22O|NCBP22T|NCBPS22T", specialisedmhservicecode, ignore.case=TRUE) ~ "MH", #OCD, PD
                                     grepl("NCBP22P|NCBPS22P", specialisedmhservicecode, ignore.case=TRUE) ~ "MH", #perinatal
                                     grepl("710", specialisedmhservicecode, ignore.case=TRUE) ~ "MH",
                                     grepl("700", specialisedmhservicecode, ignore.case=TRUE) ~ "LD",
                                     is.na(specialisedmhservicecode)|  grepl("999|711|715|960|Other", specialisedmhservicecode, ignore.case=TRUE) ~ "Unknown",
                                     TRUE ~ "Unknown"))

table(MHSDSRef$SpecialisedCode)

##CareContact####
#Don't consider because these are contacts beyond the person initially referred to. Keep as primary reason for referral only

#Look at specialised codes - presence suggests MH

##CareCoordinator####
CareCoord<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS006MHCareCoord_v0003", as.is=TRUE)

CareCoord<-CareCoord%>%
  mutate(PatRecord = paste0(llc_0037_stud_id, "-", recordnumber))%>%
  filter(PatRecord %in% MHSDSRef$PatRecord)%>%
  select(-nic_number, -avail_from_dt, -extract_date)%>%
  distinct()%>%
  mutate(startdateasscarecoord = as.Date(startdateasscarecoord, format="%Y-%m-%d"),
         enddateasscarecoord = as.Date(enddateasscarecoord, format="%Y-%m-%d"))%>%
  filter(startdateasscarecoord<=ExposureDate & (enddateasscarecoord>=(ExposureDate-(365.25*3))|is.na(enddateasscarecoord)))
  
CareCoord<-CareCoord%>%
  mutate(CareCoodinator = case_when(careprofservorteamtypeassoc == "B02"| careprofservorteamtypeassoc == "C01"|careprofservorteamtypeassoc == "C04"| careprofservorteamtypeassoc == "E01"|careprofservorteamtypeassoc == "E02"|careprofservorteamtypeassoc == "E03" ~ "LD",
                              careprofservorteamtypeassoc == "C05"|careprofservorteamtypeassoc == "C06"|careprofservorteamtypeassoc == "C07"|careprofservorteamtypeassoc == "CAM"|careprofservorteamtypeassoc == "D02"|careprofservorteamtypeassoc == "D08"|careprofservorteamtypeassoc == "E04"~ "Unknown",
                              careprofservorteamtypeassoc == "A15"|careprofservorteamtypeassoc == "A17"|careprofservorteamtypeassoc == "C08" |careprofservorteamtypeassoc == "D01"|careprofservorteamtypeassoc == "D07" ~ "Exclude",
                              startsWith(careprofservorteamtypeassoc, "A") | careprofservorteamtypeassoc=="B01" | careprofservorteamtypeassoc=="C02"|careprofservorteamtypeassoc=="C03"|careprofservorteamtypeassoc == "C09"|careprofservorteamtypeassoc == "C10"|careprofservorteamtypeassoc=="D03"|careprofservorteamtypeassoc=="D04"|careprofservorteamtypeassoc=="D05"|careprofservorteamtypeassoc=="D06"|startsWith(careprofservorteamtypeassoc, "F")|careprofservorteamtypeassoc=="Z01"|careprofservorteamtypeassoc=="Z02"~ "MH",
                              TRUE ~ "Unknown"))
table(CareCoord$CareCoodinator) 

CareCoord<-CareCoord%>%
  select(PatRecord, CareCoodinator)%>%
  filter(!is.na(CareCoodinator))%>%
  distinct()%>%
  group_by(PatRecord)%>%
  pivot_wider(names_from = CareCoodinator, values_from = CareCoodinator)

CareCoord<-CareCoord%>%  
  mutate(CareCoord = case_when(MH == "MH" ~ "MH",
                              LD == "LD" ~ "LD",
                              Exclude == "Exclude" ~ "Exclude",
                              Unknown == "Unknown" ~ "Unknown",
                              TRUE ~ "Check"))%>%
  select(PatRecord, CareCoord)%>%
  distinct()

MHSDSRef<-merge(x=MHSDSRef, y=CareCoord, by="PatRecord", all.x=TRUE, all.y=TRUE)

##Care plan####
Plan<-sqlQuery(conn,"SELECT * FROM LLC_0037.nhsd_MHSDS_MHS008CarePlanType_v0003", as.is=TRUE)

Plan<-Plan%>%
  mutate(PatRecord = paste0(llc_0037_stud_id, "-", recordnumber))%>%
  filter(PatRecord %in% MHSDSRef$PatRecord)%>%
  select(-nic_number, -avail_from_dt, -extract_date)%>%
  distinct()%>%
  mutate(careplancreatdate = as.Date(careplancreatdate, format="%Y-%m-%d"))%>%
  filter(careplancreatdate<=ExposureDate)%>% 
  mutate(Plan = case_when(careplantypemh==10 ~ "MH",
                          careplantypemh==11 ~ "MH",
                          careplantypemh==12 ~ "MH",
                          careplantypemh==14 ~ "MH",
                          TRUE ~ "Unknown"))

length(unique(Plan$PatRecord))

Plan<-Plan%>%
  select(PatRecord, Plan)%>%
  filter(Plan=="MH")%>%
  distinct()

MHSDSRef<-merge(x=MHSDSRef, y=Plan, by="PatRecord", all.x=TRUE, all.y=TRUE)

MHSDSRef<-select(MHSDSRef, llc_0037_stud_id, PrimDiag, ServType, Reason, OA_MH, SpecialisedCode, CareCoord, Plan, Start)
MHSDSRef$Plan[is.na(MHSDSRef$Plan)]<-"Unknown"
MHSDSRef$CareCoord[is.na(MHSDSRef$CareCoord)]<-"Unknown"

MHSDSRef<-MHSDSRef%>%
  mutate(RefType = case_when(PrimDiag=="Unknown" & ServType=="Unknown" & Reason=="Unknown"& OA_MH==0 & SpecialisedCode=="Unknown" & CareCoord=="Unknown" & Plan=="Unknown" ~ "Unknown",
                             OA_MH==1|Plan=="MH"|PrimDiag=="MH"|Reason=="MH" ~ "MH",
                             PrimDiag=="LD"|Reason=="LD" ~ "LD",
                             PrimDiag=="Exclude"|Reason=="Exclude" ~ "Exclude",
                             PrimDiag=="Selfharm"|Reason=="Selfharm" ~ "Selfharm",
                             ServType=="MH" | SpecialisedCode=="MH"|CareCoord=="MH" ~ "MH",
                             ServType=="LD" | SpecialisedCode=="LD"|CareCoord=="LD" ~ "LD",
                             ServType=="Exclude" | SpecialisedCode=="Exclude"|CareCoord=="Exclude" ~ "Exclude",
                             TRUE ~ "Unknown"))
MHSDSRef<-MHSDSRef%>%
  group_by(llc_0037_stud_id)%>%
  mutate(MHSDSRefDate = min(Start, na.rm=TRUE))
                             
PatRef<-MHSDSRef%>%
  select(llc_0037_stud_id, RefType, MHSDSRefDate)%>%
  group_by(llc_0037_stud_id)%>%
  distinct()%>%
  group_by(llc_0037_stud_id)%>%
  pivot_wider(names_from = RefType, values_from = RefType)

PatRef<-PatRef%>%  
  mutate(RefType = case_when(MH == "MH" ~ "MH",
                               LD == "LD" ~ "LD",
                             Selfharm == "Selfharm" ~ "Selfharm",
                               Exclude == "Exclude" ~ "Exclude",
                               Unknown == "Unknown" ~ "Unknown",
                               TRUE ~ "Check"))%>%
  select(llc_0037_stud_id, RefType, MHSDSRefDate)%>%
  distinct()

Consort<-Consort%>%
  mutate(Lag = lag(Count), Diff = Lag - Count)%>%
  select(-Lag)%>%
  mutate(Diff = case_when(Description == "Has GDPPR data" ~ NA,
                          TRUE ~ Diff))

ConsortMHSDS<-Consort
MHSDSMH<-PatRef

save(ConsortMHSDS, file = "../data/RawCohorts/ConsortMHSDS.Rdata")
save(MHSDSMH, file = "../data/RawCohorts/MHSDSMH_Cohort.Rdata")

  
                 