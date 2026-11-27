########################################################################################
# Title: Add in IMD
# 
# 
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")

load("../data/RawCohorts/FinalCohortBPCov.Rdata")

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
Place<-sqlQuery(conn,"SELECT * FROM LLC_0037.PLACE_imd_england_v0001_20250123", as.is=TRUE)
Place<-select(Place, lsoa = lsoa11cd_e, IMD = imd2019eng, region = rgn11nm)


lsoa<-sqlQuery(conn,"SELECT * FROM LLC_0037.UKLLC_nhse_lsoa11_dataset_mapping_v0004_20250807", as.is=TRUE)
lsoa<-lsoa%>%
  filter(lsoa$llc_0037_stud_id %in% DemogCohort$llc_0037_stud_id)

#Find most recent LSOA
lsoa<-lsoa%>%
  rename(lsoa = lsoa11cd_e)%>%
  filter(!is.na(lsoa))%>%
  filter(record_date<=as.Date("2024-03-31"))%>%
  group_by(llc_0037_stud_id)%>%
  mutate(max=max(record_date))%>%
  filter(max==record_date)%>%
  ungroup()

length(unique(lsoa$llc_0037_stud_id))

#Sort out ties - take GDPPR
lsoa<-lsoa%>%
  group_by(llc_0037_stud_id)%>%
  mutate(n=n(),
         priority= case_when(origin=="GDPPR" ~ 1,
                             origin=="HESAPC" ~ 2,
                             origin=="HESOP" ~ 3,
                             origin=="HESAE" ~ 4,
                             TRUE ~ 5))%>%
  mutate(minpriority = min(priority, na.rm=TRUE))%>%
  filter(priority == minpriority)%>%
  mutate(n=n())

length(unique(lsoa$llc_0037_stud_id))

#If still tied just take first
lsoa<-lsoa%>%
  group_by(llc_0037_stud_id)%>%
  mutate(row = row_number())%>%
  filter(row == 1)%>%
  select(llc_0037_stud_id, lsoa)

lsoa$lsoa<-sub("\\.0$", "", lsoa$lsoa)

IMD<-merge(x=lsoa, y=Place, by="lsoa", all.x=TRUE, all.y=FALSE)
DemogCohort<-merge(x=DemogCohort, y=IMD, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

table(DemogCohort$IMD, useNA="ifany")
table(DemogCohort$region, useNA="ifany")

DemogCohort$IMD<-as.factor(DemogCohort$IMD)

save(DemogCohort, file = "../data/RawCohorts/FinalCohortIMD.Rdata")
