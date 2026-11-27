########################################################################################
# Title: Extract blood pressure and covid observation screening
# 
# 
# Date: Tue Nov 04 09:22:55 2025 -------------
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")
library(tidyselect)
library(DescTools)

load("../data/RawCohorts/FinalCohortEHRSexEthn.Rdata")

# setup connection
conn <- odbcConnect(dsn="LLC_DB") 
# Get all table/viewnames avail in connection
allviews <- sqlTables(conn)
# just take ones attached to project schema
viewnames <- allviews[allviews$TABLE_SCHEM %in% "LLC_0037","TABLE_NAME"]
# and print to sense-check
print(viewnames) 

BP<-sqlQuery(conn,"SELECT *  FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Blood_pressure_screening_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Blood_pressure_screening_GDPPR_SNOMED_v0001.Code", as.is=TRUE)

BP<-filter(BP, llc_0037_stud_id %in% DemogCohort$llc_0037_stud_id)
  
save(BP, file = "../data/RawCohorts/BP.Rdata")        

####BP in everyone - later limit to 3 year####
Active<-DemogCohort%>%
  select(llc_0037_stud_id, Act1819, Act1920, Act2021, Act2122, Act2223, Act2324)

AnyBP<-BP%>%
  mutate(date = as.Date(date, format="%Y-%m-%d"),
         record_date = as.Date(record_date, format="%Y-%m-%d"),
         date = case_when(is.na(date) ~ record_date,
                          TRUE ~ date))%>%
  mutate(Year = case_when(date>="2018-04-01" & date<="2019-03-31" ~ "1819",
                          date>="2019-04-01" & date<="2020-03-31" ~ "1920",
                          date>="2020-04-01" & date<="2021-03-31" ~ "2021",
                          date>="2021-04-01" & date<="2022-03-31" ~ "2122",
                          date>="2022-04-01" & date<="2023-03-31" ~ "2223",
                          date>="2023-04-01" & date<="2024-03-31" ~ "2324",
                          TRUE ~ "DROP"))%>%
  filter(Year!="DROP")%>%
  group_by(llc_0037_stud_id, Year)%>%
  summarise(Count = n())%>%
  arrange(Year)%>%
  pivot_wider(names_from = Year, names_prefix = "Any", values_from = Count, values_fill=0)

# Merge to active cohort

AllBP<-merge(x=Active, y=AnyBP, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

ActVar<-vars_select(names(Active), starts_with("Act", ignore.case = TRUE))
BPVar<-vars_select(names(AllBP), starts_with("Any", ignore.case = TRUE))

for(i in (1:length(BPVar))){
  AllBP[paste0(BPVar[i])]<-if_else(AllBP[paste0(ActVar[i])]==0, 0, if_else(AllBP[paste0(BPVar[i])]>0, 1, 0))
  AllBP[paste0(BPVar[i])][is.na(AllBP[paste0(BPVar[i])])]<-0
}

#### Add in any BP####

AnyBP<-AllBP%>%
  select(llc_0037_stud_id, BP1819 = Any1819, BP1920 = Any1920, BP2021 = Any2021, BP2122 = Any2122, BP2223 = Any2223,
         BP2324 = Any2324)

DemogCohort<-merge(x=DemogCohort, y=AnyBP, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)
## COVID vaccine

CovidVacc<-sqlQuery(conn,"SELECT *  FROM LLC_0037.nhsd_CVS_v0003", as.is=TRUE)

CovidVacc<-filter(CovidVacc, llc_0037_stud_id %in% DemogCohort$llc_0037_stud_id)

save(CovidVacc, file = "../data/RawCohorts/CovidVacc.Rdata")         

DemogCohort$CovidVacc <- case_when(DemogCohort$llc_0037_stud_id %in% CovidVacc$llc_0037_stud_id ~1,
                                   TRUE ~ 0)
table(DemogCohort$CovidVacc)

save(DemogCohort, file = "../data/RawCohorts/FinalCohortBPCov.Rdata")








