########################################################################################
# Title: Extract cervical screening
# 
# 
# Date: # Tue Sep 23 11:41:43 2025 ------------------------------
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")
library(tidyselect)
library(DescTools)

load("../data/RawCohorts/FinalCohortIMD.Rdata")

Check<-filter(DemogCohort, Sex=="Unknown")

DemogCohort$AnyBP<-case_when(DemogCohort$BP1819==1 | DemogCohort$BP1920==1 |DemogCohort$BP2021==1 |DemogCohort$BP2122==1 |DemogCohort$BP2223==1| DemogCohort$BP2324==1 ~ "yes",
                             TRUE ~ "no")
DemogCohort$CovidVacc<-as.factor(DemogCohort$CovidVacc)


# setup connection
conn <- odbcConnect(dsn="LLC_DB") 
# Get all table/viewnames avail in connection
allviews <- sqlTables(conn)
# just take ones attached to project schema
viewnames <- allviews[allviews$TABLE_SCHEM %in% "LLC_0037","TABLE_NAME"]
# and print to sense-check
print(viewnames) 

Cervical<-sqlQuery(conn,"SELECT *  FROM LLC_0037.nhsd_gdppr_v0003 INNER JOIN CODELIST.llc_0037_a_Cervical_screening_GDPPR_SNOMED_v0001 ON LLC_0037.nhsd_gdppr_v0003.code = CODELIST.llc_0037_a_Cervical_screening_GDPPR_SNOMED_v0001.code", as.is=TRUE)

Cervical<-filter(Cervical, llc_0037_stud_id %in% DemogCohort$llc_0037_stud_id)

Cervical<-Cervical%>%
  mutate(date = as.Date(date, format="%Y-%m-%d"),
         record_date = as.Date(record_date, format="%Y-%m-%d"),
         date = case_when(is.na(date) ~ record_date,
                          TRUE ~ date))
  
save(Cervical, file = "../data/RawCohorts/Cervical.Rdata")         

#Find active
# Set final cohort for cervical cancer

####5 year programme ####
# To be eligible, have to be 24.5 or under 65 for at least three months of the year
DemogCohort<-DemogCohort%>%
  mutate(
    CervEligA1819 = case_when(Act1819==1 & as.numeric(as.Date("2019-03-31") - dob)/365.25 >=25 &  as.numeric(as.Date("2019-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         CervEligA1920 = case_when(Act1920==1 & as.numeric(as.Date("2020-03-31") - dob)/365.25>=25 &  as.numeric(as.Date("2020-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         CervEligA2021 = case_when(Act2021==1 & as.numeric(as.Date("2021-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2021-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         CervEligA2122 = case_when(Act2122==1 & as.numeric(as.Date("2022-03-31") - dob)/365.25 >=25& as.numeric(as.Date("2022-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         CervEligA2223 = case_when(Act2223==1 & as.numeric(as.Date("2023-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2023-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         CervEligA2324 = case_when(Act2324==1 & as.numeric(as.Date("2024-03-31") - dob)/365.25 >=25 &  as.numeric(as.Date("2024-03-31") - dob)/365.25 <65 & Sex=="Female" ~ 1,
                                  TRUE ~ 0),
         AnyCervEligAny = case_when(CervEligA1819==1|CervEligA1920==1|CervEligA2021==1|CervEligA2122==1|CervEligA2223==1|CervEligA2324==1 ~ 1,
                             TRUE ~ 0))


CervElig<-select(DemogCohort, llc_0037_stud_id, starts_with("CervEligA"))

#Find screened individuals
AnyCerv<-Cervical%>%
  mutate(Year = case_when(date>=as.Date("2018-04-01") & date<=as.Date("2019-03-31") ~ "1819",
                          date>=as.Date("2019-04-01") & date<=as.Date("2020-03-31") ~ "1920",
                          date>=as.Date("2020-04-01") & date<=as.Date("2021-03-31") ~ "2021",
                          date>=as.Date("2021-04-01") & date<=as.Date("2022-03-31") ~ "2122",
                          date>=as.Date("2022-04-01") & date<=as.Date("2023-03-31") ~ "2223",
                          date>=as.Date("2023-04-01") & date<=as.Date("2024-03-31") ~ "2324",
                          TRUE ~ "DROP"))%>%
  filter(Year!="DROP")%>%
  group_by(llc_0037_stud_id, Year)%>%
  summarise(Count = n())%>%
  arrange(Year)%>%
  pivot_wider(names_from = Year, names_prefix = "Any", values_from = Count, values_fill=0)

#By quarter
QCerv<-Cervical%>%
  mutate(Quarter = case_when(date>=as.Date("2018-04-01") & date<=as.Date("2018-06-30") ~ "18_2",
                          date>=as.Date("2018-07-01") & date<=as.Date("2018-09-30") ~ "18_3",
                          date>=as.Date("2018-10-01") & date<=as.Date("2018-12-31") ~ "18_4",
                          date>=as.Date("2019-01-01") & date<=as.Date("2019-03-31") ~ "19_1",
                          date>=as.Date("2019-04-01") & date<=as.Date("2019-06-30") ~ "19_2",
                          date>=as.Date("2019-07-01") & date<=as.Date("2019-09-30") ~ "19_3",
                          date>=as.Date("2019-10-01") & date<=as.Date("2019-12-31") ~ "19_4",
                          date>=as.Date("2020-01-01") & date<=as.Date("2020-03-31") ~ "20_1",
                          date>=as.Date("2020-04-01") & date<=as.Date("2020-06-30") ~ "20_2",
                          date>=as.Date("2020-07-01") & date<=as.Date("2020-09-30") ~ "20_3",
                          date>=as.Date("2020-10-01") & date<=as.Date("2020-12-31") ~ "20_4",
                          date>=as.Date("2021-01-01") & date<=as.Date("2021-03-31") ~ "21_1",
                          date>=as.Date("2021-04-01") & date<=as.Date("2021-06-30") ~ "21_2",
                          date>=as.Date("2021-07-01") & date<=as.Date("2021-09-30") ~ "21_3",
                          date>=as.Date("2021-10-01") & date<=as.Date("2021-12-31") ~ "21_4",
                          date>=as.Date("2022-01-01") & date<=as.Date("2022-03-31") ~ "22_1",
                          date>=as.Date("2022-04-01") & date<=as.Date("2022-06-30") ~ "22_2",
                          date>=as.Date("2022-07-01") & date<=as.Date("2022-09-30") ~ "22_3",
                          date>=as.Date("2022-10-01") & date<=as.Date("2022-12-31") ~ "22_4",
                          date>=as.Date("2023-01-01") & date<=as.Date("2023-03-31") ~ "23_1",
                          date>=as.Date("2023-04-01") & date<=as.Date("2023-06-30") ~ "23_2",
                          date>=as.Date("2023-07-01") & date<=as.Date("2023-09-30") ~ "23_3",
                          date>=as.Date("2023-10-01") & date<=as.Date("2023-12-31") ~ "23_4",
                          date>=as.Date("2024-01-01") & date<=as.Date("2024-03-31") ~ "24_1",
                          TRUE ~ "DROP"))%>%
  filter(Quarter!="DROP")%>%
  group_by(llc_0037_stud_id, Quarter)%>%
  summarise(Count = n())%>%
  arrange(Quarter)%>%
  pivot_wider(names_from = Quarter, names_prefix = "QS", values_from = Count, values_fill=0)

# Merge to active cohort

AllCerv<-merge(x=CervElig, y=AnyCerv, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
AllCerv<-merge(x=AllCerv, y=QCerv, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

EligAVar<-vars_select(names(CervElig), starts_with("CervEligA", ignore.case = TRUE))
CervVar<-vars_select(names(AllCerv), starts_with("Any", ignore.case = TRUE))

for(i in (1:length(CervVar))){
  AllCerv[paste0(CervVar[i])]<-if_else(AllCerv[paste0(EligAVar[i])]==0, 0, if_else(AllCerv[paste0(CervVar[i])]>0, 1, 0))
  AllCerv[paste0(CervVar[i])][is.na(AllCerv[paste0(CervVar[i])])]<-0
}

Cerv5<-AllCerv%>%
  select(llc_0037_stud_id, CervA1819 = Any1819, CervA1920 = Any1920, CervA2021 = Any2021, CervA2122 = Any2122, CervA2223 = Any2223,
         CervA2324 = Any2324)

DemogCohort<-merge(x=DemogCohort, y=Cerv5, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

### 3 year programme ###

DemogCohort<-DemogCohort%>%
  mutate(CervElig31819 = case_when(Act1819==1 & as.numeric(as.Date("2019-03-31") - dob)/365.25 >=25 &  as.numeric(as.Date("2019-03-31") - dob)/365.25 <50 & Sex=="Female"~ 1,
                                   TRUE ~ 0),
         CervElig31920 = case_when(Act1920==1 & as.numeric(as.Date("2020-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2020-03-31") - dob)/365.25 <50 & Sex=="Female"~ 1,
                          TRUE ~ 0),
         CervElig32021 = case_when(Act2021==1 & as.numeric(as.Date("2021-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2021-03-31") - dob)/365.25 <50 & Sex=="Female" ~ 1,
                          TRUE ~ 0),
         CervElig32122 = case_when(Act2122==1 & as.numeric(as.Date("2022-03-31") - dob)/365.25 >=25& as.numeric(as.Date("2022-03-31") - dob)/365.25 <50 & Sex=="Female"~ 1,
                          TRUE ~ 0),
         CervElig32223 = case_when(Act2223==1 & as.numeric(as.Date("2023-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2023-03-31") - dob)/365.25 <50 & Sex=="Female"~ 1,
                          TRUE ~ 0),
         CervElig32324 = case_when(Act2324==1 & as.numeric(as.Date("2024-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2024-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                                   TRUE ~ 0),
AnyCervElig3 = case_when(CervElig31819==1|CervElig31920==1|CervElig32021==1|CervElig32122==1|CervElig32223==1|CervElig32324==1 ~ 1,
                         TRUE ~ 0))
# Merge to active cohort
CervElig3<-select(DemogCohort, llc_0037_stud_id, starts_with("CervElig3"))

Cerv3<-merge(x=CervElig3, y=AnyCerv, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

Elig3Var<-vars_select(names(CervElig3), starts_with("CervElig3", ignore.case = TRUE))
CervVar<-vars_select(names(Cerv3), starts_with("Any", ignore.case = TRUE))

for(i in (1:length(CervVar))){
  Cerv3[paste0(CervVar[i])]<-if_else(Cerv3[paste0(Elig3Var[i])]==0, 0, if_else(Cerv3[paste0(CervVar[i])]>0, 1, 0))
  Cerv3[paste0(CervVar[i])][is.na(Cerv3[paste0(CervVar[i])])]<-0
}

Cerv3<-Cerv3%>%
  select(llc_0037_stud_id, Cerv31819 = Any1819, Cerv31920 = Any1920, Cerv32021 = Any2021, Cerv32122 = Any2122, Cerv32223 = Any2223,
         Cerv32324 = Any2324)

DemogCohort<-merge(x=DemogCohort, y=Cerv3, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

#### Now do it by quarter####

DemogCohort<-DemogCohort%>%
  mutate(QA18_2 = case_when(end>=as.Date("2018-06-30") & start<=as.Date("2018-04-01") ~ 1,
                               TRUE ~ 0),
         QA18_3 = case_when(end>=as.Date("2018-09-30") & start<=as.Date("2018-07-01") ~ 1,
                               TRUE ~ 0),
         QA18_4 = case_when(end>=as.Date("2018-12-31") & start<=as.Date("2018-10-01") ~ 1,
                               TRUE ~ 0),
         QA19_1 = case_when(end>=as.Date("2019-03-31") & start<=as.Date("2019-01-01")  ~ 1,
                               TRUE ~ 0),
         QA19_2 = case_when(end>=as.Date("2019-06-30") & start<=as.Date("2019-04-01") ~ 1,
                               TRUE ~ 0),
         QA19_3 = case_when(end>=as.Date("2019-09-30") & start<=as.Date("2019-07-01")  ~ 1,
                               TRUE ~ 0),
         QA19_4 = case_when(end>=as.Date("2019-12-31") & start<=as.Date("2019-10-01")~ 1,
                               TRUE ~ 0),
         QA20_1 = case_when(end>=as.Date("2020-03-31") & start<=as.Date("2020-01-01")~ 1,
                               TRUE ~ 0),
         QA20_2 = case_when(end>=as.Date("2020-06-30") & start<=as.Date("2020-04-01") ~ 1,
                               TRUE ~ 0),
         QA20_3 = case_when(end>=as.Date("2020-09-30") & start<=as.Date("2020-07-01") ~ 1,
                               TRUE ~ 0),
         QA20_4 = case_when(end>=as.Date("2020-12-31") & start<=as.Date("2020-10-01") ~ 1,
                               TRUE ~ 0),
         QA21_1 = case_when(end>=as.Date("2021-03-31") & start<=as.Date("2021-01-01")~ 1,
                               TRUE ~ 0),
         QA21_2 = case_when(end>=as.Date("2021-06-30") & start<=as.Date("2021-04-01") ~ 1,
                               TRUE ~ 0),
         QA21_3 = case_when(end>=as.Date("2021-09-30") & start<=as.Date("2021-07-01") ~ 1,
                               TRUE ~ 0),
         QA21_4 = case_when(end>=as.Date("2021-12-31") & start<=as.Date("2021-10-01") ~ 1,
                               TRUE ~ 0),
         QA22_1 = case_when(end>=as.Date("2022-03-31") & start<=as.Date("2022-01-01") ~ 1,
                               TRUE ~ 0),
         QA22_2 = case_when(end>=as.Date("2022-06-30") & start<=as.Date("2022-04-01") ~ 1,
                               TRUE ~ 0),
         QA22_3 = case_when(end>=as.Date("2022-09-30") & start<=as.Date("2022-07-01") ~ 1,
                               TRUE ~ 0),
         QA22_4 = case_when(end>=as.Date("2022-12-31") & start<=as.Date("2022-10-01")  ~ 1,
                               TRUE ~ 0),
         QA23_1 = case_when(end>=as.Date("2023-03-31") & start<=as.Date("2023-01-01")  ~ 1,
                               TRUE ~ 0),
         QA23_2 = case_when(end>=as.Date("2023-06-30") & start<=as.Date("2023-04-01") ~ 1,
                               TRUE ~ 0),
         QA23_3 = case_when(end>=as.Date("2023-09-30") & start<=as.Date("2023-07-01")  ~ 1,
                               TRUE ~ 0),
         QA23_4 = case_when(end>=as.Date("2023-12-31") & start<=as.Date("2023-10-01")  ~ 1,
                               TRUE ~ 0),
         QA24_1 = case_when(end>=as.Date("2024-03-31") & start<=as.Date("2024-01-01") ~ 1,
                               TRUE ~ 0))

DemogCohort<-DemogCohort%>%
  mutate(QE18_2 = case_when(QA18_2==1 & as.numeric(as.Date("2018-06-30") - dob)/365.25 >=25 &  as.numeric(as.Date("2018-06-30") - dob)/365.25 <50 & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE18_3 = case_when(QA18_3==1 & as.numeric(as.Date("2018-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2018-09-30") - dob)/365.25 <50 & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE18_4 = case_when(QA18_4==1 & as.numeric(as.Date("2018-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2018-12-31") - dob)/365.25 <50 & Sex=="Female" ~ 1,
                               TRUE ~ 0),
         QE19_1 = case_when(QA19_1==1 & as.numeric(as.Date("2019-03-31") - dob)/365.25 >=25& as.numeric(as.Date("2019-03-31") - dob)/365.25 <50 & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE19_2 = case_when(QA19_2==1 & as.numeric(as.Date("2019-06-30") - dob)/365.25 >=25&  as.numeric(as.Date("2019-06-30") - dob)/365.25 <50 & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE19_3 = case_when(QA19_3==1 & as.numeric(as.Date("2019-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2019-09-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE19_4 = case_when(QA19_4==1 & as.numeric(as.Date("2019-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2019-12-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE20_1 = case_when(QA20_1==1 & as.numeric(as.Date("2020-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2020-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE20_2 = case_when(QA20_2==1 & as.numeric(as.Date("2020-06-30") - dob)/365.25 >=25&  as.numeric(as.Date("2020-06-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE20_3 = case_when(QA20_3==1 & as.numeric(as.Date("2020-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2020-09-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE20_4 = case_when(QA20_4==1 & as.numeric(as.Date("2020-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2020-12-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE21_1 = case_when(QA21_1==1 & as.numeric(as.Date("2021-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2021-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE21_2 = case_when(QA21_2==1 & as.numeric(as.Date("2021-06-30") - dob)/365.25 >=25&  as.numeric(as.Date("2021-06-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE21_3 = case_when(QA21_3==1 & as.numeric(as.Date("2021-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2021-09-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE21_4 = case_when(QA21_4==1 & as.numeric(as.Date("2021-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2021-12-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE22_1 = case_when(QA22_1==1 & as.numeric(as.Date("2022-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2022-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE22_2 = case_when(QA22_2==1 & as.numeric(as.Date("2022-06-30") - dob)/365.25 >=25&  as.numeric(as.Date("2022-06-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                            TRUE ~ 0),
         QE22_3 = case_when(QA22_3==1 & as.numeric(as.Date("2022-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2022-09-30") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE22_4 = case_when(QA22_4==1 & as.numeric(as.Date("2022-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2022-12-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE23_1 = case_when(QA23_1==1 & as.numeric(as.Date("2023-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2023-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE23_2 = case_when(QA23_2==1 & as.numeric(as.Date("2023-06-30") - dob)/365.25 >=25&  as.numeric(as.Date("2023-04-01") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE23_3 = case_when(QA23_3==1 & as.numeric(as.Date("2023-09-30") - dob)/365.25 >=25&  as.numeric(as.Date("2023-07-01") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE23_4 = case_when(QA23_4==1 & as.numeric(as.Date("2023-12-31") - dob)/365.25 >=25&  as.numeric(as.Date("2023-12-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0),
         QE24_1 = case_when(QA24_1==1 & as.numeric(as.Date("2024-03-31") - dob)/365.25 >=25&  as.numeric(as.Date("2024-03-31") - dob)/365.25 <50  & Sex=="Female"~ 1,
                               TRUE ~ 0))

# Merge to active cohort
CervQ<-select(DemogCohort, llc_0037_stud_id, starts_with("QE"))

CervQ<-merge(x=CervQ, y=QCerv, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

EligQVar<-vars_select(names(CervQ), starts_with("QE", ignore.case = TRUE))
CervQVar<-vars_select(names(QCerv), starts_with("QS", ignore.case = TRUE))

for(i in (1:length(CervQVar))){
  CervQ[paste0(CervQVar[i])]<-if_else(CervQ[paste0(EligQVar[i])]==0, 0, if_else(CervQ[paste0(CervQVar[i])]>0, 1, 0))
  CervQ[paste0(CervQVar[i])][is.na(CervQ[paste0(CervQVar[i])])]<-0
}

CervQ<-CervQ%>%
  select(llc_0037_stud_id, starts_with("QS", ignore.case = TRUE))

DemogCohort<-merge(x=DemogCohort, y=CervQ, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

### Now look at the number with complete screening####

#Make these the same as NHS logic
DemogCohort<-DemogCohort%>%
  mutate(Elig3Sep2021_a = case_when(QE21_3>0 ~ 1,
                         TRUE ~ 0),
Elig3Mar2022_a = case_when(QE22_1>0 ~ 1,
                         TRUE ~ 0),
Elig3Mar2023_a = case_when(QE23_1>0~ 1,
                         TRUE ~ 0),
Elig3Mar2024_a = case_when(QE24_1>0 ~ 1,
                         TRUE ~ 0),
Elig3Mar2024_b = case_when(QE20_4>0 & QE21_1>0 & QE21_2>0 & QE21_3>0 & QE21_4>0 & QE22_1>0 & QE22_2>0 & QE22_3>0 & QE22_4>0 & QE23_1>0 & QE23_2>0 & QE23_3>0 & QE23_4>0 & QE24_1>0 ~ 1,
                           TRUE ~ 0))

CompleteCerv<-Cervical%>%
  mutate(Complete3Sep2021_a = case_when(date>=as.Date("2018-04-01") & date<=as.Date("2021-09-30") ~ 1,
                                      TRUE ~ 0),
    Complete3Mar2022_a = case_when(date>=as.Date("2018-10-01") & date<=as.Date("2022-03-31") ~ 1,
                          TRUE ~ 0),
         Complete3Mar2023_a = case_when(date>=as.Date("2019-10-01") & date<=as.Date("2023-03-31") ~ 1,
                                              TRUE ~ 0),
         Complete3Mar2024_a = case_when(date>=as.Date("2020-10-01") & date<=as.Date("2024-03-31") ~ 1,
                                                 TRUE ~ 0),
    Complete3Mar2024_b = case_when(date>=as.Date("2020-10-01") & date<=as.Date("2024-03-31") ~ 1,
                                   TRUE ~ 0),
    )%>%
  select(llc_0037_stud_id, Complete3Sep2021_a, Complete3Mar2022_a, Complete3Mar2023_a, Complete3Mar2024_a, Complete3Mar2024_b)%>%
  group_by(llc_0037_stud_id)%>%
  mutate(Complete3Sep2021_a = sum(Complete3Sep2021_a), Complete3Mar2022_a=sum(Complete3Mar2022_a), Complete3Mar2023_a = sum(Complete3Mar2023_a), Complete3Mar2024_a = sum(Complete3Mar2024_a), Complete3Mar2024_b = sum(Complete3Mar2024_b) )%>%
  distinct()

Elig<-select(DemogCohort, llc_0037_stud_id, Elig3Sep2021_a,Elig3Mar2022_a,Elig3Mar2023_a, Elig3Mar2024_a, Elig3Mar2024_b)

EligVar<-vars_select(names(Elig), starts_with("Elig3", ignore.case = TRUE))
CervVar<-vars_select(names(CompleteCerv), starts_with("Complete", ignore.case = TRUE))

CompleteScreen<-merge(x=CompleteCerv, y=Elig, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

for(i in (1:length(CervVar))){
  CompleteScreen[paste0(CervVar[i])]<-if_else(CompleteScreen[paste0(EligVar[i])]==0, 0, if_else(CompleteScreen[paste0(CervVar[i])]>0, 1, 0))
  CompleteScreen[paste0(CervVar[i])][is.na(CompleteScreen[paste0(CervVar[i])])]<-0
}

CompleteScreen<-CompleteScreen%>%
  select(llc_0037_stud_id, Complete3Sep2021_a, Complete3Mar2022_a, Complete3Mar2023_a, Complete3Mar2024_a, Complete3Mar2024_b)

DemogCohort<-merge(x=DemogCohort, y=CompleteScreen, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

## Final eligible cohort ####

#Create consort
CervConsort<-data.frame("Count" = length(unique(DemogCohort$llc_0037_stud_id)), "Description" = c("Final cohort"))

Cerv<-filter(DemogCohort, Sex == "Female")

Consort1<-data.frame("Count" = length(unique(Cerv$llc_0037_stud_id)), "Description" = c("Females only"))
CervConsort<-rbind(CervConsort, Consort1) 

Cerv<-filter(Cerv, Act1819==1 |Act1920==1|Act2021==1|Act2122==1|Act2223==1|Act2324==1)

Consort1<-data.frame("Count" = length(unique(Cerv$llc_0037_stud_id)), "Description" = c("Active between 1 Apr 2018 and 31 Mar 2024"))
CervConsort<-rbind(CervConsort, Consort1) 

Cerv<-filter(Cerv, AnyCervEligAny==1)

Consort1<-data.frame("Count" = length(unique(Cerv$llc_0037_stud_id)), "Description" = c("Age between 25 and 64"))
CervConsort<-rbind(CervConsort, Consort1) 

CervConsort<-CervConsort%>%
  mutate(Lag = lag(Count), Diff = Lag - Count)%>%
  select(-Lag)%>%
  mutate(Diff = case_when(Description == "Final cohort" ~ NA,
                          TRUE ~ Diff))

save(CervConsort, file = "../data/RawCohorts/Cerv_consort.Rdata")

table(Cerv$BP1819, useNA="ifany")
table(Cerv$CervA1819, useNA="ifany")
table(Cerv$Cerv31819, useNA="ifany")
table(Cerv$Complete3Sep2021, useNA="ifany")

####Quarterly BP for those eligible for 3 years####

load("../data/RawCohorts/BP.Rdata")

QBP<-BP%>%
  mutate(date = as.Date(date, format="%Y-%m-%d"),
         record_date = as.Date(record_date, format="%Y-%m-%d"),
         date = case_when(is.na(date) ~ record_date,
                          TRUE ~ date))%>%
  mutate(Quarter = case_when(date>=as.Date("2018-04-01") & date<=as.Date("2018-06-30") ~ "18_2",
                             date>=as.Date("2018-07-01") & date<=as.Date("2018-09-30") ~ "18_3",
                             date>=as.Date("2018-10-01") & date<=as.Date("2018-12-31") ~ "18_4",
                             date>=as.Date("2019-01-01") & date<=as.Date("2019-03-31") ~ "19_1",
                             date>=as.Date("2019-04-01") & date<=as.Date("2019-06-30") ~ "19_2",
                             date>=as.Date("2019-07-01") & date<=as.Date("2019-09-30") ~ "19_3",
                             date>=as.Date("2019-10-01") & date<=as.Date("2019-12-31") ~ "19_4",
                             date>=as.Date("2020-01-01") & date<=as.Date("2020-03-31") ~ "20_1",
                             date>=as.Date("2020-04-01") & date<=as.Date("2020-06-30") ~ "20_2",
                             date>=as.Date("2020-07-01") & date<=as.Date("2020-09-30") ~ "20_3",
                             date>=as.Date("2020-10-01") & date<=as.Date("2020-12-31") ~ "20_4",
                             date>=as.Date("2021-01-01") & date<=as.Date("2021-03-31") ~ "21_1",
                             date>=as.Date("2021-04-01") & date<=as.Date("2021-06-30") ~ "21_2",
                             date>=as.Date("2021-07-01") & date<=as.Date("2021-09-30") ~ "21_3",
                             date>=as.Date("2021-10-01") & date<=as.Date("2021-12-31") ~ "21_4",
                             date>=as.Date("2022-01-01") & date<=as.Date("2022-03-31") ~ "22_1",
                             date>=as.Date("2022-04-01") & date<=as.Date("2022-06-30") ~ "22_2",
                             date>=as.Date("2022-07-01") & date<=as.Date("2022-09-30") ~ "22_3",
                             date>=as.Date("2022-10-01") & date<=as.Date("2022-12-31") ~ "22_4",
                             date>=as.Date("2023-01-01") & date<=as.Date("2023-03-31") ~ "23_1",
                             date>=as.Date("2023-04-01") & date<=as.Date("2023-06-30") ~ "23_2",
                             date>=as.Date("2023-07-01") & date<=as.Date("2023-09-30") ~ "23_3",
                             date>=as.Date("2023-10-01") & date<=as.Date("2023-12-31") ~ "23_4",
                             date>=as.Date("2024-01-01") & date<=as.Date("2024-03-31") ~ "24_1",
                             TRUE ~ "DROP"))%>%
  filter(Quarter!="DROP")%>%
  group_by(llc_0037_stud_id, Quarter)%>%
  summarise(Count = n())%>%
  arrange(Quarter)%>%
  pivot_wider(names_from = Quarter, names_prefix = "QBP", values_from = Count, values_fill=0)

# Merge to active cohort
BPQ<-select(DemogCohort, llc_0037_stud_id, starts_with("QE"))
AllBP<-merge(x=BPQ, y=QBP, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

ActVar<-vars_select(names(AllBP), starts_with("QE", ignore.case = TRUE))
BPVar<-vars_select(names(AllBP), starts_with("QBP", ignore.case = TRUE))

for(i in (1:length(BPVar))){
  AllBP[paste0(BPVar[i])]<-if_else(AllBP[paste0(ActVar[i])]==0, 0, if_else(AllBP[paste0(BPVar[i])]>0, 1, 0))
  AllBP[paste0(BPVar[i])][is.na(AllBP[paste0(BPVar[i])])]<-0
}

AllBP<-AllBP%>%
  select(llc_0037_stud_id, starts_with("QBP", ignore.case = TRUE))

Cerv<-merge(x=Cerv, y=AllBP, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)

####Also sort BP for just active 3 year group####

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

AllBP<-merge(x=CervElig3, y=AnyBP, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

# Change to binary and set to zero if not active

ActVar<-vars_select(names(CervElig3), starts_with("CervElig3", ignore.case = TRUE))
BPVar<-vars_select(names(AllBP), starts_with("Any", ignore.case = TRUE))

for(i in (1:length(BPVar))){
  AllBP[paste0(BPVar[i])]<-if_else(AllBP[paste0(ActVar[i])]==0, 0, if_else(AllBP[paste0(BPVar[i])]>0, 1, 0))
  AllBP[paste0(BPVar[i])][is.na(AllBP[paste0(BPVar[i])])]<-0
}

#### Add in any BP####

AnyBP<-AllBP%>%
  select(llc_0037_stud_id, CBP1819 = Any1819, CBP1920 = Any1920, CBP2021 = Any2021, CBP2122 = Any2122, CBP2223 = Any2223,
         CBP2324 = Any2324)

Cerv<-merge(x=Cerv, y=AnyBP, by="llc_0037_stud_id", all.x=TRUE, all.y=FALSE)


save(Cerv, file = "../data/RawCohorts/Cerv.Rdata")

