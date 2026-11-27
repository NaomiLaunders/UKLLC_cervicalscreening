########################################################################################
# Title: Harmonise sex and ethnicity variables from cohort files
# 
# 
# Date: # Tue Sep 23 11:41:43 2025 ------------------------------
#
#######################################################################################
source("../syntax/R/1a_SetUp.R")

load("../data/RawCohorts/AllCohorts.Rdata")
load("../data/RawCohorts/FinalCohortEHR.Rdata")
load("../data/RawCohorts/Denom.Rdata")

#load labels
conn <- odbcConnect(dsn="LLC_DB") 
# Get all table/viewnames avail in connection
allviews <- sqlTables(conn)

values<-sqlQuery(conn, "SELECT * FROM VALUE.all_values", as.is=TRUE)

#Focus on housing, education, income and ethnicity
#Limit to those, with a time point field

#Harmonised variables####
#load cohort variables and NHS variables
Cohort<-all_dfs_w_labs$returned_sociodemo_harmonised_selfreport_v0007_20250108
Cohort$llc_0037_stud_id<-as.character(Cohort$llc_0037_stud_id)
Cohort<-filter(Cohort, llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)
length(unique(Cohort$llc_0037_stud_id))
table(Cohort$object)

#Pull in NHS data
NHS<-sqlQuery(conn, "SELECT * FROM LLC_0037.UKLLC_nhse_patient_demo_mortality_v0008_20250807", as.is=TRUE)
NHS<-filter(NHS, llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)

Sex<-Cohort%>%
  filter(object == "llc_sex")%>%
  select(llc_0037_stud_id, value) %>%
  distinct()%>%
  mutate(Sex=case_when(value==0 ~ "Male",
                       value==1 ~ "Female",
                       TRUE~"Unknown"))%>%
  select(-value)
length(unique(Sex$llc_0037_stud_id))

Sex1<-NHS%>%
  select(llc_0037_stud_id, sex) %>%
  distinct()%>%
  mutate(Sex1=case_when(sex=="1.0" ~ "Male",
                        sex=="2.0" ~ "Female",
                        TRUE~"Unknown"))%>%
  select(-sex)
length(unique(Sex1$llc_0037_stud_id))

Sex<-merge(x=Sex, y=Sex1, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
length(which(Sex$Sex != Sex$Sex1))

Sex<-Sex%>%
  mutate(SexFin = case_when(Sex==Sex1 ~ Sex,
                            is.na(Sex) ~ Sex1,
                            is.na(Sex1) ~ Sex,
                            Sex=="Unknown" ~ Sex1,
                            Sex1=="Unknown" ~ Sex,
                            TRUE ~ "Check"))

#Gender, group non-binary, prefer to self identify and prefer not to say into one category           
Gender<-Cohort%>%
  filter(object == "llc_gender")%>%
  select(llc_0037_stud_id, value) %>%
  distinct()%>%
  mutate(Gender=case_when(value==0 ~ "Male",
                          value==1 ~ "Female",
                          value==3|value==5|value==6 ~ "non binary etc",
                          TRUE~"Unknown"))%>%
  distinct()%>%
  select(-value)
length(unique(Gender$llc_0037_stud_id))

Sex<-merge(x=Sex, y=Gender, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

#If in the cohort studies they have set their biological sex to one and gender to the other, and NHS doesn't agree
#Or if they have listed gender as non-binary and their sex doesn't match assume they answered the sex question correctly
#Assume their cohort biological sex is correct

Sex<-Sex%>%
  mutate(SexConflict = case_when(Sex!=Sex1 & (Sex!="Unknown" & Sex1!="Unknown") ~ 1,
                                 TRUE ~ 0),
         SexFin = case_when(Sex=="Female" & Sex1=="Male" & (Gender=="Male"|Gender=="non binary etc") ~ "Female",
                            Sex=="Male" & Sex1=="Female" & (Gender=="Female"|Gender=="non binary etc") ~ "Male",
                            Sex=="Male" & Gender=="Male" ~ "Male",
                            Sex=="Female" & Gender=="Female" ~ "Female",
                            SexFin=="Check" ~ "Unknown",
                            TRUE ~ SexFin),
         GenderFin = case_when(Sex=="Female" & Sex1=="Male" & Gender=="Male" ~ "non binary etc",
                               Sex=="Male" & Sex1=="Female" & Gender=="Female" ~ "non binary etc",
                               TRUE ~ Gender))
Sex<-select(Sex, llc_0037_stud_id, Sex=SexFin, SexConflict)
FinalCohort<-merge(x=FinalCohort, y=Sex, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
FinalCohort$Sex[is.na(FinalCohort$Sex)]<-"Unknown"

#Ethnicity - Take 7 if we have it, otherwise take next
#7: 0=White, 1=Black, 2=South Asian, 3=Other Asian, 4=Mixed, 5=Other, 99=Na'
#6: 0=White, 1=Black, 4=Mixed, 5=Other, 99=NA, 6=Asian(inc. Chinese)
#3:0=White, 7=Non-white, 99=NA
Ethnicity<-Cohort%>%
  filter(object == "llc_ethnic3"|object == "llc_ethnic6"|object == "llc_ethnic7")%>%
  select(llc_0037_stud_id, object, value) %>%
  distinct()%>%
  mutate(Ethnicity = case_when((object=="llc_ethnic7"|object=="llc_ethnic6"|object=="llc_ethnic3") & value ==0 ~ "White",
                               (object=="llc_ethnic7"|object=="llc_ethnic6") & value ==1 ~ "Black",
                               object=="llc_ethnic7" & value ==2 ~ "South Asian",
                               object=="llc_ethnic7" & value ==3 ~ "Other Asian",
                               (object=="llc_ethnic7"|object=="llc_ethnic6") & value ==4 ~ "Mixed",
                               (object=="llc_ethnic7"|object=="llc_ethnic6") & value ==5 ~ "Other",
                               object=="llc_ethnic6" & value ==6 ~ "Asian",
                               object=="llc_ethnic3" & value ==7 ~ "Non-white",
                               TRUE ~ NA),
         Ethnicity=as.factor(Ethnicity))

Ethnicity<-Ethnicity%>%
  select(-value, -object)%>%
  distinct()%>%
  group_by(llc_0037_stud_id)%>%
  mutate(n=n())%>%
  filter(n==1|(n>1 & Ethnicity!="Non-white" ))%>%
  mutate(n=n(),
         EthnicityFinal = case_when(n==1 ~ Ethnicity,
                                    TRUE ~ "Check"))%>%
  pivot_wider(names_from=Ethnicity, values_from = Ethnicity)%>%
  mutate(EthnicityFinal = case_when(n==1 ~ EthnicityFinal,
                                    n==3 & `South Asian`=="South Asian" & Asian=="Asian" & `Other Asian`=="Other Asian" ~ "South Asian",
                                    n==2 & `South Asian`=="South Asian" & Asian=="Asian" ~ "South Asian",
                                    n==2 & `South Asian`=="South Asian" & `Other Asian`=="Other Asian" ~ "South Asian",
                                    n==2 & `Other Asian`=="Other Asian" & Asian=="Asian" ~ "Other Asian",
                                    TRUE ~ "Check"))

length(unique(Ethnicity$llc_0037_stud_id))

Ethnicity1<-select(NHS, llc_0037_stud_id, ethnic)  
EthCode<-filter(values, table_name == "nhse_patient_demo_mortality_v0008_20250807" & variable_name=="ethnic")
EthCode<-select(EthCode, value_value, Ethnicity = value_label)
Ethnicity1<-merge(x=Ethnicity1, y=EthCode, by.x="ethnic", by.y="value_value", all.x=TRUE, all.y=FALSE)

table(Ethnicity1$Ethnicity, useNA="ifany")

#7: 0=White, 1=Black, 2=South Asian, 3=Other Asian, 4=Mixed, 5=Other, 99=Na'
#6: 0=White, 1=Black, 4=Mixed, 5=Other, 99=NA, 6=Asian(inc. Chinese)
#3:0=White, 7=Non-white, 99=NA

Ethnicity1<-Ethnicity1%>%
  mutate(Ethnicity1 = case_when(Ethnicity == "African (Black or Black British)"|Ethnicity == "Any other Black background" | Ethnicity == "Caribbean (Black or Black British)"~ "Black",
                                Ethnicity == "Any other Asian background"| Ethnicity == "Chinese (other ethnic group)" ~ "Other Asian",
                                Ethnicity == "Any other ethnic group" ~ "Other",
                                Ethnicity == "Any other Mixed background" | Ethnicity == "White and Asian (Mixed)" | Ethnicity == "White and Black African (Mixed)" | Ethnicity == "White and Black Caribbean (Mixed)" ~ "Mixed",
                                Ethnicity == "Any other White background"| Ethnicity == "British (White) "| Ethnicity == "Irish (White)" | Ethnicity == "White" ~ "White",
                                Ethnicity == "Bangladeshi (Asian or Asian British)"|Ethnicity == "Indian" |Ethnicity == "Indian (Asian or Asian British)" | Ethnicity == "Pakistani" | Ethnicity == "Pakistani (Asian or Asian British)"~ "South Asian",
                                TRUE ~ NA))

table(Ethnicity1$Ethnicity1, useNA="ifany")

Ethnicity1<-Ethnicity1%>%
  select(llc_0037_stud_id, EthnicityNHS = Ethnicity1)%>%
  distinct()

EthnicityFinal<-merge(x=Ethnicity, y=Ethnicity1, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

#Assume cohort is more correct
EthnicityFinal<-EthnicityFinal%>%
  mutate(EthnFin = case_when(EthnicityFinal==EthnicityNHS ~ EthnicityFinal,
                             is.na(EthnicityFinal) & is.na(EthnicityNHS) ~ NA,
                             is.na(EthnicityFinal) & !is.na(EthnicityNHS) ~ EthnicityNHS,
                             !is.na(EthnicityFinal) & is.na(EthnicityNHS) ~ EthnicityFinal,
                             TRUE ~ EthnicityFinal))

Ethn<-select(EthnicityFinal, llc_0037_stud_id, Ethnicity=EthnFin)
DemogCohort<-merge(x=FinalCohort, y=Ethn, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)
DemogCohort$Ethnicity[is.na(DemogCohort$Ethnicity)]<-"Unknown"



DemogCohort<-DemogCohort%>%
  mutate(EthnGroup = case_when(Ethnicity == "Asian"|Ethnicity == "Other Asian" |Ethnicity == "South Asian" ~ "Asian",
                               Ethnicity == "Other"|Ethnicity == "Mixed"|Ethnicity == "Non-white" ~ "Other/Mixed/non-white",
                               TRUE ~ Ethnicity))

save(DemogCohort, file = "../data/RawCohorts/FinalCohortEHRSexEthn.Rdata")

