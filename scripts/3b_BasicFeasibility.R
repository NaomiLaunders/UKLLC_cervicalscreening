########################################################################################
# Title: Basic feasibility counts and descriptive tables for the whole cohort
# 
# 
# 
#
#######################################################################################

source("../syntax/R/1a_SetUp.R")
## source agreement####

load("../data/RawCohorts/AllMH_Cohort.Rdata")

Agreement<-as.data.frame(table(AllMH$GDPPRDiagnosis, AllMH$InHES))
Agreement<-Agreement%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  mutate(source="gdppr", IsitIn="hes")%>%
  rename(n = `1`)%>%
  select(-`0`)

Agreement2<-as.data.frame(table(AllMH$GDPPRDiagnosis, AllMH$InMHSDS))
Agreement2<-Agreement2%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  mutate(source="gdppr", IsitIn="mhsds")%>%
  rename(n = `1`)%>%
  select(-`0`)

Agreement3<-as.data.frame(table(AllMH$HESDiagnosis, AllMH$InGDPPR))
Agreement3<-Agreement3%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  rename(n = `1`)%>%
  mutate(source="hes", IsitIn="gdppr")%>%
  select(-`0`)%>%
  filter(Var1!= "SHAnxMood")

Agreement4<-as.data.frame(table(AllMH$HESDiagnosis, AllMH$InMHSDS))
Agreement4<-Agreement4%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  mutate(source="hes", IsitIn="mhsds")%>%
  rename(n = `1`)%>%
  select(-`0`)%>%
  filter(Var1!= "SHAnxMood")

Agreement5<-as.data.frame(table(AllMH$MHSDSRef, AllMH$InGDPPR))
Agreement5<-Agreement5%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  mutate(source="mhsds", IsitIn="gdppr")%>%
  select(-`0`)%>%
  rename(n = `1`)

Agreement6<-as.data.frame(table(AllMH$MHSDSRef, AllMH$InHES))
Agreement6<-Agreement6%>%
  pivot_wider(values_from = Freq, names_from = Var2)%>%
  mutate(Total = `0`+`1`)%>%
  mutate(Perc = `1`/Total*100)%>%
  mutate(source="mhsds", IsitIn="hes")%>%
  select(-`0`)%>%
  rename(n = `1`)

Agreement<-rbind(Agreement, Agreement2, Agreement3, Agreement4, Agreement5, Agreement6)

write.csv(Agreement, file = "../outputs/source_agreement.csv")

## Final diagnostic agreement

load("../data/RawCohorts/FinalCohortIMD.Rdata")

FinalTable<-DemogCohort%>%
  mutate(NewSource = case_when(Source == "GDPPR+HES" ~ "GDPPR_HES",
                               Source =="GDPPR" & HESSMI==1 ~ "GDPPR_HESSMI",
                               Source =="GDPPR" & InHES==1 ~ "GDPPR_OtherHES",
                               Source =="GDPPR" & InHES==0 & InMHSDS==1 ~ "GDPPR_MHSDS",
                               Source =="GDPPR" & InHES==0 & InMHSDS==0 ~ "GDPPR_Only",
                               Source =="HES" & GDPPRSMI==1 ~ "HES_GDPPRSMI",
                               Source =="HES" & InGDPPR==1 ~ "HES_OtherGDPPR",
                               Source =="HES" & InGDPPR==0  ~ "HES_MHSDS_Mix",
                               TRUE ~ "MHSDS_Only"),
         
         Order = case_when(NewSource == "GDPPR_HES" ~ 1,
                           NewSource == "GDPPR_HESSMI" ~ 2,
                           NewSource == "GDPPR_OtherHES" ~ 3,
                           NewSource == "GDPPR_MHSDS" ~ 4,
                           NewSource == "GDPPR_Only" ~ 4,
                           NewSource == "HES_GDPPRSMI" ~ 5,
                           NewSource == "HES_OtherGDPPR" ~6,
                           NewSource == "HES_MHSDS_Mix" ~7,
                           NewSource == "MHSDS_Only" ~8
         ))%>%
  arrange(Order)%>%
  select(-Order)%>%
  group_by(FinalDiag)%>%
  mutate(GroupTotal=n())%>%
  group_by(FinalDiag, NewSource)%>%
  mutate(Total=n())%>%
  mutate_all(~replace(., is.na(.),0))%>%
  mutate(Perc=Total/GroupTotal)%>%
  select(FinalDiag, NewSource, Total, Perc, GroupTotal)%>%
  distinct()%>%
  pivot_wider(names_from = NewSource, values_from = c(Total, Perc))%>%
  mutate_all(~replace(., is.na(.),0))%>%
  mutate(Order=case_when(FinalDiag=="Schizophrenia" ~1,
                         FinalDiag=="Bipolar" ~2,
                         FinalDiag=="Psychosis" ~3,
                         FinalDiag=="Complex depression" ~4,
                         FinalDiag=="Other" ~5,
                         FinalDiag=="MHSDS" ~6,
                         FinalDiag=="Antipsychotics" ~7,
                         TRUE ~ 0))%>%
  arrange(Order)%>%
  select(-Order)%>%
  ungroup()

write.csv(FinalTable, file = "../outputs/final_agreement.csv")

#Basic table for all with SMI

#Final descriptive table



MyVars <-c("AgeAtFU", "AgeAtDiagnosis", "Sex",  "EthnGroup", "Deceased", "AnyBP", "CovidVacc", "FinalDiag", "IMD", "region")

SMI<-filter(DemogCohort, FinalDiag =="Schizophrenia"|FinalDiag=="Bipolar"|FinalDiag=="Psychosis")

Table1<-CreateTableOne(vars = MyVars, data = SMI, includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_Wholecohort_SMIonlyAll.csv")

Table1<-CreateTableOne(vars = MyVars, data = DemogCohort, strata = "FinalDiag", includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_Wholecohort_bydiag.csv")

Table1<-CreateTableOne(vars = MyVars, data = DemogCohort, strata = "cohort", includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_Wholecohort_bycohort.csv")

Table1<-CreateTableOne(vars = MyVars, data = SMI, strata = "cohort", includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_Wholecohort_SMIonly_bycohort.csv")

## Representativeness of source data who have GP records####
load("../data/RawCohorts/Denom.Rdata")
load("../data/RawCohorts/NHSPresence.Rdata")

GDPPRPresence<-filter(NHSPresence, GDPPR_count>0)
GDPPRCohort<-filter(Denom, llc_0037_stud_id %in% GDPPRPresence$llc_0037_stud_id)
GDPPRCohort<-select(GDPPRCohort, llc_0037_stud_id, cohort)
Diag<-select(DemogCohort, llc_0037_stud_id, FinalDiag)
GDPPRCohort<-merge(x=GDPPRCohort, y=Diag, by="llc_0037_stud_id", all.x=TRUE, all.y=TRUE)

DiagnosisSource<-GDPPRCohort%>%
  group_by(cohort)%>%
  mutate(GroupTotal = n())%>%
  group_by(FinalDiag, cohort)%>%
  mutate(Total=n())%>%
  mutate_all(~replace(., is.na(.),0))%>%
  mutate(Order=case_when(FinalDiag=="Schizophrenia" ~1,
                         FinalDiag=="Bipolar" ~2,
                         FinalDiag=="Psychosis" ~3,
                         FinalDiag=="Complex depression" ~4,
                         FinalDiag=="Other" ~5,
                         FinalDiag=="MHSDS" ~6,
                         FinalDiag=="Antipsychotics" ~7,
                         TRUE ~ 0))%>%
  arrange(Order)%>%
  select(-Order)%>%
  mutate(Perc=Total/GroupTotal*100)%>%  
  select(FinalDiag, cohort, Total, Perc, GroupTotal)%>%
  distinct()%>%
  pivot_wider(names_from = FinalDiag, values_from = c(Total, Perc))%>%
  arrange(cohort)%>%
  mutate_all(~replace(., is.na(.),0))%>%
  ungroup()

write.csv(DiagnosisSource, "../outputs/Representative_wholecohort.csv")

## Representativeness of cervical cancer eligible cohort####

load("../data/RawCohorts/CervAnalysis.Rdata")

#Limit to those eligible for three year
Cerv<-filter(Cerv, Cerv$AnyCervElig3==1)

Diagnosis<-Cerv%>%
  group_by(Cohort)%>%
  mutate(GroupTotal = n())%>%
  group_by(FinalDiag, Cohort)%>%
  mutate(Total=n())%>%
  mutate_all(~replace(., is.na(.),0))%>%
  mutate(Order=case_when(FinalDiag=="Schizophrenia" ~1,
                         FinalDiag=="Bipolar" ~2,
                         FinalDiag=="Psychosis" ~3,
                         FinalDiag=="Complex depression" ~4,
                         FinalDiag=="Other" ~5,
                         FinalDiag=="MHSDS" ~6,
                         FinalDiag=="Antipsychotics" ~7,
                         TRUE ~ 0))%>%
  arrange(Order)%>%
  select(-Order)%>%
  mutate(Perc=Total/GroupTotal*100)%>%  
  select(FinalDiag, Cohort, Total, Perc, GroupTotal)%>%
  distinct()%>%
  pivot_wider(names_from = FinalDiag, values_from = c(Total, Perc))%>%
  arrange(Cohort)%>%
  mutate_all(~replace(., is.na(.),0))%>%
  ungroup()

write.csv(Diagnosis, "../outputs/Representativeness_CervOnly.csv")

## cervical cancer basic tables####

MyVars <-c("AgeAtFU", "AgeAtDiagnosis", "AgeGroup", "Sex", "Ethnicity", "EthnGroup", "Deceased", "region", "IMD", "FinalDiag", "Cohort", "AnyBP", "CovidVacc", "CompSupportedPreImp", "AnyhardshipPreImp","finaledu", "work", "benefits", "hardship", "living", "partner", "AnyCervElig3", "F_Elig3Mar2024")

Table1<-CreateTableOne(vars = MyVars, data = Cerv, includeNA=TRUE)
Table1Exp<-print(Table1, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table1Exp, file = "../outputs/Table1_Cervall.csv")

Table2<-CreateTableOne(vars = MyVars, data = Cerv, strata = "FinalDiag", includeNA=TRUE)
Table2Exp<-print(Table2, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table2Exp, file = "../outputs/Table1_Cervbydiag.csv")

Table3<-CreateTableOne(vars = MyVars, data = Cerv, strata = "Cohort", includeNA=TRUE)
Table3Exp<-print(Table3, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table3Exp, file = "../outputs/Table1_Cervbycohort.csv")

DemogCohort<-DemogCohort%>%
  mutate(AnyBP = case_when(BP1819==1 |BP1920==1 |BP2021==1|BP2122==1|BP2223==1|BP2324==1 ~ "Yes",
                           TRUE ~ "No"),
         CovidVacc = case_when(CovidVacc==1 ~ "Yes",
                               CovidVacc==0 ~ "No"))
DemogCohort$IMD<-as.factor(DemogCohort$IMD)

DemogCohort$Cohort<-DemogCohort$cohort
DemogCohort$AgeGroup<-cut(DemogCohort$AgeAtFU, breaks = c(0, 18, 25, 35, 45, 55, 65, 100))

Table3<-CreateTableOne(vars = MyVars, data = DemogCohort, includeNA=TRUE)
Table3Exp<-print(Table3, nonnormal=TRUE, quote=FALSE, noSpaces=TRUE, catDigits = 2, showAllLevels = TRUE)
write.csv(Table3Exp, file = "../outputs/Table1_Wholecohort.csv")

