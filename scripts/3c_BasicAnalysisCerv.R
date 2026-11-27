########################################################################################
# Title: Main analysis: Screening coverage graphs and tables
# 
# 
# Date: # Fri Aug  8 09:31:30 2025 ------------------------------
#######################################################################################
source("../syntax/R/1a_SetUp.R")

#load data who have GP records

load("../data/RawCohorts/CervAnalysis.Rdata")
Cerv<-filter(Cerv, AnyCervElig3 ==1)

SMI<-filter(Cerv, FinalDiag=="Schizophrenia"|FinalDiag=="Bipolar"|FinalDiag=="Psychosis")

# For descriptive, just use the "a" eligible and cases

Cerv<-Cerv%>%
  rename(Elig3Sep2021 = Elig3Sep2021_a, Elig3Mar2022 = Elig3Mar2022_a, Elig3Mar2023 = Elig3Mar2023_a, Elig3Mar2024 = Elig3Mar2024_a, Complete3Sep2021 = Complete3Sep2021_a, Complete3Mar2022 = Complete3Mar2022_a,Complete3Mar2023 = Complete3Mar2023_a,Complete3Mar2024 = Complete3Mar2024_a)%>%
  select(-Elig3Mar2024_b, -Complete3Mar2024_b)

# Set main exposures as factors so that we can graph consistently
Cerv<-Cerv%>%
  mutate(CompSupportedPreImp = case_when(CompSupportedPreImp=="Supported" ~ "Yes",
                                         CompSupportedPreImp=="Unsupported" ~ "No"),
         AnyhardshipPreImp = case_when(AnyhardshipPreImp=="Hardship" ~ "Yes",
                                       AnyhardshipPreImp=="None" ~ "No"))%>%
  mutate(CompSupportedPreImp = factor(CompSupportedPreImp, levels = c("Yes", "No", "Not a question")),
         AnyhardshipPreImp = factor(AnyhardshipPreImp, levels = c("No", "Yes", "Not a question")),
         benefits = factor(benefits, levels = c("No", "Yes", "Not a question")),
         living = factor(living, levels = c("Not alone", "Alone", "Not a question")),
         partner = factor(partner, levels = c("Yes", "No", "Not a question")),
         hardship = factor(hardship, levels = c("No", "Yes", "Not a question")),
         work2 = factor(work2, levels = c("In work", "At home/retired", "Student", "Unemployed", "Sick", "Other", "Not a question")),
         finaledu = factor(finaledu, levels = c("Higher", "School", "None", "Other", "Not a question")),
         )


# Regroup age
Cerv$CervAge<-as.numeric(as.Date("2018-04-01") - Cerv$dob)/365.25
Cerv$AgeGroup<-case_when(Cerv$CervAge < 25 ~ "19-24",
                         Cerv$CervAge >= 25 &  Cerv$CervAge < 30~ "25-29",
                         Cerv$CervAge >= 30 &  Cerv$CervAge < 35~ "30-34",
                         Cerv$CervAge >= 35 &  Cerv$CervAge < 40~ "35-39",
                         Cerv$CervAge >= 40 &  Cerv$CervAge < 45~ "40-44",
                         Cerv$CervAge >= 45 &  Cerv$CervAge < 50~ "45-49")


### Overall result table ####

OverallTable<-function(df, outcome, active,label){
  
Outcome<-df%>%
  select(starts_with(outcome))%>%
  summarise_all(list(sum))%>%
  pivot_longer(cols = starts_with(outcome), names_to = "AnyYear", values_to = "AnyCount")

Active<-df%>%
  select(starts_with(active))%>%
  summarise_all(list(sum))%>%
  pivot_longer(cols = starts_with(active), names_to = "ActYear", values_to = "ActCount")

Diag<-cbind(Outcome, Active)
Diag$Year<-str_replace(Diag$ActYear, active, "")
Diag<-select(Diag, Year, AnyCount, ActCount)
DiagCI<-BinomCI(Diag$AnyCount, Diag$ActCount)*100
Diag<-cbind(Diag, DiagCI)
Diag$label<-label

assign(label, Diag, envir=.GlobalEnv)

}

OverallTable(Cerv, "Cerv3", "CervElig3",  "Cerv3Over")
OverallTable(Cerv, "CBP", "CervElig3", "BPOver")
OverallTable(Cerv, "Complete3", "Elig3", "Complete")

OverallTable(SMI, "Cerv3", "CervElig3",  "SMICerv3Over")
OverallTable(SMI, "CBP", "CervElig3", "SMIBPOver")
OverallTable(SMI, "Complete3", "Elig3", "SMIComplete")

All<-rbind(Cerv3Over, BPOver, Complete)
SMI<-rbind(SMICerv3Over, SMIBPOver, SMIComplete)

write.csv(All, file = "../outputs/Table2_screenoverall.csv")
write.csv(SMI, file = "../outputs/Table2_screenoverall_SMI.csv")

All$graph<-case_when(All$label=="Cerv3Over" ~ "3-year cervical",
                     All$label=="BPOver" ~ "Blood pressure",
                     TRUE ~ "NA")

All<-filter(All, graph!="NA")

All$Year<-case_when(All$Year=="1819" ~ "18-19",
                     All$Year=="1920" ~ "19-20",
                     All$Year=="2021" ~ "20-21",
                    All$Year=="2122" ~ "21-22",
                    All$Year=="2223" ~ "22-23",
                    All$Year=="2324" ~ "23-24",
                     TRUE ~ "NA")

Plot<-ggplot()+
  geom_line(data = All, stat="identity", aes(x=Year, y=est, color=graph, group = graph))+
  geom_ribbon(data = All, aes(x=Year, ymin=lwr.ci, ymax=upr.ci, group=graph, fill = graph), alpha=0.5)+
  theme_classic()+
  guides(color="none")+
  theme(legend.position = c(0.8, 0.85), legend.text = element_text(colour="black", size=12), legend.title = element_text(colour="black", size = 14))+
  scale_y_continuous(limits = c(0,100), breaks = seq(0, 100, by=10))+
  theme(axis.text.x = element_text(size = 14, angle = 90, vjust = 0.5, hjust = 1))+
  theme(axis.text.y = element_text(size = 14))+
  theme(axis.title.x = element_text(size = 16))+
  theme(axis.title.y = element_text(size = 16))+
  labs(x="Financial year", y=("Percentage of patients screened"), fill="Screening")
Plot       
ggsave(Plot, file = "../outputs/AllScreen_yr.pdf", dpi=300)
ggsave(Plot, file = "../outputs/AllScreen_yr.png", dpi=300)

#### By quarter #####

OverallTable(Cerv,  "QS", "QE",  "QuarterCerv")
OverallTable(Cerv, "QBP", "QE", "QuarterBP")

AllQ<-rbind(QuarterCerv, QuarterBP)

write.csv(AllQ, file = "../outputs/Table2_OverallscreenbyQ.csv")

#Graph by status
AllQ$graph<-case_when(AllQ$label=="QuarterCerv" ~ "3-year cervical",
                      AllQ$label=="QuarterBP" ~ "Blood pressure",
                      TRUE ~ "NA")

AllQ$Year<-case_when(AllQ$Year=="18_2" ~ "2018 Q2",
                     AllQ$Year=="18_3" ~ "2018 Q3",
                     AllQ$Year=="18_4" ~ "2018 Q4",
                     AllQ$Year=="19_1" ~ "2019 Q1",
                     AllQ$Year=="19_2" ~ "2019 Q2",
                     AllQ$Year=="19_3" ~ "2019 Q3",
                     AllQ$Year=="19_4" ~ "2019 Q4",
                     AllQ$Year=="20_1" ~ "2020 Q1",
                     AllQ$Year=="20_2" ~ "2020 Q2",
                     AllQ$Year=="20_3" ~ "2020 Q3",
                     AllQ$Year=="20_4" ~ "2020 Q4",
                     AllQ$Year=="21_1" ~ "2021 Q1",
                     AllQ$Year=="21_2" ~ "2021 Q2",
                     AllQ$Year=="21_3" ~ "2021 Q3",
                     AllQ$Year=="21_4" ~ "2021 Q4",
                     AllQ$Year=="22_1" ~ "2022 Q1",
                     AllQ$Year=="22_2" ~ "2022 Q2",
                     AllQ$Year=="22_3" ~ "2022 Q3",
                     AllQ$Year=="22_4" ~ "2022 Q4",
                     AllQ$Year=="23_1" ~ "2023 Q1",
                     AllQ$Year=="23_2" ~ "2023 Q2",
                     AllQ$Year=="23_3" ~ "2023 Q3",
                     AllQ$Year=="23_4" ~ "2023 Q4",
                     AllQ$Year=="24_1" ~ "2024 Q1",
                    TRUE ~ "NA")
AllQ$type <- "Quarterly screening"

Screen<-All%>%
  mutate(type = "Annual screening")

AllQ<-rbind(Screen, AllQ)
  
Plot<-ggplot()+
  geom_line(data = AllQ, stat="identity", aes(x=Year, y=est, color=graph, group = graph))+
  geom_ribbon(data = AllQ, aes(x=Year, ymin=lwr.ci, ymax=upr.ci, group=graph, fill = graph), alpha=0.5)+
  theme_classic()+
  guides(color="none")+
  theme(legend.position = c(0.8, 0.8), legend.text = element_text(colour="black", size=12), legend.title = element_text(colour="black", size = 14))+
  scale_y_continuous(limits = c(0,70), breaks = seq(0, 70, by=5))+
  theme(axis.text.x = element_text(size = 14, angle = 90, vjust = 0.5, hjust = 1))+
  theme(axis.text.y = element_text(size = 14))+
  theme(axis.title.x = element_text(size = 16))+
  theme(axis.title.y = element_text(size = 16))+
  labs(x="Financial year/quarter", y=("Percentage of patients screened"), fill="Screening")+
  facet_wrap( ~ type, scales = "free")
Plot       
ggsave(Plot, file = "../outputs/AllScreen_Q.pdf", dpi=300)
ggsave(Plot, file = "../outputs/AllScreen_Q.png", dpi=300)

### Tables of stratified results at each time point - receiving any screening####

# Table function

StratTable<-function(df, group, outcome, active,  stratify, label, type){

  Outcome<-df%>%
    group_by({{group}})%>%
    select(starts_with(outcome))%>%
    summarise_all(list(sum))%>%
    pivot_longer(cols = starts_with(outcome), names_to = "AnyYear", values_to = "AnyCount")
  
  Active<-df%>%
    group_by({{group}})%>%
    select(starts_with(active))%>%
    summarise_all(list(sum))%>%
    pivot_longer(cols = starts_with(active), names_to = "ActYear", values_to = "ActCount")%>%
    select(-{{group}})
  
  Diag<-cbind(Outcome, Active)
  Diag$Year<-str_replace(Diag$ActYear, active, "")
  Diag<-select(Diag, strat=stratify, Year, AnyCount, ActCount)
  DiagCI<-BinomCI(Diag$AnyCount, Diag$ActCount)*100
  Diag<-cbind(Diag, DiagCI)
  Diag$label<-label
  Diag$type<-type
  
  assign(label, Diag, envir=.GlobalEnv)
  
}

#Exposure table for 3-year screening
StratTable(Cerv, FinalDiag, "Cerv3", "CervElig3",  "FinalDiag", "Cerv3Diag", "Annual screening")
StratTable(Cerv, Cohort, "Cerv3", "CervElig3",  "Cohort", "Cerv3cohort", "Annual screening")
StratTable(Cerv, EthnGroup, "Cerv3", "CervElig3",  "EthnGroup", "Cerv3ethnicity", "Annual screening")
StratTable(Cerv, AgeGroup, "Cerv3", "CervElig3",  "AgeGroup", "Cerv3age", "Annual screening")
StratTable(Cerv, CovidVacc, "Cerv3", "CervElig3",  "CovidVacc", "Cerv3covid", "Annual screening")
StratTable(Cerv, AnyBP, "Cerv3", "CervElig3",  "AnyBP", "Cerv3bp", "Annual screening")
StratTable(Cerv, CompSupportedPreImp, "Cerv3", "CervElig3",  "CompSupportedPreImp", "Cerv3Compsupport", "Annual screening")
StratTable(Cerv, AnyhardshipPreImp, "Cerv3", "CervElig3",  "AnyhardshipPreImp", "Cerv3Anyhardship", "Annual screening")
StratTable(Cerv, AnyBP, "Cerv3", "CervElig3",  "AnyBP", "Cerv3bp", "Annual screening")
StratTable(Cerv, work2, "Cerv3", "CervElig3",  "work2", "Cerv3work", "Annual screening")
StratTable(Cerv, benefits, "Cerv3", "CervElig3",  "benefits", "Cerv3benefit", "Annual screening")
StratTable(Cerv, finaledu, "Cerv3", "CervElig3",  "finaledu", "Cerv3finaledu", "Annual screening")
StratTable(Cerv, living, "Cerv3", "CervElig3",  "living", "Cerv3living", "Annual screening")
StratTable(Cerv, partner, "Cerv3", "CervElig3",  "partner", "Cerv3partner", "Annual screening")
StratTable(Cerv, hardship, "Cerv3", "CervElig3",  "hardship", "Cerv3finance", "Annual screening")
StratTable(Cerv, IMD, "Cerv3", "CervElig3",  "IMD", "Cerv3IMD", "Annual screening")
StratTable(Cerv, region, "Cerv3", "CervElig3",  "region", "Cerv3Region", "Annual screening")

ExposureAll<-rbind(Cerv3Diag, Cerv3cohort, Cerv3ethnicity, Cerv3age, Cerv3covid, Cerv3bp, Cerv3Compsupport, Cerv3Anyhardship, Cerv3finaledu, Cerv3work, Cerv3benefit,  Cerv3finance, Cerv3living, Cerv3partner, Cerv3IMD, Cerv3Region)
write.csv(ExposureAll, file = "../outputs/Table3_screenbyyear_exposure.csv")

#Complete screening stratified by diagnosis cohort, ethnicity, age, previous healthcare attendance

StratTable(Cerv, FinalDiag, "Complete3", "Elig3",  "FinalDiag", "CompleteDiag", "Screening coverage")
StratTable(Cerv, Cohort, "Complete3", "Elig3",  "Cohort", "Completecohort", "Screening coverage")
StratTable(Cerv, EthnGroup, "Complete3", "Elig3",  "EthnGroup", "Completeethn", "Screening coverage")
StratTable(Cerv, AgeGroup, "Complete3", "Elig3",  "AgeGroup", "Completeage", "Screening coverage")
StratTable(Cerv, CovidVacc, "Complete3", "Elig3",  "CovidVacc", "Completecovid", "Screening coverage")
StratTable(Cerv, AnyBP, "Complete3", "Elig3",  "AnyBP", "Completebp", "Screening coverage")
StratTable(Cerv, CompSupportedPreImp, "Complete3", "Elig3",  "CompSupportedPreImp", "CompleteCompsupport", "Screening coverage")
StratTable(Cerv, AnyhardshipPreImp, "Complete3", "Elig3",  "AnyhardshipPreImp", "CompleteAnyhardship", "Screening coverage")
StratTable(Cerv, work2, "Complete3", "Elig3",  "work2", "Completework", "Screening coverage")
StratTable(Cerv, benefits, "Complete3", "Elig3",  "benefits", "Completeben", "Screening coverage")
StratTable(Cerv, finaledu, "Complete3", "Elig3",  "finaledu", "Completefinaledu", "Screening coverage")
StratTable(Cerv, living, "Complete3", "Elig3",  "living", "Completeliving", "Screening coverage")
StratTable(Cerv, partner, "Complete3", "Elig3",  "partner", "Completepartner", "Screening coverage")
StratTable(Cerv, hardship, "Complete3", "Elig3",  "hardship", "Completefinance", "Screening coverage")
StratTable(Cerv, IMD, "Complete3", "Elig3",  "IMD", "CompleteIMD", "Screening coverage")
StratTable(Cerv, region, "Complete3", "Elig3",  "region", "Completeregion", "Screening coverage")

Complete<-rbind(CompleteDiag, Completecohort, Completeethn, Completeage, Completecovid, Completebp, CompleteCompsupport, CompleteAnyhardship, Completefinaledu, Completework, Completeben,  Completefinance, Completeliving, Completepartner, CompleteIMD, Completeregion)

write.csv(Complete, file = "../outputs/Table3_completeexposure.csv")

#Run a graph for each exposure

StratGraph<-function(Diag1, Diag2, title){
  
  Data<-rbind(Diag1, Diag2)
  
  Data<-filter(Data, strat!="Not a question")
  Data<-filter(Data, strat!="other")
  Data<-filter(Data, strat!="Other")
  Data<-filter(Data, strat!="MHSDS")
  Data<-filter(Data, strat!="Antipsychotics")
  Data<-filter(Data, !is.na(strat))
  Data<-filter(Data, strat!="19-24")
  Data<-filter(Data, strat!="45-49")
  
  Data$Year<-case_when(Data$Year=="1819" ~ "18-19",
                       Data$Year=="1920" ~ "19-20",
                       Data$Year=="2021" ~ "20-21",
                       Data$Year=="2122" ~ "21-22",
                       Data$Year=="2223" ~ "22-23",
                       Data$Year=="2324" ~ "23-24",
                       Data$Year=="Sep2021" ~ "Sep 2021",
                       Data$Year=="Mar2022" ~ "Mar 2022",
                       Data$Year=="Mar2023" ~ "Mar 2023",
                       Data$Year=="Mar2024" ~ "Mar 2024",
                      TRUE ~ "NA")
  Data$Year<-factor(Data$Year, levels = c("18-19", "19-20", "20-21", "21-22", "22-23", "23-24", "Sep 2021", "Mar 2022", "Mar 2023", "Mar 2024"))
  
  PlotA<-ggplot()+
    geom_line(data = Data, stat="identity", aes(x=Year, y=est, color=strat, group = strat))+
    geom_ribbon(data = Data, aes(x=Year, ymin=lwr.ci, ymax=upr.ci, fill=strat, group = strat), alpha=0.5)+
    theme_classic()+
    guides(color="none")+
    theme(legend.position = c(0.8, 0.25), legend.text = element_text(colour="black", size=12), legend.title = element_text(colour="black", size = 14))+
    scale_y_continuous(limits = c(0,100), breaks = seq(0, 100, by=10))+
    theme(axis.text.x = element_text(size = 14, angle = 90, vjust = 0.5, hjust = 1))+
    theme(axis.text.y = element_text(size = 14))+
    theme(axis.title.x = element_text(size = 16))+
    theme(axis.title.y = element_text(size = 16))+
    labs(x="Year", y="Percentage of patients screened", fill=title)+
    facet_wrap(~ type, scales = "free")
  
  print(PlotA)
  
  pdf = paste0("../outputs/ScreenYExp",title, ".pdf")
  png = paste0("../outputs/ScreenYExp",title, ".png")
  ggsave(PlotA, file = pdf, dpi=300)
  ggsave(PlotA, file = png, dpi=300)
}

#Run them for each group

StratGraph(Cerv3Diag, CompleteDiag, "Diagnosis")
StratGraph(Cerv3ethnicity, Completeethn, "Ethnicity")
StratGraph(Cerv3age, Completeage, "Age group")
StratGraph(Cerv3covid, Completecovid, "Covid vaccination status")
StratGraph(Cerv3bp, Completebp, "Blood pressure status")
StratGraph(Cerv3Compsupport, CompleteCompsupport, "Close social contact")
StratGraph(Cerv3Anyhardship, CompleteAnyhardship, "Hardship")
StratGraph(Cerv3work, Completework, "Work status")
StratGraph(Cerv3benefit, Completeben, "Receipt of benefits")
StratGraph(Cerv3finaledu, Completefinaledu, "Highest qualification")
StratGraph(Cerv3living, Completeliving, "Living situation")
StratGraph(Cerv3partner, Completepartner, "Relationship")
StratGraph(Cerv3finance, Completefinance, "Financial difficulties")
StratGraph(Cerv3Region, Completeregion, "Region")
StratGraph(Cerv3IMD, CompleteIMD, "IMD")

####Quarterly 3-year####

StratTable(Cerv, FinalDiag, "QS", "QE",  "FinalDiag", "QuarterDiag", "Quarterly")
StratTable(Cerv, Cohort, "QS", "QE",  "Cohort", "Quartercohort", "Quarterly")
StratTable(Cerv, EthnGroup, "QS", "QE",  "EthnGroup", "Quarterethnicity", "Quarterly")
StratTable(Cerv, AgeGroup, "QS", "QE",  "AgeGroup", "Quarterage", "Quarterly")
StratTable(Cerv, CovidVacc, "QS", "QE",  "CovidVacc", "Quartercovid", "Quarterly")
StratTable(Cerv, AnyBP, "QS", "QE",  "AnyBP", "Quarterbp", "Quarterly")
StratTable(Cerv, CompSupportedPreImp, "QS", "QE",  "CompSupportedPreImp", "QuarterCompsupport", "Quarterly")
StratTable(Cerv, AnyhardshipPreImp, "QS", "QE",  "AnyhardshipPreImp", "QuarterAnyhardship", "Quarterly")
StratTable(Cerv, work2, "QS", "QE",  "work2", "Quarterwork", "Quarterly")
StratTable(Cerv, benefits, "QS", "QE",  "benefits", "Quarterbenefit", "Quarterly")
StratTable(Cerv, finaledu, "QS", "QE",  "finaledu", "Quarterfinaledu", "Quarterly")
StratTable(Cerv, living, "QS", "QE","living", "Quarterliving", "Quarterly")
StratTable(Cerv, partner, "QS", "QE",  "partner", "Quarterpartner", "Quarterly")
StratTable(Cerv, hardship, "QS", "QE",  "hardship", "Quarterfinance", "Quarterly")
StratTable(Cerv, IMD, "QS", "QE",  "IMD", "QuarterIMD", "Quarterly")
StratTable(Cerv, region, "QS", "QE",  "region", "Quarterregion", "Quarterly")

ExposureAll<-rbind(QuarterDiag, Quarterethnicity, Quarterage, Quartercovid, Quarterbp, QuarterCompsupport, QuarterAnyhardship, Quarterfinaledu, Quarterwork, Quarterbenefit,Quarterfinance, Quarterliving, Quarterpartner, QuarterIMD, Quarterregion)
write.csv(ExposureAll, file = "../outputs/Table3_screenbyquarter_exposure.csv")

QGraph<-function(Diag, title){
  
  Diag<-filter(Diag, strat!="Not a question")
  Diag<-filter(Diag, strat!="other")
  Diag<-filter(Diag, strat!="Other")
  Diag<-filter(Diag, strat!="MHSDS")
  Diag<-filter(Diag, strat!="Antipsychotics")
  Diag<-filter(Diag, !is.na(strat))
  Diag<-filter(Diag, strat!="19-24")
  Diag<-filter(Diag, strat!="45-49")
  
  Diag$Year<-case_when(Diag$Year=="18_2" ~ "2018 Q2",
                       Diag$Year=="18_3" ~ "2018 Q3",
                       Diag$Year=="18_4" ~ "2018 Q4",
                       Diag$Year=="19_1" ~ "2019 Q1",
                       Diag$Year=="19_2" ~ "2019 Q2",
                       Diag$Year=="19_3" ~ "2019 Q3",
                       Diag$Year=="19_4" ~ "2019 Q4",
                       Diag$Year=="20_1" ~ "2020 Q1",
                       Diag$Year=="20_2" ~ "2020 Q2",
                       Diag$Year=="20_3" ~ "2020 Q3",
                       Diag$Year=="20_4" ~ "2020 Q4",
                       Diag$Year=="21_1" ~ "2021 Q1",
                       Diag$Year=="21_2" ~ "2021 Q2",
                       Diag$Year=="21_3" ~ "2021 Q3",
                       Diag$Year=="21_4" ~ "2021 Q4",
                       Diag$Year=="22_1" ~ "2022 Q1",
                       Diag$Year=="22_2" ~ "2022 Q2",
                       Diag$Year=="22_3" ~ "2022 Q3",
                       Diag$Year=="22_4" ~ "2022 Q4",
                       Diag$Year=="23_1" ~ "2023 Q1",
                       Diag$Year=="23_2" ~ "2023 Q2",
                       Diag$Year=="23_3" ~ "2023 Q3",
                       Diag$Year=="23_4" ~ "2023 Q4",
                       Diag$Year=="24_1" ~ "2024 Q1",
                       TRUE ~ "NA")
  
  Plot<-ggplot()+
    geom_line(data = Diag, stat="identity", aes(x=Year, y=est, color=strat, group = strat))+
    geom_ribbon(data = Diag, aes(x=Year, ymin=lwr.ci, ymax=upr.ci, fill=strat, group = strat), alpha=0.5)+
    theme_classic()+
    guides(color="none")+
    theme(legend.position = c(0.8, 0.8), legend.text = element_text(colour="black", size=12), legend.title = element_text(colour="black", size = 14))+
    scale_y_continuous(limits = c(0,40), breaks = seq(0,40, by=5))+
    theme(axis.text.x = element_text(size = 14, angle = 90, vjust = 0.5, hjust = 1))+
    theme(axis.text.y = element_text(size = 14))+
    theme(axis.title.x = element_text(size = 16))+
    theme(axis.title.y = element_text(size = 16))+
    labs(x="Year", y="Percentage of patients screened", fill=title)
  pdf = paste0("../outputs/ScreenQExp",title, "_yr.pdf")
  png = paste0("../outputs/ScreenQExp",title, "_yr.png")
  ggsave(Plot, file = pdf, dpi=300)
  ggsave(Plot, file = png, dpi=300)
  print(Plot)
}

QGraph(QuarterDiag, "Diagnosis")
QGraph(Quarterethnicity, "Ethnicity")
QGraph(Quarterage, "Age group")
QGraph(Quartercovid, "Covid vaccination status")
QGraph(Quarterbp, "Blood pressure status")
QGraph(QuarterCompsupport, "Close social contact")
QGraph(QuarterAnyhardship, "Hardship")
QGraph(Quarterwork, "Work status")
QGraph(Quarterbenefit, "Recepit of benefits")
QGraph(Quarterfinaledu, "Highest qualification")
QGraph(Quarterliving, "Living situation")
QGraph(Quarterpartner, "Relationship")
QGraph(Quarterfinance, "Financial difficulties")
QGraph(Quarterregion, "Region")
QGraph(QuarterIMD, "IMD")

