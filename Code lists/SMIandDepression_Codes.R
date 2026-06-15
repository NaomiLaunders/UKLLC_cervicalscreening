####Cross check current SMI codes with MH_COD####
rm(list = ls(all.names = TRUE))
####Libraries####
library(tidyverse)

####Working directory####
#In office
setwd("C:/Users/uctvnjl/OneDrive - University College London/Fellowship")

#At home
#setwd("C:/Users/naomi/OneDrive - University College London/Fellowship")

#Pull in SNOMED QOF lists. 
#Note the latest SNOMED codes can be downloaded here: https://digital.nhs.uk/data-and-information/data-collections-and-data-sets/data-collections/quality-and-outcomes-framework-qof/quality-and-outcome-framework-qof-business-rules/primary-care-domain-reference-set-portal
#Just click "download the data files" and save the latest PCD_Refset_Content file

####SNOMED####

SNOMED_24<-read.table("Data resources/GDPPR/20240531_PCD_Refset_Content_v2.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED_code="character", PCD.Refset.ID="character"))              
SNOMED_24<-select(SNOMED_24, Cluster_ID, Cluster_description, SNOMED_code, SNOMED_code_description)
SNOMED_24$Year <- 24
SNOMED_24<-distinct(SNOMED_24)

SNOMED_23<-read.table("Data resources/GDPPR/Expanded_Cluster_List_QOF_v48_2023.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.concept.ID="character"))              
SNOMED_23<-select(SNOMED_23, Cluster_ID = Cluster.ID, Cluster_description = Cluster.description, SNOMED_code = SNOMED.concept.ID, SNOMED_code_description = Code.description)
SNOMED_23$Year <- 23
SNOMED_23<-distinct(SNOMED_23)

SNOMED_22<-read.table("Data resources/GDPPR/Expanded_Cluster_List_QOF_v47_2022.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.concept.ID="character"))              
SNOMED_22<-select(SNOMED_22, Cluster_ID = Cluster.ID, Cluster_description = Cluster.description, SNOMED_code = SNOMED.concept.ID, SNOMED_code_description = Code.description)
SNOMED_22$Year <- 22
SNOMED_22<-distinct(SNOMED_22)

SNOMED_21<-read.table("Data resources/GDPPR/Expanded_Cluster_List_QOF_v46_2021.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.concept.ID="character"))              
SNOMED_21<-select(SNOMED_21, Cluster_ID = Cluster.ID, Cluster_description = Cluster.description, SNOMED_code = SNOMED.concept.ID, SNOMED_code_description = Code.description)
SNOMED_21$Year <- 21
SNOMED_21<-distinct(SNOMED_21)

SNOMED_20<-read.table("Data resources/GDPPR/Expanded_Cluster_List_QOF_v45_2020.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.concept.ID="character"))              
SNOMED_20<-select(SNOMED_20, Cluster_ID = Cluster.ID, Cluster_description = Cluster.description, SNOMED_code = SNOMED.concept.ID, SNOMED_code_description = Code.description)
SNOMED_20$Year <- 20
SNOMED_20<-distinct(SNOMED_20)

SNOMED_19<-read.table("Data resources/GDPPR/QOF_V41_2_Expanded_Clusters_for_Publication_2019.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.concept.ID="character"))              
SNOMED_19<-select(SNOMED_19, Cluster_ID = Cluster.ID, Cluster_description = Cluster.description, SNOMED_code = SNOMED.concept.ID, SNOMED_code_description = Code.description)
SNOMED_19$Year <- 19
SNOMED_19<-distinct(SNOMED_19)

SNOMED<-rbind(SNOMED_19, SNOMED_20, SNOMED_21, SNOMED_22, SNOMED_23, SNOMED_24)
SNOMED<-select(SNOMED, -Cluster_description)

#Need to make the terms the same!
SNOMED<-SNOMED%>%
  group_by(Cluster_ID, SNOMED_code)%>%
  mutate(MaxYear=max(Year), n=n())%>%
  arrange(Cluster_ID, SNOMED_code, Year)%>%
  mutate(Term=case_when(Year==24 ~ SNOMED_code_description,
                        Year==23 & MaxYear==23 ~ SNOMED_code_description,
                        Year==22 & MaxYear==22 ~ SNOMED_code_description,
                        Year==21 & MaxYear==21 ~ SNOMED_code_description,
                        Year==20 & MaxYear==20 ~ SNOMED_code_description,
                        Year==19 & MaxYear==19 ~ SNOMED_code_description,
                        TRUE ~ NA))%>%
  fill(Term, .direction = "up")%>%
  mutate(SNOMED_code_description=Term)%>%
  select(-Term, -MaxYear)%>%
  distinct()%>%
  pivot_wider(names_from=Year, values_from = Year)%>%
  distinct()

length(unique(SNOMED$SNOMED_code))

#Filter based on cluster id. Note I have not included codes for being invited for e.g. depression care plan. Patients shouldn't have this without a diagnosis.

SMI_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="MH_COD")%>%
  ungroup()%>%
  select(-Cluster_ID)%>%
  distinct()

#Are there any remission codes to add?
SMI_Rem<-subset(SNOMED, Cluster_ID=="MHREM_COD")
length(which(SMI_Rem$SNOMED_code %in% SMI_SNOMED$SNOMED_code))
#No

length(unique(SMI_SNOMED$SNOMED_code))

DEP_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="DEPR_COD")%>%
  ungroup()%>%
  select(-Cluster_ID)%>%
  distinct()

#Are there any remission codes to add?
Dep_Rem<-subset(SNOMED, Cluster_ID=="DEPRES_COD")
length(which(Dep_Rem$SNOMED_code %in% DEP_SNOMED$SNOMED_code))

#Yes - add it
DEPREM_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="DEPRES_COD")%>%
  ungroup()%>%
  select(-Cluster_ID)%>%
  distinct()

DEP_SNOMED<-rbind(DEP_SNOMED, DEPREM_SNOMED)

length(unique(DEP_SNOMED$SNOMED_code))

#Check Kelly's list
Kel<-read.table("CodeLists/UKLLC/Other/CCU046_03_codelists_Kelly.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(code="character"))
Check<-subset(Kel, !(Kel$code %in% SMI_SNOMED$SNOMED_code) & !(Kel$code %in% DEP_SNOMED$SNOMED_code))

####Exclude and group####
SMI_SNOMED<-SMI_SNOMED%>%
  mutate(SNOMED_code_description = tolower(SNOMED_code_description))%>%
  mutate(Group = case_when(grepl("hysterical|epileptic|stimulant|alcohol|confusion|schemazia|lethal|phencyclidine", SNOMED_code_description) ~ "DROP",
                           grepl("postpartum", SNOMED_code_description) & !grepl("bipolar", SNOMED_code_description) ~ "DROP",
                           grepl("organic", SNOMED_code_description) & !grepl("non-organic", SNOMED_code_description) ~ "DROP",
                          grepl("depress|cotard", SNOMED_code_description) & !grepl("schiz|bipolar", SNOMED_code_description) ~ "Depression",
                          TRUE ~ "SMI"))


#Match to UCL
Aurum<-read.table("Data resources/CPRD/CPRD_CodeBrowser_202406_Aurum/CPRD_CodeBrowser_202406_Aurum/CPRDAurumMedical.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(MedCodeId="character", SnomedCTConceptId="character"))
UCL<-read.table("R:/Datamind_Repurposing/Codelists/SMI/Final2023/UCLDoP_SMISNOMED.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(Aurum.MedCode="character", Code = "character"))
length(which(UCL$Code %in% SMI_SNOMED$SNOMED_code))
length(unique(UCL$Code))
UCL<-select(UCL, Code, Cat = Group)
UCL<-distinct(UCL)

SMI_SNOMED<-merge(x=SMI_SNOMED, y=UCL, by.x="SNOMED_code", by.y="Code", all.x=TRUE, all.y=FALSE)

#Final groups
SMI_SNOMED$Cat[grepl("delusion", SMI_SNOMED$SNOMED_code_description) & is.na(SMI_SNOMED$Cat)& SMI_SNOMED$Group!="DROP"]<-"other psychosis"
SMI_SNOMED$Cat[SMI_SNOMED$Group=="Depression" & is.na(SMI_SNOMED$Cat)]<-"Depression"
SMI_SNOMED<-select(SMI_SNOMED, c(1,2,9,8,5,6,7,4,10, 11))

####Exclude and group depression####
DEP_SNOMED<-DEP_SNOMED%>%
  mutate(SNOMED_code_description = tolower(SNOMED_code_description))%>%
  mutate(Cat = case_when(grepl("premenstrual|dementia|antenatal|postnatal|postpartum|amphetamine", SNOMED_code_description) ~ "DROP",
                           grepl("manic|bipolar", SNOMED_code_description) ~ "bipolar",
                           grepl("schizophrenic", SNOMED_code_description) ~ "schizophrenia",
                           grepl("schizoaffective", SNOMED_code_description) ~ "other psychosis",
                           TRUE ~ "Depression"))

DEP_SNOMED<-select(DEP_SNOMED, c(1,2,9,8,5,6,7,4,10))

write.table(SMI_SNOMED, "Codelists/UKLLC/Draft/SMI_WithExclusions.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 
write.table(DEP_SNOMED, "Codelists/UKLLC/Draft/DEP_WithExclusions.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 

####Create final lists####
SMI_SNOMED<-subset(SMI_SNOMED, Group!="DROP")
DEP_SNOMED<-subset(DEP_SNOMED, Cat!="DROP")
SMI_SNOMED<-select(SMI_SNOMED, -Group)                

DEP_SNOMED$Cluster = "DEP"
SMI_SNOMED$Cluster = "SMI"

AllMH<-rbind(SMI_SNOMED, DEP_SNOMED)
AllMH<-AllMH%>%
  group_by(SNOMED_code)%>%
  pivot_wider(names_from = Cluster, values_from = Cluster)%>%
  mutate(n=n())

#Fix the duplicates
AllMH<-AllMH%>%
  group_by(SNOMED_code)%>%
  mutate(row=row_number())%>%
  subset(n==1 | (SNOMED_code == "191634005" & row==1) | (SNOMED_code == "357705009" & row==2))%>%
  mutate(SMI=case_when(SNOMED_code == "191634005" ~ "SMI_All",
                       SNOMED_code == "357705009" ~ "SMI_19",
                       TRUE ~ SMI),
         DEP=case_when(SNOMED_code == "191634005" ~ "DEP_21-24",
                       SNOMED_code == "357705009" ~ "DEP_ALL",
                       TRUE ~ DEP))%>%
  select(-n, -row)%>%
  rename(SMIRegister = SMI, DepressionRegister= DEP)%>%
  ungroup()

SMI_SNOMED_FINAL<-subset(AllMH, Cat == "other psychosis" | Cat =="bipolar" | Cat=="schizophrenia")
DEP_SNOMED_FINAL<-subset(AllMH, Cat == "Depression")

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & (SNOMED_code %in% SMI_SNOMED_FINAL$SNOMED_code|SNOMED_code %in% DEP_SNOMED_FINAL$SNOMED_code))

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% SMI_SNOMED_FINAL$SNOMED_code)& !(SNOMED_code %in% DEP_SNOMED_FINAL$SNOMED_code))
#Check 2 searched for "psych", "SMI", "mental", "schizo", "bipolar", "depress", "mania"
Check3<-subset(SMI_SNOMED_FINAL, !(SNOMED_code %in% GDPPR$SNOMED_code))


#Check for duplicates
Dups<-SMI_SNOMED_FINAL%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

Dups<-DEP_SNOMED_FINAL%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

#Final check with Kelly's

CheckKelly<-subset(Kel, !(Kel$code %in% SMI_SNOMED$SNOMED_code) & !(Kel$code %in% DEP_SNOMED$SNOMED_code))
CheckSMI<-subset(SMI_SNOMED, !(SMI_SNOMED$SNOMED_code %in% Kel$code))
CheckDep<-subset(DEP_SNOMED, !(DEP_SNOMED$SNOMED_code %in% Kel$code))

write.table(SMI_SNOMED_FINAL, "Codelists/UKLLC/Final lists/SMI_20241007.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 
write.table(DEP_SNOMED_FINAL, "Codelists/UKLLC/Final lists/DEPRESSION_20241007.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".")

####Cross check with most recent verison of pcd
SNOMED_24_1<-read.table("Data resources/GDPPR/20241205_PCD_Refset_Content.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED_code="character", PCD.Refset.ID="character"))              
SNOMED_24_1<-select(SNOMED_24_1, Cluster_ID, Cluster_description, SNOMED_code, SNOMED_code_description)
SNOMED_24_1$Year <- 25
SNOMED_24_1<-distinct(SNOMED_24_1)

length(which(SNOMED_24_1$SNOMED_code %in%  SNOMED_24$SNOMED_code))

Check<-subset(SNOMED_24_1, !(SNOMED_code %in%  SNOMED_24$SNOMED_code))
GDPPRNew<-subset(SNOMED_24_1, startsWith(Cluster_ID, "GDPPR"))

Check2<-subset(GDPPRNew, !(SNOMED_code %in%  GDPPR$SNOMED_code))





