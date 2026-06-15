####Cross check current SMI codes with MH_COD####
rm(list = ls(all.names = TRUE))
####Libraries####
library(tidyverse)

####Working directory####
#In office
#setwd("C:/Users/uctvnjl/OneDrive - University College London/Fellowship")

#At home
setwd("C:/Users/naomi/OneDrive - University College London/Fellowship")

#Pull in SNOMED QOF lists. 
#Note the latest SNOMED codes can be downloaded here: https://digital.nhs.uk/data-and-information/data-collections-and-data-sets/data-collections/quality-and-outcomes-framework-qof/quality-and-outcome-framework-qof-business-rules/primary-care-domain-reference-set-portal
#Just click "download the data files" and save the latest PCD_Refset_Content file

####SNOMED####

#Taken the most recent codes from the RefSet but also included any that were in QOF prior to this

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
table(SNOMED$Cluster_ID)

Cancer_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="CAN_COD"|Cluster_ID=="C19CAN_COD"|Cluster_ID=="C19CAN_COD"|Cluster_ID=="EPPSOLIDCAN_COD"|Cluster_ID=="C19HAEMCAN_COD")%>%
  ungroup()%>%
  distinct()

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & SNOMED_code %in% Cancer_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% Cancer_SNOMED$SNOMED_code))

#Check 2 searched for "cancer", "malignan", "neoplasm"

#Check for duplicates
Dups<-Cancer_SNOMED%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

table(Cancer_SNOMED$Cluster_ID)

Cancer_SNOMED<-Cancer_SNOMED%>%
  mutate(Can = case_when(Cluster_ID =="CAN_COD" ~ 1,
                         TRUE ~ 0))%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(Can == max(Can))%>%
  select(-Can)

####Group#####
#Decision: Don't include anal in colorectal in line with NHS ICD-10, dont include thoracic (too general) in line with ICD-10
#Dont include head and neck in lung in line with ICD-10.

Cancer_SNOMED<-Cancer_SNOMED%>%
    mutate(Type = case_when(grepl("breast|nipple", SNOMED_code_description, ignore.case=TRUE) & !grepl("bone", SNOMED_code_description, ignore.case=TRUE) ~ "Breast",
                          grepl("colon|bowel|rectal|rectum|rectosigmoid|appendix|flexure|large intestine", SNOMED_code_description, ignore.case=TRUE) ~ "Colorectal",
                          grepl("prostate", SNOMED_code_description, ignore.case=TRUE) ~ "Prostate",
                          grepl("lung|bronch| trachea|pleura|pulmon|pancoast|respir|carina", SNOMED_code_description, ignore.case=TRUE) ~ "Lung",
                          grepl("cervi", SNOMED_code_description, ignore.case=TRUE) & !grepl("cervical lymph|cervical spine|phag|vertebra", SNOMED_code_description, ignore.case=TRUE) ~ "Cervical",
                               TRUE ~ "Other"))

#If malignant melanoma of skin the breast then not breast cancer as per icd-10 and the route to diagnosis
Cancer_SNOMED$Type<-case_when(Cancer_SNOMED$Type=="Breast" & grepl("malignant melanoma", Cancer_SNOMED$SNOMED_code_description, ignore.case=TRUE) ~ "Other",
                              Cancer_SNOMED$Type=="Breast" ~ "Breast",
                              TRUE ~ Cancer_SNOMED$Type)

#Then search for secondary, unknown primary or metastatic

Cancer_SNOMED<-Cancer_SNOMED%>%
  mutate(Primary = case_when(Type!="Other" & grepl("metastasis from prostate", SNOMED_code_description, ignore.case=TRUE) ~ "Metastatic",
    Type!="Other" & grepl("secondary|unknown primary", SNOMED_code_description, ignore.case=TRUE) ~ "Secondary",
                               Type!="Other" & grepl("metasta", SNOMED_code_description, ignore.case=TRUE) ~ "Metastatic",
                               TRUE ~ "Primary"))
#set some manually
Cancer_SNOMED$Historic<-case_when(grepl("histor", Cancer_SNOMED$SNOMED_code_description, ignore.case=TRUE) ~ "Historical",
                          TRUE ~ "Current")


#Then check each one
Breast<-subset(Cancer_SNOMED, Type =="Breast") #Happy with that
Lung<-subset(Cancer_SNOMED, Type =="Lung") #Happy
Prostate<-subset(Cancer_SNOMED, Type =="Prostate") #Happy
Bowel<-subset(Cancer_SNOMED, Type =="Colorectal")
Cervical<-subset(Cancer_SNOMED, Type =="Cervical")
Other<-subset(Cancer_SNOMED, Type =="Other")


#Cross check with open safely
LungOS<-read.table("CodeLists/UKLLC/OpenSafely_Cancer/Lung.txt", header=TRUE, fill=TRUE, sep="\t", quote='', colClasses=c(id="character"))
BowelOS<-read.table("CodeLists/UKLLC/OpenSafely_Cancer/Bowel.txt", header=TRUE, fill=TRUE, sep="\t", quote='',colClasses=c(code="character"))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% LungOS$id) & Type=="Lung")
Check2<-subset(LungOS, !(id %in% Lung$SNOMED_code) & (id %in% Cancer_SNOMED$SNOMED_code))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% BowelOS$code) & Type=="Colorectal")
Check2<-subset(BowelOS, !(code %in% Bowel$SNOMED_code) & (code %in% Cancer_SNOMED$SNOMED_code))

#Compare with our old codelists
BowelA<-read.table("R:/pathfinder/Naomi/Cancer/Jan20ReRun/Code Lists/NL_aurum_bowelCa.txt", header=TRUE, quote="", fill=TRUE, sep="\t", colClasses = c("SnomedCTConceptId"="character"))
BreastA<-read.table("R:/pathfinder/Naomi/Cancer/Jan20ReRun/Code Lists/NL_aurum_BreastCa.txt", header=TRUE, quote="", fill=TRUE, sep="\t", colClasses = c("SnomedCTConceptId"="character"))
LungA<-read.table("R:/pathfinder/Naomi/Cancer/Jan20ReRun/Code Lists/NL_aurum_LungCa.txt", header=TRUE, quote="", fill=TRUE, sep="\t", colClasses = c("SnomedCTConceptId"="character"))
ProstateA<-read.table("R:/pathfinder/Naomi/Cancer/Jan20ReRun/Code Lists/NL_aurum_ProstateCa.txt", header=TRUE, quote="", fill=TRUE, sep="\t", colClasses = c("SnomedCTConceptId"="character"))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% LungA$SnomedCTConceptId) & Type=="Lung")
Check2<-subset(LungA, !(SnomedCTConceptId %in% Lung$SNOMED_code) & (SnomedCTConceptId %in% Cancer_SNOMED$SNOMED_code))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% BreastA$SnomedCTConceptId) & Type=="Breast")
Check2<-subset(BreastA, !(SnomedCTConceptId %in% Breast$SNOMED_code) & (SnomedCTConceptId %in% Cancer_SNOMED$SNOMED_code))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% ProstateA$SnomedCTConceptId) & Type=="Prostate")
Check2<-subset(ProstateA, !(SnomedCTConceptId %in% Prostate$SNOMED_code) & (SnomedCTConceptId %in% Cancer_SNOMED$SNOMED_code))

Check<-subset(Cancer_SNOMED, !(SNOMED_code %in% BowelA$SnomedCTConceptId) & Type=="Bowel")
Check2<-subset(BowelA, !(SnomedCTConceptId %in% Bowel$SNOMED_code) & (SnomedCTConceptId %in% Cancer_SNOMED$SNOMED_code))

write.table(Cancer_SNOMED, "Codelists/UKLLC/Cancer.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 
save(Cancer_SNOMED, file="Codelists/UKLLC/Cancer.Rdata")       
