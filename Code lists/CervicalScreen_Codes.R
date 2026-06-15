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

CervicalScreen_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="SMEAR_COD")%>%
  ungroup()%>%
  distinct()

#Are there any refusal codes to add?
Cerv_Rem<-subset(SNOMED, Cluster_ID=="CSDEC_COD"|Cluster_ID=="CSPCAINVITE_COD"|Cluster_ID=="CSPU_COD"|Cluster_ID=="NOCX_COD"|Cluster_ID=="PREG_COD")
length(which(Cerv_Rem$SNOMED_code %in% CervicalScreen_SNOMED$SNOMED_code))

#Yes

####Combine####
CervicalScreen_SNOMED$Group<-"Cervical screening"
Cerv_Rem$Group<-"Removed from screening"

CervicalScreen_SNOMED<-rbind(CervicalScreen_SNOMED, Cerv_Rem)

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & SNOMED_code %in% CervicalScreen_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% CervicalScreen_SNOMED$SNOMED_code))

#Check2 searched for "cervi", "smear", "pappiloma"

#Check for duplicates
Dups<-CervicalScreen_SNOMED%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

table(Dups$Group)

####Cross check with most recent verison of pcd
SNOMED_24_1<-read.table("Data resources/GDPPR/20241205_PCD_Refset_Content.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED_code="character", PCD.Refset.ID="character"))              
SNOMED_24_1<-select(SNOMED_24_1, Cluster_ID, Cluster_description, SNOMED_code, SNOMED_code_description)
SNOMED_24_1$Year <- 25
SNOMED_24_1<-distinct(SNOMED_24_1)

length(which(SNOMED_24_1$SNOMED_code %in%  SNOMED_24$SNOMED_code))

Check<-subset(SNOMED_24_1, !(SNOMED_code %in%  SNOMED_24$SNOMED_code))
GDPPRNew<-subset(SNOMED_24_1, startsWith(Cluster_ID, "GDPPR"))

Check2<-subset(GDPPRNew, !(SNOMED_code %in%  GDPPR$SNOMED_code))

write.table(CervicalScreen_SNOMED, "Codelists/UKLLC/CervicalScreen.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 

       