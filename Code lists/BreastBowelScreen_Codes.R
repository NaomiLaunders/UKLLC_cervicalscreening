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
#Breast and bowel screening are GDPPR specific so just look at latest ref set (this is May 2024, but Dec 2024 has no new codes)

SNOMED<-read.table("Data resources/GDPPR/20240531_PCD_Refset_Content_v2.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED_code="character", PCD.Refset.ID="character"))              
SNOMED<-select(SNOMED, Cluster_ID, Cluster_description, SNOMED_code, SNOMED_code_description)
SNOMED$Year <- 24
SNOMED<-distinct(SNOMED)

#Filter based on cluster id. Note I have not included codes for being invited for e.g. depression care plan. Patients shouldn't have this without a diagnosis.
table(SNOMED$Cluster_ID)

BBScreen_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="BRCANSCR_COD"|Cluster_ID=="COLCANSCR_COD"|Cluster_ID=="COLCANSCREV_COD")%>%
  ungroup()%>%
  distinct()

#Are there any refusal codes to add?
BB_Rem<-subset(SNOMED, Cluster_ID=="BRCANSCRDEC_COD"|Cluster_ID=="COLCANSCRDEC_COD")
length(which(BB_Rem$SNOMED_code %in% BBScreen_SNOMED$SNOMED_code))

#Yes

####Combine####
BBScreen_SNOMED$Group<-"BB screening"
BB_Rem$Group<-"Removed from screening"

BBScreen_SNOMED<-rbind(BBScreen_SNOMED, BB_Rem)

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED, SNOMED_code %in% BBScreen_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% BBScreen_SNOMED$SNOMED_code))

#Some clusters not included in GDPPR so remove
Check3<-subset(BBScreen_SNOMED, Cluster_ID =="COLCANSCREV_COD")
Check4<-subset(BBScreen_SNOMED, SNOMED_code %in% Check3$SNOMED_code & Cluster_ID!="COLCANSCREV_COD")
BBScreen_SNOMED<-subset(BBScreen_SNOMED, Cluster_ID!="BRCANSCRDEC_COD"&Cluster_ID!="COLCANSCRDEC_COD"&Cluster_ID!="COLCANSCREV_COD")

#Check for duplicates
Dups<-BBScreen_SNOMED%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)


write.table(BBScreen_SNOMED, "Codelists/UKLLC/BBScreen.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 

       