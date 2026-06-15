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

CVDScreen_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="ALC_COD"|Cluster_ID=="BMI_COD"|Cluster_ID=="BMI30_COD"|Cluster_ID=="BMIHEALTHY_COD"|Cluster_ID=="BMIOBESE_COD"|Cluster_ID=="BMIOVER_COD"|
           Cluster_ID=="BMIUNDER_COD"|Cluster_ID=="BMIVAL_COD"|Cluster_ID=="BP_COD"|Cluster_ID=="CHOL2_COD"|Cluster_ID=="EXSMOK_COD"|
           Cluster_ID=="GLUC_COD"|
           Cluster_ID=="HDLCCHOL_COD"|Cluster_ID=="IFCCHBAM_COD"|Cluster_ID=="LBMI40_COD"|Cluster_ID=="LDLCCHOL_COD"|Cluster_ID=="LSMOK_COD"|Cluster_ID=="NONHDLCCHOL_COD"|
           Cluster_ID=="NONVALCHOL_COD"|Cluster_ID=="NSMOK_COD"|Cluster_ID=="SMOK_COD"|Cluster_ID=="TCHOLHDL_COD"|Cluster_ID=="TRIGLYC_COD")%>%
  ungroup()%>%
  distinct()

#Are there any refusal codes to add?
CVD_Rem<-subset(SNOMED, Cluster_ID=="ALCSCRNDEC_COD"|Cluster_ID=="BMIPU_COD"|Cluster_ID=="BPDEC_COD"|Cluster_ID=="GLUCDEC_COD"|Cluster_ID=="MHINVITE_COD"|
                   Cluster_ID=="MHPCADEC_COD"|Cluster_ID=="MHPCAPU_COD"|Cluster_ID=="SMOKSTATDEC_COD"|Cluster_ID=="CHOLDEC_COD")
length(which(CVDScreen_SNOMED$SNOMED_code %in% CVD_Rem$SNOMED_code))

table(CVDScreen_SNOMED$Cluster_ID)
table(CVD_Rem$Cluster_ID)

#Yes

####Combine####
CVDScreen_SNOMED$Group<-"CVD screening"
CVD_Rem$Group<-"Removed from screening"

CVDScreen_SNOMED<-rbind(CVDScreen_SNOMED, CVD_Rem)

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & SNOMED_code %in% CVDScreen_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% CVDScreen_SNOMED$SNOMED_code))

####Add GDPPR codes####
GDPPRCod<-SNOMED%>%
  subset(Cluster_ID=="CHOL_COD"|Cluster_ID=="NDAWEIGHT_COD"|Cluster_ID=="NDASMOK_COD")%>%
  mutate(Group="Extra GRPPR codes")%>%
  ungroup()%>%
  distinct()

CVDScreen_SNOMED<-rbind(CVDScreen_SNOMED, GDPPRCod)

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & SNOMED_code %in% CVDScreen_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% CVDScreen_SNOMED$SNOMED_code))

#Check 2 searched for "BMI", "weight", "obes", "smok", "chol", "lipi", "gucose", "hba1c", "pressure"

#Check for duplicates
Dups<-CVDScreen_SNOMED%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

table(Dups$Group)

#Take CVD screening first
CVDScreen_SNOMED<-CVDScreen_SNOMED%>%
  mutate(GDPPR = case_when(Group=="CVD screening" ~ 1,
                           TRUE ~ 0))%>%
  mutate(BMI = case_when(Cluster_ID =="BMI_COD" ~ 1,
                         TRUE ~ 0))%>%
  mutate(SMOKE = case_when(Cluster_ID =="SMOK_COD" ~ 1,
                         TRUE ~ 0))%>%
  group_by(SNOMED_code)%>%
  mutate(n=n(),
         maxGDPPR = max(GDPPR),
         maxBMI = max(BMI),
         maxSMOKE = max(SMOKE))%>%
  subset(GDPPR == maxGDPPR)%>%
  subset(BMI == maxBMI)%>%
  subset(SMOKE == maxSMOKE)

CVDScreen_SNOMED<-select(CVDScreen_SNOMED, -GDPPR, -BMI, -SMOKE)

####Cross check with most recent verison of pcd
SNOMED_24_1<-read.table("Data resources/GDPPR/20241205_PCD_Refset_Content.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED_code="character", PCD.Refset.ID="character"))              
SNOMED_24_1$Year <- 25
SNOMED_24_1<-distinct(SNOMED_24_1)

length(which(SNOMED_24_1$SNOMED_code %in%  SNOMED_24$SNOMED_code))

Check<-subset(SNOMED_24_1, !(SNOMED_code %in%  SNOMED_24$SNOMED_code))
GDPPRNew<-subset(SNOMED_24_1, startsWith(Cluster_ID, "GDPPR"))

Check2<-subset(GDPPRNew, !(SNOMED_code %in%  GDPPR$SNOMED_code))

####Check PHSMI codes####
PHSMI<-subset(SNOMED_24_1, Cluster_ID=="ALCUSAGE_COD"|Cluster_ID=="AUDIT_COD"|Cluster_ID=="AUDITC_COD"|
                Cluster_ID=="FAST_COD"|Cluster_ID=="AUDIT_COD"|Cluster_ID=="AUDITC_COD"|Cluster_ID=="PLSTRATE_COD"|
                Cluster_ID=="BMILMH_COD"|Cluster_ID=="NDAHEIGHT_COD"|Cluster_ID=="WAIST_COD"|Cluster_ID=="HDLCCHOL_COD"|
                Cluster_ID=="QRISKSCORE_COD")

#Already in  my list
InMyList<-subset(PHSMI, SNOMED_code %in%  CVDScreen_SNOMED$SNOMED_code)
NotMyList<-subset(PHSMI, !(SNOMED_code %in%  CVDScreen_SNOMED$SNOMED_code))

table(NotMyList$Cluster_ID)

#In GDPPR
MightAdd<-subset(NotMyList, SNOMED_code %in%  GDPPRNew$SNOMED_code)

#Not in PHSMI
NotInPHSMI<-subset(CVDScreen_SNOMED, !(SNOMED_code %in%  PHSMI$SNOMED_code)& 
                     Cluster_ID!="ALC_COD"&Cluster_ID!="BMI_COD" & Cluster_ID!="BP_COD" & Cluster_ID!="CHOL2_COD"&
                     Cluster_ID!="GLUC_COD"&
                     Cluster_ID!="HDLCCHOL_COD" & Cluster_ID!="IFCCHBAM_COD" & Cluster_ID!="LDLCCHOL_COD" & Cluster_ID!="NONHDLCCHOL_COD"
                     & Cluster_ID!="SMOK_COD"&Cluster_ID!="TCHOLHDL_COD" & Cluster_ID!="TRIGLYC_COD" & Cluster_ID!="NDAWEIGHT_COD" &
                     !(SNOMED_code %in%  CVD_Rem$SNOMED_code))

ToAdd<-subset(MightAdd, Cluster_ID == "AUDIT_COD"|Cluster_ID == "AUDITC_COD")
ToAdd<-select(ToAdd, -PCD.Refset.ID, -Service_and_Ruleset, -Year)
ToAdd$`24`<-NA
ToAdd$`21`<-NA
ToAdd$`22`<-NA
ToAdd$`23`<-NA
ToAdd$`20`<-NA
ToAdd$`19`<-NA
ToAdd$Group<-"CVD Screening"

CVDScreen_SNOMED<-select(CVDScreen_SNOMED, -maxGDPPR, -maxBMI, -maxSMOKE, -n)

CVDScreen_SNOMED<-rbind(CVDScreen_SNOMED, ToAdd)

write.table(CVDScreen_SNOMED, "Codelists/UKLLC/CVDScreen.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 

       