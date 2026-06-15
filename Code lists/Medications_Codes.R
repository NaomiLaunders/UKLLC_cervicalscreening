####Medication codes####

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

table(SNOMED$Cluster_ID)

ANTIPSYCH_SNOMED<-SNOMED%>%
  subset(Cluster_ID=="ANTIPSYDRUG_COD"|Cluster_ID=="LITH_COD"|	
           Cluster_ID=="LITSTP_COD")%>%
  ungroup()%>%
  select(-Cluster_ID)%>%
  distinct()

ANTIPSYCH_SNOMED<-ANTIPSYCH_SNOMED%>%
  mutate(Substance = word(SNOMED_code_description, 1))

table(ANTIPSYCH_SNOMED$Substance)

ANTIPSYCH_SNOMED<-ANTIPSYCH_SNOMED%>%
  mutate(Substance = case_when(Substance=="Abilify" ~ "Aripiprazole",
                               Substance=="Anquil" ~ "Benperidol",
                               Substance=="Arkolamyl" ~ "Olanzapine",
                               Substance=="Arpoya" ~ "Aripiprazole",
                               Substance=="Atrolak" ~ "Quetiapine",
                               Substance=="Benquil" ~ "Benperidol",
                               Substance=="Biquelle" ~ "Quetiapine",
                               Substance=="Brancico" ~ "Quetiapine",
                               Substance=="Ciatyl-Z" ~ "Zuclopenthixol",
                               Substance=="Clopixol" ~ "Zuclopenthixol",
                               Substance=="Clozaril" ~ "Clozapine",
                               Substance=="Denzapine" ~ "Clozapine",
                               Substance=="Depixol" ~ "Flupentixol",
                               Substance=="Dolmatil" ~ "Sulpiride",
                               Substance=="Dozic" ~ "Haldol",
                               Substance=="Ebesque" ~ "Quetiapine",
                               Substance=="Fentazin" ~ "Perphenazine",
                               Substance=="Fluanxol" ~ "Flupentixol",
                               Substance=="Halkid" ~ "Haloperidol",
                               Substance=="Invega" ~ "Paliperidone",
                               Substance=="Largactil" ~ "Chlorpromazine",
                               Substance=="Latuda" ~ "Lurasidone",
                               Substance=="Levinan" ~ "Levomepromazine",
                               Substance=="Melleril" ~ "Thioridazine",
                               Substance=="Methotrimeprazine" ~ "Levomepromazine",
                               Substance=="Mintreleq" ~ "Quetiapine",
                               Substance=="Neulactil" ~ "Pericyazine",
                               Substance=="Nozinan" ~ "Levomepromazine",
                               Substance=="Orap" ~ "Pimozide",
                               Substance=="Prazine" ~ "Promazine",
                               Substance=="Product" ~ NA,
                               Substance=="Psyquet" ~ "Quetiapine",
                               Substance=="Rideril" ~ "Thioridazine",
                               Substance=="Risperdal" ~ "Risperidone",
                               Substance=="Seotiapim" ~ "Quetiapine",
                               Substance=="Serenace" ~ "Haloperidol",
                               Substance=="Seroquel" ~ "Quetiapine",
                               Substance=="Solian" ~ "Amisulpride",
                               Substance=="Stelazine" ~ "Trifluoperazine",
                               Substance=="Sondate" ~ "Quetiapine",
                               Substance=="Sulpitil" ~ "Sulpiride",
                               Substance=="Sulpor" ~ "Sulpiride",
                               Substance=="Sycrest" ~ "Asenapine",
                               Substance=="Tenprolide" ~ "Quetiapine",
                               Substance=="Terrazine" ~ "Trifluoperazine",
                               Substance=="Xeplion" ~ "Paliperidone",
                               Substance=="Zalasta" ~ "Olanzapine",
                               Substance=="Zaluron" ~ "Quetiapine",
                               Substance=="Zaponex" ~ "Clozapine",
                               Substance=="Zyprexa" ~ "Olanzapine",
                               grepl("lithium", SNOMED_code_description) ~ "Lithium",
                               TRUE ~ Substance))%>%
  mutate(Substance = case_when(is.na(Substance) & grepl("quetiapine", SNOMED_code_description) ~ "Quetiapine",
                               is.na(Substance) & grepl("amisulpride", SNOMED_code_description) ~ "amisulpride",
                               is.na(Substance) & grepl("chlorpromazine", SNOMED_code_description) ~ "Chlorpromazine",
                               is.na(Substance) & grepl("benperidol", SNOMED_code_description) ~ "Benperidol",
                               is.na(Substance) & grepl("flupentixol", SNOMED_code_description) ~ "Flupentixol",
                               is.na(Substance) & grepl("haloperidol", SNOMED_code_description) ~ "Haloperidol",
                               is.na(Substance) & grepl("levomepromazine", SNOMED_code_description) ~ "Levomepromazine",
                               is.na(Substance) & grepl("periciazine", SNOMED_code_description) ~ "Periciazine",
                               is.na(Substance) & grepl("perphenazine", SNOMED_code_description) ~ "Perphenazine",
                               is.na(Substance) & grepl("pimozide", SNOMED_code_description) ~ "Pimozide",
                               is.na(Substance) & grepl("promazine", SNOMED_code_description) ~ "Promazine",
                               is.na(Substance) & grepl("sulpiride", SNOMED_code_description) ~ "Sulpiride",
                               is.na(Substance) & grepl("thioridazine", SNOMED_code_description) ~ "Thioridazine",
                               is.na(Substance) & grepl("trifluoperazine", SNOMED_code_description) ~ "Trifluoperazine",
                               is.na(Substance) & grepl("zuclopenthixol", SNOMED_code_description) ~ "Zuclopenthixol",
                               is.na(Substance) & grepl("clozapine", SNOMED_code_description) ~ "Clozapine",
                               is.na(Substance) & grepl("risperidone", SNOMED_code_description) ~ "Risperidone",
                               is.na(Substance) & grepl("olanzapine", SNOMED_code_description) ~ "Olanzapine",
                               is.na(Substance) & grepl("aripiprazole", SNOMED_code_description) ~ "aripiprazole",
                               TRUE ~ Substance))

table(ANTIPSYCH_SNOMED$Substance, useNA="ifany")

#Map to BNF
Map<-read.table("Data resources/Medicines/BNF Snomed Mapping data 20241119.txt", header=TRUE, fill=TRUE, sep="\t", quote="", colClasses=c(SNOMED.Code="character"))

Antipsych_BNF<-merge(x=ANTIPSYCH_SNOMED, y=Map, by.x="SNOMED_code", by.y="SNOMED.Code", all.x=TRUE, all.y=FALSE)

#Check first 4-6 digits
Antipsych_BNF$four<-substr(Antipsych_BNF$BNF.Code, 1,4)
Antipsych_BNF$Six<-substr(Antipsych_BNF$BNF.Code, 1,6)
table(Antipsych_BNF$Six)
table(Antipsych_BNF$four)

#Check other BNF codes
BNF040201<-subset(Map, startsWith(BNF.Code, "0402010")==1)
length(which(BNF040201$BNF.Code %in% Antipsych_BNF$BNF.Code)) 

Check<-subset(BNF040201, !BNF040201$BNF.Code %in% Antipsych_BNF$BNF.Code)

#Check those without a code
Check<-subset(Antipsych_BNF, BNF.Code=="")

ANTIPSYCH_SNOMED<-Antipsych_BNF

####Check how many are in current GDPPR####
GDPPR<-subset(SNOMED_24, startsWith(Cluster_ID, "GDPPR"))
SN24<-subset(SNOMED_24, Year==24 & SNOMED_code %in% ANTIPSYCH_SNOMED$SNOMED_code)

#All codes from QOF 2024 are in current GDPPR
Check<-subset(SN24, !(SNOMED_code %in% GDPPR$SNOMED_code))
Check2<-subset(GDPPR, !(SNOMED_code %in% ANTIPSYCH_SNOMED$SNOMED_code))

#Searched for prescri, psycho, quet, risp, aripip, olanz

Dups<-ANTIPSYCH_SNOMED%>%
  group_by(SNOMED_code)%>%
  mutate(n=n())%>%
  subset(n>1)

write.table(ANTIPSYCH_SNOMED, "Codelists/UKLLC/Antipsychotics.txt", col.names=TRUE, row.names=FALSE, sep="\t", dec = ".") 
