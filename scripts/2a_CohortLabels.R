########################################################################################
# Title: UK LLC R value and variable labelling helper
#
# Naomi's changes: This and the helper file have been changed to exclude NHS records and 
# to only pull in records that are in our NHS-derived cohort
#
# ACTIONS: 1) UPDATE project number at ACTION1
# ACTIONS: 2) C: all project data in one go - NO UPDATE required
#         
# Date: 23/09/2025 
#######################################################################################

#ACTION:
#Check your R version
#Please make sure you are using the latest version of R which is [64-bit] C:\Program Files\R\R-4.5.0
#To change the version of R: click on the 'Tools' tab then select 'Global Options' then click 'Change'.
#Select '[64-bit] C:\Program Files\R\R-4.5.0'.
#You will have to exit R studio to reboot the new R version.
#################################
# ACTION1: enter/update project number in form "LLC_0001"
#################################
source("../syntax/R/1a_SetUp.R")
proj_no = "LLC_0037"

##############################################################
# define function to check and install packages if required
##############################################################
load_install_packages <-function(x){
  for(i in x){
    # returns true if package loads
    if(!require(i, character.only = T)){
      # if package not able to be loaded (re)install
      install.packages(i, dependencies = T)
      # load package following install
      require(i, character.only = T)
    }
  }
}

##############
# packages
#############
packages = c("tidyr", "dplyr", "RODBC", "expss", "stringr", "tidyr", "rstudioapi")
# run function to load and install packages
load_install_packages(packages)

##############
#Load our cohort
##############

load("../data/RawCohorts/FinalCohortEHR.Rdata")

####################################################################################################################
# set the dir to where this script is save and source the labelling function (assumes both scripts in same location)
####################################################################################################################
source("../syntax/R/r_label_functions.R")

#########################################
# DB connection and project information
#########################################
# # setup connection
# conn <- odbcConnect(dsn="LLC_DB") 
# # Get all table/viewnames avail in connection
# allviews <- sqlTables(conn)
# just take ones attached to project schema
viewnames <- tolower(allviews[allviews$TABLE_SCHEM %in% proj_no,"TABLE_NAME"])
# and print to sense-check
print(viewnames) 

## Naomi's naming convention: datasource_timeperiod_person
## Where person is M = mother, C= child, P = parent, F= father, MP = main participant
## If more than 3 data sets then save as list for now

# create empty list to populate
all_dfs_w_labs <- list()
# separate study name from descriptive part of table name
all_views_split <- str_split_fixed(viewnames,"_",2)
# go through each dataframe and apply values and variable labels
for (i in 1:length(viewnames)){
  # define schema and tables names for function to run 
  data_source <- all_views_split[i,1]
  table <- all_views_split[i,2]
  # run labelling function
  data <- lab_func(proj_no,data_source,table)
  if ("LLC_0037_stud_id" %in% colnames(data)) {
    data<-filter(data, LLC_0037_stud_id %in% FinalCohort$llc_0037_stud_id)
  } else if ("llc_0037_stud_id" %in% colnames(data)) {
    data<-filter(data, llc_0037_stud_id %in% FinalCohort$llc_0037_stud_id)
  } else{}
  # create df name
  name_t1 <- paste0(data_source,"_",table)
  # add dataframe to list
  all_dfs_w_labs[[name_t1]] = data.frame(data)
}

save(all_dfs_w_labs, file = "../data/RawCohorts/AllCohorts.Rdata")