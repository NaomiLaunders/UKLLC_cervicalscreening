########################################################################################
# Title: Simple script to run at the start to set some useful things
#
# Date: Fri Aug  8 09:23:17 2025 ------------------------------
#######################################################################################


#Load some favourites
library(tableone)
library(rprojroot)
library(tidyverse)
library(tidyselect)
library(lubridate)
library(gt)
library(RODBC)
library(DescTools)

#Clear workspace
rm(list = ls(all.names = TRUE))

#Set directories
root.dir = find_rstudio_root_file()
DataDir = "../data"
OutputDir = "../outputs"

ExposureDate<-as.Date("2019-05-01")
FUDate<-as.Date("2019-11-01")

####Include any project specific functions here####