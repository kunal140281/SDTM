rm(list=ls())
library(haven)
library(dplyr)
library(r2rtf)
library(stringr)
library(lubridate)
library(tidyverse)
library(tidyr)
library(sqldf)
library(admiral)
setwd("C:\\SKSTATRprogramming")
getwd()
OUTPUT <- "C:\\SKSTATRprogramming\\Output"
path_raw <- "C:\\SKSTATRprogramming\\Sdtm_raw\\"
dm <- read_sas(paste0(path_raw,"demog_raw.sas7bdat"))
suppdm <- dm %>% filter(ETHOT!='') %>% 
  mutate(STUDYID = trimws (STUDY),
         DOMAIN = "DM",
         SUBJID = trimws(SUBJID),
         SITEID= trimws(SITE),
         USUBJID = paste0(STUDYID, "-", SITEID,"-",SUBJID),
         RDOMAIN = "DM",
         IDVARVAL = '',
         IDVAR = '',
         QNAM = "RACEOTH",
         QLABEL = "RACE, OTHER",
         QVAL=trimws(ETHOT),QORIG = 'CRF',
         QEVAL = inv) %>% 
  select(STUDYID, DOMAIN, USUBJID, IDVAR, IDVARVAL,RDOMAIN, QNAM, QLABEL, QVAL,QORIG,QEVAL)
vars.label <- c(
  STUDYID=" Study Identifier ",
  RDOMAIN=" Related Domain Abbreviation",

  USUBJID=" Unique Subject Identifier ",
  IDVAR=" Identifying Variable" ,
  IDVARVAL=" Identifying Variable Value ",
  QNAM=  "Qualifier Variable Name" ,
  QLABEL= "Qualifier Variable Label" ,
  QVAL=" Data Value ",
  QORIG=" Origin ",
  QEVAL=" Evaluator "
  
)

library(Hmisc)


SUPPDM <- Hmisc::upData(suppdm, labels = vars.label)
saveRDS(SUPPDM, file = "SUPPDM.rds")