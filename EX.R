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
sdtm_path <-"C:\\SKSTATRprogramming\\sdtm\\"
ex <- read_sas(paste0(path_raw,"exposure_raw.sas7bdat"))
dm <- read_rds(paste0(sdtm_path,"dm.rds"))

ex1<- ex %>% 
  mutate(STUDYID = trimws (STUDY),
         DOMAIN = "EX",
         SUBJID = trimws(SUBJID),
         SITEID= trimws(SITE),
         USUBJID = paste0(STUDYID, "-", SITEID,"-",SUBJID),
         EXTRT = trimws(TRT),
         EXDOSE = as.numeric(str_sub(DOSE,1,2)),
         EXDOSTXT = trimws(DOSEN),
         EXDOSU = str_sub(DOSE,4,5),
         EXDOSFRM= trimws(DOSTP),
         EXDOSFRQ = "Once",
         EXROUTE= str_to_upper(route),
         EXFAST = str_sub(fast,1,1),
         EPOCH = "Treatment"
               )
ex2 <- ex1 %>% 
  mutate(
    DSDTN = as.Date(DSDT,format = "%m/%d/%Y"),
    EXSTDTC = paste0(as.character(DSDTN),"T",as.character(DSDTM)),
    EXENDTC = paste0(as.character(DSDTN),"T",as.character(DSDTM)),
    EXSTDTN = as.Date(EXSTDTC),
    
    EXENDTN= as.Date(EXENDTC)
  ) %>% arrange(USUBJID)
#  variables derived from dm
dm1 <- dm %>% mutate(
  RFSTDTN = as.Date(RFSTDTC)) %>% 
  select(USUBJID, RFSTDTC,RFSTDTN) %>% arrange(USUBJID)
# merge two datasets dm and ex


dm1 <- dm1 %>% mutate(USUBJID = as.character(USUBJID))
ex2 <- ex2 %>% mutate(USUBJID = as.character(USUBJID))
ex3 <- inner_join(dm1, ex2, by = c("USUBJID" = "USUBJID")) %>% 
  mutate(EXSTDY = ifelse(!is.na(EXSTDTN)< !is.na(RFSTDTN),
                                EXSTDTN-RFSTDTN,
                                EXSTDTN-RFSTDTN+1)) %>% 
  mutate(EXENDY = ifelse(!is.na(EXENDTN)< !is.na(RFSTDTN),
                         EXENDTN-RFSTDTN,
                         EXENDTN-RFSTDTN+1)) %>% 
  mutate(EXDUR1 = EXENDTN-EXSTDTN+1,
         EXDUR = paste0("P",EXDUR1,"D")) %>% 
  group_by(USUBJID) %>% 
  mutate(EXSEQ = row_number()) %>%
  ungroup() %>% 
  select(STUDYID,
         DOMAIN,
         USUBJID,
         EXSEQ,
         EXTRT,
         EXDOSE,
         EXDOSTXT,
         EXDOSU,
         EXDOSFRM,
         EXDOSFRQ,
         EXROUTE,
         EXFAST,
         EPOCH,
         EXSTDTC,
         EXENDTC,
         EXSTDY,
         EXENDY,
         EXDUR
         )

vars.label <- c(
  STUDYID="Study Identifier" ,
  DOMAIN="Domain Abbreviation" ,
  USUBJID="Unique Subject Identifier" ,
  EXSEQ="Sequence Number" ,
  EXTRT="Name of Treatment" ,
  EXDOSE="Dose" ,
  EXDOSTXT="Dose Description" ,
  EXDOSU="Dose Units" ,
  EXDOSFRM="Dose Form" ,
  EXDOSFRQ="Dosing Frequency per Interval" ,
  #EXDOSRGM="Intended Dose Regimen" ,
  EXROUTE="Route of Administration" ,
  EXFAST="Fasting Status" ,
  EPOCH="Epoch" ,
  EXSTDTC="Start Date/Time of Treatment" ,
  EXENDTC="End Date/Time of Treatment" ,
  EXSTDY="Study Day of Start of Treatment" ,
  EXENDY="Study Day of End of Treatment" ,
  EXDUR="Duration of Treatment"
  )
library(Hmisc)


EX <- Hmisc::upData(ex3, labels = vars.label)
saveRDS(EX, file = "EX.rds")
  
