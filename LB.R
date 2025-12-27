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
lb <- read_sas(paste0(path_raw,"lab_raw.sas7bdat"))
dm <- read_rds(paste0(sdtm_path,"dm.rds"))
lb1 <- lb %>% 
  mutate(STUDYID = trimws (STUDYID),
         DOMAIN = "LB",
         SUBJID = trimws(SUBJID),
         SITEID= trimws(SITE),
         USUBJID = paste0(STUDYID, "-", SITEID,"-",SUBJID),
         LBTESTCD=trimws(TESTCD),
         LBTEST=trimws(TEST),
         LBCAT=trimws(CAT),
         LBORRES=trimws(VAL),
         LBORRESU=trimws(UNIT),
         LBORNRLO=trimws(LO),
         LBORNRHI=trimws(UP),
         LBSTRESC=trimws(STD_VAL),
         LBSTRESN= N_STD_VAL,
         LBSTRESU=trimws(STD_UNIT),
         LBSTNRLO=as.numeric(STD_LO),
         LBSTNRHI=as.numeric(STD_UP),
         LBSTNRC=trimws(C_STD_VAL),
         LBNRIND=trimws(INDI),
         LBDTC = as.character(DATE),
         VISITNUM = case_when(VISIT =="SCREENING"~0,
                              VISIT =="PERIOD-1"~1,
                              VISIT == "PERIOD-2"~2) ) %>% 
  mutate(LBBLFL = ifelse(VISIT =="SCREENING" & LBORRES != "","Y",""),
         LBFAST = "Y",
         #LBDTCN =  as.numeric(as.Date(LBDTC)),
         LBDTCN = as.Date(LBDTC, format = "%Y-%m-%d")
         
    
  )
# variables deriving from DM dataset
dm1 <- dm %>% 
  mutate(
    RFSTDTN = as.Date(RFSTDTC)) %>% 
  select(USUBJID, RFSTDTC,RFSTDTN) %>% arrange(USUBJID)


dm1 <- dm1 %>% mutate(USUBJID = as.character(USUBJID))
lb2 <- lb1 %>% mutate(USUBJID = as.character(USUBJID))
lb3 <- inner_join(dm1, lb2, by = c("USUBJID" = "USUBJID")) %>% 
  mutate(LBDY = ifelse(!is.na(LBDTCN)< !is.na(RFSTDTN),
                       LBDTCN-RFSTDTN,
                       LBDTCN-RFSTDTN+1))%>%  arrange(USUBJID, LBDTC, LBTESTCD) %>%
  group_by(USUBJID) %>%
  mutate(LBSEQ = row_number()) %>%
  ungroup()
lb4 <-lb3 %>% select(
  STUDYID,
  DOMAIN,
  USUBJID,
  LBSEQ,
  LBTESTCD,
  LBTEST,
  LBCAT,
  LBORRES,
  LBORRESU,
  LBORNRLO,
  LBORNRHI,
  LBSTRESC,
  LBSTRESN,
  LBSTRESU,
  LBSTNRLO,
  LBSTNRHI,
  LBSTNRC,
  LBNRIND,
  LBBLFL,
  LBFAST,
  VISITNUM,
  VISIT,
  LBDTC,
  LBDY
  )
vars.label = c(
  LBORRES  =   "Result or Finding in Original Units",
  LBORRESU  =   "Original Units",
  LBORNRLO =   "Reference Range Lower Limit in Orig Unit",
  LBORNRHI=   "Reference Range Upper Limit in Orig Unit",
  LBSTRESC  =   "Character Result/Finding in Std Format",
  LBSTRESN  =   "Numeric Result/Finding in Standard Units",
  LBSTRESU  =   "Standard Units",
  LBSTNRLO  =   "Reference Range Lower Limit-Std Units",
  LBSTNRHI  =   "Reference Range Upper Limit-Std Units",
  LBSTNRC  =   "Reference Range for Char Rslt-Std Units",
  LBNRIND  =   "Reference Range Indicator",
  LBBLFL  =   "Baseline Flag",
  LBFAST  =   "Fasting Status",
  VISITNUM  =   "Visit Number",
  VISIT  =   "Visit Name",
  LBDTC  =   "Date/Time of Specimen Collection",
  #LBENDTC  =   "End Date/Time of Specimen Collection",
  LBDY  =   "Study Day of Specimen Collection"
  
)

library(Hmisc)


LB <- Hmisc::upData(lb4, labels = vars.label)
saveRDS(lb, file = "LB.rds")

