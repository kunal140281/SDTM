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
vs <- read_sas(paste0(path_raw,"vital_raw.sas7bdat"))
dm <- read_rds(paste0(sdtm_path,"dm.rds"))
vs1 <- vs %>% 
  mutate(STUDYID = trimws (STUDYID),
         DOMAIN = "VS",
         SUBJID = trimws(SUBJID),
         SITEID= trimws(SITE),
         USUBJID = paste0(STUDYID, "-", SITEID,"-",SUBJID),
         VSDTC = paste0(as.character(RECDT),"T",as.character(RECDTM)),
         VSTPT = trimws(TP),
         VSTPTNUM = case_when(TP =="Check-in" ~ 1,
                              TP == "0" ~ 2,
                              TP == "2" ~3,
                              TP == "8" ~4,
                              TP == "Check-out" ~ 5,
                              TRUE ~NA),
         VISITNUM = case_when(VISIT =="SCREENING"~0,
                              VISIT =="PERIOD-1"~1,
                              VISIT == "PERIOD-2"~2,
                              TRUE ~NA))
vs2<- vs1 %>% 
  arrange(STUDYID, DOMAIN,USUBJID,VISITNUM,VISIT, VSTPTNUM, VSTPT,VSDTC) %>% 
  pivot_longer(
    cols = c(PULSE,TEMP,SYS,DIA),
    names_to = "VSTESTCD",
    values_to = "VSSTRESN"
  )
VS3 <- vs2 %>% mutate(
  VSTESTCD = case_when(VSTESTCD =="PULSE" ~"PULSE",
                       VSTESTCD =="TEMP" ~"TEMP",
                       VSTESTCD =="DIA" ~"DIABP",
                       VSTESTCD =="SYS" ~"SYSBP",
                       TRUE ~NA),

VSTEST = case_when(VSTESTCD =="PULSE" ~"PULSE",
                     VSTESTCD =="TEMP" ~"TEMPERATURE",
                     VSTESTCD =="DIABP" ~"DIASTOLIC BLOOD PRESSURE",
                     VSTESTCD =="SYS" ~"SYSSTOLIC BLOOD PRESSURE",
                   TRUE ~NA),
VSORRES= as.character(trimws(VSSTRESN)))
vs4 <- vs1 %>% 
  arrange(STUDYID, DOMAIN,USUBJID,VISITNUM,VISIT, VSTPTNUM, VSTPT,VSDTC) %>% 
  pivot_longer(
    cols = c(PULSER,TEMPR,SYSR,DIAR),
    names_to = "VSTESTCD1",
    values_to = "VSSTRESN1"
  )
VS5 <- vs4 %>% mutate(
  VSTESTCD = case_when(VSTESTCD1 =="PULSER" ~"PULSE",
                       VSTESTCD1 =="TEMPR" ~"TEMP",
                       VSTESTCD1 =="DIAR" ~"DIABP",
                       VSTESTCD1 =="SYSR" ~"SYSBP",
                       TRUE ~NA),
  
  # VSTEST = case_when(VSTESTCD =="PULSE" ~"PULSE",
  #                    VSTESTCD =="TEMP" ~"TEMPERATURE",
  #                    VSTESTCD =="DIABP" ~"DIASTOLIC BLOOD PRESSURE",
  #                    VSTESTCD =="SYS" ~"SYSSTOLIC BLOOD PRESSURE",
  #                    TRUE ~NA),
VSSTRESC = trimws(VSSTRESN1),
VSBLFL = case_when(VSTPT =="0" ~"Y",
                   TRUE ~NA),
VSDTN = as.Date(VSDTC)) %>% select(-c(VSTESTCD1, VSSTRESN1))

vs6 <- vs1 %>% 
  arrange(STUDYID, DOMAIN,USUBJID,VISITNUM,VISIT, VSTPTNUM, VSTPT,VSDTC) %>% 
  pivot_longer(
    cols = c(PULSEU,TEMPU,SYSU,DIAU),
    names_to = "VSTESTCD2",
    values_to = "VSSTRESN2"
  )
VS7 <- vs6 %>% mutate(
  VSTESTCD = case_when(VSTESTCD2 =="PULSEU" ~"PULSE",
                       VSTESTCD2 =="TEMPU" ~"TEMP",
                       VSTESTCD2 =="DIAU" ~"DIABP",
                       VSTESTCD2 =="SYSU" ~"SYSBP",
                       TRUE ~NA),
  VSORRESU = case_when(VSSTRESN2 == "per min" ~ "beats/min",
                       VSSTRESN2 == "mm of Hg" ~ "mmHg",
                       VSSTRESN2 ==  "F" ~ "F",
                       TRUE ~ ""),
  VSSTRESU = VSORRESU) %>% select(-c(VSTESTCD2, VSSTRESN2))
vs3 <- VS3 %>% arrange(STUDYID, DOMAIN, USUBJID, VISITNUM, VISIT, VSTPTNUM, VSTPT, VSTESTCD)
vs5 <- VS5 %>% arrange(STUDYID, DOMAIN, USUBJID, VISITNUM, VISIT, VSTPTNUM, VSTPT, VSTESTCD)    
vs7 <- VS7 %>% arrange(STUDYID, DOMAIN, USUBJID, VISITNUM, VISIT, VSTPTNUM, VSTPT, VSTESTCD)

vs8 <- merge(vs3,vs5,by = c("STUDYID", "DOMAIN", "USUBJID", "VISITNUM",
                            "VISIT", "VSTPTNUM", "VSTPT","VSTESTCD"), all = TRUE)
VS9 <- merge(vs7,vs8,by = c("STUDYID", "DOMAIN", "USUBJID", "VISITNUM",
                            "VISIT", "VSTPTNUM", "VSTPT","VSTESTCD"), all = TRUE)
# variables deriving from DM dataset
dm1 <- dm %>% 
  mutate(
    RFSTDTN = as.Date(RFSTDTC)) %>% 
  select(USUBJID, RFSTDTC,RFSTDTN) %>% arrange(USUBJID)


dm1 <- dm1 %>% mutate(USUBJID = as.character(USUBJID))
vs9 <- VS9 %>% mutate(USUBJID = as.character(USUBJID))
vs10 <- inner_join(dm1, vs9, by = c("USUBJID" = "USUBJID")) %>% 
  mutate(VSDTN = as.Date(VSDTC),
         VSDY = ifelse(!is.na(VSDTN)< !is.na(RFSTDTN),
                       VSDTN-RFSTDTN,
                       VSDTN-RFSTDTN+1))%>%  arrange(USUBJID, VSDTC, VSTESTCD) %>%
  group_by(USUBJID) %>%
  mutate(VSSEQ = row_number()) %>%
  ungroup()
vs11 <- vs10 %>% select(
  STUDYID,
  DOMAIN,
  USUBJID,
  VSSEQ,
  VSTESTCD,
  VSTEST,
  VSORRES,
  VSORRESU,
  VSSTRESC,
  VSSTRESN,
  VSSTRESU,
  VSBLFL,
  VISITNUM,
  VISIT,
  VSDTC,
  VSDY,
  VSTPT,
  VSTPTNUM)


vars.label <- c(
  STUDYID= "Study Identifier",
  DOMAIN= "Domain Abbreviation",
  USUBJID= "Unique Subject Identifier",
  VSSEQ= "Sequence Number",
  VSTESTCD= "Vital Signs Test Short Name",
  VSTEST= "Vital Signs Test Name",
  VSORRES= "Result or Finding in Original Units",
  VSORRESU= "Original Units",
  VSSTRESC= "Character Result/Finding in Std Format",
  VSSTRESN= "Numeric Result/Finding in Standard Units",
  VSSTRESU= "Standard Units",
  VSBLFL= "Baseline Flag",
  VISITNUM= "Visit Number",
  VISIT= "Visit Name",
  VSDTC= "Date/Time of Measurements",
  VSDY= "Study Day of Vital Signs",
  VSTPT= "Planned Time Point Name",
  VSTPTNUM= "Planned Time Point Number")
library(Hmisc)





VS <- Hmisc::upData(vs11, labels = vars.label)
saveRDS(VS, file = "VS.rds")

