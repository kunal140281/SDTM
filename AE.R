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
ae <- read_sas(paste0(path_raw,"ae_raw.sas7bdat"))
dm <- read_rds(paste0(sdtm_path,"dm.rds"))
ae1 <- ae %>% 
   mutate(STUDYID = trimws (STUDY),
          DOMAIN = "AE",
          SUBJID = trimws(SUBJID),
          SITEID= trimws(SITE),
          USUBJID = paste0(STUDYID, "-", SITEID,"-",SUBJID),
          AETERM = trimws(EVENT),
          AELLT = trimws(llt),
          AELLTCD = as.numeric(lltcd),
          AEDECOD = trimws(DECOD),
          AEPTCD = as.numeric(ptcd),
          AEHLT = trimws(hlt),
          AEHLTCD= as.numeric(hltcd),
          AEHLGT = trimws(HLGT),
          AEHLGTCD = as.numeric(HLGTcd),
          AEBODSYS = trimws(BODSYS),
          AEBDSYCD = as.numeric(BDSYCD),
          AESOC = trimws(soc),
          AESOCCD = as.numeric(soccd),
          AESEV= str_to_upper(SEV),
          AESER=str_sub(str_to_upper(SER),1,1),
          AEACN = str_to_upper(trimws(ACTT)),
          AEACNOTH=trimws(COCN),
          AEREL = trimws(CAU),
          AEOUT = trimws(OUTCOME),
          AECONTRT=str_sub(str_to_upper(COCN),1,1)
          )
# variables deriving from DM dataset
dm1 <- dm %>% 
  mutate(
    RFSTDTN = as.Date(RFSTDTC)) %>% 
  select(USUBJID, RFSTDTC,RFSTDTN) %>% arrange(USUBJID)

#  Deriving AESTDTC and AEENDTC

ae2 <- ae1 %>%  mutate(AESTDTC= paste(as.character(STDT),as.character(STTM), sep = "T"),
                     AEENDTC= paste(as.character(STOPDT),as.character(STOPTM), sep = "T")
) %>% mutate(
  AESTDTN = as.Date(AESTDTC),
  
  AEENDTN= as.Date(AEENDTC)
) %>% arrange(USUBJID)

# derive AESTDY, AEENDY

dm1 <- dm1 %>% mutate(USUBJID = as.character(USUBJID))
ae2 <- ae2 %>% mutate(USUBJID = as.character(USUBJID))
ae3 <- inner_join(dm1, ae2, by = c("USUBJID" = "USUBJID")) %>% 
  mutate(AESTDY = ifelse(!is.na(AESTDTN)< !is.na(RFSTDTN),
                         AESTDTN-RFSTDTN,
                         AESTDTN-RFSTDTN+1)) %>% 
  mutate(AEENDY = ifelse(!is.na(AEENDTN)< !is.na(RFSTDTN),
                         AEENDTN-RFSTDTN,
                         AEENDTN-RFSTDTN+1)) %>% 
  mutate(AEDUR1 = AEENDTN-AESTDTN+1,
         AEDUR = paste0("P",AEDUR1,"D")
    
  ) %>% arrange(USUBJID, AESTDTC, AEDECOD) %>% 
  group_by(USUBJID) %>% 
  mutate(AESEQ = row_number()) %>% 
  ungroup() %>% select(
    STUDYID,
    DOMAIN,
    USUBJID,
    AESEQ,
    # AEGRPID,
    # AEREFID,
    # AESPID,
    AETERM,
    # AEMODIFY,
    AELLT,
    AELLTCD,
    AEDECOD,
    AEPTCD,
    AEHLT,
    AEHLTCD,
    AEHLGT,
    AEHLGTCD,
    AEBODSYS,
    AEBDSYCD,
    AESOC,
    AESOCCD,
    AESEV,
    AESER,
    AEACN,
    AEACNOTH,
    AEREL,
    AEOUT,
    AECONTRT,
    AESTDTC,
    AEENDTC,
    AESTDY,
    AEENDY,
    AEDUR
    
  )
vars.label=c(
  STUDYID=  "Study Identifier   "  ,
  DOMAIN=  "Domain Abbreviation   "  ,
  USUBJID=  "Unique Subject Identifier   "  ,
  AESEQ=  "Sequence Number   "  ,
  AETERM=  "Reported Term for the Adverse Event   "  ,
  AELLT=  "Lowest Level Term   "  ,
  AELLTCD=  "Lowest Level Term Code   "  ,
  AEDECOD=  "Dictionary-Derived Term   "  ,
  AEPTCD=  "Preferred Term Code   "  ,
  AEHLT=  "High Level Term   "  ,
  AEHLTCD=  "High Level Term Code   "  ,
  AEHLGT=  "High Level Group Term   "  ,
  AEHLGTCD=  "High Level Group Term Code   "  ,
  AEBODSYS=  "Body System or Organ Class   "  ,
  AEBDSYCD=  "Body System or Organ Class Code   "  ,
  AESOC=  "Primary System Organ Class   "  ,
  AESOCCD=  "Primary System Organ Class Code   "  ,
  AESEV=  "Severity/Intensity   "  ,
  AESER=  "Serious Event   "  ,
  AEACN=  "Action Taken with Study Treatment   "  ,
  AEACNOTH=  "Other Action Taken   "  ,
  AEREL=  "Causality   "  ,
  AEOUT=  "Outcome of Adverse Event   "  ,
  AECONTRT=  "Concomitant or Additional Trtmnt Given   "  ,
  AESTDTC=  "Start Date/Time of Adverse Event   "  ,
  AEENDTC=  "End Date/Time of Adverse Event   "  ,
  AESTDY=  "Study Day of Start of Adverse Event   "  ,
  AEENDY=  "Study Day of End of Adverse Event   "  ,
  AEDUR=  "Duration of Adverse Event   "  
  
)

library(Hmisc)


AE <- Hmisc::upData(ae3, labels = vars.label)
saveRDS(AE, file = "AE.rds")

