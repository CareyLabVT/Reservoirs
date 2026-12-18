# tss_qaqc_2023.R
# QAQC of tss data
# Created by ADD, modified by HLW
# First developed: 2023-12-04
# Last edited: 2026-12-18 modifed to fix tss structure AEB

#install.packages('pacman')
pacman::p_load(tidyverse, lubridate,
               dplyr, EDIutils, xml2, gsheet) ## Use pacman package to install/load other packages

edi_access_key = Sys.getenv("EDI_ACCESS_KEY")
login(key = edi_access_key)

## identify latest date for data on EDI (need to add one (+1) to both dates because we want to exclude all possible start_day data and include all possible data for end_day)
package_ID <- 'edi.198.14'
eml <- read_metadata(package_ID)
date_attribute <- xml_find_all(eml, xpath = ".//temporalCoverage/rangeOfDates/endDate/calendarDate")
last_edi_date <- as.Date(xml_text(date_attribute)) + lubridate::days(1)


source('https://raw.githubusercontent.com/CareyLabVT/Reservoirs/master/Scripts/L1_functions/tss_create.R')

data_file = 'https://docs.google.com/spreadsheets/d/1U9RFpc8Zpky1LAKU86zmCrYAA9HODGoiSKXnj_FmVQY/edit?gid=0#gid=0'
maintenance_file <- 'Data/DataNotYetUploadedToEDI/Raw_TSS/maintenance_log.csv'
outfile <- './Data/DataNotYetUploadedToEDI/Raw_TSS/tss_L1.csv'

tss_qaqc(data_file = data_file,
            gsheet_data = TRUE,
            maintenance_file = maintenance_file,
            outfile = outfile, 
            start_date = last_edi_date, 
            end_date = Sys.Date() + lubridate::days(1))

