# tss_qaqc_2026.R
# QAQC of tss data from 2026
# Modified from secchi by AEB, Created by ADD, modified by HLW, and ABP
# First developed: 2023-12-04
# Last edited: 2026-12-18

# Edit:
# 2025-11-13 consolidating column types

#install.packages('pacman')
pacman::p_load(tidyverse, lubridate,
               dplyr, EDIutils, xml2, gsheet) ## Use pacman package to install/load other packages
# DateTime Flags:
#   1: Time not recorded, set to noon
#
# TSS_mgL/FilteredVol_L Flags:
#   2: Field protocol not followed, values suspect
#   3: Value below detection limit
#   4: Lab protocol not followed, values suspect

# tss_qaqc <- function(data_file, 
#                         gsheet_data = TRUE, 
#                         maintenance_file = NULL, 
#                         outfile, 
#                         start_date = NULL,
#                         end_date = NULL){
  
  data_file <- "https://docs.google.com/spreadsheets/d/1U9RFpc8Zpky1LAKU86zmCrYAA9HODGoiSKXnj_FmVQY/edit?gid=0#gid=0"
  gsheet_data <- TRUE
  # maintenance_file <- read_csv("https://raw.githubusercontent.com/CareyLabVT/Reservoirs/refs/heads/master/Data/DataNotYetUploadedToEDI/Raw_TSS/tss_maintenance_log.csv")
  
  #load to match times to samples
  sampletime_sheet <- gsheet::gsheet2tbl("https://docs.google.com/spreadsheets/d/1MbSN2G_NyKyXQUEzfMHmxEgZYI_s-VDVizOZM8qPpdg/edit?gid=0#gid=0") 
  isco_sites <- c(301.1) #sites that have multiple samples in a day; times directly in tss log
  
  sampletime_sheet <- sampletime_sheet |>
    select(Reservoir, Site, Depth_m, Date, Time, TSS) |>
    filter(!is.na(TSS), !Site %in% isco_sites) |>
    mutate(Date_key = as.Date(lubridate::parse_date_time(Date, orders = c('ymd HMS','ymd HM', 'mdy HM','ymd','mdy'), tz = "America/New_York"))) |>
    select(-Date) |>
    arrange(Reservoir, Site, Depth_m, Date_key, Time) |> #put real time over NAs
    distinct(Reservoir, Site, Depth_m, Date_key, .keep_all = TRUE)
  
  #load TSS data
  if(is.character(data_file) & gsheet_data == FALSE){
    tss_df <- read_csv(data_file, skip = 1, col_names = CATPRES_COL_NAMES,
                        col_types = cols(.default = col_double(), DateTime = col_datetime()))

  } else if (is.character(data_file) & gsheet_data == TRUE){
    tss_df <- gsheet::gsheet2tbl(data_file)

  }else {
    tss_df <- data_file
  }

#set data types and establish flag columns
tss_df <- tss_df |>
  select(Reservoir, Site, Depth_m, Rep, DateCollected, DateFiltered, PanMass_g, FilterMassPre_g, PanAndFilterMassPost_g, FilterVol_L) |>
  mutate(Reservoir = as.character(Reservoir),
        across(c(Site, Depth_m, Rep, PanMass_g, FilterMassPre_g, PanAndFilterMassPost_g, FilterVol_L), as.numeric),
        Flag_TSS_mgL = 0,
        Flag_DateTime = 0,
        Flag_FilterVol_L = 0)

## fill in any missing times from time sheet
tss_df <- tss_df |>
  mutate(
    Date_orig = lubridate::parse_date_time(DateCollected, orders = c('ymd HMS','ymd HM','mdy HM','ymd','mdy'),
                                           tz = "America/New_York"),                                   # keeps time if present
    Date_key  = as.Date(Date_orig, tz = "America/New_York")
  ) |>
  left_join(sampletime_sheet, by = c('Reservoir', 'Site', 'Depth_m', 'Date_key')) |>
  mutate(
    DateTime_collected = if_else(
      Site %in% isco_sites,
      Date_orig,  # ISCO timestamp already in Date
      ymd_hms(paste(Date_key, Time), tz = "America/New_York")
    ),
    Flag_DateTime = if_else(is.na(DateTime_collected), 1L, 0L), 
    DateTime_collected = if_else(
      is.na(DateTime_collected),
      ymd_hms(paste(Date_key, "12:00:00"), tz = "America/New_York"),
      DateTime_collected)
  ) |>
  select(c(Reservoir, Site, Depth_m, Rep, DateTime_collected, DateFiltered, PanMass_g, FilterMassPre_g, PanAndFilterMassPost_g,
           FilterVol_L, Flag_DateTime, Flag_FilterVol_L, Flag_TSS_mgL))

#Flag for filtering >5 days post collection
tss_df <- tss_df |>
  mutate(
    DateTime_filtered = lubridate::parse_date_time(
      DateFiltered, orders = c('ymd HMS','ymd HM','mdy HM','ymd','mdy'),
      tz = "America/New_York"),
    Flag_DateTime = if_else(
      !is.na(DateTime_filtered) &
        DateTime_filtered > DateTime_collected + lubridate::days(5),
      2L, Flag_DateTime)
  ) |>
  mutate(DateTime = DateTime_collected)

#calculate tss, flag below detection, format
tss_df <- tss_df |>
  mutate(TSS_mgL = (PanAndFilterMassPost_g - (FilterMassPre_g + PanMass_g)) / FilterVol_L * 1000,
         Flag_TSS_mgL = if_else(!is.na(TSS_mgL) & TSS_mgL < 1, 3L, Flag_TSS_mgL),
         TSS_mgL = pmax(TSS_mgL, 0)) |>
  select(c(Reservoir, Site, Depth_m, DateTime, Rep, FilterVol_L, TSS_mgL, Flag_DateTime, Flag_FilterVol_L, Flag_TSS_mgL))
  
tss_reformat <- tss_df |>
  arrange(Reservoir, Site, Depth_m, DateTime) |>
  as.data.frame()

#apply maintenance log
  if(!is.null(maintenance_file)){ # only run this file if the maint file argument is non-null

  # ## ADD MAINTENANCE LOG FLAGS (manual edits to the data for suspect samples or human error)
    log_read <- read_csv(maintenance_file, col_types = cols(
      .default = col_character(),
      #TIMESTAMP_start = col_datetime("%Y-%m-%d %H:%M:%S%*"),
      #TIMESTAMP_end = col_datetime("%Y-%m-%d %H:%M:%S%*"),
      flag = col_integer()
    ))

  log <- log_read%>%
    # parse datetime depending on the format it is in
    mutate(
    TIMESTAMP_start =  lubridate::parse_date_time(TIMESTAMP_start, orders = c('ymd HMS','ymd HM','ymd','mdy', 'mdy HM')),
    TIMESTAMP_end = lubridate::parse_date_time(TIMESTAMP_end, orders = c('ymd HMS','ymd HM','ymd','mdy', 'mdy HM'))
    )

  # subset the maintenance log if there are defined start and end times
  if (!is.null(start_date)){

    log <- log %>%
      filter(TIMESTAMP_start <= end_date)
  }

  if(!is.null(end_date)){

    log <- log %>%
      filter(TIMESTAMP_end >= start_date)
  }

  ## filter maintenance log is there are star
  if(nrow(log)==0){
    print('No Maintenance Events Found...')

  } else {
    for(i in 1:nrow(log)){
      ### Assign variables based on lines in the maintenance log.

      ### get start and end time of one maintenance event
      start <- force_tz(as.POSIXct(log$TIMESTAMP_start[i]), tzone = "America/New_York")
      end <- force_tz(as.POSIXct(log$TIMESTAMP_end[i]), tzone = "America/New_York")

      ### Get the Reservoir Name
      Reservoir <- log$Reservoir[i]

      ### Get the Site Number
      Site_temp <- as.numeric(log$Site[i])

      ### Get the Maintenance Flag
      flag <- log$flag[i]

      ### Get the new value for a column or an offset
      update_value <- as.numeric(log$update_value[i])

      ### Get the names of the columns affected by maintenance
      colname_start <- log$start_parameter[i]
      colname_end <- log$end_parameter[i]

      ### if it is only one parameter parameter then only one column will be selected

      if(is.na(colname_start)){

        maintenance_cols <- colnames(tss_reformat%>%select(colname_end))

      }else if(is.na(colname_end)){

        maintenance_cols <- colnames(tss_reformat%>%select(colname_start))

      }else{
        maintenance_cols <- colnames(tss_reformat%>%select(colname_start:colname_end))
      }

      if(is.na(end)){
        # If there the maintenance is on going then the columns will be removed until
        # and end date is added
        Time <- tss_reformat |> filter(DateTime >= start) |> select(DateTime)

      }else if (is.na(start)){
        # If there is only an end date change columns from beginning of data frame until end date
        Time <- tss_reformat |> filter(DateTime <= end) |> select(DateTime)

      }else {
        Time <- tss_reformat |> filter(DateTime >= start & DateTime <= end) |> select(DateTime)
      }

      ### This is where information in the maintenance log gets updated

      if(flag %in% c(1) & colname_start != 'Site'){ ## UPDATE THIS WITH ANY NEW FLAGS

        tss_reformat[tss_reformat$DateTime %in% Time$DateTime  &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), maintenance_cols] <- NA
        tss_reformat[tss_reformat$DateTime %in% Time$DateTime &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), paste0("Flag_",maintenance_cols)] <- flag

      }else if (flag %in% c(2)){
        # value is suspect
        tss_reformat[tss_reformat$DateTime %in% Time$DateTime &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), paste0("Flag_",maintenance_cols)] <- flag

      } else if (flag %in% c(3) & colname_start == 'Site'){
        ## this fixes site issues for now -- no flag shown in data
        tss_reformat[tss_reformat$DateTime %in% Time$DateTime &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), maintenance_cols] <- update_value

      } else if (flag %in% c(3) & colname_start != 'Site'){
        ## this fixes digitizing issues and adds a flag
        tss_reformat[tss_reformat$DateTime %in% Time$DateTime &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), maintenance_cols] <- update_value
        tss_reformat[tss_reformat$DateTime %in% Time$DateTime &
                          tss_reformat$Site %in% c(Site_temp) &
                          tss_reformat$Reservoir %in% c(Reservoir), paste0("Flag_",maintenance_cols)] <- flag



      }else if (flag %in% c(4)){
        # to be deleted
        tss_reformat <- tss_reformat[!(tss_reformat$DateTime  %in%
                                               Time$DateTime & (tss_reformat$Reservoir == Reservoir &
                                                                  tss_reformat$Site %in% Site_temp)),]
      }else{
        warning("Flag not coded in the L1 script. See Austin or Adrienne")
        }
      } # end for loop
    } #end conditional statement
  }
  # #### END MAINTENANCE LOG CODE #####

  ## CHECK FOR DUPLICATES
  tss_dup <- tss_reformat |>
    group_by(Reservoir, Site, DateTime) |>
    mutate(n = n()) |>
    filter(n > 1)

  if (nrow(tss_dup) > 0){
    warning('DUPLICATE DATA FOUND - removing duplicates')
    tss_duplicates <- tss_reformat

    tss_deduped <- tss_duplicates |>
      distinct()

    tss_reformat <- tss_deduped
  }



  
  # filter so you just have current data
  #force tz check 
  
  # ### identify the date subsetting for the data
  # if (!is.null(start_date)){
  #   #force tz check 
  #   start_date <- force_tz(as.POSIXct(start_date), tzone = "America/New_York")
  #   
  #   tss_df <- tss_df %>% 
  #     filter(DateTime >= start_date)
  # }
  # 
  # if(!is.null(end_date)){
  #   #force tz check 
  #   end_date <- force_tz(as.POSIXct(end_date), tzone = "America/New_York")
  #   
  #   tss_df <- tss_df %>% 
  #     filter(DateTime <= end_date)
  # }
  # 
  # if(nrow(tss_df)==0){
  #   
  #   print("No new files for the current year")
  #   
  # }else{

  
      
    

    
    ###end of edits
  # tss_reformat <- tss_df |>
  #   rename(Flag_tss_m = Flag_tss)
# 

# 
# 
#   # ## CHECK FOR DUPLICATES
#   # tss_dup <- tss_reformat |>
#   #   group_by(Reservoir, Site, DateTime) |>
#   #   mutate(n = n()) |>
#   #   filter(n > 1)
#   #
#   # if (nrow(tss_dup) > 0){
#   #   print('DUPLICATE DATA FOUND')
#   # }
# 

#   # # ## identify latest date for data on EDI (need to add one (+1) to both dates because we want to exclude all possible start_day data and include all possible data for end_day)
#   # package_ID <- 'edi.198.11'
#   # eml <- read_metadata(package_ID)
#   # date_attribute <- xml_find_all(eml, xpath = ".//temporalCoverage/rangeOfDates/endDate/calendarDate")
#   # last_edi_date <- as.Date(xml_text(date_attribute)) + lubridate::days(1)
#   #
#   # tss_reformat <- tss_reformat |> filter(DateTime > last_edi_date)
# 
#   if (!is.null(outfile)){
#     # Write to CSV -- save as L1 file
#     
#     # format datetime as a character
#     
#     tss_reformat$DateTime <- as.character(format(tss_reformat$DateTime)) # convert DateTime to character
#     
#     write_csv(tss_reformat, outfile)
#   }
# 
#   return(tss_reformat)
#   } # ends the if statement
# } # ends the function
# #
# #data_file = 'https://docs.google.com/spreadsheets/d/1fvM0fDRliuthicQWZT7c9RYErikI5DwrzbOC7TCoMGI/edit#gid=1172894977'
# #maintenance_file <- 'Data/DataNotYetUploadedToEDI/tss/maintenance_log.csv'
# #outfile <- './Data/DataNotYetUploadedToEDI/tss/tss_L1.csv'
# #
# # tss_qaqc(data_file = data_file,
# #             gsheet_data = TRUE,
# #             maintenance_file = maintenance_file,
# #             outfile = outfile)
