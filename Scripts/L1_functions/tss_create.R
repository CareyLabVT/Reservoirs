# tss_qaqc_2026.R
# QAQC of tss data from 2026
# Modified from secchi by AEB, Created by ADD, modified by HLW, and ABP
# First developed: 2023-12-04
# Last edited: 2026-12-18

# Edit:
# 2025-11-13 consolidating column types
# 2026-12-04 restructured to fit TSS data

#install.packages('pacman')
pacman::p_load(tidyverse, lubridate,
               dplyr, EDIutils, xml2, gsheet) ## Use pacman package to install/load other packages

# DateTime Flags:
#   1: Time not recorded, set to noon
#
# TSS_mgL/FilteredVol_L Flags:
#   0: Good data
#   2: Value below detection limit - auto
#   3: Sample was filtered > 5 days after collection - auto
#   4: Lab protocol not followed, values suspect - maintenance log
#   5: Field protocol not followed, values suspect - maintenance log

tss_qaqc <- function(data_file,
                        gsheet_data = TRUE,
                        maintenance_file = NULL,
                        outfile,
                        start_date = NULL,
                        end_date = NULL){

        # data_file <- "https://docs.google.com/spreadsheets/d/1U9RFpc8Zpky1LAKU86zmCrYAA9HODGoiSKXnj_FmVQY/edit?gid=0#gid=0"
        # gsheet_data <- TRUE
        # maintenance_file <- "https://raw.githubusercontent.com/CareyLabVT/Reservoirs/refs/heads/master/Data/DataNotYetUploadedToEDI/Raw_TSS/tss_maintenance_log.csv"
        # outfile <- './Data/DataNotYetUploadedToEDI/Raw_TSS/tss_L1.csv'
        # start_date = NULL
        # end_date = NULL

  ## all dates/times in this script are in local time (America/New_York)
  local_tz <- "America/New_York"
  
  ## define MDL for TSS (sqrt(3)*balance precision)
  MDL <- 1.7 #mg/L

  ## parse the requested window in local time right away so every later
  ## comparison (data, maintenance log) uses the same timezone
  if (!is.null(start_date)){
    start_date <- lubridate::parse_date_time(start_date, orders = c('ymd HMS','ymd HM','ymd','mdy HMS','mdy HM','mdy'), tz = local_tz)
  }

  if (!is.null(end_date)){
    end_date <- lubridate::parse_date_time(end_date, orders = c('ymd HMS','ymd HM','ymd','mdy HMS','mdy HM','mdy'), tz = local_tz)
  }
  
  #load to match times to samples
  # suppressWarnings: readr guesses `Field Rep` as logical and warns on its X/DUP
  # entries. That column is not used here, so the parse warning is spurious.
  sampletime_sheet <- suppressWarnings(gsheet::gsheet2tbl("https://docs.google.com/spreadsheets/d/1MbSN2G_NyKyXQUEzfMHmxEgZYI_s-VDVizOZM8qPpdg/edit?gid=0#gid=0")) 
  isco_sites <- c(301.1) #sites that have multiple samples in a day; times directly in tss log, all samples from site must have times in log
  
  sampletime_sheet <- sampletime_sheet |>
    select(Reservoir, Site, Depth_m, Date, Time, TSS) |>
    filter(!is.na(TSS), !Site %in% isco_sites) |>
    mutate(Date_key = as.Date(lubridate::parse_date_time(Date, orders = c('ymd HMS','ymd HM', 'mdy HM','ymd','mdy'), tz = local_tz),
                              tz = local_tz)) |>
    select(-Date) |>
    arrange(Reservoir, Site, Depth_m, Date_key, Time) |> #put real time over NAs
    distinct(Reservoir, Site, Depth_m, Date_key, .keep_all = TRUE) |>
    select(Reservoir, Site, Depth_m, Date_key, Time, TSS)
  
  #load TSS data
  if(is.character(data_file) & gsheet_data == FALSE){
    tss_df <- read_csv(data_file)

  } else if (is.character(data_file) & gsheet_data == TRUE){
    tss_df <- gsheet::gsheet2tbl(data_file)

  }else {
    tss_df <- data_file
  }

#set data types and establish flag columns
tss_orig <- tss_df  
  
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
    Date_orig = lubridate::parse_date_time(DateCollected, orders = c('ymd HMS','mdy HMS','ymd HM','mdy HM','ymd','mdy'),
                                           tz = local_tz),                                   # keeps time if present
    Date_key  = as.Date(Date_orig, tz = local_tz)
  ) |>
  left_join(sampletime_sheet, by = c('Reservoir', 'Site', 'Depth_m', 'Date_key')) |>
  mutate(
    DateTime_sheet = ymd_hms(paste(Date_key, Time), tz = local_tz, quiet = TRUE),
    DateTime_time = if_else(
      Site %in% isco_sites,
      Date_orig,  # ISCO timestamp already in Date
      DateTime_sheet
    ),
    Flag_DateTime = if_else(is.na(DateTime_time), 1L, 0L), #set missing time flag (1)
    DateTime_collected = coalesce(
      DateTime_time,
      ymd_hms(paste(Date_key, "12:00:00"), tz = local_tz) #put noon for missing times
    )
  ) |>
  select(c(Reservoir, Site, Depth_m, Rep, DateTime_collected, DateFiltered, PanMass_g, FilterMassPre_g, PanAndFilterMassPost_g,
           FilterVol_L, Flag_DateTime, Flag_FilterVol_L, Flag_TSS_mgL))

# #flag stack helper function
add_flag <- function(existing, condition, new_flag) {
  case_when(
    !condition | is.na(condition)  ~ existing,                                # condition not met: keep as is
    is.na(existing) | existing == 0 ~ as.integer(new_flag),                   # no flag (NA or 0): replace
    grepl(new_flag, existing)      ~ as.integer(existing),                    # already has this flag: don't duplicate
    TRUE                           ~ as.integer(paste0(existing, new_flag))   # stack it
  )
}

#Calc TSS, remove negatives, add automatic flags
tss_df <- tss_df |>
  mutate(
    DateTime_filtered = lubridate::parse_date_time(
      DateFiltered, orders = c('ymd HMS','mdy HMS','ymd HM','mdy HM','ymd','mdy'),
      tz = local_tz)
  ) |>
  mutate(DateTime = DateTime_collected) |>
  mutate(
    TSS_mgL = (PanAndFilterMassPost_g - (FilterMassPre_g + PanMass_g)) / FilterVol_L * 1000, # calculate TSS
    
    Flag_TSS_mgL = add_flag(Flag_TSS_mgL,
                            !is.na(TSS_mgL) & TSS_mgL < MDL,
                            2),   # below MDL
    
    Flag_TSS_mgL = add_flag(Flag_TSS_mgL,
                            !is.na(DateTime_filtered) &
                              DateTime_filtered > DateTime_collected + lubridate::days(5),
                            3)) |>  # filtered outside allowable window
  select(c(Reservoir, Site, Depth_m, DateTime, Rep, FilterVol_L, TSS_mgL, Flag_DateTime, Flag_FilterVol_L, Flag_TSS_mgL))

  # filter so you just have current data
  # start_date and end_date were already parsed in local_tz at the top of the function

  ### identify the date subsetting for the data
  if (!is.null(start_date)){

    tss_df <- tss_df %>%
      filter(DateTime >= start_date)
  }

  if(!is.null(end_date)){

    tss_df <- tss_df %>%
      filter(DateTime <= end_date)
  }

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
    TIMESTAMP_start =  lubridate::parse_date_time(TIMESTAMP_start, orders = c('ymd HMS','ymd HM','ymd','mdy', 'mdy HM'), tz = local_tz),
    TIMESTAMP_end = lubridate::parse_date_time(TIMESTAMP_end, orders = c('ymd HMS','ymd HM','ymd','mdy', 'mdy HM'), tz = local_tz)
    )

  # subset the maintenance log if there are defined start and end times
  if (!is.null(start_date)){

    log <- log %>%
      filter(TIMESTAMP_end >= start_date)
  }

  if(!is.null(end_date)){

    log <- log %>%
      filter(TIMESTAMP_start <= end_date)
  }

  ## filter maintenance log is there are star
  if(nrow(log)==0){
    print('No Maintenance Events Found...')

  } else {
    for(i in 1:nrow(log)){
      ### Assign variables based on lines in the maintenance log.

      ### get start and end time of one maintenance event
      start <- log$TIMESTAMP_start[i] # already parsed in local_tz
      end <- log$TIMESTAMP_end[i] # already parsed in local_tz

      ### Pull values
      Reservoir <- log$Reservoir[i] #res name
      Site_temp <- as.numeric(log$Site[i]) #Site Number
      Depth_temp <- as.numeric(log$Depth_m[i])
      Rep_temp <- as.numeric(log$Rep[i])

      ### Get the Maintenance Flag
      flag <- log$flag[i]

      ### Get the new value for a column or an offset
      update_value <- as.numeric(log$update_value[i])

      ### Get the names of the columns affected by maintenance
      colname_start <- log$start_parameter[i]
      colname_end <- log$end_parameter[i]

      ### if it is only one parameter then only one column will be selected

      if(is.na(colname_start)){
        maintenance_cols <- colnames(tss_reformat %>% select(colname_end))
      }else if(is.na(colname_end)){
        maintenance_cols <- colnames(tss_reformat %>% select(colname_start))
      }else{
        maintenance_cols <- colnames(tss_reformat %>% select(colname_start:colname_end))
      }
      
      if(is.na(end)){
        # maintenance ongoing: columns removed until an end date is added
        Time <- tss_reformat |> filter(DateTime >= start) |> select(DateTime)
      }else if (is.na(start)){
        # only an end date: from beginning of data frame until end date
        Time <- tss_reformat |> filter(DateTime <= end) |> select(DateTime)
      }else {
        Time <- tss_reformat |> filter(DateTime >= start & DateTime <= end) |> select(DateTime)
      }
      
      # rows affected by this maintenance log entry
      rows <- tss_reformat$DateTime  %in% Time$DateTime &
        tss_reformat$Site      %in% c(Site_temp) &
        tss_reformat$Reservoir %in% c(Reservoir) &
        tss_reformat$Depth_m   %in% c(Depth_temp) &
        tss_reformat$Rep       %in% c(Rep_temp)
      
      flag_cols <- paste0("Flag_", maintenance_cols)
      
      if(flag %in% c(4) & colname_start != 'Site'){ ## UPDATE THIS WITH ANY NEW FLAGS
        # lab error: set data to NA, then stack flag
        #tss_reformat[rows, maintenance_cols] <- NA #just flag for now
        for(fc in flag_cols){
          tss_reformat[[fc]] <- add_flag(tss_reformat[[fc]], rows, flag)
        }
        
      }else if (flag %in% c(5)){
        # field error: set data to NA, then stack flag
        #tss_reformat[rows, maintenance_cols] <- NA #just flag for now
        for(fc in flag_cols){
          tss_reformat[[fc]] <- add_flag(tss_reformat[[fc]], rows, flag)
        }
        
      }else{
        warning("Flag not coded in the L1 script. See Austin or Adrienne")
      }
      
      } # end for loop
    } #end conditional statement
  }
  # #### END MAINTENANCE LOG CODE #####

#select only columns to publish
  tss_reformat <- tss_reformat |>
    select(Reservoir, Site, Depth_m, DateTime, Rep, FilterVol_L, TSS_mgL, 
           Flag_DateTime, Flag_FilterVol_L, Flag_TSS_mgL)

  ## CHECK FOR DUPLICATES
  tss_dup <- tss_reformat |>
    group_by(Reservoir, Site, Depth_m, DateTime, Rep) |>
    mutate(n = n()) |>
    filter(n > 1)

  if (nrow(tss_dup) > 0){
    warning('DUPLICATE DATA FOUND - removing duplicates')
    tss_duplicates <- tss_reformat

    tss_deduped <- tss_duplicates |>
      distinct()

    tss_reformat <- tss_deduped
  }

  if(nrow(tss_df)==0){

    print("No new files for the current year")

  }else{

  if (!is.null(outfile)){
    # Write to CSV -- save as L1 file

    # format datetime as a character

    tss_reformat$DateTime <- as.character(format(tss_reformat$DateTime, tz = local_tz)) # convert DateTime to character

    write_csv(tss_reformat, outfile)
  }

   return(tss_reformat)
  } # ends the if statement
 } # ends the function
