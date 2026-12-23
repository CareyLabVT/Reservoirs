library(tidyverse)
library(lubridate)
library(zoo)
library(plotly)

# ============================================================================
# COLUMN DEFINITIONS
# ============================================================================

CATPRES_COL_NAMES = c("DateTime", "RECORD", "CR3000Battery_V", "CR3000Panel_Temp_C", 
                      "ThermistorTemp_C_1", "ThermistorTemp_C_2", "ThermistorTemp_C_3", "ThermistorTemp_C_4",
                      "ThermistorTemp_C_5", "ThermistorTemp_C_6", "ThermistorTemp_C_7", "ThermistorTemp_C_8",
                      "ThermistorTemp_C_9","ThermistorTemp_C_10","ThermistorTemp_C_11", "ThermistorTemp_C_12",
                      "ThermistorTemp_C_13","EXO_Date_1", "EXO_Time_1", "EXOTemp_C_1", "EXOCond_uScm_1",
                      "EXOSpCond_uScm_1", "EXOTDS_mgL_1", "EXODOsat_percent_1", "EXODO_mgL_1", "EXOChla_RFU_1",
                      "EXOChla_ugL_1", "EXOBGAPC_RFU_1", "EXOBGAPC_ugL_1", "EXOfDOM_RFU_1", "EXOfDOM_QSU_1",
                      "EXOPressure_psi_1", "EXODepth_m_1", "EXOBattery_V_1", "EXOCablepower_V_1", "EXOWiper_V_1",
                      "EXO_Date_9", "EXO_Time_9", "EXOTemp_C_9", "EXOCond_uScm_9",
                      "EXOSpCond_uScm_9", "EXOTDS_mgL_9", "EXODOsat_percent_9", "EXODO_mgL_9", 
                      "EXOfDOM_RFU_9", "EXOfDOM_QSU_9","EXOPressure_psi_9", "EXODepth_m_9", "EXOBattery_V_9",
                      "EXOCablepower_V_9", "EXOWiper_V_9","LvlPressure_psi_13", "LvlTemp_C_13")

# Add the turbidity columns to the header list
CATPRES_COL_NAMES2 <- append(CATPRES_COL_NAMES, c("EXOTurbidity_FNU_1", "EXOTSS_mgL_1"), after = 31)

github_url <- 'https://raw.githubusercontent.com/FLARE-forecast/CCRE-data/ccre-dam-data/ccre-waterquality2.csv'

wq_data <- read_csv(github_url, skip = 1, col_names = CATPRES_COL_NAMES2,
                    col_types = cols(.default = col_double(), DateTime = col_datetime()),
                    show_col_types = FALSE)


# Let's just look at the depth data 

raw_depth <- wq_data |>
  drop_na(DateTime) |>
  select(DateTime, LvlPressure_psi_13, LvlTemp_C_13, EXODepth_m_1, EXOCond_uScm_1, EXODepth_m_9, EXOCond_uScm_9, EXOSpCond_uScm_9, EXOfDOM_RFU_9, EXOTemp_C_9, EXOWiper_V_9) |>
  filter(EXODepth_m_9 < 0.75)


# Let's look at the turbidity

a <- wq_data |>
  select(DateTime, EXOSpCond_uScm_1, EXOCond_uScm_1, EXOTDS_mgL_1, EXOTemp_C_1, EXODepth_m_1)|>
  filter(EXOSpCond_uScm_1 < 50000, DateTime > as.Date("2026-12-10")) |>
ggplot(aes(x = DateTime, y = EXOSpCond_uScm_9)) +
  geom_point() +
  theme_bw()

ggplotly(a)

# Look at the temperature and the depth

temp <- wq_data |>
  select(DateTime, LvlPressure_psi_13, ThermistorTemp_C_3:ThermistorTemp_C_7) |>
  filter(DateTime > as.Date("2026-04-01"), DateTime < as.Date("2026-12-01"))|>
  pivot_longer(-c(DateTime, LvlPressure_psi_13), names_to = "sensor", values_to = "temp") |>
  mutate(LvlDepth_m_13=LvlPressure_psi_13*0.70455)#1psi=2.31ft, 1ft=0.305m

temp |>
  filter(DateTime > as.Date("2026-10-11"), DateTime < as.Date("2026-10-12"), ) |>
ggplot(aes(x = DateTime, y = temp, color = sensor)) +
  geom_line() + 
  theme_bw()
