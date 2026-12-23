# Check out the wind issues in 2026

library(tidyverse)
library(openair)
library(scattermore)

# load the data file or from EDI

current_df <- read_csv("./Data/DataAlreadyUploadedToEDI/EDIProductionFiles/MakeEML_CCRMetData/2026/ccre-met_2021_2026.csv")



# make a 2026 data frame 

met26 <- current_df |>
  filter(DateTime >= as.Date("2026-01-01")) |>
  mutate(month = months(DateTime))


# make a timeseries of each of the variables 


# make a monthly wind rose

daily <- current_df%>% 
  select(DateTime, WindDir_degrees, WindSpeed_Average_m_s)|>
  #mutate(Date = as.Date(DateTime))|>
  #group_by(Date)|>
  #summarise_if(is.numeric, mean, na.rm=T)|>
  mutate(Year = year(DateTime),
         month = months(DateTime),
         Date = as.Date(DateTime))
        

# Visualize wind directions for all obs by Year     
chicago_wind <- daily |>
  dplyr::rename(date = DateTime, ws = WindSpeed_Average_m_s, wd = WindDir_degrees)|>

# Make plot
pollutionRose(chicago_wind, pollutant="ws", type = "month", main= "Wind By the month")

# look at the rain gauge 

# for rain calculate daily totals 

rain <- met26 |>
  select(DateTime, Rain_Total_mm)|>
  mutate(Date = as.Date(DateTime))|>
  group_by(Date) |>
  summarise(Daily_Total = sum(Rain_Total_mm)) |>
  ungroup()


# get the summary of rain 
ggplot(rain, aes(x = DateTime, y = Daily_Total))+
  geom_scattermore( pointsize = 3)+
  theme_bw()


# function: takes a column name (as a string) and returns a plot
plot_met <- function(var, data = met26) {
  a <- ggplot(data, aes(x = DateTime, y = .data[[var]])) +
    geom_scattermore(pointsize = 3) +
    labs(y = var, title = var) +
    theme_bw()
  
  # This saves the plots as .png
  ggsave(filename = paste0("met_", var, ".png"), plot = a,
         width = 7, height = 4, dpi = 150)
}

# variables to loop over
vars <- met26 |> select(CR3000Battery_V:Albedo_Average_W_m2)|>
  colnames()


# run to make and save the file
lapply(vars, plot_met)








