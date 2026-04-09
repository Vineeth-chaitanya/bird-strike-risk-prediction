rm(list = ls())
# Load required libraries -------------------------------------------------
library(tidyverse)
library(ggplot2)
library(here)



# Load the data -----------------------------------------------------------

weather.data <- read.csv(here("data", "raw_data", "DEN_weather.csv"))
strikedata <- read.csv(here("data", "raw_data", "Strike_data.csv"))

# lets work with the Denver International Airport
denver.strikes <- strikedata %>% 
  filter(AIRPORT_ID == "KDEN")

# we have to change the incident_date char to date
denver.strikes$INCIDENT_DATE <- as.Date(denver.strikes$INCIDENT_DATE, format = "%m/%d/%Y")

# filter out the related columns
weather <- weather.data %>%
  rename(
    date = DATE,
    temp_max = TMAX,
    temp_min = TMIN,
    temp_avg = TAVG,
    precip = PRCP,
    snow = SNOW,
    snow_depth = SNWD,
    wind_avg = AWND,
    wind_gust2 = WSF2,
    wind_gust5 = WSF5,
    fog = WT01,
    thunder = WT03,
    haze = WT08,
    high_winds = WT11,
    rain = WT16,
    snow_event = WT18
  ) %>%
  select(
    date, temp_max, temp_min, temp_avg, precip, snow, snow_depth,
    wind_avg, wind_gust2, wind_gust5,
    fog, thunder, haze, high_winds, rain, snow_event
  )

weather$date <- as.Date(weather$date, format = "%Y-%m-%d")

# lets find out no of strikes on each day.
no_of_strikes_day <- denver.strikes %>% 
  count(INCIDENT_DATE) %>% 
  rename(
    date = INCIDENT_DATE,
    strikes = n
  )

# lets mutate no of strikes a day data with weather.
combined <- left_join(weather, no_of_strikes_day, by = "date")


# Feature Engineering -----------------------------------------------------

combined <- combined %>% 
  mutate(
    year = lubridate::year(date),
    month = lubridate::month(date),
    day = lubridate::day(date),
    doy = lubridate::yday(date),
    dow = lubridate::wday(date, label = TRUE),
    is_weekend = dow %in% c("Sat", "Sun"),
    season = case_when(
      month %in% c(12, 1, 2) ~ "winter",
      month %in% c(3, 4, 5) ~ "spring",
      month %in% c(6, 7, 8) ~ "summer",
      TRUE ~ "fall"
    )
  )

# lets add lag features
combined <- combined %>% 
  arrange(date) %>%
  mutate(
    lag1 = lag(strikes, 1),
    lag7 = lag(strikes, 7),
    lag30 = lag(strikes, 30),
    roll7 = zoo::rollmean(strikes, 7, fill = NA, align = "right"),
    roll30 = zoo::rollmean(strikes, 30, fill = NA, align = "right")
  )

# lets fill NAs logically
# days where is strike is na is actually no strike happened that day.
combined$strikes[is.na(combined$strikes)] <- 0

# lets fix the NAs in WT flags
combined <- combined %>% 
  mutate(across(c(fog, thunder, haze, high_winds, rain, snow_event),
                ~ ifelse(is.na(.), 0, .)))

# fix the NA's in temperature, by taking the avg of temp_max & temp_min
combined$temp_avg <- ifelse(
  is.na(combined$temp_avg),
  (combined$temp_min + combined$temp_max) / 2,
  combined$temp_avg
)

# lets fix temp max using temp_min and temp_avg
combined$temp_max <- ifelse(
  is.na(combined$temp_max) &
    !is.na(combined$temp_avg) &
    !is.na(combined$temp_min),
  combined$temp_avg * 2 - combined$temp_min,
  combined$temp_max
)

#lets fix tmin using temp max and temp_avg
combined$temp_min <- ifelse(
  is.na(combined$temp_min) &
    !is.na(combined$temp_avg) &
    !is.na(combined$temp_max),
  combined$temp_avg * 2 - combined$temp_max,
  combined$temp_min
)

# lets fix NAs in precipitation, snow, wind
combined <- combined %>%
  mutate(
    precip = ifelse(is.na(precip), 0, precip),
    snow = ifelse(is.na(snow), 0, snow),
    snow_depth = ifelse(is.na(snow_depth), 0, snow_depth),
    wind_avg = ifelse(is.na(wind_avg), 0, wind_avg),
    wind_gust2 = ifelse(is.na(wind_gust2), 0, wind_gust2),
    wind_gust5 = ifelse(is.na(wind_gust5), 0, wind_gust5)
  )

# lets change the NA values of lag features with 0
combined <- combined %>%
  mutate(
    lag1 = ifelse(is.na(lag1), 0, lag1),
    lag7 = ifelse(is.na(lag7), 0, lag7),
    lag30 = ifelse(is.na(lag30), 0, lag30),
    roll7 = ifelse(is.na(roll7), 0, roll7),
    roll30 = ifelse(is.na(roll30), 0, roll30)
  )

# for records where temp_max, temp_min and temp_avg have NAs, we will use a 3 day rolling window
combined <- combined %>%
  arrange(date) %>%
  mutate(
    temp_max = zoo::na.approx(temp_max, na.rm = FALSE),
    temp_min = zoo::na.approx(temp_min, na.rm = FALSE),
    temp_avg = zoo::na.approx(temp_avg, na.rm = FALSE)
  )

# lets change the dow to factor rather than ord.factor
combined$dow <- factor(combined$dow, ordered = FALSE)


# Saving File -------------------------------------------------------------

write_csv(combined, here("data", "processed_data", "DEN_daily_data.csv"))
