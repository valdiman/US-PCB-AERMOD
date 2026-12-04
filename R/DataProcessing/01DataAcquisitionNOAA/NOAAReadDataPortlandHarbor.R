# Code to read NOAA meteorological data
# to be used for flux calculations
# https://docs.ropensci.org/rnoaa/articles/rnoaa.html
# Documentation:
# https://www.ncei.noaa.gov/data/global-hourly/doc/isd-format-document.pdf

# Packages and libraries needed --------------------------------------------
# Install packages
install.packages("rnoaa") # For future use, noaaweather package will need to be installed it.
install.packages("leaflet")
install.packages("dplyr")
install.packages("stringr")
install.packages("geosphere")

# Libraries
{
  library(rnoaa)
  library(geosphere)
  library(dplyr)
  library(lubridate)
  library(zoo)
}

# The rnoaa package will soon be retired and archived because the underlying
# APIs have changed dramatically. The package currently works but does not pull
# the most recent data in all cases. A noaaWeather package is planned as a
# replacement but the functions will not be interchangeable.

# Portland Harbor coordinates ---------------------------------------------
site_lat <- 45.5800
site_lon <- -122.7400

# Load NOAA ISD station list
stations <- isd_stations()

# Find nearby stations (within 50 km)
stations_nearby <- stations %>%
  filter(!is.na(lat), !is.na(lon)) %>%
  mutate(
    distance_km = distHaversine(
      cbind(site_lon, site_lat),
      cbind(lon, lat)
    ) / 1000
  ) %>%
  filter(distance_km <= 50) %>%
  arrange(distance_km)

# Review nearby stations
print(stations_nearby)

# Select Portland International Airport
poh.station <- stations[stations$usaf == "726980", ]

# Review selected station
print(poh.station)

# Read Portland Harbor PCB water data -------------------------------------
poh <- read.csv("Data/PortlandHarbor/PortlandHarbor.csv")
poh$SampleDate <- as.Date(poh$SampleDate)

# Get unique sampling years
years_needed <- sort(
  unique(as.integer(format(poh$SampleDate, "%Y"))))

years_needed <- years_needed[!is.na(years_needed)]

print(years_needed)

# NOAA station IDs
usaf <- as.character(poh.station$usaf[1])
wban <- as.character(poh.station$wban[1])

# Download yearly ISD data ------------------------------------------------
weather_list <- list()

for (y in years_needed) {
  
  cat("Downloading year:", y, "\n")
  
  dat <- isd(
    usaf = usaf,
    wban = wban,
    year = y
  )
  
  weather_list[[as.character(y)]] <- dat
}

# Combine meteorological data
weather_all <- bind_rows(weather_list)

# Calculate daily meteorological averages ---------------------------------
weather_daily <- weather_all %>%
  mutate(
    date = as.Date(as.character(date), format = "%Y%m%d"),
    
    air_temp = as.numeric(temperature),
    wind_speed = as.numeric(wind_speed),
    air_pressure = as.numeric(air_pressure),
    
    # Remove missing-value codes and convert units
    air_temp = ifelse(
      abs(air_temp) >= 9999, NA_real_, air_temp / 10
    ), # [C]
    
    wind_speed = ifelse(
      wind_speed >= 9999, NA_real_, wind_speed / 10
    ), # [m/s]
    
    air_pressure = ifelse(
      air_pressure >= 99999, NA_real_, air_pressure / 10
    ) # [hPa]
  ) %>%
  filter(!is.na(date)) %>%
  group_by(date) %>%
  summarise(
    air_temp = mean(air_temp, na.rm = TRUE),
    wind_speed = mean(wind_speed, na.rm = TRUE),
    air_pressure = mean(air_pressure, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(air_temp, wind_speed, air_pressure),
      ~ ifelse(is.nan(.x), NA_real_, .x)
    )
  )

# Review daily meteorological data ----------------------------------------
summary(weather_daily$air_temp)
summary(weather_daily$wind_speed)
summary(weather_daily$air_pressure)

# Merge meteorological data with PCB water samples ------------------------
poh <- poh %>%
  left_join(weather_daily, by = c("SampleDate" = "date"))

# Check missing meteorological values -------------------------------------
colSums(is.na(poh[, c("air_temp", "wind_speed", "air_pressure")]))

# Identify sampling dates with missing meteorological data
poh %>%
  filter(
    is.na(air_temp) |
      is.na(wind_speed) |
      is.na(air_pressure)
  ) %>%
  select(SampleDate, air_temp, wind_speed, air_pressure)

# Review final dataset
summary(poh)

# Save data ---------------------------------------------------------------
write.csv(poh, "Data/PortlandHarbor/PortlandHarborMeteo.csv",
          row.names = FALSE)
