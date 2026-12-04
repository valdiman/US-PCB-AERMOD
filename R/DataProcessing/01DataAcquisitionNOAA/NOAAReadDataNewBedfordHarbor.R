# Code to read NOAA meteorological and water temperature data
# New Bedford Harbor (NBH)
# To be used for PCB volatilization flux calculations
#
# NOAA NCEI ISD:
# https://docs.ropensci.org/rnoaa/articles/rnoaa.html
# https://www.ncei.noaa.gov/data/global-hourly/doc/isd-format-document.pdf
#
# NOAA NDBC:
# https://www.ndbc.noaa.gov/station_page.php?station=bzbm3

# Packages and libraries needed --------------------------------------------

# Install packages if needed
# install.packages("rnoaa")
# install.packages("dplyr")
# install.packages("geosphere")
# install.packages("lubridate")
# install.packages("ggplot2")

# Libraries
{
  library(rnoaa)
  library(geosphere)
  library(dplyr)
  library(lubridate)
  library(ggplot2)
}

# New Bedford Harbor coordinates ------------------------------------------
site_lat <- 41.652962
site_lon <- -70.918825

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

# Select New Bedford Regional Airport
nbh.station <- stations[stations$usaf == "725065", ]

# Read water PCB concentration data ---------------------------------------
nbh <- read.csv("Data/NewBedfordHarbor/NewBedfordHarbor.csv")

# Convert sampling dates
nbh$SampleDate <- as.Date(
  parse_date_time(nbh$SampleDate, orders = c("ymd", "mdy")))

stopifnot(!anyNA(nbh$SampleDate))

# Get unique sampling years
years_needed <- sort(unique(year(nbh$SampleDate)))

print(years_needed)

# NOAA ISD meteorological data --------------------------------------------
# NOAA station IDs
usaf <- as.character(nbh.station$usaf[1])
wban <- as.character(nbh.station$wban[1])

# Download yearly ISD data
weather_list <- list()

for (y in years_needed) {
  
  cat("Downloading ISD data for year:", y, "\n")
  
  dat <- isd(
    usaf = usaf,
    wban = wban,
    year = y
  )
  
  weather_list[[as.character(y)]] <- dat
}

weather_all <- bind_rows(weather_list)

# Calculate daily meteorological averages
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
      wind_speed >= 9999 | wind_speed < 0,
      NA_real_, wind_speed / 10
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

# Review NOAA ISD meteorological data
summary(weather_daily$air_temp)
summary(weather_daily$wind_speed)
summary(weather_daily$air_pressure)

# Merge meteorological data with PCB samples
nbh <- nbh %>%
  left_join(weather_daily, by = c("SampleDate" = "date"))

# NOAA NDBC water temperature data ----------------------------------------
# Station BZBM3 - Buzzards Bay, MA
# Only water temperature is retrieved from this station

station <- "bzbm3"

ndbc_list <- list()

# Download historical NDBC data
for (y in years_needed) {
  
  cat("Downloading NDBC data for year:", y, "\n")
  
  url <- paste0(
    "https://www.ndbc.noaa.gov/data/historical/stdmet/",
    station, "h", y, ".txt.gz"
  )
  
  temp.file <- tempfile(fileext = ".gz")
  
  dat <- tryCatch({
    
    download.file(
      url,
      destfile = temp.file,
      mode = "wb",
      quiet = TRUE
    )
    
    # Read column names
    header <- readLines(gzfile(temp.file), n = 1)
    header <- sub("^#", "", header)
    header <- strsplit(trimws(header), "\\s+")[[1]]
    
    # Read historical observations
    x <- read.table(
      gzfile(temp.file),
      header = FALSE,
      skip = 1,
      comment.char = "#",
      fill = TRUE,
      stringsAsFactors = FALSE,
      na.strings = c("MM", "NA")
    )
    
    names(x) <- header
    
    # Standardize year column
    if ("YYYY" %in% names(x)) {
      names(x)[names(x) == "YYYY"] <- "YY"
    }
    
    # Convert two-digit years to four-digit years
    x$YY <- ifelse(
      as.numeric(x$YY) < 100,
      y,
      as.numeric(x$YY)
    )
    
    # Verify required variables
    stopifnot(all(c("YY", "MM", "DD", "WTMP") %in% names(x)))
    
    # Retain only water temperature and date
    x %>%
      select(YY, MM, DD, WTMP) %>%
      mutate(across(everything(), as.numeric))
    
  }, error = function(e) {
    
    warning(paste(
      "Unable to retrieve NDBC data for", y,
      "-", conditionMessage(e)
    ))
    
    NULL
  })
  
  unlink(temp.file)
  
  if (!is.null(dat)) {
    ndbc_list[[as.character(y)]] <- dat
  }
}

# Verify downloaded years
print(names(ndbc_list))

stopifnot(length(ndbc_list) > 0)

# Identify unavailable years
setdiff(years_needed, as.numeric(names(ndbc_list)))

# Combine NDBC historical records
ndbc_all <- bind_rows(ndbc_list)

# Calculate daily water temperature ---------------------------------------
water_daily <- ndbc_all %>%
  mutate(
    date = make_date(YY, MM, DD),
    
    # Water temperature [C]
    # Remove missing-value codes
    water_temp = ifelse(abs(WTMP) >= 99, NA_real_, WTMP)
  ) %>%
  filter(!is.na(date)) %>%
  group_by(date) %>%
  summarise(
    n.temp = sum(!is.na(water_temp)),
    water_temp = mean(water_temp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    water_temp = ifelse(is.nan(water_temp), NA_real_, water_temp)
  ) %>%
  arrange(date)

# Review daily water temperature
summary(water_daily$water_temp)

# Water temperature time series
ggplot(water_daily, aes(x = date, y = water_temp)) +
  geom_line() +
  theme_bw() +
  labs(
    title = "NOAA NDBC BZBM3 - Buzzards Bay",
    x = NULL,
    y = "Water temperature (°C)"
  )

# Merge NDBC water temperature with NBH data ------------------------------
nbh <- nbh %>%
  left_join(
    water_daily %>% select(date, water_temp),
    by = c("SampleDate" = "date"))

# Review final environmental parameters -----------------------------------
summary(nbh$air_temp)
summary(nbh$wind_speed)
summary(nbh$air_pressure)
summary(nbh$water_temp)

# Check missing environmental parameters
colSums(is.na(nbh[, c(
  "air_temp",
  "wind_speed",
  "air_pressure",
  "water_temp")]))

# Identify sampling dates with missing environmental data
nbh %>%
  filter(
    is.na(air_temp) |
      is.na(wind_speed) |
      is.na(air_pressure) |
      is.na(water_temp)
  ) %>%
  select(
    SampleDate,
    air_temp,
    wind_speed,
    air_pressure,
    water_temp
  ) %>%
  distinct() %>%
  arrange(SampleDate) %>%
  print()

# Review environmental conditions for each sampling date
nbh %>%
  select(
    SampleDate,
    air_temp,
    wind_speed,
    air_pressure,
    water_temp
  ) %>%
  distinct() %>%
  arrange(SampleDate) %>%
  print()

# Check negative water temperatures
nbh %>%
  filter(water_temp < 0) %>%
  select(SampleDate, water_temp) %>%
  distinct() %>%
  print()

# Save data ---------------------------------------------------------------
write.csv(nbh, "Data/NewBedfordHarbor/NewBedfordHarborMeteoWaterTemp.csv",
          row.names = FALSE)

