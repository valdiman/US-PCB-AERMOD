# -------------------------------------------------------------------
# Code use to retrieve water temperature from a USGS station

# Install packages
{
  install.packages("dataRetrieval")
  install.packages("dplyr")
  install.packages('sf')
  install.packages("zoo")
  install.packages("lubridate")
}

# Load libraries
{
  library(dataRetrieval) # read data from USGS
  library(dplyr)         # data manipulation
  library(sf)            # for handling sf objects (used by read_waterdata_daily)
  library(zoo)           # for interpolation
  library(lubridate)
  library(geosphere)
}

# Read data ---------------------------------------------------------------
# From Data Folder, PortlandHarborMeteo.csv
por <- read.csv("Data/PortlandHarbor/PortlandHarborMeteo.csv")

# Convert from "m/d/YYYY" to Date
por$SampleDate <- as.Date(por$SampleDate)

# Define USGS site and parameter ------------------------------------------
# WILLAMETTE RIVER AT PORTLAND, OR
site <- "14211720"

# Water temperature [C]
paramtemp <- "00010"

# Fetch daily water temperature -------------------------------------------
temp <- read_waterdata_daily(
  monitoring_location_id = paste("USGS", site, sep = "-"),
  parameter_code = paramtemp,
  statistic_id = "00003", # Mean daily values
  time = c(
    as.character(min(por$SampleDate, na.rm = TRUE)),
    as.character(max(por$SampleDate, na.rm = TRUE))))

# Clean USGS data ---------------------------------------------------------
temp_values <- temp %>%
  st_drop_geometry() %>%
  mutate(
    time = as.Date(time),
    value = as.numeric(value)
  ) %>%
  group_by(time) %>%
  summarise(
    temp = mean(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    temp = ifelse(is.nan(temp), NA_real_, temp))

# Review retrieved water temperature ---------------------------------------
summary(temp_values$temp)

plot(
  temp_values$time,
  temp_values$temp,
  type = "l",
  xlab = "Date",
  ylab = "Water temperature (°C)"
)

# Create complete daily temperature record --------------------------------
temp_daily <- data.frame(
  time = seq(
    min(por$SampleDate, na.rm = TRUE),
    max(por$SampleDate, na.rm = TRUE),
    by = "day"
  )
) %>%
  left_join(temp_values, by = "time") %>%
  arrange(time)

# Interpolate short gaps --------------------------------------------------
# Linear interpolation for gaps of up to 7 consecutive days
temp_daily$temp_interp <- zoo::na.approx(
  temp_daily$temp,
  x = as.numeric(temp_daily$time),
  maxgap = 7,
  na.rm = FALSE)

# Predict remaining missing values ----------------------------------------
# Calculate seasonal day using a common non-leap reference year
seasonal_day <- function(x) {
  x <- as.Date(x)
  md <- format(x, "%m-%d")
  md[md == "02-29"] <- "02-28"
  yday(as.Date(paste0("2001-", md)))
}

# Seasonal smoothing with year-end wrapping
fill_seasonal_wrap <- function(temp_vec, doy_vec, window = 7) {
  
  temp_smoothed <- temp_vec
  n_days <- 365
  
  for (i in which(is.na(temp_vec))) {
    
    distances <- abs(doy_vec - doy_vec[i])
    
    distances <- pmin(
      distances,
      n_days - distances
    )
    
    neighbors <- which(
      distances <= window & !is.na(temp_vec)
    )
    
    if (length(neighbors) > 0) {
      temp_smoothed[i] <- mean(
        temp_vec[neighbors],
        na.rm = TRUE
      )
    }
  }
  
  return(temp_smoothed)
}

# Estimate missing temperatures
temp_daily <- temp_daily %>%
  mutate(
    doy = seasonal_day(time),
    temp_pred_seasonal = fill_seasonal_wrap(
      temp_interp, doy, window = 7
    ),
    temp_final = coalesce(
      temp,
      temp_interp,
      temp_pred_seasonal
    ),
    temp_source = case_when(
      !is.na(temp) ~ "USGS measured",
      !is.na(temp_interp) ~ "Linear interpolation",
      !is.na(temp_pred_seasonal) ~ "Seasonal estimation",
      TRUE ~ "Missing"
    )
  )

# Merge USGS temperature into Portland Harbor dataset ---------------------
por <- por %>%
  left_join(
    temp_daily %>%
      select(time, temp_final, temp_source),
    by = c("SampleDate" = "time"))

# Review final water temperatures -----------------------------------------
summary(por$temp_final)

# Number of measured and estimated temperatures
table(por$temp_source, useNA = "ifany")

# Identify missing temperatures
por %>%
  filter(is.na(temp_final)) %>%
  select(SampleDate, temp_final, temp_source)

# Review temperature assigned to each sampling date
print(
  por %>%
    select(SampleDate, temp_final, temp_source) %>%
    distinct() %>%
    arrange(SampleDate))

# Save data ---------------------------------------------------------------
write.csv(por %>% select(-temp_source),
          "Data/PortlandHarbor/PortlandHarborMeteoWaterTemp.csv",
          row.names = FALSE)
