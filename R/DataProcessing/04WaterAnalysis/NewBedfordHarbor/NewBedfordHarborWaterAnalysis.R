# Evaluate New Bedford Harbor water PCB data -------------------------------
# Packages and libraries needed -------------------------------------------

{
  library(ggplot2)
  library(dplyr)
  library(lubridate)
  library(leaflet)
}

# Read data ---------------------------------------------------------------
nbh <- read.csv("Data/NewBedfordHarbor/NewBedfordHarborMeteoWaterTemp.csv")

# Convert sampling dates
nbh$SampleDate <- as.Date(
  parse_date_time(nbh$SampleDate, orders = c("ymd", "mdy")))

stopifnot(!anyNA(nbh$SampleDate))

# Select locations, sampling dates, coordinates and total PCBs
tpcb <- data.frame(
  SiteID     = nbh$SiteID,
  SiteName   = nbh$SiteName,
  SampleDate = nbh$SampleDate,
  Latitude   = nbh$Latitude,
  Longitude  = nbh$Longitude,
  tPCB       = nbh$tPCB,
  air_temp   = nbh$air_temp,
  wind_speed = nbh$wind_speed,
  air_pressure = nbh$air_pressure,
  water_temp = nbh$water_temp
)

# Change to numeric
tpcb[, 4:10] <- lapply(tpcb[, 4:10], as.numeric)

# Extract year and month
tpcb$Year <- year(tpcb$SampleDate)
tpcb$Month <- month(tpcb$SampleDate)

# Descriptive statistics --------------------------------------------------
summary(tpcb$tPCB)

nrow(tpcb)
sum(is.na(tpcb$tPCB))
sum(tpcb$tPCB == 0, na.rm = TRUE)

# Geometric mean function
geo_mean <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (length(x) == 0) return(NA_real_)
  exp(mean(log(x)))
}

# Geometric standard deviation function
geo_gsd <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (length(x) < 2) return(NA_real_)
  exp(sd(log(x)))
}

# Overall statistics ------------------------------------------------------
overall.summary <- tpcb %>%
  summarise(
    n.total = n(),
    n.valid = sum(is.finite(tPCB) & tPCB >= 0),
    AM = mean(tPCB, na.rm = TRUE),
    SD = sd(tPCB, na.rm = TRUE),
    GM = geo_mean(tPCB),
    GSD = geo_gsd(tPCB),
    Median = median(tPCB, na.rm = TRUE),
    Min = min(tPCB, na.rm = TRUE),
    Max = max(tPCB, na.rm = TRUE)
  )

print(overall.summary)

# Check environmental data availability -----------------------------------
tpcb <- tpcb %>%
  mutate(
    ValidPCB = is.finite(tPCB) & tPCB >= 0,
    CompleteMeteo = is.finite(air_temp) &
      is.finite(wind_speed) &
      is.finite(air_pressure) &
      is.finite(water_temp),
    FluxReady = ValidPCB & CompleteMeteo
  )

colSums(is.na(tpcb[, c(
  "air_temp",
  "wind_speed",
  "air_pressure",
  "water_temp"
)]))

# Annual summary statistics -----------------------------------------------
annual.summary <- tpcb %>%
  group_by(Year) %>%
  summarise(
    n.total = n(),
    n.valid = sum(ValidPCB),
    n.flux.ready = sum(FluxReady),
    n.sites = n_distinct(SiteID[ValidPCB]),
    n.dates = n_distinct(SampleDate[ValidPCB]),
    n.months = n_distinct(Month[ValidPCB]),
    AM = mean(tPCB[ValidPCB]),
    GM = geo_mean(tPCB[ValidPCB]),
    SD = sd(tPCB[ValidPCB]),
    GSD = geo_gsd(tPCB[ValidPCB]),
    Median = median(tPCB[ValidPCB]),
    Min = if (any(ValidPCB)) min(tPCB[ValidPCB]) else NA_real_,
    Max = if (any(ValidPCB)) max(tPCB[ValidPCB]) else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(
    Eligible = n.valid >= 10,
    FluxEligible = n.flux.ready >= 10
  )

print(annual.summary, n = Inf, width = Inf)

# Identify years with at least 10 valid PCB samples ------------------------
years.selected <- annual.summary %>%
  filter(Eligible) %>%
  pull(Year)

print(years.selected)

# Years with at least 10 samples ready for flux calculations
years.flux.ready <- annual.summary %>%
  filter(FluxEligible) %>%
  pull(Year)

print(years.flux.ready)

# Plot number of samples per year -----------------------------------------
ggplot(annual.summary, aes(x = factor(Year), y = n.valid)) +
  geom_col(
    aes(fill = Eligible),
    color = "black",
    width = 0.7
  ) +
  geom_hline(
    yintercept = 10,
    linetype = "dashed",
    color = "red",
    linewidth = 0.8
  ) +
  geom_text(
    aes(label = n.valid),
    vjust = -0.5
  ) +
  scale_fill_manual(
    values = c("FALSE" = "grey80", "TRUE" = "steelblue"),
    labels = c("Fewer than 10", "At least 10")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))
  ) +
  theme_bw() +
  labs(
    title = "New Bedford Harbor",
    x = "Sampling year",
    y = "Number of valid samples",
    fill = "Selection criterion"
  )

# Histogram of all concentrations ----------------------------------------
ggplot(tpcb, aes(x = tPCB)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 15,
    fill = "grey70",
    color = "black",
    alpha = 0.7
  ) +
  geom_density(color = "blue", linewidth = 1) +
  theme_bw() +
  labs(
    x = expression(bold(Sigma*"PCB (pg/L)")),
    y = "Density"
  )

# Log-transformed histogram -----------------------------------------------
ggplot(
  tpcb %>% filter(is.finite(tPCB), tPCB > 0),
  aes(x = log10(tPCB))
) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 15,
    fill = "grey70",
    color = "black",
    alpha = 0.7
  ) +
  geom_density(color = "blue", linewidth = 1) +
  theme_bw() +
  labs(
    x = expression(bold(log[10]*"("*Sigma*"PCB (pg/L))")),
    y = "Density"
  )

# Identify highest concentrations -----------------------------------------
tpcb.top10 <- tpcb %>%
  arrange(desc(tPCB)) %>%
  slice_head(n = 10) %>%
  select(SiteID, SiteName, SampleDate, tPCB, water_temp, wind_speed)

print(tpcb.top10)

# Annual concentration distribution ---------------------------------------
ggplot(
  tpcb %>% filter(is.finite(tPCB), tPCB > 0),
  aes(x = factor(Year), y = tPCB)
) +
  geom_boxplot(
    outlier.shape = NA,
    fill = "grey80"
  ) +
  geom_jitter(
    width = 0.2,
    size = 1.8,
    alpha = 0.7
  ) +
  scale_y_log10() +
  theme_bw() +
  labs(
    title = "New Bedford Harbor",
    x = "Sampling year",
    y = expression(bold(Sigma*"PCB (pg/L)"))
  )

# Annual arithmetic and geometric means -----------------------------------
ggplot(annual.summary, aes(x = Year)) +
  geom_point(
    aes(y = AM, color = "Arithmetic mean"),
    size = 3
  ) +
  geom_point(
    aes(y = GM, color = "Geometric mean"),
    size = 3
  ) +
  scale_y_log10() +
  scale_x_continuous(breaks = annual.summary$Year) +
  theme_bw() +
  labs(
    x = "Sampling year",
    y = expression(bold(Sigma*"PCB (pg/L)")),
    color = NULL
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Temporal distribution ---------------------------------------------------
ggplot(
  tpcb %>% filter(is.finite(tPCB), tPCB > 0),
  aes(x = SampleDate, y = tPCB)
) +
  geom_point(
    aes(color = SiteID),
    size = 2
  ) +
  scale_y_log10() +
  theme_bw() +
  labs(
    title = "New Bedford Harbor",
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)")),
    color = "Site"
  ) +
  theme(
    aspect.ratio = 10/20,
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Monthly sampling coverage -----------------------------------------------
monthly.summary <- tpcb %>%
  filter(ValidPCB) %>%
  group_by(Year, Month) %>%
  summarise(
    n = n(),
    AM = mean(tPCB),
    GM = geo_mean(tPCB),
    .groups = "drop"
  )

print(monthly.summary, n = Inf)

# Monthly sampling heatmap
ggplot(monthly.summary, aes(x = Month, y = factor(Year), fill = n)) +
  geom_tile(color = "white") +
  geom_text(aes(label = n)) +
  scale_x_continuous(
    breaks = 1:12,
    labels = month.abb
  ) +
  scale_fill_gradient(
    low = "grey90",
    high = "steelblue"
  ) +
  theme_bw() +
  labs(
    x = "Sampling month",
    y = "Sampling year",
    fill = "Samples"
  )

# Spatial summary by year -------------------------------------------------
site.summary <- tpcb %>%
  filter(ValidPCB) %>%
  group_by(Year, SiteID, SiteName) %>%
  summarise(
    n = n(),
    AM = mean(tPCB),
    GM = geo_mean(tPCB),
    SD = sd(tPCB),
    Min = min(tPCB),
    Max = max(tPCB),
    .groups = "drop"
  )

print(site.summary, n = Inf)

# Spatial concentration distribution -------------------------------------
ggplot(
  tpcb %>% filter(is.finite(tPCB), tPCB > 0),
  aes(x = SiteID, y = tPCB)
) +
  geom_point(
    aes(color = factor(Year)),
    shape = 1,
    size = 2
  ) +
  scale_y_log10() +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)")),
    color = "Year"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 60,
      hjust = 1,
      face = "bold",
      size = 8
    )
  )

# Select candidate years for further evaluation ---------------------------
tpcb.selected <- tpcb %>%
  filter(Year %in% years.selected)

# Concentration distribution for candidate years
ggplot(
  tpcb.selected %>% filter(is.finite(tPCB), tPCB > 0),
  aes(x = factor(Year), y = tPCB)
) +
  geom_boxplot(
    outlier.shape = NA,
    fill = "grey80"
  ) +
  geom_jitter(width = 0.15, size = 2, alpha = 0.7) +
  scale_y_log10() +
  theme_bw() +
  labs(
    title = "NBH: Years with at least 10 samples",
    x = "Sampling year",
    y = expression(bold(Sigma*"PCB (pg/L)"))
  )

# Interactive map ---------------------------------------------------------
# Calculate concentration statistics by location and year
nbh.map <- tpcb %>%
  filter(
    ValidPCB,
    is.finite(Latitude),
    is.finite(Longitude)
  ) %>%
  group_by(Year, SiteID, SiteName, Latitude, Longitude) %>%
  summarise(
    n = n(),
    AM = mean(tPCB),
    GM = geo_mean(tPCB),
    Min = min(tPCB),
    Max = max(tPCB),
    .groups = "drop"
  )

# Use a common logarithmic color scale across years
pal <- colorNumeric(
  palette = "YlOrRd",
  domain = log10(nbh.map$GM[nbh.map$GM > 0])
)

# Base map
map.nbh <- leaflet() %>%
  addProviderTiles(
    providers$Esri.WorldImagery,
    group = "Satellite"
  ) %>%
  addProviderTiles(
    providers$OpenStreetMap,
    group = "Street map"
  )

# Add separate layers for each sampling year
for (y in sort(unique(nbh.map$Year))) {
  
  map.year <- nbh.map %>%
    filter(Year == y)
  
  map.nbh <- map.nbh %>%
    addCircleMarkers(
      data = map.year,
      lng = ~Longitude,
      lat = ~Latitude,
      radius = 8,
      color = "black",
      weight = 1,
      fillColor = ~pal(ifelse(GM > 0, log10(GM), NA_real_)),
      fillOpacity = 0.9,
      group = as.character(y),
      label = ~SiteID,
      popup = ~paste0(
        "<b>", SiteID, "</b><br>",
        SiteName, "<br>",
        "Year: ", Year, "<br>",
        "Number of samples: ", n, "<br>",
        "AM: ", round(AM, 2), " pg/L<br>",
        "GM: ", round(GM, 2), " pg/L<br>",
        "Min: ", round(Min, 2), " pg/L<br>",
        "Max: ", round(Max, 2), " pg/L"
      )
    )
}

# Add map controls and legend
map.nbh <- map.nbh %>%
  addLayersControl(
    baseGroups = c("Satellite", "Street map"),
    overlayGroups = as.character(sort(unique(nbh.map$Year))),
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = log10(nbh.map$GM[nbh.map$GM > 0]),
    title = "log10 GM PCB (pg/L)",
    opacity = 1
  ) %>%
  addScaleBar(position = "bottomleft")

# Initially hide years with fewer than 10 valid samples
years.hidden <- setdiff(unique(nbh.map$Year), years.selected)

if (length(years.hidden) > 0) {
  map.nbh <- map.nbh %>%
    hideGroup(as.character(years.hidden))
}

# Display map
map.nbh

# Review candidate years --------------------------------------------------
annual.summary %>%
  filter(Eligible) %>%
  print(n = Inf, width = Inf)

# Save data ---------------------------------------------------------------
# Preliminary candidate dataset only
# Retain all original congener-specific concentrations and metadata
nbh.candidate <- nbh %>%
  filter(year(SampleDate) %in% years.selected)

write.csv(nbh.candidate,
          "Data/NewBedfordHarbor/NewBedfordHarborMeteoWaterTempConcVF.csv",
          row.names = FALSE)

