# Evaluate Portland Harbor water PCB data
# August 2018 sampling campaign
# Selected based on seasonal and temporal representativeness
# relative to the summer 2022 atmospheric sampling campaign

# Packages and libraries needed --------------------------------------------

# Install packages if needed
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("leaflet")

# Libraries
{
  library(ggplot2)
  library(dplyr)
  library(leaflet)
}

# Read data ---------------------------------------------------------------
por <- read.csv("Data/PortlandHarbor/PortlandHarborMeteoWaterTemp.csv")

# Change date format
por$SampleDate <- as.Date(por$SampleDate)

# Select August 2018 sampling campaign
por.site <- por %>%
  filter(format(SampleDate, "%Y-%m") == "2018-08")

# Verify selected samples
nrow(por.site)
table(por.site$SiteID)

# Select locations, sampling dates, coordinates and total PCBs
tpcb <- data.frame(
  SiteID     = por.site$SiteID,
  SiteName   = por.site$SiteName,
  SampleDate = por.site$SampleDate,
  Latitude   = por.site$Latitude,
  Longitude  = por.site$Longitude,
  tPCB       = por.site$tPCB
)

# Change to numeric
tpcb[, 4:6] <- lapply(tpcb[, 4:6], as.numeric)

# Descriptive statistics --------------------------------------------------
summary(tpcb$tPCB)

# Number of observations
nrow(tpcb)
sum(is.na(tpcb$tPCB))
sum(tpcb$tPCB == 0, na.rm = TRUE)

# Arithmetic mean and standard deviation
arith_mean <- mean(tpcb$tPCB, na.rm = TRUE)
arith_sd <- sd(tpcb$tPCB, na.rm = TRUE)

# Geometric mean and geometric standard deviation
positive <- tpcb$tPCB[is.finite(tpcb$tPCB) & tpcb$tPCB > 0]

mu_log <- mean(log(positive))
sd_log <- sd(log(positive))

geo_mean <- exp(mu_log)
geo_gsd <- exp(sd_log)

# Summary statistics
stats.tpcb <- data.frame(
  AM = arith_mean,
  SD = arith_sd,
  GM = geo_mean,
  GSD = geo_gsd,
  Median = median(tpcb$tPCB, na.rm = TRUE),
  Min = min(tpcb$tPCB, na.rm = TRUE),
  Max = max(tpcb$tPCB, na.rm = TRUE),
  n.total = nrow(tpcb),
  n.positive = length(positive)
)

print(stats.tpcb)

# Histogram ---------------------------------------------------------------
ggplot(tpcb, aes(x = tPCB)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 10,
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
    bins = 10,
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

# Check maximum concentration ---------------------------------------------
tpcb.max <- tpcb %>%
  filter(tPCB == max(tPCB, na.rm = TRUE))

print(tpcb.max)

# Rank all concentrations
tpcb.ranked <- tpcb %>%
  arrange(desc(tPCB))

print(tpcb.ranked)

# Box plot ----------------------------------------------------------------
ggplot(tpcb, aes(x = "", y = tPCB)) +
  geom_boxplot(
    width = 0.7,
    outlier.shape = NA,
    alpha = 0.7
  ) +
  geom_point(
    shape = 21,
    color = "black",
    position = position_jitter(width = 0.3),
    size = 1.5,
    alpha = 0.6
  ) +
  geom_text(
    data = tpcb.max,
    aes(label = SiteID),
    vjust = -0.5,
    fontface = "bold"
  ) +
  labs(
    x = NULL,
    y = expression(bold("Water Concentration "*Sigma*"PCB (pg/L)"))
  ) +
  theme_bw() +
  theme(aspect.ratio = 4/1)

# Spatial distribution ----------------------------------------------------
ggplot(tpcb, aes(x = SiteID, y = tPCB)) +
  geom_point(size = 2) +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)"))
  ) +
  theme(
    aspect.ratio = 10/18,
    axis.text.y = element_text(face = "bold", size = 9),
    axis.title.y = element_text(face = "bold", size = 9),
    axis.text.x = element_text(
      face = "bold", size = 8,
      angle = 60, hjust = 1
    ),
    axis.ticks = element_line(linewidth = 0.8, color = "black"),
    axis.ticks.length = grid::unit(0.2, "cm")
  )

# Spatial distribution with sampling dates --------------------------------
ggplot(tpcb, aes(x = SiteID, y = tPCB)) +
  geom_point(
    aes(color = SampleDate),
    shape = 1,
    size = 2
  ) +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)")),
    color = "Date"
  ) +
  theme(
    aspect.ratio = 10/18,
    axis.text.y = element_text(face = "bold", size = 9),
    axis.title.y = element_text(face = "bold", size = 9),
    axis.text.x = element_text(
      face = "bold", size = 8,
      angle = 60, hjust = 1
    )
  )

# Box plot by sampling location -------------------------------------------
ggplot(tpcb, aes(x = SiteID, y = tPCB)) +
  geom_boxplot(
    outlier.shape = NA,
    fill = "grey80"
  ) +
  geom_jitter(
    width = 0.15,
    size = 2,
    alpha = 0.8
  ) +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)"))
  ) +
  theme(
    aspect.ratio = 10/18,
    axis.text.x = element_text(
      face = "bold",
      angle = 60,
      hjust = 1
    )
  )

# Temporal distribution ---------------------------------------------------
ggplot(tpcb, aes(x = SampleDate, y = tPCB)) +
  geom_point(aes(color = SiteID), size = 2) +
  scale_x_date(date_breaks = "1 day", date_labels = "%m/%d/%Y") +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold(Sigma*"PCB (pg/L)")),
    color = "Site"
  ) +
  theme(
    aspect.ratio = 10/20,
    axis.text.x = element_text(
      face = "bold",
      angle = 60,
      hjust = 1
    )
  )

# Summary statistics by sampling location ---------------------------------
# Geometric mean function
geo_mean_fun <- function(x) {
  x <- x[is.finite(x) & x > 0]
  if (length(x) == 0) return(NA_real_)
  exp(mean(log(x)))
}

site.summary <- tpcb %>%
  group_by(SiteID, SiteName) %>%
  summarise(
    n = sum(!is.na(tPCB)),
    AM = mean(tPCB, na.rm = TRUE),
    GM = geo_mean_fun(tPCB),
    SD = sd(tPCB, na.rm = TRUE),
    Median = median(tPCB, na.rm = TRUE),
    Min = min(tPCB, na.rm = TRUE),
    Max = max(tPCB, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(AM))

print(site.summary)

# Plot mean concentrations by site ----------------------------------------
ggplot(site.summary, aes(x = SiteID, y = AM)) +
  geom_col(
    fill = "grey70",
    color = "black",
    width = 0.6
  ) +
  geom_errorbar(
    aes(ymin = AM - SD, ymax = AM + SD),
    width = 0.2
  ) +
  theme_bw() +
  labs(
    x = NULL,
    y = expression(bold("Mean "*Sigma*"PCB (pg/L)"))
  ) +
  theme(
    aspect.ratio = 10/18,
    axis.text.x = element_text(
      face = "bold",
      angle = 60,
      hjust = 1
    )
  )

# Interactive map ---------------------------------------------------------
# Calculate mean concentration at each sampling location
por.map <- tpcb %>%
  group_by(SiteID, SiteName, Latitude, Longitude) %>%
  summarise(
    AM = mean(tPCB, na.rm = TRUE),
    GM = geo_mean_fun(tPCB),
    SD = sd(tPCB, na.rm = TRUE),
    Min = min(tPCB, na.rm = TRUE),
    Max = max(tPCB, na.rm = TRUE),
    n = sum(!is.na(tPCB)),
    .groups = "drop"
  ) %>%
  filter(is.finite(Latitude), is.finite(Longitude))

# Define concentration color palette
pal <- colorNumeric(
  palette = "YlOrRd",
  domain = por.map$AM
)

# Create interactive map
map.por <- leaflet(por.map) %>%
  addProviderTiles(
    providers$Esri.WorldImagery,
    group = "Satellite"
  ) %>%
  addProviderTiles(
    providers$OpenStreetMap,
    group = "Street map"
  ) %>%
  addCircleMarkers(
    lng = ~Longitude,
    lat = ~Latitude,
    radius = 8,
    color = "black",
    weight = 1,
    fillColor = ~pal(AM),
    fillOpacity = 0.9,
    label = ~SiteID,
    popup = ~paste0(
      "<b>", SiteID, "</b><br>",
      SiteName, "<br>",
      "Number of samples: ", n, "<br>",
      "AM: ", round(AM, 2), " pg/L<br>",
      "GM: ", round(GM, 2), " pg/L<br>",
      "SD: ", round(SD, 2), " pg/L<br>",
      "Min: ", round(Min, 2), " pg/L<br>",
      "Max: ", round(Max, 2), " pg/L"
    )
  ) %>%
  addLabelOnlyMarkers(
    lng = ~Longitude,
    lat = ~Latitude,
    label = ~sub("WCPCB-", "", SiteID),
    labelOptions = labelOptions(
      noHide = TRUE,
      direction = "right",
      textOnly = TRUE,
      style = list(
        "color" = "white",
        "font-weight" = "bold",
        "font-size" = "12px",
        "text-shadow" = "1px 1px 3px black"
      )
    )
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = ~AM,
    title = "Mean PCB (pg/L)",
    opacity = 1
  ) %>%
  addLayersControl(
    baseGroups = c("Satellite", "Street map"),
    options = layersControlOptions(collapsed = FALSE)
  ) %>%
  addScaleBar(position = "bottomleft")

# Display map
map.por

# Save data ---------------------------------------------------------------
# To be used for congener-specific PCB flux calculations
# Retain all August 2018 observations and original variables

por.final <- por.site

write.csv(por.final, "Data/PortlandHarbor/PortlandHarborMeteoWaterTempConcVF.csv",
          row.names = FALSE)


