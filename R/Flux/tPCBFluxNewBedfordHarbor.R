# Code to estimate total PCB fluxes from New Bedford Harbor
# The code estimate the flux of each congener, and
# sum them to get total PCB
# Air data are not used in these calculations

# Packages and libraries --------------------------------------------------
# Install packages
install.packages("ggplot2")

# Load libraries
library("ggplot2")

# Chemical properties -----------------------------------------------------
cp <- data.frame(
  Congener = c(
    "PCB8", "PCB18", "PCB28", "PCB44", "PCB52", "PCB66",
    "PCB101", "PCB105", "PCB118", "PCB128", "PCB138", "PCB153",
    "PCB170", "PCB180", "PCB187", "PCB195", "PCB206", "PCB209"),
  MW.PCB = c(
    223.09792, 257.54298, 257.54298,
    291.98804, 291.98804, 291.98804,
    326.43310, 326.43310, 326.43310,
    360.87816, 360.87816, 360.87816,
    395.32322, 395.32322, 395.32322,
    429.76828, 464.21334, 498.65840),
  nOrtho.Cl = c(
    1, 2, 1, 2, 2, 1,
    2, 1, 1, 2, 2, 2,
    2, 2, 3, 3, 3, 4),
  H0.mean = c(
    -3.518, -3.495, -3.544, -3.638, -3.496, -3.693,
    -3.610, -4.003, -3.901, -3.984, -3.886, -3.783,
    -4.059, -3.969, -3.693, -3.926, -4.059, -3.948),
  Kow.mean = log10(c(
    44668.3592, 173780.083, 467735.141,
    562341.325, 691830.971, 1584893.19,
    2398832.92, 4466835.92, 5495408.74,
    5495408.74, 6760829.75, 8317637.71,
    18620871.4, 22908676.5, 14791083.9,
    36307805.5, 123026877, 151356125)),
  DeltaUow = c(
    -23.2390, -22.8889, -24.7889,
    -24.4389, -24.4389, -26.3389,
    -25.9889, -27.8889, -27.8889,
    -27.5389, -27.5389, -27.5389,
    -29.0889, -29.0889, -27.1889,
    -28.7388, -30.3583, -29.9388))

# Update names
{
  Congener <- cp$Congener
  MW.PCB <- cp$MW.PCB
  nOrtho.Cl <- cp$nOrtho.Cl
  H0 <- cp$H0.mean
  Kow <- cp$Kow.mean
  DeltaUow <- cp$DeltaUow
}

Num.Congener <- nrow(cp)

# Water concentrations and meteorological data ----------------------------
# Read data from Data Folder
# Concentration in pg/L [ng/m3]
nbh <- read.csv("Data/NewBedforHarbor/NewBedforHarborMeteoWaterTempConcVF.csv",
                stringsAsFactors = FALSE)

# Calculate averages
C.PCB.water <- nbh[, 12:115]
SampleSite <- nbh$SiteName
SampleDate <- nbh$SampleDate
Latitude <- nbh$Latitude
Longitude <- nbh$Longitude


