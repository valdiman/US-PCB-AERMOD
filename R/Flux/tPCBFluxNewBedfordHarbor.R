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
    "PCB1", "PCB2", "PCB3", "PCB4+10", "PCB5+8", "PCB6", "PCB7+9", "PCB11", "PCB12+13",
    "PCB14", "PCB15", "PCB16+32", "PCB17", "PCB18+30", "PCB19", "PCB20+21+28+31+33+50+53",
    "PCB22", "PCB23", "PCB24+27", "PCB25", "PCB26+29", "PCB34", "PCB35", "PCB36", "PCB37+42",
    "PCB38", "PCB39", "PCB40+41+64+71+72", "PCB43+49+52+69+73", "PCB44+47+65", "PCB45+51",
    "PCB46", "PCB48+59+62+75", "PCB54", "PCB55", "PCB56+60", "PCB57", "PCB58",
    "PCB61+66+70+74+76+93+95+98+100+102", "PCB63", "PCB67", "PCB68",
    "PCB77+85+110+111+115+116+117", "PCB78", "PCB79", "PCB80",
    "PCB81+86+87+97+107+108+109+112+119+124+125", "PCB82+135+144+151+154",
    "PCB83+99", "PCB84+92", "PCB88+91", "PCB89", "PCB90+101+113", "PCB94", "PCB96",
    "PCB103", "PCB104", "PCB105", "PCB106+118", "PCB114+122+131+133+142+146+165",
    "PCB120", "PCB121", "PCB123+139+140+147+149", "PCB126", "PCB127",
    "PCB128+162+166+167", "PCB129+137+138+158+160+163+164+176+178", "PCB130",
    "PCB132+153+161+168", "PCB134+143", "PCB136", "PCB141", "PCB145", "PCB148",
    "PCB150", "PCB152", "PCB155", "PCB156+157+172+197+200", "PCB159", "PCB169",
    "PCB170+190", "PCB171+173+202", "PCB174", "PCB175", "PCB177", "PCB179",
    "PCB180+193", "PCB181", "PCB182+187", "PCB183+185", "PCB184", "PCB186",
    "PCB188", "PCB189", "PCB191", "PCB192", "PCB194+205", "PCB195+208",
    "PCB196+203", "PCB198+199+201", "PCB204", "PCB206", "PCB207", "PCB209"),
  MW.PCB = c(
    rep(188.644, 3),
    rep(223.088, 8),
    rep(257.532, 13),
    rep(291.976, 1),
    rep(257.532, 2),
    rep(291.976, 15),
    rep(326.42, 1),
    rep(291.976, 3),
    rep(326.42, 16),
    rep(360.864, 1),
    rep(326.42, 2),
    rep(360.864, 15),
    rep(395.308, 16),
    rep(429.752, 5),
    rep(465.740544, 2),
    498.64),
  nOrtho.Cl = c(
    1, 0, 0, 2, 1, 1, 1, 0, 0, 0,
    0, 2, 2, 2, 3, 1, 1, 1, 2, 1,
    1, 1, 0, 0, 2, 0, 0, 2, 2, 2,
    3, 3, 2, 4, 1, 1, 3, 1, 1, 1,
    1, 1, 2, 0, 0, 0, 2, 2, 2, 3,
    3, 3, 2, 3, 4, 3, 4, 1, 1, 1,
    1, 2, 3, 0, 0, 2, 2, 2, 2, 3,
    4, 2, 4, 3, 4, 4, 4, 1, 1, 0,
    2, 3, 3, 3, 3, 4, 2, 3, 3, 3,
    4, 4, 4, 1, 2, 2, 1, 3, 3, 3,
    4, 3, 4, 4
  ),
  H0.mean = c(
    -3.526, -3.544, -3.562, -3.483, -3.518, -3.486, -3.49, -3.537, -3.595, -3.376,
    -3.649, -3.6, -3.428, -3.495, -3.355, -3.562, -3.719, -3.497, -3.393, -3.5,
    -3.526, -3.375, -3.3745, -3.473, -3.592, -3.634, -3.524, -3.565, -3.496, -3.638,
    -3.45, -3.47, -3.519, -3.242, -3.739, -3.82, -3.568, -3.602, -3.694, -3.615,
    -3.631, -3.424, -3.707, -3.787, -3.705, -3.426, -3.736, -3.835, -3.407, -3.6,
    -3.461, -3.526, -3.61, -3.407, -3.387, -3.298, -3.13, -4.003, -3.901, -3.845,
    -3.61, -3.253, -3.625, -4.087, -3.807, -3.984, -3.886, -3.817, -3.783, -3.639,
    -3.492, -3.76, -3.328, -3.367, -3.296, -3.369, -3.418, -4.053, -3.808, -4.186,
    -4.059, -3.763, -3.772, -3.651, -3.787, -3.56, -3.969, -3.638, -3.693, -3.696,
    -3.339, -3.434, -3.353, -3.177, -3.876, -3.718, -3.926, -3.884, -3.853, -3.644,
    -3.463, -4.059, -3.772, -3.948),
  H0.error = rep(0.662, 104),
  Kow.mean = c(
    4.46, 4.69, 4.69, 4.65, 5.07, 5.06, 5.06, 5.28, 5.29, 5.28,
    5.3, 5.16, 5.25, 5.24, 5.02, 5.67, 5.58, 5.57, 5.44, 5.67,
    5.66, 5.66, 5.82, 5.88, 5.76, 5.76, 5.89, 5.95, 5.84, 5.75,
    5.53, 5.53, 5.78, 5.21, 6.11, 6.11, 6.17, 6.17, 6.2, 6.17,
    6.2, 6.26, 6.48, 6.35, 6.42, 6.48, 6.29, 6.2, 6.39, 6.04,
    6.13, 6.07, 6.38, 6.13, 5.71, 6.22, 5.81, 6.65, 6.74, 6.65,
    6.79, 6.64, 6.67, 6.89, 6.95, 6.74, 6.83, 6.8, 6.92, 6.55,
    6.22, 6.82, 6.25, 6.73, 6.32, 6.22, 6.41, 7.18, 7.24, 7.42,
    7.27, 7.11, 7.11, 7.17, 7.08, 6.73, 7.36, 7.11, 7.17, 7.2,
    6.85, 6.69, 6.82, 7.71, 7.55, 7.52, 7.8, 7.56, 7.65, 7.2,
    7.3, 8.09, 7.74, 8.18),
  Kow.error = rep(0.32, 104)
)

# Update names
{
  Congener <- cp$Congener
  MW.PCB <- cp$MW.PCB
  nOrtho.Cl <- cp$nOrtho.Cl
  H0 <- cp$H0.mean
  Kow <- cp$Kow.mean
}

# Water concentrations and meteorological data ----------------------------
# Read data from Data Folder
# Concentration in pg/L [ng/m3]
nbh <- read.csv("Data/NewBedfordHarbor/NewBedfordHarborMeteoWaterTempConcVF.csv",
                stringsAsFactors = FALSE)

# Calculate averages
C.PCB.water <- nbh[, 7:110]

# Verify the number of congener groups
stopifnot(ncol(C.PCB.water) == nrow(cp))

# Verify congener alignment
print(data.frame(Chemical.Properties = cp$Congener,
                 Water.Data = colnames(C.PCB.water)))

SampleSite <- nbh$SiteName
SampleDate <- nbh$SampleDate
Latitude <- nbh$Latitude
Longitude <- nbh$Longitude

# Environmental conditions
tair <- nbh$air_temp # [C]
twater <- nbh$water_temp # [C]
u <- nbh$wind_speed # [m/s]
# Modify u @6.7 m to @10 m
u10 <- (10.4/(log(6.7) + 8.1)) * u # [m/s]
P <- nbh$air_pressure # [atm]

Num.Congener <- ncol(C.PCB.water)
Num.Samples <- nrow(nbh)

# Flux calculations -------------------------------------------------------

final.result <- function(MW.PCB, H0, C.PCB.water.vec, nOrtho.Cl, Kow,
                         tair, twater, u10, P) {
  
  R <- 8.3144  # [Pa m3/K/mol]
  T <- 298.15  # reference temp [K]
  F.PCB.aw <- numeric(length(C.PCB.water.vec))
  
  # Loop over each sample
  for (i in seq_along(C.PCB.water.vec)) {
    Cw <- C.PCB.water.vec[i]
    T.water <- twater[i]
    T.air <- tair[i]
    u <- u10[i]
    P.atm <- P[i]
    
    # If water temperature is below 0 C, assume ice-covered conditions
    # and set volatilization flux to zero.
    # Ice cover substantially restricts gas exchange, although some
    # diffusion through ice may occur (Loose et al. 2010; Ahn et al. 2008).
    # Note: these references support restricted gas exchange under
    # ice-covered conditions but do not prescribe the 0 C threshold.
    
    if (T.water < 0) {
      F.PCB.aw[i] <- 0
      next
    }
    
    # Internal energies of phase transfer [J/mol]
    # Li et al. (2003), Table 21, p. 1586
    DeltaUaw <- (0.085 * MW.PCB - 1.0 * nOrtho.Cl + 32.7) * 1000
    DeltaUoa <- (-0.13 * MW.PCB + 2.9 * nOrtho.Cl - 47.8) * 1000
    DeltaUow <- DeltaUaw + DeltaUoa
    
    # Henry's law constant
    K <- 10^(H0) * 101325 / (R * T) # [Lwater/Lair]
    K.air.water <- K*exp(-(DeltaUaw/R)*(1/(T.water + 273.15) - 1/T)) # [Lwater/Lair]
    
    # Salting-out effect (Setschenow equation)
    Ks <- 0.3           # Setschenow constant [L/mol]
    Salinity <- 18.82   # Salinity [g/L]
    MW.salt <- 68.35    # Effective molar mass of salts [g/mol]
    
    C.salt <- Salinity/MW.salt # Salt concentration [mol/L]
    Salt.factor <- 10^(Ks*C.salt)
    
    # Combined temperature and salinity correction
    K.final <- K.air.water*(T.water + 273.15)/(T.air + 273.15)*Salt.factor # [Lwater/Lair]
    
    # DOC and Kow partitioning
    Kow.water.t <- 10^(Kow)*exp(-(DeltaUow/R)*(1/(T.water + 273.15) - 1/T)) # [Loctanol/Lwater]
    Kdoc.t <- 0.06 * Kow.water.t # [Lwater/kgdoc]
    DOC <- 2.3 # [mg/L]
    C.PCB.water.f <- Cw/(1 + Kdoc.t*DOC/1000^2) # [pg/L] or [ng/m3]
    
    # Air side mass transfer
    D.water.air <- (10^(-3)*1013.25*((273.15+T.air)^1.75*((1/28.97)+(1/18.0152))^(0.5))/P.atm/(20.1^(1/3)+9.5^(1/3))^2) # [cm2/s]
    D.PCB.air <- D.water.air*(MW.PCB/18.0152)^(-0.5) # [cm2/s]
    V.water.air <- 0.2*u + 0.3 # u @10 meters [cm/s]
    V.PCB.air <- V.water.air*(D.PCB.air/D.water.air)^(2/3) # [cm/s]
    
    # Water side mass transfer
    visc.water <- 10^(-4.5318-220.57/(149.39-(273.15+T.water)))
    dens.water <- (999.83952+16.945176*T.water - 7.9870401*10^-3*T.water^2 -
                     46.170461*10^-6*T.water^3 + 105.56302*10^-9*T.water^4 -
                     280.54253*10^-12*T.water^5)/(1+16.87985*10^-3*T.water)
    v.water <- visc.water/dens.water*10000 # [cm2/s]
    diff.co2 <- 0.05019*exp(-19.51*1000/(273.15+T.water)/R) # [cm2/s]
    D.PCB.water <- diff.co2*(MW.PCB/44.0094)^(-0.5) # [cm2/s]
    Sc.PCB.water <- v.water/D.PCB.water
    Sc.co2.water <- 600
    
    # Raymond and Cole (2001)
    # Estuarine parameterization, non-dome measurements
    # u: wind speed at 10 m [m/s]
    # k600 originally in [cm/h]
    
    k600 <- (1.58 * exp(0.30 * u)) / 3600 # [cm/s]
    
    # Congener-specific water-side mass transfer
    if (u > 4.2) {
      V.PCB.water <- k600 *
        (Sc.PCB.water/Sc.co2.water)^(-0.5)
    } else {
      V.PCB.water <- k600 *
        (Sc.PCB.water/Sc.co2.water)^(-2/3)
    }
    
    # Combined air-water mass transfer
    mtc.PCB <- 1/(1/V.PCB.water + 1/(V.PCB.air*K.final)) # [cm/s]
    F.PCB.aw[i] <- mtc.PCB * C.PCB.water.f * 60 * 60 * 24 / 100  # [ng/m2/d]
  }
  
  return(F.PCB.aw)
}

# Compute flux matrix -----------------------------------------------------
flux.mat <- matrix(NA, nrow = nrow(nbh), ncol = ncol(C.PCB.water))
colnames(flux.mat) <- colnames(C.PCB.water)

for(i in 1:ncol(C.PCB.water)){
  flux.mat[, i] <- final.result(
    MW.PCB[i], H0[i],
    C.PCB.water.vec = C.PCB.water[[i]],
    nOrtho.Cl[i], Kow[i],
    tair = nbh$air_temp,
    twater = nbh$water_temp,
    u10 = (10.4/(log(6.7) + 8.1)) * nbh$wind_speed,
    P = nbh$air_pressure
  )
}

# Convert to data frame
flux.df <- as.data.frame(flux.mat)
flux.df$tPCB <- rowSums(flux.df, na.rm = TRUE)
flux.df$tPCB[rowSums(!is.na(flux.mat)) == 0] <- NA_real_

# Add SampleSite and SampleDate columns at the beginning
flux.df <- cbind(
  SampleSite = SampleSite,
  SampleDate = SampleDate,
  Latitude = Latitude,
  Longitude = Longitude,
  flux.df
)

# Descriptive stats
summary(flux.df$tPCB)
sss <- sd(flux.df$tPCB)
sss
q2.5 <- quantile(flux.df$tPCB, 0.025)
q2.5
q97.5 <- quantile(flux.df$tPCB, 0.975)
q97.5

# Visualization -----------------------------------------------------------
# Histogram
ggplot(flux.df, aes(x = tPCB)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 10,
                 fill = "grey70",
                 color = "black",
                 alpha = 0.7) +
  geom_density(color = "blue", linewidth = 1) +
  theme_bw() +
  labs(x = expression(bold("Flux "*Sigma*"PCB (pg/L)")),
       y = "Density")

ggplot(flux.df, aes(x = log10(tPCB))) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 10,
                 fill = "grey70",
                 color = "black",
                 alpha = 0.7) +
  geom_density(color = "blue", linewidth = 1) +
  theme_bw() +
  labs(x = expression(bold("log10 Flux "*Sigma*"PCB (ng/m2/d)")),
       y = "Density")

# Time series
# Change SampleDate to date format
flux.df$SampleDate <- as.Date(flux.df$SampleDate)

plot.flux <- ggplot(flux.df, aes(x = SampleDate, y = tPCB)) +
  geom_point(shape = 21, fill = NA, size = 4, stroke = 1.2, color = "#F8766D") +
  labs(x = NULL, y = expression(Sigma*"PCB Flux (ng/"*m^2*"/d)")) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b-%Y") +
  theme_bw(base_size = 14) +
  theme(aspect.ratio = 8/16,
        axis.text.x = element_text(angle = 45, hjust = 1)) +
  annotate("text", x = as.Date("2014-06-01"), y = 10^6.3,
           label = "New Bedford Harbor", size = 5)

# see plot
plot.flux

# Save plot in folder
ggsave("Output/Plot/NewBedfordHarbor/fluxtPCBNewBedfordHarbor.png", plot = plot.flux, width = 16,
       height = 8, dpi = 500)

# Save data ---------------------------------------------------------------
write.csv(flux.df, "Output/Data/NewBedfordHarbor/fluxPCBNewBedfordHarbor2006_2007_2015_2016.csv",
          row.names = FALSE)




