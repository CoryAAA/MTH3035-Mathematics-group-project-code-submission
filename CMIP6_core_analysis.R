# CMIP6 compound hot-dry events
# Historical 1950-2014; SSP5-8.5 2050-2099.
# Requires original NetCDF files.
# EHF flags any positive three-day-window EHF within JJA.
# Seasonal temperature threshold is 90th percentile; EHF daily threshold is 95th.

# Packages and input data 

library(terra)
library(ncdf4)
library(ggplot2)
library(lubridate)

library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# Get European country boundaries
europe <- ne_countries(
  continent = "Europe",
  returnclass = "sf"
)

# Include countries extending into Europe
extra <- ne_countries(
  country = c("Russia", "Turkey"),
  returnclass = "sf"
)

# Combine boundaries
europe <- rbind(europe, extra)

# Convert to terra vector
europe_vect <- vect(europe)

# Historical temperature
hist_tmax <- rast("tasmax_day_EC_hist.nc")
hist_tmin <- rast("tasmin_day_EC_hist.nc")

# Historical May temperature
hist_tmax_may <- rast("tasmax_day_EC_hist_may.nc")
hist_tmin_may <- rast("tasmin_day_EC_hist_may.nc")

# Future SSP5-8.5 temperature
future_tmax <- rast("tasmax_day_EC_ssp585.nc")
future_tmin <- rast("tasmin_day_EC_ssp585.nc")

# Future May temperature
future_tmax_may <- rast("tasmax_day_EC_ssp585_may.nc")
future_tmin_may <- rast("tasmin_day_EC_ssp585_may.nc")

# Precipitation (already contains JJA)
hist_pr <- rast("pr_Amon_EC_hist.nc")
future_pr <- rast("pr_Amon_EC_ssp585.nc")



#ORDERING AND COMBINING TEMP. DATA

# Historical maximum temperature
hist_tmax_full <- c(hist_tmax_may, hist_tmax)
hist_tmax_full <- hist_tmax_full[[order(time(hist_tmax_full))]]

# Historical minimum temperature
hist_tmin_full <- c(hist_tmin_may, hist_tmin)
hist_tmin_full <- hist_tmin_full[[order(time(hist_tmin_full))]]

# Future maximum temperature
future_tmax_full <- c(future_tmax_may, future_tmax)
future_tmax_full <- future_tmax_full[[order(time(future_tmax_full))]]

# Future minimum temperature
future_tmin_full <- c(future_tmin_may, future_tmin)
future_tmin_full <- future_tmin_full[[order(time(future_tmin_full))]]

# Check for duplicate dates
anyDuplicated(time(hist_tmax_full))
anyDuplicated(time(future_tmax_full))

# Check Tmax and Tmin dates match
identical(time(hist_tmax_full), time(hist_tmin_full))

identical(time(future_tmax_full), time(future_tmin_full))

# Historical daily mean temperature in Celsius
hist_tmean <- (
  hist_tmax_full + hist_tmin_full
) / 2 - 273.15

# Future daily mean temperature in Celsius
future_tmean <- (
  future_tmax_full + future_tmin_full
) / 2 - 273.15

# ---- 2. Seasonal aggregation and classification ----

# Extract dates
hist_dates <- as.Date(time(hist_tmean))
future_dates <- as.Date(time(future_tmean))

# Select JJA
hist_jja <- hist_tmean[[
  which(format(hist_dates, "%m") %in% c("06", "07", "08"))
]]

future_jja <- future_tmean[[
  which(format(future_dates, "%m") %in% c("06", "07", "08"))
]]

# Calculate mean temperature for each summer
hist_temp_jja <- tapp(
  hist_jja,
  index = format(time(hist_jja), "%Y"),
  fun = mean,
  na.rm = TRUE
)

future_temp_jja <- tapp(
  future_jja,
  index = format(time(future_jja), "%Y"),
  fun = mean,
  na.rm = TRUE
)

# Extract dates
hist_pr_dates <- as.Date(time(hist_pr))
future_pr_dates <- as.Date(time(future_pr))

# Number of days in each month
days_in_month <- function(dates) {
  first_day <- as.Date(format(dates, "%Y-%m-01"))
  next_month <- as.Date(
    format(first_day + 32, "%Y-%m-01")
  )
  as.numeric(next_month - first_day)
}

# Convert kg m-2 s-1 to monthly mm
hist_pr_mm <- hist_pr * (
  86400 * days_in_month(hist_pr_dates)
)

future_pr_mm <- future_pr * (
  86400 * days_in_month(future_pr_dates)
)

# Calculate total JJA precipitation for each year
hist_precip_jja <- tapp(
  hist_pr_mm,
  index = format(hist_pr_dates, "%Y"),
  fun = sum,
  na.rm = TRUE
)

future_precip_jja <- tapp(
  future_pr_mm,
  index = format(future_pr_dates, "%Y"),
  fun = sum,
  na.rm = TRUE
)

temp_90 <- app(
  hist_temp_jja,
  function(x) quantile(x, 0.90, na.rm = TRUE)
)

# Historical precipitation 10th percentile
precip_10 <- app(
  hist_precip_jja,
  function(x) quantile(x, 0.10, na.rm = TRUE)
)


#geographical alignment 
compareGeom(
  hist_temp_jja,
  hist_precip_jja,
  stopOnError = FALSE
)

compareGeom(
  future_temp_jja,
  future_precip_jja,
  stopOnError = FALSE
)

# Historical compound events
hist_compound <- (
  (hist_temp_jja > temp_90) &
    (hist_precip_jja < precip_10)
)

# Future compound events
future_compound <- (
  (future_temp_jja > temp_90) &
    (future_precip_jja < precip_10)
)

# ---- 3. Land-only frequency and area analysis ----

# Obtain global country polygons
land <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

land_vect <- vect(land)

# Match CMIP6 coordinate system
land_vect <- project(
  land_vect,
  crs(hist_compound)
)

# Mask ocean cells
hist_compound_land <- mask(
  hist_compound,
  land_vect
)

future_compound_land <- mask(
  future_compound,
  land_vect
)

# Historical frequency - land only
hist_frequency <- app(
  hist_compound_land,
  mean,
  na.rm = TRUE
) * 100

# Future frequency - land only
future_frequency <- app(
  future_compound_land,
  mean,
  na.rm = TRUE
) * 100


# Change in frequency
CMPI6_freq_change <- future_frequency - hist_frequency

calculate_land_area <- function(compound_raster) {
  
  # Calculate area of each grid cell in km²
  area <- cellSize(
    compound_raster[[1]],
    unit = "km"
  )
  
  # Calculate total valid land area
  total_land <- global(
    ifel(!is.na(compound_raster[[1]]), area, NA),
    "sum",
    na.rm = TRUE
  )[1, 1]
  
  # Calculate affected land area for each summer
  affected_area <- global(
    compound_raster * area,
    "sum",
    na.rm = TRUE
  )[, 1]
  
  # Calculate percentage of land area affected
  percent_area <- 100 * affected_area / total_land
  
  return(percent_area)
}

# Percentage of land affected each summer
hist_area_europe <- calculate_land_area(
  hist_compound_land
)

future_area_europe <- calculate_land_area(
  future_compound_land
)

# Create dataframe
series_europe <- data.frame(
  year = c(1950:2014, 2050:2099),
  percent_area = c(
    hist_area_europe,
    future_area_europe
  ),
  period = c(
    rep("Historical", 65),
    rep("SSP5-8.5", 50)
  )
)

plot(CMPI6_freq_change, main = "Change in compound frequency (percentage points)")
plot(europe_vect, add = TRUE, border = "black")

# ---- 4. Regional EHF classification ----

iberia <- ext(-10, 4, 36, 44)

central_europe <- ext(-1, 15, 45, 55)

scandinavia <- ext(5, 25, 55, 65)

# Iberian Peninsula
hist_iberia <- crop(hist_tmean, iberia)
future_iberia <- crop(future_tmean, iberia)

# Crop seasonal precipitation
hist_pr_iberia <- crop(hist_precip_jja, iberia)
future_pr_iberia <- crop(future_precip_jja, iberia)

# Historical 95th-percentile temperature
temp_95_iberia <- app(
  hist_iberia,
  function(x) quantile(x, 0.95, na.rm = TRUE)
)

# Historical 10th-percentile precipitation
precip_10_iberia <- app(
  hist_pr_iberia,
  function(x) quantile(x, 0.10, na.rm = TRUE)
) 

hist_pr_iberia <- resample(
  hist_pr_iberia,
  hist_iberia[[1]],
  method = "bilinear"
)


#use bilinear metho: averages surrounding values suited 
#for continuous data - blurry looking cells but morea accurate


future_pr_iberia <- resample(
  future_pr_iberia,
  hist_iberia[[1]],
  method = "bilinear"
)

# Recalculate precipitation threshold on aligned grid
precip_10_iberia <- app(
  hist_pr_iberia,
  function(x) quantile(x, 0.10, na.rm = TRUE)
)

calculate_ehf_summers <- function(temp_data, threshold) {
  
  dates <- as.Date(time(temp_data))
  years <- sort(unique(format(dates, "%Y")))
  
  results <- vector("list", length(years))
  
  for (y in seq_along(years)) {
    
    # Select May-August for one year
    idx <- which(format(dates, "%Y") == years[y])
    summer <- temp_data[[idx]]
    summer_dates <- dates[idx]
    
    # Start with no heatwave detected
    heatwave <- summer[[1]] * 0
    
    # Calculate EHF for each 3-day window
    for (i in 33:nlyr(summer)) {
      
      # Only count windows ending in June-August
      if (!(format(summer_dates[i], "%m") %in%
            c("06", "07", "08"))) next
      
      # Three-day mean
      t3 <- mean(summer[[(i-2):i]], na.rm = FALSE)
      
      # Mean of preceding 30 days
      t30 <- mean(summer[[(i-32):(i-3)]], na.rm = FALSE)
      
      # EHF components
      ehi_sig <- t3 - threshold
      ehi_accl <- t3 - t30
      
      # Calculate EHF
      ehf <- ehi_sig * ifel(ehi_accl > 1, ehi_accl, 1)
      
      # Mark grid cells with positive EHF
      heatwave <- ifel(ehf > 0, 1, heatwave)
    }
    
    results[[y]] <- heatwave
    
    cat("Finished year:", years[y], "\n")
  }
  
  # Combine annual layers
  output <- rast(results)
  names(output) <- paste0("Y", years)
  
  return(output)
}

# Historical heatwave occurrence
hist_ehf_heatwaves <- calculate_ehf_summers(
  hist_iberia,
  temp_95_iberia
)

# Future heatwave occurrence
future_ehf_heatwaves <- calculate_ehf_summers(
  future_iberia,
  temp_95_iberia
)

# Identify historically dry summers
hist_dry <- hist_pr_iberia < precip_10_iberia

# Identify future dry summers
future_dry <- future_pr_iberia < precip_10_iberia

# Check annual layers align
nlyr(hist_dry)
nlyr(hist_ehf_heatwaves)

nlyr(future_dry)
nlyr(future_ehf_heatwaves)

# Compound hot-dry classification
hist_ehf_compound <- hist_ehf_heatwaves & hist_dry

future_ehf_compound <- future_ehf_heatwaves & future_dry

# Crop temperature
hist_central <- crop(hist_tmean, central_europe)
future_central <- crop(future_tmean, central_europe)

# Crop seasonal precipitation
hist_pr_central <- crop(hist_precip_jja, central_europe)
future_pr_central <- crop(future_precip_jja, central_europe)

# Align precipitation with temperature grid
hist_pr_central <- resample(
  hist_pr_central,
  hist_central[[1]],
  method = "bilinear"
)

future_pr_central <- resample(
  future_pr_central,
  hist_central[[1]],
  method = "bilinear"
)

# Historical 95th-percentile temperature
temp_95_central <- app(
  hist_central,
  function(x) quantile(x, 0.95, na.rm = TRUE)
)

# Historical 10th-percentile precipitation
precip_10_central <- app(
  hist_pr_central,
  function(x) quantile(x, 0.10, na.rm = TRUE)
)

# Calculate historical and future EHF
hist_ehf_central <- calculate_ehf_summers(
  hist_central,
  temp_95_central
)

future_ehf_central <- calculate_ehf_summers(
  future_central,
  temp_95_central
)

# Identify dry summers
hist_dry_central <- hist_pr_central < precip_10_central
future_dry_central <- future_pr_central < precip_10_central

# Compound hot-dry events
hist_compound_central_ehf <-
  hist_ehf_central & hist_dry_central

future_compound_central_ehf <-
  future_ehf_central & future_dry_central

# Crop temperature
hist_scand <- crop(hist_tmean, scandinavia)
future_scand <- crop(future_tmean, scandinavia)

# Crop seasonal precipitation
hist_pr_scand <- crop(hist_precip_jja, scandinavia)
future_pr_scand <- crop(future_precip_jja, scandinavia)

# Align precipitation with temperature grid
hist_pr_scand <- resample(
  hist_pr_scand,
  hist_scand[[1]],
  method = "bilinear"
)

future_pr_scand <- resample(
  future_pr_scand,
  hist_scand[[1]],
  method = "bilinear"
)

# Historical 95th-percentile temperature
temp_95_scand <- app(
  hist_scand,
  function(x) quantile(x, 0.95, na.rm = TRUE)
)

# Historical 10th-percentile precipitation
precip_10_scand <- app(
  hist_pr_scand,
  function(x) quantile(x, 0.10, na.rm = TRUE)
)

# Calculate historical and future EHF
hist_ehf_scand <- calculate_ehf_summers(
  hist_scand,
  temp_95_scand
)

future_ehf_scand <- calculate_ehf_summers(
  future_scand,
  temp_95_scand
)

# Identify dry summers
hist_dry_scand <- hist_pr_scand < precip_10_scand
future_dry_scand <- future_pr_scand < precip_10_scand

# Compound hot-dry events
hist_compound_scand_ehf <-
  hist_ehf_scand & hist_dry_scand

future_compound_scand_ehf <-
  future_ehf_scand & future_dry_scand

hist_ehf_compound_land <- mask(
  hist_ehf_compound,
  land_vect
)

future_ehf_compound_land <- mask(
  future_ehf_compound,
  land_vect
)


# CENTRAL EUROPE - EHF LAND ONLY

hist_compound_central_ehf_land <- mask(
  hist_compound_central_ehf,
  land_vect
)

future_compound_central_ehf_land <- mask(
  future_compound_central_ehf,
  land_vect
)


# SOUTHERN SCANDINAVIA - EHF LAND ONLY

hist_compound_scand_ehf_land <- mask(
  hist_compound_scand_ehf,
  land_vect
)

future_compound_scand_ehf_land <- mask(
  future_compound_scand_ehf,
  land_vect
)

# Historical frequency (% of summers)
hist_ehf_frequency_land <- app(
  hist_ehf_compound_land,
  mean,
  na.rm = TRUE
) * 100

# Future frequency (% of summers)
future_ehf_frequency_land <- app(
  future_ehf_compound_land,
  mean,
  na.rm = TRUE
) * 100

# Change in frequency (percentage points)
ehf_frequency_change_land <-
  future_ehf_frequency_land - hist_ehf_frequency_land

# Historical frequency (% of summers)
hist_freq_central_ehf_land <- app(
  hist_compound_central_ehf_land,
  mean,
  na.rm = TRUE
) * 100

# Future frequency (% of summers)
future_freq_central_ehf_land <- app(
  future_compound_central_ehf_land,
  mean,
  na.rm = TRUE
) * 100

# Change in frequency (percentage points)
change_central_ehf_land <-
  future_freq_central_ehf_land - hist_freq_central_ehf_land

# Historical frequency (% of summers)
hist_freq_scand_ehf_land <- app(
  hist_compound_scand_ehf_land,
  mean,
  na.rm = TRUE
) * 100

# Future frequency (% of summers)
future_freq_scand_ehf_land <- app(
  future_compound_scand_ehf_land,
  mean,
  na.rm = TRUE
) * 100

# Change in frequency (percentage points)
change_scand_ehf_land <-
  future_freq_scand_ehf_land - hist_freq_scand_ehf_land

plot(ehf_frequency_change_land, main = "Iberian Peninsula: EHF frequency change")
plot(change_central_ehf_land, main = "Central Europe: EHF frequency change")
plot(change_scand_ehf_land, main = "Southern Scandinavia: EHF frequency change")

# ---- 5. Regional seasonal and EHF time series ----

# Crop to Iberian Peninsula
hist_iberia_compound <- crop(hist_compound, iberia)
future_iberia_compound <- crop(future_compound, iberia)

# Remove ocean cells
hist_iberia_compound <- mask(
  hist_iberia_compound,
  land_vect
)

future_iberia_compound <- mask(
  future_iberia_compound,
  land_vect
)

# Calculate percentage of land area affected
hist_area <- calculate_land_area(
  hist_iberia_compound
)

future_area <- calculate_land_area(
  future_iberia_compound
)
series_iberia <- data.frame(
  year = c(1950:2014, 2050:2099),
  percent_area = c(
    hist_area,
    future_area
  ),
  period = c(
    rep("Historical", 65),
    rep("SSP5-8.5", 50)
  )
)

hist_central_compound <- crop(
  hist_compound,
  central_europe
)

future_central_compound <- crop(
  future_compound,
  central_europe
)

# Remove ocean cells
hist_central_compound <- mask(
  hist_central_compound,
  land_vect
)

future_central_compound <- mask(
  future_central_compound,
  land_vect
)

# Calculate percentage of land area affected
hist_area_central <- calculate_land_area(
  hist_central_compound
)

future_area_central <- calculate_land_area(
  future_central_compound
)

# Create dataframe
series_central <- data.frame(
  year = c(1950:2014, 2050:2099),
  percent_area = c(
    hist_area_central,
    future_area_central
  ),
  period = c(
    rep("Historical", 65),
    rep("SSP5-8.5", 50)
  )
)

# SOUTHERN SCANDINAVIA - LAND ONLY ###

hist_scand_compound <- crop(
  hist_compound,
  scandinavia
)

future_scand_compound <- crop(
  future_compound,
  scandinavia
)

# Remove ocean cells
hist_scand_compound <- mask(
  hist_scand_compound,
  land_vect
)

future_scand_compound <- mask(
  future_scand_compound,
  land_vect
)

# Calculate percentage of land area affected
hist_area_scand <- calculate_land_area(
  hist_scand_compound
)

future_area_scand <- calculate_land_area(
  future_scand_compound
)

# Create dataframe
series_scand <- data.frame(
  year = c(1950:2014, 2050:2099),
  percent_area = c(
    hist_area_scand,
    future_area_scand
  ),
  period = c(
    rep("Historical", 65),
    rep("SSP5-8.5", 50)
  )
)

# Add region labels
series_iberia$region <- "Iberian Peninsula"
series_central$region <- "Central Europe"
series_scand$region <- "Southern Scandinavia"

series_regions <- rbind(
  series_iberia,
  series_central,
  series_scand
)

# Iberian Peninsula
hist_area_iberia_ehf <- calculate_land_area(
  hist_ehf_compound_land
)

future_area_iberia_ehf <- calculate_land_area(
  future_ehf_compound_land
)

# Central Europe
hist_area_central_ehf <- calculate_land_area(
  hist_compound_central_ehf_land
)

future_area_central_ehf <- calculate_land_area(
  future_compound_central_ehf_land
)

# Southern Scandinavia
hist_area_scand_ehf <- calculate_land_area(
  hist_compound_scand_ehf_land
)

future_area_scand_ehf <- calculate_land_area(
  future_compound_scand_ehf_land
)

# Create regional EHF time series

series_ehf <- data.frame(
  year = rep(
    c(1950:2014, 2050:2099),
    3
  ),
  
  percent_area = c(
    hist_area_iberia_ehf,
    future_area_iberia_ehf,
    
    hist_area_central_ehf,
    future_area_central_ehf,
    
    hist_area_scand_ehf,
    future_area_scand_ehf
  ),
  
  period = rep(
    c(
      rep("Historical", 65),
      rep("SSP5-8.5", 50)
    ),
    3
  ),
  
  region = rep(
    c(
      "Iberian Peninsula",
      "Central Europe",
      "Southern Scandinavia"
    ),
    each = 115
  )
)

#Widespread event frequencies

thresholds <- c(5, 10, 20, 30, 40, 50)

frequency_regions <- expand.grid(
  region = unique(series_regions$region),
  threshold = thresholds,
  period = c("Historical", "SSP5-8.5")
)

frequency_regions$frequency <- mapply(
  function(r, t, p) {
    
    values <- series_regions$percent_area[
      series_regions$region == r &
        series_regions$period == p
    ]
    
    mean(values > t, na.rm = TRUE) * 100
  },
  frequency_regions$region,
  frequency_regions$threshold,
  frequency_regions$period
)

# Thresholds for widespread compound summers
thresholds <- c(5, 10, 20, 30, 40, 50)
frequency_ehf <- expand.grid(
  region = unique(series_ehf$region),
  threshold = thresholds,
  period = c("Historical", "SSP5-8.5")
)
# Calculate percentage of summers exceeding each threshold
frequency_ehf$frequency <- mapply(
  function(r, t, p) {
    values <- series_ehf$percent_area[
      series_ehf$region == r &
        series_ehf$period == p
    ]
    mean(values > t, na.rm = TRUE) * 100
  },
  frequency_ehf$region,
  frequency_ehf$threshold,
  frequency_ehf$period
)


europe_comparison_plot <- ggplot(
  series_europe,
  aes(x = year, y = percent_area, colour = period)
) +
  geom_line(linewidth = 0.6) +
  geom_smooth(
    method = "lm", formula = y ~ x, se = FALSE,
    colour = "black", linewidth = 0.5
  ) +
  facet_wrap(~ period, ncol = 2, scales = "free_x") +
  scale_colour_manual(values = c(
    "Historical" = "steelblue",
    "SSP5-8.5"   = "firebrick"
  )) +
  scale_y_continuous(breaks = seq(0, 60, 15)) +
  coord_cartesian(ylim = c(0, 60)) +
  labs(x = "Year", y = "Europe affected (%)") +
  theme_minimal(base_size = 11) +
  theme(
    axis.title  = element_text(size = 10),
    axis.text   = element_text(size = 9),
    strip.text  = element_text(size = 10, face = "bold"),
    legend.position = "none",
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank()
  )

europe_comparison_plot

ggsave("europe_compound_comparison.png", europe_comparison_plot,
       width = 8, height = 2.9, units = "in", dpi = 300, bg = "white")

# Shared style for both regional plots
make_regional_plot <- function(data) {
  ggplot(data, aes(x = year, y = percent_area, colour = region)) +
    geom_line(linewidth = 0.6) +
    facet_wrap(~ period, ncol = 2, scales = "free_x") +
    scale_colour_manual(values = c(
      "Iberian Peninsula"    = "firebrick",
      "Central Europe"       = "steelblue",
      "Southern Scandinavia" = "forestgreen"
    )) +
    scale_y_continuous(breaks = seq(0, 100, 20)) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(x = "Year", y = "Region affected (%)", colour = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      axis.title  = element_text(size = 10),
      axis.text   = element_text(size = 9),
      strip.text  = element_text(size = 10, face = "bold"),
      legend.position  = "bottom",
      legend.text      = element_text(size = 10),
      legend.key.width = unit(1.2, "cm"),
      legend.margin    = margin(t = -5),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

# Make both plots
seasonal_regions_plot <- make_regional_plot(series_regions)
ehf_regions_plot      <- make_regional_plot(series_ehf)

seasonal_regions_plot
ehf_regions_plot

#Save at report size
ggsave("seasonal_regional_comparison.png", seasonal_regions_plot,
       width = 8, height = 3.2, units = "in", dpi = 300, bg = "white")
ggsave("ehf_regional_comparison.png", ehf_regions_plot,
       width = 8, height = 3.2, units = "in", dpi = 300, bg = "white")


make_widespread_plot <- function(data) {
  data$region <- factor(
    data$region,
    levels = c("Iberian Peninsula", "Central Europe", "Southern Scandinavia")
  )
  
  ggplot(data, aes(x = factor(threshold), y = frequency, fill = period)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    facet_wrap(~ region, ncol = 3) +
    scale_fill_manual(values = c(
      "Historical" = "steelblue",
      "SSP5-8.5"   = "firebrick"
    )) +
    scale_y_continuous(breaks = seq(0, 100, 25), expand = c(0, 0)) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(
      x = "Threshold: region affected (%)",
      y = "Summers exceeding (%)",
      fill = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      axis.title  = element_text(size = 10),
      axis.text   = element_text(size = 9),
      strip.text  = element_text(size = 10, face = "bold"),
      legend.position = "bottom",
      legend.text     = element_text(size = 10),
      legend.margin   = margin(t = -5),
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank()
    )
}

#Make both plots
frequency_regions_plot <- make_widespread_plot(frequency_regions)
frequency_ehf_plot     <- make_widespread_plot(frequency_ehf)

frequency_regions_plot
frequency_ehf_plot

#Save at report size
ggsave("widespread_compound_summers_frequency.png", frequency_regions_plot,
       width = 8, height = 3.2, units = "in", dpi = 300, bg = "white")
ggsave("widespread_ehf_compound_frequency.png", frequency_ehf_plot,
       width = 8, height = 3.2, units = "in", dpi = 300, bg = "white")


