# ERA5 compound hot-dry summer analysis
# Input files must be in the working directory and contain JJA monthly data.
# Precipitation conversion assumes monthly means of daily accumulated metres.
# Thresholds use the full available record.


# 1. Packages and data preparation

library(terra)
library(lubridate)
library(ncdf4)
library(ggplot2)
library(rnaturalearth)

#create raster ###

temp <- rast("2m_temp.nc")
precip <- rast("av_precip.nc")

# Function to extract dates from NetCDF files
get_dates <- function(filename) {
  nc <- nc_open(filename)
  on.exit(nc_close(nc))
  
  dates <- ncvar_get(nc, "valid_time")
  
  as.Date(as.POSIXct(
    dates,
    origin = "1970-01-01",
    tz = "UTC"
  ))
}

# Extract dates
temp_dates <- get_dates("2m_temp.nc")
precip_dates <- get_dates("av_precip.nc")

# Checking dates match 
stopifnot(length(temp_dates) == nlyr(temp))
stopifnot(length(precip_dates) == nlyr(precip))

time(temp) <- temp_dates
time(precip) <- precip_dates

# Convert temperature from Kelvin to Celsius
temp <- temp - 273.15

# Calculate average JJA temperature for each year
# tapp() - converts monthly into seasonal average 

jja_temp <- tapp(
  temp,
  index = year(temp_dates),
  fun = mean,
  na.rm = FALSE
)

#monthly total summer seasonal precipitation 

precip_mm <- precip * 1000

days <- lubridate::days_in_month(precip_dates)

monthly_total <- precip_mm * days

# Calculate total JJA precipitation
jja_precip <- tapp(
  monthly_total,
  index = lubridate::year(precip_dates),
  fun = sum,
  na.rm = FALSE
)

jja_precip <- jja_precip / 92

# Name raster layers by year
names(jja_temp) <- paste0("Y", sort(unique(year(temp_dates))))
names(jja_precip) <- paste0("Y", sort(unique(year(precip_dates))))

# Match common years
common_yrs <- intersect(names(jja_temp), names(jja_precip))

jja_temp <- jja_temp[[common_yrs]]
jja_precip <- jja_precip[[common_yrs]]

# Check matching grid geometry
compareGeom(jja_temp, jja_precip)

# 2. Single grid-point analysis: central France

point <- vect(
  data.frame(lon = 2, lat = 47),
  geom = c("lon", "lat"),
  crs = "EPSG:4326"
)

# Extract values
temp_point <- terra::extract(jja_temp, point)
precip_point <- terra::extract(jja_precip, point)

# Create dataframe
griddata <- data.frame(
  year = as.integer(sub("Y", "", common_yrs)),
  temperature = as.numeric(temp_point[1, -1]),
  precipitation = as.numeric(precip_point[1, -1])
)

# Calculate local thresholds
temp_90 <- quantile(griddata$temperature, 0.90, na.rm = TRUE)
precip_10 <- quantile(griddata$precipitation, 0.10, na.rm = TRUE)

# Classify events
griddata$hot <- griddata$temperature > temp_90
griddata$dry <- griddata$precipitation < precip_10
griddata$compound <- griddata$hot & griddata$dry

# Show compound event years
subset(griddata, compound)

# Temperature time series
ggplot(griddata, aes(year, temperature)) +
  geom_line(colour = "lightblue") +
  geom_hline(yintercept = temp_90,
             linetype = "dashed", colour = "red") +
  geom_point(data = subset(griddata, hot),
             colour = "red", size = 2) +
  geom_point(data = subset(griddata, compound),
             colour = "lightgreen", size = 3) +
  labs(
    title = "Summer Temperature - Central France",
    x = "Year",
    y = "Average JJA Temperature (°C)"
  ) +
  theme_minimal()

ggsave("temp_time_series.pdf", width = 10, height = 6)

# Precipitation time series
ggplot(griddata, aes(year, precipitation)) +
  geom_line(colour = "lightblue") +
  geom_hline(yintercept = precip_10,
             linetype = "dashed", colour = "red") +
  geom_point(data = subset(griddata, dry),
             colour = "red", size = 2) +
  geom_point(data = subset(griddata, compound),
             colour = "lightgreen", size = 3) +
  labs(
    title = "Summer Precipitation - Central France",
    x = "Year",
    y = "Mean JJA precipitation (mm/day)") +
  theme_minimal()
ggsave("precip_time_series.pdf", width = 10, height = 6)

# 3. Compound event classification across the grid

# Extract raster values into matrices
temp_values <- values(jja_temp, mat = TRUE)
precip_values <- values(jja_precip, mat = TRUE)

# Create empty matrix to store results
compound_vals <- matrix(
  NA_integer_,
  nrow = ncell(jja_temp),
  ncol = nlyr(jja_temp)
)

# Loop through each grid cell
for (i in 1:ncell(jja_temp)) {
  
  # Time series at grid cell i
  t <- temp_values[i, ]
  p <- precip_values[i, ]
  
  # Find years with valid observations
  valid <- is.finite(t) & is.finite(p)
  
  if (sum(valid) < 10) next
  
  # Calculate local percentiles
  t90 <- quantile(t[valid], 0.90)
  p10 <- quantile(p[valid], 0.10)
  
  # Identify compound events
  compound_vals[i, valid] <- as.integer(
    t[valid] > t90 & p[valid] < p10
  )
}

# Convert results into raster
compound_occur <- jja_temp
values(compound_occur) <- compound_vals

# 4. Spatial frequency and example summer

# European country boundaries
europe <- ne_countries(
  continent = "Europe",
  returnclass = "sv"
)

# Select 2022
europe <- project(europe, crs(compound_occur))
compound2022 <- compound_occur[["Y2022"]]

# Hide cells without compound events
compound2022[compound2022 == 0] <- NA

# Plot
pdf("compound_freq_map_2022.pdf", width = 10, height = 6)
plot(
  compound2022,
  col = "red",
  legend = FALSE,
  main = "Compound Hot-Dry Events - Europe 2022"
)

plot(europe, add = TRUE, col = NA, border = "black")
dev.off()

# Percentage of valid summers with compound events
compound_freq <- app(
  compound_occur,
  fun = mean,
  na.rm = TRUE
) * 100

# Plot frequency
map_colours <-  hcl.colors(100, "YlOrRd")

pdf("compound_map_freq.pdf", width = 10, height = 6)
plot(
  compound_freq,
  col = map_colours,
  main = "Frequency of compound hot–dry summers",
  axes = FALSE,
  box = FALSE,
  plg = list(title = "Summers (%)")
)

# Country outlines
plot(
  europe,
  add = TRUE,
  col = NA,
  border = "black",
  lwd = 0.9
)
dev.off()

# 5. Area-weighted European time series and trends

# Keep grid cells within European country boundaries
europe_events <- mask(
  compound_occur,
  project(europe, crs(compound_occur))
)

# Calculate grid-cell areas (cells differ in size with latitude)
cell_area <- cellSize(europe_events[[1]], unit = "km")

# Area experiencing compound events each year
event_area <- global(
  europe_events * cell_area,
  fun = "sum",
  na.rm = TRUE
)[, 1]

# Area with valid data each year
valid_area <- global(
  (!is.na(europe_events)) * cell_area,
  fun = "sum",
  na.rm = TRUE
)[, 1]

# Create a time-series data frame
europe_series <- data.frame(
  year = as.integer(sub("^Y", "", names(europe_events))),
  percent_area = 100 * event_area / valid_area
)

europe_series$p <- europe_series$percent_area / 100   # proportion 0–1

# ---- Trend per decade ----
lm_fit <- lm(percent_area ~ year, data = europe_series)
summary(lm_fit)                                   # slope and p-value
coef(lm_fit)["year"] * 10                         # % points per decade
confint(lm_fit)["year", ] * 10                    # 95% CI per decade

# ---- Trend line that can't go below 0% (for the plot) ----
glm_fit <- glm(p ~ year, family = quasibinomial, data = europe_series)
europe_series$fit <- 100 * predict(glm_fit, type = "response")

# ---- Plot ----
era5_area_plot <- ggplot(europe_series, aes(year, percent_area)) +
  geom_line(colour = "firebrick", linewidth = 0.6) +
  geom_point(colour = "firebrick", size = 0.9) +
  geom_line(aes(y = fit), colour = "black", linewidth = 0.6) +
  scale_x_continuous(breaks = seq(1950, 2025, 10)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Year", y = "European area affected (%)") +
  theme_minimal(base_size = 11) +
  theme(axis.title = element_text(size = 10),
        axis.text  = element_text(size = 9),
        panel.grid.minor = element_blank())

era5_area_plot

ggsave("compound_freq_time_series_new.pdf", era5_area_plot,
       width = 8, height = 3.5, units = "in", bg = "white")

# 6. Comparison of selected summers

pdf(
  "4_yr_comparison.pdf",
  width = 10,
  height = 8
)

# Arrange four maps in two rows and two columns
par(mfrow = c(2, 2), mar = c(1, 1, 3, 1), font.main = 1)

# Compare selected summers
selected_years <- c(1976, 2003, 2017, 2022)

# Match country outlines to the raster coordinates
europe_outline <- project(vect(europe), crs(europe_events))

for (yr in selected_years) {
  
  plot(
    europe_events[[paste0("Y", yr)]],
    breaks = c(-0.5, 0.5, 1.5),
    col = c("grey95", "firebrick"),
    legend = FALSE,
    axes = FALSE,
    box = FALSE,
    main = paste("Summer", yr)
  )
  
  plot(
    europe_outline,
    add = TRUE,
    col = NA,
    border = "grey40",
    lwd = 0.5
  )
}

dev.off()

# Return to one plot per figure
par(mfrow = c(1, 1))

# 7. Change in frequency between two 30-year periods

# Extract years from layer names
event_years <- as.integer(
  sub("^Y", "", names(europe_events))
)

# Select two 30-year periods
early_events <- europe_events[[
  which(event_years >= 1961 & event_years <= 1990)
]]

late_events <- europe_events[[
  which(event_years >= 1991 & event_years <= 2020)
]]

# Check both periods contain 30 summers
stopifnot(
  nlyr(early_events) == 30,
  nlyr(late_events) == 30
)

# Count valid summers at each grid cell
early_valid <- app(!is.na(early_events), sum)
late_valid <- app(!is.na(late_events), sum)

# Calculate frequency in each period
early_freq <- app(early_events, mean, na.rm = TRUE) * 100
late_freq <- app(late_events, mean, na.rm = TRUE) * 100

# Compare only cells with all 30 summers in both periods
frequency_change <- ifel(
  early_valid == 30 & late_valid == 30,
  late_freq - early_freq,
  NA
)

# Convert the raster into a data frame for ggplot
change_data <- as.data.frame(
  frequency_change,
  xy = TRUE,
  na.rm = TRUE
)

names(change_data) <- c("x", "y", "change")

# Country outlines in the same coordinates
europe_sf <- sf::st_as_sf(europe_outline)

# Symmetric colour scale centred on zero
colour_lim <- max(
  5,
  ceiling(max(abs(change_data$change)) / 5) * 5
)


ggplot() +
  geom_tile(
    data = change_data,
    aes(x, y, fill = change),
    width = res(frequency_change)[1],
    height = res(frequency_change)[2]
  ) +
  geom_sf(
    data = europe_sf,
    fill = NA,
    colour = "grey",
    linewidth = 0.2
  ) +
  scale_fill_gradient2(
    low = "turquoise",
    mid = "white",
    high = "maroon",
    midpoint = 0,
    limits = c(-colour_lim, colour_lim),
    breaks = c(
      -colour_lim,
      -colour_lim / 2,
      0,
      colour_lim / 2,
      colour_lim
    ),
    name = "Change in frequency (% points)"
  ) +
  coord_sf(
    crs = sf::st_crs(europe_sf),
    xlim = c(xmin(frequency_change), xmax(frequency_change)),
    ylim = c(ymin(frequency_change), ymax(frequency_change)),
    expand = FALSE
  ) +
  labs(
    title = "Change in compound hot-dry summers",
    subtitle = "1991-2020 vs 1961-1990",
    caption = "Blue = less frequent     White = no change     Red = more frequent"
  ) +
  theme_void() +
  theme(legend.position = "bottom")

ggsave("compound_hot_dry_change.png", width = 12, height = 7, dpi = 300)

# 8. Ten most widespread compound summers

europe_series[order(-europe_series$percent_area), ][1:10, ]
