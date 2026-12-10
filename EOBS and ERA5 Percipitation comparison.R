#import librarys
library(ncdf4)
library(tidyverse)

ERA5_1 <- nc_open("ERA5 1950-1987 Total Precipitation.nc")
ERA5_2 <- nc_open("ERA5 1988-2025 Total Precipitation.nc")
EOBS <- nc_open("E-OBS_1950-2025_precipitation_JJA.nc")

#read data for ERA5
percipitationERA5_1 <- ncvar_get(ERA5_1, "tp")
percipitationERA5_2 <- ncvar_get(ERA5_2, "tp")
longitudeERA5 <- ncvar_get(ERA5_1, "longitude")
latitudeERA5 <- ncvar_get(ERA5_1, "latitude")
timeERA5 <- ncvar_get(ERA5_1, "valid_time") # not "time"
#nc_close(ERA5)
#Brussels long and lat coordinates
brus_lon <- 4.25 #closest to 4.35
brus_lat <- 50.75 #closest to 50.8
#Find closets long and lat to data set
i2 <- 118
j2 <- 86
#extract coordinates
longitudeERA5[i2]; latitudeERA5[j2]

brussels_1 <- tibble(
  date = as.POSIXct(timeERA5, origin = "1950-01-01", tz = "UTC"),
  rainERA5 = percipitationERA5_1[i2, j2, ]*1000
)

brussels_2 <- tibble(
  date = as.POSIXct(timeERA5, origin = "1988-01-01", tz = "UTC"),
  rainERA5 = percipitationERA5_2[i2, j2, ]*1000 #to get into mm
)

brussels <- rbind(brussels_1,brussels_2)

brussels_jja <- tibble(
  year = 1950:2025,
  rainERA5 = colMeans(matrix(brussels$rainERA5, nrow = 3))
)

# read data for EOBS
longitude     <- ncvar_get(EOBS, "longitude")
latitude      <- ncvar_get(EOBS, "latitude")
time          <- ncvar_get(EOBS, "time")   # not "time"

# long and lat coordinates
lat <- 50.875 #closest to 50.8
lon <- 4.375 #closest to 4.35

# Find closest long and lat coordinates in the data set 
i <- which.min(abs(longitude - lon))
j <- which.min(abs(latitude  - lat))

# extract coordinates
longitude[i]; latitude[j]   

# Obtain the temperature data for this grid point
rain <- ncvar_get(EOBS,"rr", start = c(i,j,1),count = c(1,1,-1))

# create a tibble of the times and temperatures
dailyRain <- tibble(
  date = as.POSIXct(86400*time, origin = "1950-01-01", tz = "UTC"),
  rain)

# Find the month and year for each data point
dailyRain$Month <- months(dailyRain$date)
dailyRain$Year <- format(dailyRain$date,format="%Y")

#Find the monthly average temperatures
averageMonthlyRain <- aggregate( rain ~ Month + Year , dailyRain , mean)
averageYearlyRain <- aggregate( rain ~ Year, dailyRain, mean)

test <- filter(averageYearlyRain, Year<2026)

test2 <- tibble(brussels_jja$rainERA5, test$rain)

meanRainPlot <- ggplot(test2, aes(x = brussels_jja$rainERA5, y = test$rain))+
  geom_point() +
  geom_abline(slope=1) +
  labs(x = "ERA5", y = "EOBS", title = "EOBS vs ERA5 seasonal mean precipitation for Brussels")

ggsave("ERA5 vs EOBS mean rain plot.png", meanRainPlot, width=6,height = 6,
       units = "in", dpi = 300, bg = "white")

