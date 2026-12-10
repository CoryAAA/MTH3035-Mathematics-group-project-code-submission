library(ncdf4)
library(tidyverse)

ERA5 <- nc_open("ERA5temp2m.nc")
EOBS <- nc_open("E-OBS_1950-2025_Temp_JJA.nc")

#read data for ERA5
temperature_K <- ncvar_get(ERA5, "t2m")
longitudeERA5 <- ncvar_get(ERA5, "longitude")
latitudeERA5 <- ncvar_get(ERA5, "latitude")
timeERA5 <- ncvar_get(ERA5, "valid_time") # not "time"
#nc_close(ERA5)
#Brussels long and lat coordinates
brus_lon <- 4.25 #closest to 4.35
brus_lat <- 50.75 #closest to 50.8
#Find closets long and lat to data set
i2 <- 118
j2 <- 86
#extract coordinates
longitudeERA5[i2]; latitudeERA5[j2]
brussels <- tibble(
  date = as.POSIXct(timeERA5, origin = "1970-01-01", tz = "UTC"),
  # temperature in degrees
  tempERA5 = temperature_K[i2, j2, ] - 273.15
)

#yearly average
brussels_jja <- tibble(
  year = 1940:2026,
  temp = colMeans(matrix(brussels$tempERA5, nrow = 3))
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
temp <- ncvar_get(EOBS,"tg", start = c(i,j,1),count = c(1,1,-1))

# create a tibble of the times and temperatures
dailyTemp <- tibble(
  date = as.POSIXct(86400*time, origin = "1950-01-01", tz = "UTC"),
  temp)

# Find the month and year for each data point
dailyTemp$Month <- months(dailyTemp$date)
dailyTemp$Year <- format(dailyTemp$date,format="%Y")

#Find the monthly average temperatures
averageMonthlyTemp <- aggregate( temp ~ Month + Year , dailyTemp , mean)
averageYearlyTemp <- aggregate( temp ~ Year, dailyTemp, mean)

test <- filter(brussels_jja, between(year,1950,2025))

test2 <- tibble(test$temp, averageYearlyTemp$temp)

#plot(test$temp,averageYearlyTemp$temp) + geom_abline (slope=1, linetype = "dashed", color="Red")

meanTempPlot <- ggplot(test2, aes(x = test$temp, y = averageYearlyTemp$temp))+
  geom_point() +
  geom_abline(slope=1) +
  labs(x = "ERA5", y = "EOBS", title = "EOBS vs ERA5 seasonal mean temperature for Brussels")

ggsave("ERA5 vs EOBS mean temp plot.png", meanTempPlot, width=6,height = 6,
       units = "in", dpi = 300, bg = "white")
       