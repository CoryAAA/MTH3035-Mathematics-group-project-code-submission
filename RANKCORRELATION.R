#### Installation and Libraries ####
install.packages("ncdf4")
library(ggplot2)
library(ncdf4)

#### Downloading the data into R ####
nc <- nc_open("1950-1987 2m Temperature.nc")
nc_2 <- nc_open("1950-1987 Total Precipitation.nc")
nc_3 <- nc_open("1988-2025 2m Temperature Copy.nc")
nc_4 <- nc_open("1988-2025 Total Precipitation.nc")

####Assigning Variables for Longitude and Latitude####
longitude <- ncvar_get(nc, "longitude")
latitude <- ncvar_get(nc, "latitude")
longitude_2 <- ncvar_get(nc_2, "longitude")
latitude_2 <- ncvar_get(nc_2, "latitude")
longitude_3 <- ncvar_get(nc_3, "longitude")
latitude_3 <- ncvar_get(nc_3, "latitude")
longitude_4 <- ncvar_get(nc_4, "longitude")
latitude_4 <- ncvar_get(nc_4, "latitude")

####Assigning Variables for Temperature####
temperature_old <- ncvar_get(nc, "t2m")
temperature_new <- ncvar_get(nc_3, "t2m")
##Converting to Degrees
temperature_old <- temperature_old - 273
temperature_new <- temperature_new - 273

temp_old_berlin<-temperature_old[155,79,]
temp_old_brussels<-temperature_old[118,86,]
temp_old_malaga<-temperature_old[83,142,]
temp_old_exeter<-temperature_old[87,86,]
temp_old_bourges<-temperature_old[111,101,]
temp_old_szeged<-temperature_old[182,104,]
temp_new_berlin<-temperature_new[155,79,]
temp_new_brussels<-temperature_new[118,86,]
temp_new_malaga<-temperature_new[83,142,]
temp_new_exeter<-temperature_new[87,86,]
temp_new_bourges<-temperature_new[111,101,]
temp_new_szeged<-temperature_new[182,104,]

#### Assigning Variables for Precipitation ####
precipitation_old <- ncvar_get(nc_2, "tp")
precipitation_new <- ncvar_get(nc_4, "tp")
##Converting to mm
precipitation_old <- precipitation_old * 1000
precipitation_new <- precipitation_new * 1000

precip_old_berlin<-precipitation_old[155,79,]
precip_old_brussels<-precipitation_old[118,86,]
precip_old_malaga<-precipitation_old[83,142,]
precip_old_exeter<-precipitation_old[87,86,]
precip_old_bourges<-precipitation_old[111,101,]
precip_old_szeged<-precipitation_old[182,104,]
precip_new_berlin<-precipitation_new[155,79,]
precip_new_brussels<-precipitation_new[118,86,]
precip_new_malaga<-precipitation_new[83,142,]
precip_new_exeter<-precipitation_new[87,86,]
precip_new_bourges<-precipitation_new[111,101,]
precip_new_szeged<-precipitation_new[182,104,]
#### Assigning Variables for The Spearman's Rank ####
x_berlin_old<-temp_old_berlin
y_berlin_old<-precip_old_berlin
x_brussels_old<-temp_old_brussels
y_brussels_old<-precip_old_brussels
x_malaga_old<-temp_old_malaga
y_malaga_old<-precip_old_malaga
x_exeter_old<-temp_old_exeter
y_exeter_old<-precip_old_exeter
x_bourges_old<-temp_old_bourges
y_bourges_old<-precip_old_bourges
x_szeged_old<-temp_old_szeged
y_szeged_old<-precip_old_szeged

x_berlin_new<-temp_new_berlin
y_berlin_new<-precip_new_berlin
x_brussels_new<-temp_new_brussels
y_brussels_new<-precip_new_brussels
x_malaga_new<-temp_new_malaga
y_malaga_new<-precip_new_malaga
x_exeter_new<-temp_new_exeter
y_exeter_new<-precip_new_exeter
x_bourges_new<-temp_new_bourges
y_bourges_new<-precip_new_bourges
x_szeged_new<-temp_new_szeged
y_szeged_new<-precip_new_szeged

#### Berlin Old####
ggplot() + geom_point(aes(x = x_berlin_old, y = y_berlin_old), size = 2)
m1_berlin_old <- lm(y_berlin_old ~ x_berlin_old)
ggplot() + geom_point(aes(x = x_berlin_old, y = y_berlin_old), size = 2) +
  geom_abline(intercept = coef(m1_berlin_old)[1], slope = coef(m1_berlin_old)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Berlin 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_berlin_old<-cor(x_berlin_old, y_berlin_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_berlin_old), y = rank(y_berlin_old)), size = 2)
m2_berlin_old <- lm(rank(y_berlin_old) ~ rank(x_berlin_old))
ggplot() + geom_point(aes(x = rank(x_berlin_old), y = rank(y_berlin_old)), size = 2) +
  geom_abline(intercept = coef(m2_berlin_old)[1], slope = coef(m2_berlin_old)[2], col = 2) +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Berlin 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_berlin_old<-cor(rank(x_berlin_old), rank(y_berlin_old)) # Spearman's sample rank correlation coefficient
cor(x_berlin_old, y_berlin_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Berlin New####
ggplot() + geom_point(aes(x = x_berlin_new, y = y_berlin_new), size = 2)
m1_berlin_new <- lm(y_berlin_new ~ x_berlin_new)
ggplot() + geom_point(aes(x = x_berlin_new, y = y_berlin_new), size = 2) +
  geom_abline(intercept = coef(m1_berlin_new)[1], slope = coef(m1_berlin_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Berlin 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_berlin_new<-cor(x_berlin_new, y_berlin_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_berlin_new), y = rank(y_berlin_new)), size = 2)
m2_berlin_new <- lm(rank(y_berlin_new) ~ rank(x_berlin_new))
ggplot() + geom_point(aes(x = rank(x_berlin_new), y = rank(y_berlin_new)), size = 2) +
  geom_abline(intercept = coef(m2_berlin_new)[1], slope = coef(m2_berlin_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Berlin 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_berlin_new<-cor(rank(x_berlin_new), rank(y_berlin_new)) # Spearman's sample rank correlation coefficient
cor(x_berlin_new, y_berlin_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Brussels Old####
ggplot() + geom_point(aes(x = x_brussels_old, y = y_brussels_old), size = 2)
m1_brussels_old <- lm(y_brussels_old ~ x_brussels_old)
ggplot() + geom_point(aes(x = x_brussels_old, y = y_brussels_old), size = 2) +
  geom_abline(intercept = coef(m1_brussels_old)[1], slope = coef(m1_brussels_old)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Brussels 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_brussels_old<-cor(x_brussels_old, y_brussels_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_brussels_old), y = rank(y_brussels_old)), size = 2)
m2_brussels_old <- lm(rank(y_brussels_old) ~ rank(x_brussels_old))
ggplot() + geom_point(aes(x = rank(x_brussels_old), y = rank(y_brussels_old)), size = 2) +
  geom_abline(intercept = coef(m2_brussels_old)[1], slope = coef(m2_brussels_old)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Brussels 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_brussels_old<-cor(rank(x_brussels_old), rank(y_brussels_old)) # Spearman's sample rank correlation coefficient
cor(x_brussels_old, y_brussels_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Brussels New####
ggplot() + geom_point(aes(x = x_brussels_new, y = y_brussels_new), size = 2)
m1_brussels_new <- lm(y_brussels_new ~ x_brussels_new)
ggplot() + geom_point(aes(x = x_brussels_new, y = y_brussels_new), size = 2) +
  geom_abline(intercept = coef(m1_brussels_new)[1], slope = coef(m1_brussels_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Brussels 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_brussels_new<-cor(x_brussels_new, y_brussels_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_brussels_new), y = rank(y_brussels_new)), size = 2)
m2_brussels_new <- lm(rank(y_brussels_new) ~ rank(x_brussels_new))
ggplot() + geom_point(aes(x = rank(x_brussels_new), y = rank(y_brussels_new)), size = 2) +
  geom_abline(intercept = coef(m2_brussels_new)[1], slope = coef(m2_brussels_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Brussels 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_brussels_new<-cor(rank(x_brussels_new), rank(y_brussels_new)) # Spearman's sample rank correlation coefficient
cor(x_brussels_new, y_brussels_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Malaga Old####
ggplot() + geom_point(aes(x = x_malaga_old, y = y_malaga_old), size = 2)
m1_malaga_old <- lm(y_malaga_old ~ x_malaga_old)
ggplot() + geom_point(aes(x = x_malaga_old, y = y_malaga_old), size = 2) +
  geom_abline(intercept = coef(m1_malaga_old)[1], slope = coef(m1_malaga_old)[2], col = 2)  +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Malaga 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_malaga_old<-cor(x_malaga_old, y_malaga_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_malaga_old), y = rank(y_malaga_old)), size = 2)
m2_malaga_old <- lm(rank(y_malaga_old) ~ rank(x_malaga_old))
ggplot() + geom_point(aes(x = rank(x_malaga_old), y = rank(y_malaga_old)), size = 2) +
  geom_abline(intercept = coef(m2_malaga_old)[1], slope = coef(m2_malaga_old)[2], col = 2) +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Malaga 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_malaga_old<-cor(rank(x_malaga_old), rank(y_malaga_old)) # Spearman's sample rank correlation coefficient
cor(x_malaga_old, y_malaga_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Malaga New####
ggplot() + geom_point(aes(x = x_malaga_new, y = y_malaga_new), size = 2)
m1_malaga_new <- lm(y_malaga_new ~ x_malaga_new)
ggplot() + geom_point(aes(x = x_malaga_new, y = y_malaga_new), size = 2) +
  geom_abline(intercept = coef(m1_malaga_new)[1], slope = coef(m1_malaga_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Malaga 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_malaga_new<-cor(x_malaga_new, y_malaga_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_malaga_new), y = rank(y_malaga_new)), size = 2)
m2_malaga_new <- lm(rank(y_malaga_new) ~ rank(x_malaga_new))
ggplot() + geom_point(aes(x = rank(x_malaga_new), y = rank(y_malaga_new)), size = 2) +
  geom_abline(intercept = coef(m2_malaga_new)[1], slope = coef(m2_malaga_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Malaga 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_malaga_new<-cor(rank(x_malaga_new), rank(y_malaga_new)) # Spearman's sample rank correlation coefficient
cor(x_malaga_new, y_malaga_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method
#### Exeter Old####
ggplot() + geom_point(aes(x = x_exeter_old, y = y_exeter_old), size = 2)
m1_exeter_old <- lm(y_exeter_old ~ x_exeter_old)
ggplot() + geom_point(aes(x = x_exeter_old, y = y_exeter_old), size = 2) +
  geom_abline(intercept = coef(m1_exeter_old)[1], slope = coef(m1_exeter_old)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Exeter 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_exeter_old<-cor(x_exeter_old, y_exeter_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_exeter_old), y = rank(y_exeter_old)), size = 2)
m2_exeter_old <- lm(rank(y_exeter_old) ~ rank(x_exeter_old))
ggplot() + geom_point(aes(x = rank(x_exeter_old), y = rank(y_exeter_old)), size = 2) +
  geom_abline(intercept = coef(m2_exeter_old)[1], slope = coef(m2_exeter_old)[2], col = 2)  +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Exeter 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_exeter_old<-cor(rank(x_exeter_old), rank(y_exeter_old)) # Spearman's sample rank correlation coefficient
cor(x_exeter_old, y_exeter_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Exeter New####
ggplot() + geom_point(aes(x = x_exeter_new, y = y_exeter_new), size = 2)
m1_exeter_new <- lm(y_exeter_new ~ x_exeter_new)
ggplot() + geom_point(aes(x = x_exeter_new, y = y_exeter_new), size = 2) +
  geom_abline(intercept = coef(m1_exeter_new)[1], slope = coef(m1_exeter_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Exeter 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_exeter_new<-cor(x_exeter_new, y_exeter_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_exeter_new), y = rank(y_exeter_new)), size = 2)
m2_exeter_new <- lm(rank(y_exeter_new) ~ rank(x_exeter_new))
ggplot() + geom_point(aes(x = rank(x_brussels_new), y = rank(y_exeter_new)), size = 2) +
  geom_abline(intercept = coef(m2_exeter_new)[1], slope = coef(m2_exeter_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Exeter 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_exeter_new<-cor(rank(x_exeter_new), rank(y_exeter_new)) # Spearman's sample rank correlation coefficient
cor(x_exeter_new, y_exeter_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Bourges Old####
ggplot() + geom_point(aes(x = x_bourges_old, y = y_bourges_old), size = 2)
m1_bourges_old <- lm(y_bourges_old ~ x_bourges_old)
ggplot() + geom_point(aes(x = x_bourges_old, y = y_bourges_old), size = 2) +
  geom_abline(intercept = coef(m1_bourges_old)[1], slope = coef(m1_bourges_old)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Bourges 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_bourges_old<-cor(x_bourges_old, y_bourges_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_bourges_old), y = rank(y_bourges_old)), size = 2)
m2_bourges_old <- lm(rank(y_bourges_old) ~ rank(x_bourges_old))
ggplot() + geom_point(aes(x = rank(x_bourges_old), y = rank(y_bourges_old)), size = 2) +
  geom_abline(intercept = coef(m2_bourges_old)[1], slope = coef(m2_bourges_old)[2], col = 2) +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Bourges 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_bourges_old<-cor(rank(x_bourges_old), rank(y_bourges_old)) # Spearman's sample rank correlation coefficient
cor(x_bourges_old, y_bourges_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Bourges New####
ggplot() + geom_point(aes(x = x_bourges_new, y = y_bourges_new), size = 2)
m1_bourges_new <- lm(y_bourges_new ~ x_bourges_new)
ggplot() + geom_point(aes(x = x_bourges_new, y = y_bourges_new), size = 2) +
  geom_abline(intercept = coef(m1_bourges_new)[1], slope = coef(m1_bourges_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Bourges 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_bourges_new<-cor(x_bourges_new, y_bourges_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_bourges_new), y = rank(y_bourges_new)), size = 2)
m2_bourges_new <- lm(rank(y_bourges_new) ~ rank(x_bourges_new))
ggplot() + geom_point(aes(x = rank(x_bourges_new), y = rank(y_bourges_new)), size = 2) +
  geom_abline(intercept = coef(m2_bourges_new)[1], slope = coef(m2_bourges_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Bourges 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_bourges_new<-cor(rank(x_bourges_new), rank(y_bourges_new)) # Spearman's sample rank correlation coefficient
cor(x_bourges_new, y_bourges_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Szeged Old####
ggplot() + geom_point(aes(x = x_szeged_old, y = y_szeged_old), size = 2)
m1_szeged_old <- lm(y_szeged_old ~ x_szeged_old)
ggplot() + geom_point(aes(x = x_szeged_old, y = y_szeged_old), size = 2) +
  geom_abline(intercept = coef(m1_szeged_old)[1], slope = coef(m1_szeged_old)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Szeged 1950 - 1987 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_szeged_old<-cor(x_szeged_old, y_szeged_old) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_szeged_old), y = rank(y_szeged_old)), size = 2)
m2_szeged_old <- lm(rank(y_szeged_old) ~ rank(x_szeged_old))
ggplot() + geom_point(aes(x = rank(x_szeged_old), y = rank(y_szeged_old)), size = 2) +
  geom_abline(intercept = coef(m2_szeged_old)[1], slope = coef(m2_szeged_old)[2], col = 2) +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Szeged 1950 - 1987 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_szeged_old<-cor(rank(x_szeged_old), rank(y_szeged_old)) # Spearman's sample rank correlation coefficient
cor(x_szeged_old, y_szeged_old, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Szeged New####
ggplot() + geom_point(aes(x = x_szeged_new, y = y_szeged_new), size = 2)
m1_szeged_new <- lm(y_szeged_new ~ x_szeged_new)
ggplot() + geom_point(aes(x = x_szeged_new, y = y_szeged_new), size = 2) +
  geom_abline(intercept = coef(m1_szeged_new)[1], slope = coef(m1_szeged_new)[2], col = 2) +
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Szeged 1988 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_szeged_new<-cor(x_szeged_new, y_szeged_new) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_szeged_new), y = rank(y_szeged_new)), size = 2)
m2_szeged_new <- lm(rank(y_szeged_new) ~ rank(x_szeged_new))
ggplot() + geom_point(aes(x = rank(x_szeged_new), y = rank(y_szeged_new)), size = 2) +
  geom_abline(intercept = coef(m2_szeged_new)[1], slope = coef(m2_szeged_new)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Szeged 1988 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_szeged_new<-cor(rank(x_szeged_new), rank(y_szeged_new)) # Spearman's sample rank correlation coefficient
cor(x_szeged_new, y_szeged_new, method = "spearman") # Spearman's sample rank correlation coefficient alternative method


#### Combined Data####
temp_combined_berlin <- append(temp_old_berlin, temp_new_berlin)
temp_combined_brussels <- append(temp_old_brussels, temp_new_brussels)
temp_combined_malaga <- append(temp_old_malaga, temp_new_malaga)
temp_combined_exeter <- append(temp_old_exeter, temp_new_exeter)
temp_combined_bourges <- append(temp_old_bourges, temp_new_bourges)
temp_combined_szeged <- append(temp_old_szeged, temp_new_szeged)
precip_combined_berlin <- append(precip_old_berlin, precip_new_berlin)
precip_combined_brussels <- append(precip_old_brussels, precip_new_brussels)
precip_combined_malaga <- append(precip_old_malaga, precip_new_malaga)
precip_combined_exeter <- append(precip_old_exeter, precip_new_exeter)
precip_combined_bourges <- append(precip_old_bourges, precip_new_bourges)
precip_combined_szeged <- append(precip_old_szeged, precip_new_szeged)

##### Combined Variables####
x_berlin_combined<-temp_combined_berlin
y_berlin_combined<-precip_combined_berlin
x_brussels_combined<-temp_combined_brussels
y_brussels_combined<-precip_combined_brussels
x_malaga_combined<-temp_combined_malaga
y_malaga_combined<-precip_combined_malaga
x_exeter_combined<-temp_combined_exeter
y_exeter_combined<-precip_combined_exeter
x_bourges_combined<-temp_combined_bourges
y_bourges_combined<-precip_combined_bourges
x_szeged_combined<-temp_combined_szeged
y_szeged_combined<-precip_combined_szeged
#### Berlin Combined####
ggplot() + geom_point(aes(x = x_berlin_combined, y = y_berlin_combined), size = 2)
m1_berlin_combined <- lm(y_berlin_combined ~ x_berlin_combined)
ggplot() + geom_point(aes(x = x_berlin_combined, y = y_berlin_combined), size = 2) +geom_abline(intercept = coef(m1_berlin_combined)[1], slope = coef(m1_berlin_combined)[2], col = 2)+labs(
  x = "2m Temperature (°C)",
  y = "Total Precipitation (mm)",
  title = "Total Precipitation vs. 2m Temperature",
  subtitle = "Scatter plot for Berlin 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
)
  geom_abline(intercept = coef(m1_berlin_combined)[1], slope = coef(m1_berlin_combined)[2], col = 2)
Pearson_correlation_coefficient_berlin_combined<-cor(x_berlin_combined, y_berlin_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_berlin_combined), y = rank(y_berlin_combined)), size = 2)
m2_berlin_combined <- lm(rank(y_berlin_combined) ~ rank(x_berlin_combined))
ggplot() + geom_point(aes(x = rank(x_berlin_combined), y = rank(y_berlin_combined)), size = 2) +
  geom_abline(intercept = coef(m2_berlin_combined)[1], slope = coef(m2_berlin_combined)[2], col = 2) +
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Berlin 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_berlin_combined<-cor(rank(x_berlin_combined), rank(y_berlin_combined)) # Spearman's sample rank correlation coefficient
cor(x_berlin_combined, y_berlin_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Brussels Combined####
ggplot() + geom_point(aes(x = x_brussels_combined, y = y_brussels_combined), size = 2)
m1_brussels_combined <- lm(y_brussels_combined ~ x_brussels_combined)
ggplot() + geom_point(aes(x = x_brussels_combined, y = y_brussels_combined), size = 2) +
  geom_abline(intercept = coef(m1_brussels_combined)[1], slope = coef(m1_brussels_combined)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Brussels 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_brussels_combined<-cor(x_brussels_combined, y_brussels_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_brussels_combined), y = rank(y_brussels_combined)), size = 2)
m2_brussels_combined <- lm(rank(y_brussels_combined) ~ rank(x_brussels_combined))
ggplot() + geom_point(aes(x = rank(x_brussels_combined), y = rank(y_brussels_combined)), size = 2) +
  geom_abline(intercept = coef(m2_brussels_combined)[1], slope = coef(m2_brussels_combined)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Brussels 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_brussels_combined<-cor(rank(x_brussels_combined), rank(y_brussels_combined)) # Spearman's sample rank correlation coefficient
cor(x_brussels_combined, y_brussels_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method
#### Malaga Combined####
ggplot() + geom_point(aes(x = x_malaga_combined, y = y_malaga_combined), size = 2)
m1_malaga_combined <- lm(y_malaga_combined ~ x_malaga_combined)
ggplot() + geom_point(aes(x = x_malaga_combined, y = y_malaga_combined), size = 2) +
  geom_abline(intercept = coef(m1_malaga_combined)[1], slope = coef(m1_malaga_combined)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Malaga 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_malaga_combined<-cor(x_malaga_combined, y_malaga_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_malaga_combined), y = rank(y_malaga_combined)), size = 2)
m2_malaga_combined <- lm(rank(y_malaga_combined) ~ rank(x_malaga_combined))
ggplot() + geom_point(aes(x = rank(x_malaga_combined), y = rank(y_malaga_combined)), size = 2) +
  geom_abline(intercept = coef(m2_malaga_combined)[1], slope = coef(m2_malaga_combined)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Malaga 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_malaga_combined<-cor(rank(x_malaga_combined), rank(y_malaga_combined)) # Spearman's sample rank correlation coefficient
cor(x_malaga_combined, y_malaga_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method
#### Exeter Combined####
ggplot() + geom_point(aes(x = x_exeter_combined, y = y_exeter_combined), size = 2)
m1_exeter_combined <- lm(y_exeter_combined ~ x_exeter_combined)
ggplot() + geom_point(aes(x = x_exeter_combined, y = y_exeter_combined), size = 2) +
  geom_abline(intercept = coef(m1_exeter_combined)[1], slope = coef(m1_exeter_combined)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Exeter 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_exeter_combined<-cor(x_exeter_combined, y_exeter_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_exeter_combined), y = rank(y_exeter_combined)), size = 2)
m2_exeter_combined <- lm(rank(y_exeter_combined) ~ rank(x_exeter_combined))
ggplot() + geom_point(aes(x = rank(x_exeter_combined), y = rank(y_exeter_combined)), size = 2) +
  geom_abline(intercept = coef(m2_exeter_combined)[1], slope = coef(m2_exeter_combined)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Exeter 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_exeter_combined<-cor(rank(x_exeter_combined), rank(y_exeter_combined)) # Spearman's sample rank correlation coefficient
cor(x_exeter_combined, y_exeter_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Bourges Combined####
ggplot() + geom_point(aes(x = x_bourges_combined, y = y_bourges_combined), size = 2)
m1_bourges_combined <- lm(y_bourges_combined ~ x_bourges_combined)
ggplot() + geom_point(aes(x = x_bourges_combined, y = y_bourges_combined), size = 2) +
  geom_abline(intercept = coef(m1_bourges_combined)[1], slope = coef(m1_bourges_combined)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Bourges 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_bourges_combined<-cor(x_bourges_combined, y_bourges_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_bourges_combined), y = rank(y_bourges_combined)), size = 2)
m2_bourges_combined <- lm(rank(y_bourges_combined) ~ rank(x_bourges_combined))
ggplot() + geom_point(aes(x = rank(x_bourges_combined), y = rank(y_bourges_combined)), size = 2) +
  geom_abline(intercept = coef(m2_bourges_combined)[1], slope = coef(m2_bourges_combined)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Bourges 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_bourges_combined<-cor(rank(x_bourges_combined), rank(y_bourges_combined)) # Spearman's sample rank correlation coefficient
cor(x_bourges_combined, y_bourges_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Szeged Combined####
ggplot() + geom_point(aes(x = x_szeged_combined, y = y_szeged_combined), size = 2)
m1_szeged_combined <- lm(y_szeged_combined ~ x_szeged_combined)
ggplot() + geom_point(aes(x = x_szeged_combined, y = y_szeged_combined), size = 2) +
  geom_abline(intercept = coef(m1_szeged_combined)[1], slope = coef(m1_szeged_combined)[2], col = 2)+
  labs(
    x = "2m Temperature (°C)",
    y = "Total Precipitation (mm)",
    title = "Total Precipitation vs. 2m Temperature",
    subtitle = "Scatter plot for Szeged 1950 - 2025 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_szeged_combined<-cor(x_szeged_combined, y_szeged_combined) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_szeged_combined), y = rank(y_szeged_combined)), size = 2)
m2_szeged_combined <- lm(rank(y_szeged_combined) ~ rank(x_szeged_combined))
ggplot() + geom_point(aes(x = rank(x_szeged_combined), y = rank(y_szeged_combined)), size = 2) +
  geom_abline(intercept = coef(m2_szeged_combined)[1], slope = coef(m2_szeged_combined)[2], col = 2)+
  labs(
    x = "Rank [2m Temperature (°C)]",
    y = "Rank[Total Precipitation (mm)]",
    title = "Rank [Total Precipitation] vs. Rank[2m Temperature]",
    subtitle = "Scatter plot for Szeged 1950 - 2025 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_szeged_combined<-cor(rank(x_szeged_combined), rank(y_szeged_combined)) # Spearman's sample rank correlation coefficient
cor(x_szeged_combined, y_szeged_combined, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Data Frames ####
df_old_pearson <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                 coeff = c(Pearson_correlation_coefficient_berlin_old, Pearson_correlation_coefficient_brussels_old, Pearson_correlation_coefficient_malaga_old,Pearson_correlation_coefficient_exeter_old,Pearson_correlation_coefficient_bourges_old,Pearson_correlation_coefficient_szeged_old))
df_new_pearson <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                  coeff = c(Pearson_correlation_coefficient_berlin_new, Pearson_correlation_coefficient_brussels_new, Pearson_correlation_coefficient_malaga_new,Pearson_correlation_coefficient_exeter_new,Pearson_correlation_coefficient_bourges_new,Pearson_correlation_coefficient_szeged_new))
df_combined_pearson <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                  coeff = c(Pearson_correlation_coefficient_berlin_combined, Pearson_correlation_coefficient_brussels_combined, Pearson_correlation_coefficient_malaga_combined,Pearson_correlation_coefficient_exeter_combined,Pearson_correlation_coefficient_bourges_combined,Pearson_correlation_coefficient_szeged_combined))
df_old_spearman <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                             coeff = c(Spearman_correlation_coefficient_berlin_old, Spearman_correlation_coefficient_brussels_old, Spearman_correlation_coefficient_malaga_old,Spearman_correlation_coefficient_exeter_old,Spearman_correlation_coefficient_bourges_old,Spearman_correlation_coefficient_szeged_old))
df_new_spearman <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                             coeff = c(Spearman_correlation_coefficient_berlin_new, Spearman_correlation_coefficient_brussels_new, Spearman_correlation_coefficient_malaga_new,Spearman_correlation_coefficient_exeter_new,Spearman_correlation_coefficient_bourges_new,Spearman_correlation_coefficient_szeged_new))
df_combined_spearman <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                                  coeff = c(Spearman_correlation_coefficient_berlin_combined, Spearman_correlation_coefficient_brussels_combined, Spearman_correlation_coefficient_malaga_combined,Spearman_correlation_coefficient_exeter_combined,Spearman_correlation_coefficient_bourges_combined,Spearman_correlation_coefficient_szeged_combined))
df_berlin_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_berlin_old,Pearson_correlation_coefficient_berlin_new,Pearson_correlation_coefficient_berlin_combined))
df_brussels_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_brussels_old,Pearson_correlation_coefficient_brussels_new,Pearson_correlation_coefficient_brussels_combined))
df_malaga_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_malaga_old,Pearson_correlation_coefficient_malaga_new,Pearson_correlation_coefficient_malaga_combined))
df_exeter_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_exeter_old,Pearson_correlation_coefficient_exeter_new,Pearson_correlation_coefficient_exeter_combined))
df_bourges_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_bourges_old,Pearson_correlation_coefficient_bourges_new,Pearson_correlation_coefficient_bourges_combined))
df_szeged_pearson<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Pearson_correlation_coefficient_szeged_old,Pearson_correlation_coefficient_szeged_new,Pearson_correlation_coefficient_szeged_combined))
df_berlin_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Spearman_correlation_coefficient_berlin_old,Spearman_correlation_coefficient_berlin_new,Spearman_correlation_coefficient_berlin_combined))
df_brussels_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                                coeff = c(Spearman_correlation_coefficient_brussels_old,Spearman_correlation_coefficient_brussels_new,Spearman_correlation_coefficient_brussels_combined))
df_malaga_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Spearman_correlation_coefficient_malaga_old,Spearman_correlation_coefficient_malaga_new,Spearman_correlation_coefficient_malaga_combined))
df_exeter_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                              coeff = c(Spearman_correlation_coefficient_exeter_old,Spearman_correlation_coefficient_exeter_new,Spearman_correlation_coefficient_exeter_combined))
df_bourges_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                               coeff = c(Spearman_correlation_coefficient_bourges_old,Spearman_correlation_coefficient_bourges_new,Spearman_correlation_coefficient_bourges_combined))
df_szeged_spearman<-data.frame(group = c("1950 - 1987","1988 - 2025","1950 - 2025"),
                               coeff = c(Spearman_correlation_coefficient_szeged_old,Spearman_correlation_coefficient_szeged_new,Spearman_correlation_coefficient_szeged_combined))
#### Bar Charts####
ggplot(df_old_pearson, aes(x = group, y = coeff)) +
  geom_col() +
  labs(
    x = "Location",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1950 - 1987"
  )
ggplot(df_new_pearson, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Location",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1988 - 2025"
  )
ggplot(df_combined_pearson, aes(x = group, y = coeff)) +
  geom_col() +
  labs(
    x = "Location",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1950 - 2025"
  )
ggplot(df_old_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Location",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1950 - 1987"
  )
ggplot(df_new_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Location",
    y = "Spearman's Correlation Coefficent",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1988 - 2025"
  )
ggplot(df_combined_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Location",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for 1950 - 2025"
  )
ggplot(df_berlin_pearson, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Berlin"
  )
ggplot(df_brussels_pearson, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Brussels"
  )
ggplot(df_malaga_pearson, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Malaga"
  )
ggplot(df_exeter_pearson, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Pearson Correlation Coefficient",
    title = "Pearson Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Exeter"
  )
ggplot(df_berlin_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Berlin"
  )
ggplot(df_brussels_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Brussels"
  )
ggplot(df_malaga_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Malaga"
  )
ggplot(df_exeter_spearman, aes(x = group, y = coeff)) +
  geom_col()+
  labs(
    x = "Time Period",
    y = "Spearman's Correlation Coefficient",
    title = "Spearman's Correlation Coefficient for Total Precipitation vs. 2m Temperature",
    subtitle = "Bar Chart to compare the different pearson correlation coefficients 
for Exeter"
  )

