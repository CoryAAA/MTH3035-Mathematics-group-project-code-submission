#### Installation and Libraries ####
install.packages("ncdf4")
library(terra)
library(lubridate)
library(ggplot2)
library(ncdf4)

#### Downloading the data into R ####
#temp_historical
nc_5 <- nc_open("tas_Amon_EC-Earth3-CC_historical_r1i1p1f1_gr_19500616-20140816.nc") 
#precipitation_historical
nc_6 <- nc_open("pr_Amon_EC-Earth3-CC_historical_r1i1p1f1_gr_19500616-20140816.nc")
#temp_future_model
nc_7 <- nc_open("tas_Amon_EC-Earth3-CC_ssp585_r1i1p1f1_gr_20500616-20990816.nc")
#precipitation_future_model
nc_8 <- nc_open("pr_Amon_EC-Earth3-CC_ssp585_r1i1p1f1_gr_20500616-20990816.nc")

ncatt_get(nc_8,"time","units")$value
ncatt_get(nc_8,0,"frequency")
ncvar_get(nc_8,"time")[1:5]
####Assigning Variables for Longitude and Latitude####
longitude_5 <- ncvar_get(nc_5, "lon")
latitude_5 <- ncvar_get(nc_5, "lat")
longitude_6 <- ncvar_get(nc_6, "lon")
latitude_6 <- ncvar_get(nc_6, "lat")
longitude_7 <- ncvar_get(nc_7, "lon")
latitude_7 <- ncvar_get(nc_7, "lat")
longitude_8 <- ncvar_get(nc_8, "lon")
latitude_8 <- ncvar_get(nc_8, "lat")

####Assigning Variables for Temperature####
temperature_past <- ncvar_get(nc_5, "tas")
temperature_future_ssp5 <- ncvar_get(nc_7, "tas")

####LONGITUDE,LATITUDE
temp_past_berlin<-temperature_past[55,27,]
temp_past_brussels<-temperature_past[42,25,]
temp_past_malaga<-temperature_past[30,5,]
temp_past_exeter<-temperature_past[31,25,]
temp_past_bourges<-temperature_past[39,20,]
temp_past_szeged<-temperature_past[65,19,]
temp_future_ssp5_berlin<-temperature_future_ssp5[55,27,]
temp_future_ssp5_brussels<-temperature_future_ssp5[42,25,]
temp_future_ssp5_malaga<-temperature_future_ssp5[30,5,]
temp_future_ssp5_exeter<-temperature_future_ssp5[31,25,]
temp_future_ssp5_bourges<-temperature_future_ssp5[39,20,]
temp_future_ssp5_szeged<-temperature_future_ssp5[65,19,]
##Converting to Degrees
temp_past_berlin_<- temp_past_berlin - 273
temp_past_brussels<-temp_past_brussels - 273
temp_past_malaga<-temp_past_malaga - 273
temp_past_exeter<-temp_past_exeter - 273
temp_past_bourges<-temp_past_bourges - 273
temp_past_szeged<-temp_past_szeged - 273
temp_future_ssp5_berlin<-temp_future_ssp5_berlin - 273
temp_future_ssp5_brussels<-temp_future_ssp5_brussels - 273
temp_future_ssp5_malaga<-temp_future_ssp5_malaga - 273
temp_future_ssp5_exeter<-temp_future_ssp5_exeter - 273
temp_future_ssp5_bourges<-temp_future_ssp5_bourges - 273
temp_future_ssp5_szeged<-temp_future_ssp5_szeged - 273
#### Assigning Variables for Precipitation ####
precipitation_past <- ncvar_get(nc_6, "pr") 
precipitation_future_ssp5 <- ncvar_get(nc_8, "pr")

precip_past_berlin<-precipitation_past[55,27,]
precip_past_brussels<-precipitation_past[42,25,]
precip_past_malaga<-precipitation_past[30,5,]
precip_past_exeter<-precipitation_past[31,25,]
precip_past_bourges<-precipitation_past[39,20,]
precip_past_szeged<-precipitation_past[65,19,]
precip_future_ssp5_berlin<-precipitation_future_ssp5[55,27,]
precip_future_ssp5_brussels<-precipitation_future_ssp5[42,25,]
precip_future_ssp5_malaga<-precipitation_future_ssp5[30,5,]
precip_future_ssp5_exeter<-precipitation_future_ssp5[31,25,]
precip_future_ssp5_bourges<-precipitation_future_ssp5[39,20,]
precip_future_ssp5_szeged<-precipitation_future_ssp5[65,19,]

#### Assigning Variables for The Spearman's Rank ####
x_berlin_past<-temp_past_berlin
y_berlin_past<-precip_past_berlin
x_brussels_past<-temp_past_brussels
y_brussels_past<-precip_past_brussels
x_malaga_past<-temp_past_malaga
y_malaga_past<-precip_past_malaga
x_exeter_past<-temp_past_exeter
y_exeter_past<-precip_past_exeter
x_bourges_past<-temp_past_bourges
y_bourges_past<-precip_past_bourges
x_szeged_past<-temp_past_szeged
y_szeged_past<-precip_past_szeged

x_berlin_future_ssp5<-temp_future_ssp5_berlin
y_berlin_future_ssp5<-precip_future_ssp5_berlin
x_brussels_future_ssp5<-temp_future_ssp5_brussels
y_brussels_future_ssp5<-precip_future_ssp5_brussels
x_malaga_future_ssp5<-temp_future_ssp5_malaga
y_malaga_future_ssp5<-precip_future_ssp5_malaga
x_exeter_future_ssp5<-temp_future_ssp5_exeter
y_exeter_future_ssp5<-precip_future_ssp5_exeter
x_bourges_future_ssp5<-temp_future_ssp5_bourges
y_bourges_future_ssp5<-precip_future_ssp5_bourges
x_szeged_future_ssp5<-temp_future_ssp5_szeged
y_szeged_future_ssp5<-precip_future_ssp5_szeged


#### Berlin Past####
ggplot(
) + geom_point(aes(x = x_berlin_past, y = y_berlin_past), size = 2)
m1_berlin_past <- lm(y_berlin_past ~ x_berlin_past)
ggplot() + geom_point(aes(x = x_berlin_past, y = y_berlin_past), size = 2) +
  geom_abline(intercept = coef(m1_berlin_past)[1], slope = coef(m1_berlin_past)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C)",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Berlin 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_berlin_past<-cor(x_berlin_past, y_berlin_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_berlin_past), y = rank(y_berlin_past)), size = 2)
m2_berlin_past <- lm(rank(y_berlin_past) ~ rank(x_berlin_past))
ggplot() + geom_point(aes(x = rank(x_berlin_past), y = rank(y_berlin_past)), size = 2) +
  geom_abline(intercept = coef(m2_berlin_past)[1], slope = coef(m2_berlin_past)[2], col = 2) +
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Berlin 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_berlin_past<-cor(rank(x_berlin_past), rank(y_berlin_past)) # Spearman's sample rank correlation coefficient
cor(x_berlin_past, y_berlin_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Berlin future_ssp5####
ggplot() + geom_point(aes(x = x_berlin_future_ssp5, y = y_berlin_future_ssp5), size = 2)
m1_berlin_future_ssp5 <- lm(y_berlin_future_ssp5 ~ x_berlin_future_ssp5)
ggplot() + geom_point(aes(x = x_berlin_future_ssp5, y = y_berlin_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_berlin_future_ssp5)[1], slope = coef(m1_berlin_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Berlin 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_berlin_future_ssp5<-cor(x_berlin_future_ssp5, y_berlin_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_berlin_future_ssp5), y = rank(y_berlin_future_ssp5)), size = 2)
m2_berlin_future_ssp5 <- lm(rank(y_berlin_future_ssp5) ~ rank(x_berlin_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_berlin_future_ssp5), y = rank(y_berlin_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_berlin_future_ssp5)[1], slope = coef(m2_berlin_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Berlin 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_berlin_future_ssp5<-cor(rank(x_berlin_future_ssp5), rank(y_berlin_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_berlin_future_ssp5, y_berlin_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Brussels past####
ggplot() + geom_point(aes(x = x_brussels_past, y = y_brussels_past), size = 2)
m1_brussels_past <- lm(y_brussels_past ~ x_brussels_past)
ggplot() + geom_point(aes(x = x_brussels_past, y = y_brussels_past), size = 2) +
  geom_abline(intercept = coef(m1_brussels_past)[1], slope = coef(m1_brussels_past)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Brussels 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_brussels_past<-cor(x_brussels_past, y_brussels_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_brussels_past), y = rank(y_brussels_past)), size = 2)
m2_brussels_past <- lm(rank(y_brussels_past) ~ rank(x_brussels_past))
ggplot() + geom_point(aes(x = rank(x_brussels_past), y = rank(y_brussels_past)), size = 2) +
  geom_abline(intercept = coef(m2_brussels_past)[1], slope = coef(m2_brussels_past)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Brussels 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_brussels_past<-cor(rank(x_brussels_past), rank(y_brussels_past)) # Spearman's sample rank correlation coefficient
cor(x_brussels_past, y_brussels_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Brussels future_ssp5####
ggplot() + geom_point(aes(x = x_brussels_future_ssp5, y = y_brussels_future_ssp5), size = 2)
m1_brussels_future_ssp5 <- lm(y_brussels_future_ssp5 ~ x_brussels_future_ssp5)
ggplot() + geom_point(aes(x = x_brussels_future_ssp5, y = y_brussels_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_brussels_future_ssp5)[1], slope = coef(m1_brussels_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Brussels 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_brussels_future_ssp5<-cor(x_brussels_future_ssp5, y_brussels_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_brussels_future_ssp5), y = rank(y_brussels_future_ssp5)), size = 2)
m2_brussels_future_ssp5 <- lm(rank(y_brussels_future_ssp5) ~ rank(x_brussels_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_brussels_future_ssp5), y = rank(y_brussels_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_brussels_future_ssp5)[1], slope = coef(m2_brussels_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Brussels 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_brussels_future_ssp5<-cor(rank(x_brussels_future_ssp5), rank(y_brussels_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_brussels_future_ssp5, y_brussels_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Malaga past####
ggplot() + geom_point(aes(x = x_malaga_past, y = y_malaga_past), size = 2)
m1_malaga_past <- lm(y_malaga_past ~ x_malaga_past)
ggplot() + geom_point(aes(x = x_malaga_past, y = y_malaga_past), size = 2) +
  geom_abline(intercept = coef(m1_malaga_past)[1], slope = coef(m1_malaga_past)[2], col = 2)  +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Malaga 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_malaga_past<-cor(x_malaga_past, y_malaga_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_malaga_past), y = rank(y_malaga_past)), size = 2)
m2_malaga_past <- lm(rank(y_malaga_past) ~ rank(x_malaga_past))
ggplot() + geom_point(aes(x = rank(x_malaga_past), y = rank(y_malaga_past)), size = 2) +
  geom_abline(intercept = coef(m2_malaga_past)[1], slope = coef(m2_malaga_past)[2], col = 2) +
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Malaga 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_malaga_past<-cor(rank(x_malaga_past), rank(y_malaga_past)) # Spearman's sample rank correlation coefficient
cor(x_malaga_past, y_malaga_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Malaga future_ssp5####
ggplot() + geom_point(aes(x = x_malaga_future_ssp5, y = y_malaga_future_ssp5), size = 2)
m1_malaga_future_ssp5 <- lm(y_malaga_future_ssp5 ~ x_malaga_future_ssp5)
ggplot() + geom_point(aes(x = x_malaga_future_ssp5, y = y_malaga_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_malaga_future_ssp5)[1], slope = coef(m1_malaga_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Malaga 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_malaga_future_ssp5<-cor(x_malaga_future_ssp5, y_malaga_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_malaga_future_ssp5), y = rank(y_malaga_future_ssp5)), size = 2)
m2_malaga_future_ssp5 <- lm(rank(y_malaga_future_ssp5) ~ rank(x_malaga_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_malaga_future_ssp5), y = rank(y_malaga_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_malaga_future_ssp5)[1], slope = coef(m2_malaga_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Malaga 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_malaga_future_ssp5<-cor(rank(x_malaga_future_ssp5), rank(y_malaga_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_malaga_future_ssp5, y_malaga_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method
#### Exeter past####
ggplot() + geom_point(aes(x = x_exeter_past, y = y_exeter_past), size = 2)
m1_exeter_past <- lm(y_exeter_past ~ x_exeter_past)
ggplot() + geom_point(aes(x = x_exeter_past, y = y_exeter_past), size = 2) +
  geom_abline(intercept = coef(m1_exeter_past)[1], slope = coef(m1_exeter_past)[2], col = 2)+
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Exeter 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_exeter_past<-cor(x_exeter_past, y_exeter_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_exeter_past), y = rank(y_exeter_past)), size = 2)
m2_exeter_past <- lm(rank(y_exeter_past) ~ rank(x_exeter_past))
ggplot() + geom_point(aes(x = rank(x_exeter_past), y = rank(y_exeter_past)), size = 2) +
  geom_abline(intercept = coef(m2_exeter_past)[1], slope = coef(m2_exeter_past)[2], col = 2)  +
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Exeter 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_exeter_past<-cor(rank(x_exeter_past), rank(y_exeter_past)) # Spearman's sample rank correlation coefficient
cor(x_exeter_past, y_exeter_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Exeter future_ssp5####
ggplot() + geom_point(aes(x = x_exeter_future_ssp5, y = y_exeter_future_ssp5), size = 2)
m1_exeter_future_ssp5 <- lm(y_exeter_future_ssp5 ~ x_exeter_future_ssp5)
ggplot() + geom_point(aes(x = x_exeter_future_ssp5, y = y_exeter_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_exeter_future_ssp5)[1], slope = coef(m1_exeter_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Exeter 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_exeter_future_ssp5<-cor(x_exeter_future_ssp5, y_exeter_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_exeter_future_ssp5), y = rank(y_exeter_future_ssp5)), size = 2)
m2_exeter_future_ssp5 <- lm(rank(y_exeter_future_ssp5) ~ rank(x_exeter_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_brussels_future_ssp5), y = rank(y_exeter_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_exeter_future_ssp5)[1], slope = coef(m2_exeter_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Exeter 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_exeter_future_ssp5<-cor(rank(x_exeter_future_ssp5), rank(y_exeter_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_exeter_future_ssp5, y_exeter_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Bourges past####
ggplot() + geom_point(aes(x = x_bourges_past, y = y_bourges_past), size = 2)
m1_bourges_past <- lm(y_bourges_past ~ x_bourges_past)
ggplot() + geom_point(aes(x = x_bourges_past, y = y_bourges_past), size = 2) +
  geom_abline(intercept = coef(m1_bourges_past)[1], slope = coef(m1_bourges_past)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Bourges 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_bourges_past<-cor(x_bourges_past, y_bourges_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_bourges_past), y = rank(y_bourges_past)), size = 2)
m2_bourges_past <- lm(rank(y_bourges_past) ~ rank(x_bourges_past))
ggplot() + geom_point(aes(x = rank(x_bourges_past), y = rank(y_bourges_past)), size = 2) +
  geom_abline(intercept = coef(m2_bourges_past)[1], slope = coef(m2_bourges_past)[2], col = 2) +
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Bourges 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_bourges_past<-cor(rank(x_bourges_past), rank(y_bourges_past)) # Spearman's sample rank correlation coefficient
cor(x_bourges_past, y_bourges_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Bourges future_ssp5####
ggplot() + geom_point(aes(x = x_bourges_future_ssp5, y = y_bourges_future_ssp5), size = 2)
m1_bourges_future_ssp5 <- lm(y_bourges_future_ssp5 ~ x_bourges_future_ssp5)
ggplot() + geom_point(aes(x = x_bourges_future_ssp5, y = y_bourges_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_bourges_future_ssp5)[1], slope = coef(m1_bourges_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Bourges 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_bourges_future_ssp5<-cor(x_bourges_future_ssp5, y_bourges_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_bourges_future_ssp5), y = rank(y_bourges_future_ssp5)), size = 2)
m2_bourges_future_ssp5 <- lm(rank(y_bourges_future_ssp5) ~ rank(x_bourges_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_bourges_future_ssp5), y = rank(y_bourges_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_bourges_future_ssp5)[1], slope = coef(m2_bourges_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Bourges 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_bourges_future_ssp5<-cor(rank(x_bourges_future_ssp5), rank(y_bourges_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_bourges_future_ssp5, y_bourges_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Szeged past####
ggplot() + geom_point(aes(x = x_szeged_past, y = y_szeged_past), size = 2)
m1_szeged_past <- lm(y_szeged_past ~ x_szeged_past)
ggplot() + geom_point(aes(x = x_szeged_past, y = y_szeged_past), size = 2) +
  geom_abline(intercept = coef(m1_szeged_past)[1], slope = coef(m1_szeged_past)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Szeged 1950 - 2014 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_szeged_past<-cor(x_szeged_past, y_szeged_past) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_szeged_past), y = rank(y_szeged_past)), size = 2)
m2_szeged_past <- lm(rank(y_szeged_past) ~ rank(x_szeged_past))
ggplot() + geom_point(aes(x = rank(x_szeged_past), y = rank(y_szeged_past)), size = 2) +
  geom_abline(intercept = coef(m2_szeged_past)[1], slope = coef(m2_szeged_past)[2], col = 2) +
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Szeged 1950 - 2014 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_szeged_past<-cor(rank(x_szeged_past), rank(y_szeged_past)) # Spearman's sample rank correlation coefficient
cor(x_szeged_past, y_szeged_past, method = "spearman") # Spearman's sample rank correlation coefficient alternative method

#### Szeged future_ssp5####
ggplot() + geom_point(aes(x = x_szeged_future_ssp5, y = y_szeged_future_ssp5), size = 2)
m1_szeged_future_ssp5 <- lm(y_szeged_future_ssp5 ~ x_szeged_future_ssp5)
ggplot() + geom_point(aes(x = x_szeged_future_ssp5, y = y_szeged_future_ssp5), size = 2) +
  geom_abline(intercept = coef(m1_szeged_future_ssp5)[1], slope = coef(m1_szeged_future_ssp5)[2], col = 2) +
  labs(
    x = "Near-Surface air temperature (°C) ",
    y = "Precipitation (kg m-2 s-1)",
    title = "Precipitation vs. Near-Surface air temperature (°C)",
    subtitle = "Scatter plot for Szeged 2050 - 2099 with a simple linear 
regression of Precipitation and Temperature"
  )
Pearson_correlation_coefficient_szeged_future_ssp5<-cor(x_szeged_future_ssp5, y_szeged_future_ssp5) # Pearson's correlation coefficient
ggplot() + geom_point(aes(x = rank(x_szeged_future_ssp5), y = rank(y_szeged_future_ssp5)), size = 2)
m2_szeged_future_ssp5 <- lm(rank(y_szeged_future_ssp5) ~ rank(x_szeged_future_ssp5))
ggplot() + geom_point(aes(x = rank(x_szeged_future_ssp5), y = rank(y_szeged_future_ssp5)), size = 2) +
  geom_abline(intercept = coef(m2_szeged_future_ssp5)[1], slope = coef(m2_szeged_future_ssp5)[2], col = 2)+
  labs(
    x = "Rank [Near-Surface air temperature (°C)]",
    y = "Rank[Precipitation (kg m-2 s-1)]",
    title = "Rank [Precipitation] vs. Rank [Near-Surface air temperature (°C)]",
    subtitle = "Scatter plot for Szeged 2050 - 2099 with a simple linear 
regression of the rank of Precipitation and Temperature"
  )
Spearman_correlation_coefficient_szeged_future_ssp5<-cor(rank(x_szeged_future_ssp5), rank(y_szeged_future_ssp5)) # Spearman's sample rank correlation coefficient
cor(x_szeged_future_ssp5, y_szeged_future_ssp5, method = "spearman") # Spearman's sample rank correlation coefficient alternative method
#### Data Frames ####
df_past_pearson <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                             coeff = c(Pearson_correlation_coefficient_berlin_past, Pearson_correlation_coefficient_brussels_past, Pearson_correlation_coefficient_malaga_past,Pearson_correlation_coefficient_exeter_past,Pearson_correlation_coefficient_bourges_past,Pearson_correlation_coefficient_szeged_past))
df_future_ssp5_pearson <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                             coeff = c(Pearson_correlation_coefficient_berlin_future_ssp5, Pearson_correlation_coefficient_brussels_future_ssp5, Pearson_correlation_coefficient_malaga_future_ssp5,Pearson_correlation_coefficient_exeter_future_ssp5,Pearson_correlation_coefficient_bourges_future_ssp5,Pearson_correlation_coefficient_szeged_future_ssp5))
df_past_spearman <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                              coeff = c(Spearman_correlation_coefficient_berlin_past, Spearman_correlation_coefficient_brussels_past, Spearman_correlation_coefficient_malaga_past,Spearman_correlation_coefficient_exeter_past,Spearman_correlation_coefficient_bourges_past,Spearman_correlation_coefficient_szeged_past))
df_future_ssp5_spearman <- data.frame(group = c("Berlin", "Brussels", "Malaga","Exeter","Bourges","Szeged"),
                              coeff = c(Spearman_correlation_coefficient_berlin_future_ssp5, Spearman_correlation_coefficient_brussels_future_ssp5, Spearman_correlation_coefficient_malaga_future_ssp5,Spearman_correlation_coefficient_exeter_future_ssp5,Spearman_correlation_coefficient_bourges_future_ssp5,Spearman_correlation_coefficient_szeged_future_ssp5))
df_berlin_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                              coeff = c(Pearson_correlation_coefficient_berlin_past,Pearson_correlation_coefficient_berlin_future_ssp5))
df_brussels_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                                coeff = c(Pearson_correlation_coefficient_brussels_past,Pearson_correlation_coefficient_brussels_future_ssp5))
df_malaga_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                              coeff = c(Pearson_correlation_coefficient_malaga_past,Pearson_correlation_coefficient_malaga_future_ssp5))
df_exeter_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                              coeff = c(Pearson_correlation_coefficient_exeter_past,Pearson_correlation_coefficient_exeter_future_ssp5))
df_bourges_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                               coeff = c(Pearson_correlation_coefficient_bourges_past,Pearson_correlation_coefficient_bourges_future_ssp5))
df_szeged_pearson<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                              coeff = c(Pearson_correlation_coefficient_szeged_past,Pearson_correlation_coefficient_szeged_future_ssp5))
df_berlin_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                               coeff = c(Spearman_correlation_coefficient_berlin_past,Spearman_correlation_coefficient_berlin_future_ssp5))
df_brussels_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                                 coeff = c(Spearman_correlation_coefficient_brussels_past,Spearman_correlation_coefficient_brussels_future_ssp5))
df_malaga_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                               coeff = c(Spearman_correlation_coefficient_malaga_past,Spearman_correlation_coefficient_malaga_future_ssp5))
df_exeter_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                               coeff = c(Spearman_correlation_coefficient_exeter_past,Spearman_correlation_coefficient_exeter_future_ssp5))
df_bourges_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                                coeff = c(Spearman_correlation_coefficient_bourges_past,Spearman_correlation_coefficient_bourges_future_ssp5))
df_szeged_spearman<-data.frame(group = c("1950 - 2014","2050 - 2099"),
                               coeff = c(Spearman_correlation_coefficient_szeged_past,Spearman_correlation_coefficient_szeged_future_ssp5))

