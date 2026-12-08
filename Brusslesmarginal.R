library(ncdf4)
library(tidyverse)

# TEMPERATURE #
# open file 
nc <- nc_open("ERA5temp2m.nc")


# read data 
temperature_K <- ncvar_get(nc, "t2m")
longitude     <- ncvar_get(nc, "longitude")
latitude      <- ncvar_get(nc, "latitude")
time          <- ncvar_get(nc, "valid_time")   # not "time"
nc_close(nc)

# Brussels long and lat coordinates
brus_lon <- 4.35
brus_lat <- 50.8

# Find closets long and lat to data set 
i <- which.min(abs(longitude - brus_lon))
j <- which.min(abs(latitude  - brus_lat))
# extract coordinates
longitude[i]; latitude[j] 

brussels <- tibble(
  date = as.POSIXct(time, origin = "1970-01-01", tz = "UTC"),
  # temperature in degrees 
  temp = temperature_K[i, j, ] - 273.15
)

# yearly average 
brussels_jja <- tibble(
  year = 1940:2026,
  temp = colMeans(matrix(brussels$temp, nrow = 3))
)

ggplot(brussels_jja, aes(x = temp)) +
  geom_histogram(bins = 15, fill = "red4", colour = "white") +
  labs(x = "Mean summer-month temperature (°C)", y = "Count",
       title = "Monthly mean 2m temperature for JJA, Brussles")

loglik_norm <- function(p, y) {
  # Computes the log-likelihood for an iid normal model
  -length(y) * log(p[2]) - sum((y - p[1])^2) / (2 * p[2]^2)
}

y <- brussels_jja$temp
# use optim to compute the mle with sensible starting values 
fitnorm <- optim(c(mean(y), sd(y)), loglik_norm,
             control = list(fnscale = -1), y = y)

mu_hat    <- fitnorm$par[1]
sigma_hat <- fitnorm$par[2]

ggplot(brussels_jja, aes(x = temp)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "red4", colour = "white") +
  stat_function(fun = dnorm,
                args = list(mean = mu_hat, sd = sigma_hat),
                linewidth = 1) +
  labs(x = "JJA mean temperature (°C)", y = "Count",
       title = "JJA mean temperature, Brussels, with fitted normal") +
  theme(plot.title = element_text(size = 12, hjust=0.5))

# standardised residuals = (actual - prediction) / estimated SD
brussels_jja$z <- (brussels_jja$temp - mu_hat) / sigma_hat

plot1 = ggplot(data = brussels_jja, mapping = aes(sample = z)) +
  geom_qq(colour = "red4") + geom_qq_line() +
  labs(x = "Theoretical N(0,1) quantiles", y = "Standardised residuals", title= 
         "Normal QQ plot, Brussels JJA mean temperature") +
  theme(plot.title = element_text(size = 12, hjust=0.5))

# PRECIPITATION # 
# open file 
nc <- nc_open("ERA5Tp.nc")

# read data 
precip <- ncvar_get(nc, "tp")
longitude2     <- ncvar_get(nc, "longitude")
latitude2      <- ncvar_get(nc, "latitude")
time2          <- ncvar_get(nc, "valid_time")   # not "time"
nc_close(nc)


# Find closets long and lat to data set 
i <- which.min(abs(longitude2 - brus_lon))
j <- which.min(abs(latitude2  - brus_lat))
# extract coordinates
longitude2[i]; latitude2[j] 

brussels_tp <- tibble(
  date2 = as.POSIXct(time2, origin = "1970-01-01", tz = "UTC"),
  # precipitation in mm per month 
  tp = precip[i, j, ] * 1000 * rep(c(30, 31, 31), times = 87)
)

# yearly Sum 
brussels_jja_tp <- tibble(
  year = 1940:2026,
  tp = colSums(matrix(brussels_tp$tp, nrow = 3))
)


ggplot(brussels_jja_tp, aes(x = tp)) +
  geom_histogram(bins = 15, fill = "azure4", colour = "white") +
  labs(x = "Total summer-month precipitation (mm)", y = "Count",
       title = "Total precipiation for JJA, Brussles") + 
  theme(plot.title = element_text(size = 12, hjust=0.5))
  


loglik_gamma <- function(p, y){
  # Computes the log-likelihood for an iid gamma model, p = (shape, rate)
  if (p[1] <= 0 || p[2] <= 0) {
    return(-1e20)
  }
  n <- length(y)
  n * p[1] * log(p[2]) - n * lgamma(p[1]) +
    (p[1] - 1) * sum(log(y)) - p[2] * sum(y)
}

# y = one total JJA rainfall per year
y <- brussels_jja_tp$tp 
# use optim to compute the mle with sensible starting values 
fitgam <- optim(c(mean(y)^2 / var(y), mean(y) / var(y)), loglik_gamma,
             control = list(fnscale = -1), y = y)

alpha_hat    <- fitgam$par[1]
beta_hat <- fitgam$par[2]

ggplot(brussels_jja_tp, aes(x = tp)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "dodgerblue4", colour = "white") +
  stat_function(fun = dgamma,
                args = list(shape = alpha_hat, rate = beta_hat),
                linewidth = 1) +
  labs(x = "Total precipitation (mm)", y = "Count",
       title = "Total JJA precipitation, Brussels, with fitted gamma") + 
  theme(plot.title = element_text(size = 12, hjust=0.5))

ggplot(brussels_jja_tp, aes(sample = tp)) +
  geom_qq(distribution = qgamma,
          dparams = list(shape = fitgam$par[1], rate = fitgam$par[2]), 
          colour = "dodgerblue4") +
  geom_abline(intercept = 0, slope = 1) +
  labs(x = "Theoretical gamma quantiles (mm)", y = "Observed JJA precipitation (mm)",
       title = "Gamma QQ plot, Brussels JJA precipitation") + 
  theme(plot.title = element_text(size = 12, hjust=0.5))

brussels_both <- tibble(
  year   = 1940:2026,
  temp   = brussels_jja$temp,
  precip = brussels_jja_tp$tp
)

# extreme value mixture modelling 
library(evmix)

# bulk normal and tails GPD
# define threshold 

temp  <- brussels_jja$temp
u1 <- quantile(temp, 0.7)
u2 <- quantile(temp, 0.90)
u3 <- quantile(temp, 0.80)

fit.new1 <- fnormgpd(temp, useq = u2, fixedu = TRUE) # 90th 
fit.new <- fnormgpd(temp, useq = u1, fixedu = TRUE) # 70th
fit.new2 <- fnormgpd(temp, useq = u3, fixedu = TRUE) # 80th 

sum(temp > fit.new1$u)   # 90th percentile
sum(temp > fit.new2$u)   # 80th percentile
sum(temp > fit.new$u)    # 70th percentile

normgpd <- ggplot(brussels_jja, aes(x = temp)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "red4", colour = "white") + 
  stat_function(fun = dnorm,
                args = list(mean = mu_hat, sd = sigma_hat),
                linewidth = 1) + 
  stat_function(fun = dnormgpd, 
                args = list(nmean = fit.new2$nmean, nsd = fit.new2$nsd,
                            u = fit.new2$u, sigma = fit.new2$sigmau, 
                            xi = fit.new2$xi, phiu = TRUE), 
                linewidth = 1, linetype = "dotted") + 
  labs(x = "JJA mean temperature (°C)", y = "Density",
       title = "JJA mean temperature, Brussels: normal bulk with GPD tails") + 
  theme(plot.title = element_text(size = 12, hjust=0.5))

#upper bound 
fit.new2$u - (fit.new2$sigmau/fit.new2$xi)

1 / pnorm(temp, mu_hat, sigma_hat, lower.tail = FALSE)
1 / pnormgpd(temp, nmean = fit.new2$nmean, 
             nsd = fit.new2$nsd, 
             u = fit.new2$u, 
             sigmau = fit.new2$sigmau, 
             xi = fit.new2$xi, 
             phiu = TRUE, lower.tail = FALSE)

rp <- data.frame(
  year      = brussels_jja$year,
  temp      = temp,
  rp_normal = 1 / pnorm(temp, mu_hat, sigma_hat, lower.tail = FALSE),
  rp_gpd    = 1 / pnormgpd(temp, nmean = fit.new2$nmean, nsd = fit.new2$nsd,
                           u = fit.new2$u, sigmau = fit.new2$sigmau,
                           xi = fit.new2$xi, phiu = TRUE, lower.tail = FALSE)
)

# hottest first
rp <- rp[order(-rp$temp), ]  
head(rp, 10)

year <- brussels_jja$year

ggplot(data = brussels_jja, mapping = aes(x = year, 
                                          y = temp) ) + 
  geom_point() + 
  stat_smooth(method = "lm") + 
  labs(x = "Year 1940-2026", y = "JJA mean temperature (°C)",
       title = "Year vs mean summer temperature with fitted simple linear regression") +
  theme(plot.title = element_text(size = 12, hjust=0.5))
# p val for linear regression model 
warmingfit <- lm(temp~year)
summary(warmingfit)

# QQ-plot for mixture model 

brussels_jja$z_gpd <- qnorm(pnormgpd(temp, 
                                     nmean = fit.new2$nmean, 
                                     nsd = fit.new2$nsd, 
                                     u = fit.new2$u, 
                                     sigmau = fit.new2$sigmau, 
                                     xi = fit.new2$xi, 
                                     phiu = TRUE))


plot2 <- ggplot(data = brussels_jja, mapping = aes(sample = z_gpd)) +
  geom_qq(colour = "red4") + geom_qq_line() + 
  labs(x = "Theoretical N(0,1) quantiles", y = "Transformed residuals",
          title = "Normal + GPD QQ plot, Brussels JJA mean temperature") + 
  theme(plot.title = element_text(size = 12, hjust=0.5))
  





