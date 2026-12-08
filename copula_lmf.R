# =====================================================================
# STEP B: LMF and joint return periods from COPULAS (RStudio)
#
# Needs summer_data.csv (columns: year, lat, lon, temp, precip) in the same folder.
# In RStudio: Session > Set Working Directory > To Source File Location, then click Source.
# First time only:  install.packages("VineCopula")
#
# Outputs:
#   copula_results_region.csv  region-average series: copula family, Kendall's tau,
#                              P(hot and dry), LMF, return periods, bootstrap 95% CIs
#   copula_results_cells.csv   the same for every grid cell (for maps)
#
# ORIENTATION:
#   u = pseudo-observation of temperature  (high u = hot)
#   v = pseudo-observation of rainfall     (low v  = dry)
#   P(hot and dry) = P(u > 0.9, v < 0.1) = 0.1 - C(0.9, 0.1)
#   If their copula was fitted to (u, 1 - v), i.e. temperature against -rainfall as in
#   Zscheischler and Seneviratne (2017), use C(0.9, 0.9) - 0.8 (see guide).
# =====================================================================
library(VineCopula)
set.seed(2026)

STUDY_BOX <- list(lat_min = 36, lat_max = 60, lon_min = -10, lon_max = 15)
PERIODS   <- list("1950-1987" = c(1950, 1987), "1988-2026" = c(1988, 2026),
                  "1950-2026" = c(1950, 2026))
P_HOT  <- 0.10        # hot = top 10% of temperature
P_DRY  <- 0.10        # dry = bottom 10% of summer rainfall
N_BOOT <- 500         # bootstrap repeats for the region (cells are not bootstrapped)
# Families: Gaussian, Clayton, Gumbel, Frank, Joe and their rotations.
# 90 and 270 degree rotations (2x, 3x) allow NEGATIVE dependence (hot with low rainfall).
FAMILIES <- c(1, 3, 4, 5, 6, 13, 14, 16, 23, 24, 26, 33, 34, 36)

dat <- read.csv("summer_data.csv")
dat <- subset(dat, lat >= STUDY_BOX$lat_min & lat <= STUDY_BOX$lat_max &
                   lon >= STUDY_BOX$lon_min & lon <= STUDY_BOX$lon_max)

pobs <- function(x) rank(x, ties.method = "random") / (length(x) + 1)

joint_numbers <- function(fit) {
  p_and <- P_DRY - BiCopCDF(1 - P_HOT, P_DRY, obj = fit)   # P(u > 0.9, v < 0.1)
  p_or  <- P_HOT + P_DRY - p_and
  c(p_and = p_and, lmf = p_and / (P_HOT * P_DRY),
    T_and = 1 / p_and, T_or = 1 / p_or)
}

fit_one <- function(temp, precip) {
  u <- pobs(temp); v <- pobs(precip)
  fit <- BiCopSelect(u, v, familyset = FAMILIES, selectioncrit = "AIC")
  c(list(family = fit$familyname, family_code = fit$family,
         par = fit$par, par2 = fit$par2, tau = fit$tau, AIC = fit$AIC,
         tau_empirical = cor(temp, precip, method = "kendall")),
    as.list(joint_numbers(fit)), list(fit = fit))
}

# ---------------------------------------------------------------- 1. region-average series
reg <- aggregate(cbind(temp, precip) ~ year, data = dat, FUN = mean)
region_rows <- list()
for (pname in names(PERIODS)) {
  yr  <- PERIODS[[pname]]
  sub <- subset(reg, year >= yr[1] & year <= yr[2])
  res <- fit_one(sub$temp, sub$precip)

  # Bootstrap: resample summers, re-rank, refit the SAME family, recompute numbers
  boot <- replicate(N_BOOT, {
    i <- sample(nrow(sub), replace = TRUE)
    u <- pobs(sub$temp[i]); v <- pobs(sub$precip[i])
    out <- tryCatch({
      f <- BiCopEst(u, v, family = res$family_code, method = "mle")
      joint_numbers(f)
    }, error = function(e) c(p_and = NA, lmf = NA, T_and = NA, T_or = NA))
    out
  })
  ci <- function(name) quantile(boot[name, ], c(0.025, 0.975), na.rm = TRUE)

  # Optional goodness-of-fit test (slow; comment out if it takes too long)
  gof_p <- tryCatch(BiCopGofTest(pobs(sub$temp), pobs(sub$precip), family = res$family_code,
                                 method = "kendall", B = 200)$p.value.CvM,
                    error = function(e) NA)

  region_rows[[pname]] <- data.frame(
    period = pname, n = nrow(sub), family = res$family, tau = res$tau,
    tau_empirical = res$tau_empirical, AIC = res$AIC,
    p_and = res$p_and, lmf = res$lmf,
    lmf_lo95 = ci("lmf")[1], lmf_hi95 = ci("lmf")[2],
    T_and_years = res$T_and, T_and_lo95 = ci("T_and")[1], T_and_hi95 = ci("T_and")[2],
    T_or_years = res$T_or, gof_p_value = gof_p, row.names = NULL)
  cat(sprintf("%s: %s copula, tau = %.2f, LMF = %.2f (95%% CI %.2f to %.2f), T_and = %.0f years\n",
              pname, res$family, res$tau, res$lmf, ci("lmf")[1], ci("lmf")[2], res$T_and))
}
region_out <- do.call(rbind, region_rows)
write.csv(region_out, "copula_results_region.csv", row.names = FALSE)

# ---------------------------------------------------------------- 2. every grid cell
cells <- unique(dat[, c("lat", "lon")])
cat("Fitting", nrow(cells), "cells x", length(PERIODS), "periods - this can take a few minutes\n")
cell_rows <- list(); k <- 0
for (j in seq_len(nrow(cells))) {
  one <- subset(dat, lat == cells$lat[j] & lon == cells$lon[j])
  for (pname in names(PERIODS)) {
    yr  <- PERIODS[[pname]]
    sub <- subset(one, year >= yr[1] & year <= yr[2])
    res <- tryCatch(fit_one(sub$temp, sub$precip), error = function(e) NULL)
    if (is.null(res)) next
    k <- k + 1
    cell_rows[[k]] <- data.frame(lat = cells$lat[j], lon = cells$lon[j], period = pname,
                                 family = res$family, tau = res$tau, p_and = res$p_and,
                                 lmf = res$lmf, T_and_years = res$T_and, T_or_years = res$T_or)
  }
  if (j %% 50 == 0) cat("  done", j, "cells\n")
}
write.csv(do.call(rbind, cell_rows), "copula_results_cells.csv", row.names = FALSE)
cat("Saved copula_results_region.csv and copula_results_cells.csv\n")
