library(shiny)
library(bslib)
library(plotly)
library(numDeriv)

# Uses full dataset once finished, or malaysia_sample.csv while downloading
data_file <- if (file.exists("malaysia_climate_1964_2014.csv")) {
  "malaysia_climate_1964_2014.csv"
} else {
  "malaysia_sample.csv"
}

climate_df <- read.csv(data_file, stringsAsFactors = FALSE)
climate_df <- climate_df[, c("date", "temp_C", "rain_mm", "wind_ms")]
climate_df$date <- as.Date(climate_df$date)
climate_df <- climate_df[!is.na(climate_df$date), ]
climate_df <- climate_df[order(climate_df$date), ]
climate_df$month <- as.numeric(format(climate_df$date, "%m"))
climate_df$year  <- as.numeric(format(climate_df$date, "%Y"))

# Custom Log-Likelihood function for 2-parameter distributions
loglik_fn <- function(par, x, dist) {
  if (par[2] <= 0 || (dist != "norm" && par[1] <= 0)) return(-1e12)
  switch(dist,
         "norm"    = sum(dnorm(x, mean = par[1], sd = par[2], log = TRUE)),
         "gamma"   = sum(dgamma(x, shape = par[1], rate = par[2], log = TRUE)),
         "weibull" = sum(dweibull(x, shape = par[1], scale = par[2], log = TRUE))
  )
}

# Exact Profile Likelihood 95% CI using Wilks' Theorem (chi-square df = 1)
compute_profile_ci <- function(x, est, max_ll, dist) {
  cutoff <- max_ll - 0.5 * qchisq(0.95, df = 1)
  
  prof_p1 <- function(p1) {
    if (dist != "norm" && p1 <= 0) return(-1e12)
    opt2 <- optimize(function(p2) loglik_fn(c(p1, p2), x, dist),
                     interval = c(est[2] * 0.1, est[2] * 5), maximum = TRUE)
    opt2$objective - cutoff
  }
  
  prof_p2 <- function(p2) {
    if (p2 <= 0) return(-1e12)
    lo1 <- if (dist == "norm") est[1] - 5 * est[2] else est[1] * 0.1
    hi1 <- if (dist == "norm") est[1] + 5 * est[2] else est[1] * 5
    opt1 <- optimize(function(p1) loglik_fn(c(p1, p2), x, dist),
                     interval = c(lo1, hi1), maximum = TRUE)
    opt1$objective - cutoff
  }
  
  lo_bound1 <- if (dist == "norm") est[1] - 4 * est[2] else max(1e-5, est[1] * 0.2)
  hi_bound1 <- if (dist == "norm") est[1] + 4 * est[2] else est[1] * 3
  
  ci1_low  <- tryCatch(uniroot(prof_p1, c(lo_bound1, est[1]))$root, error = function(e) NA)
  ci1_high <- tryCatch(uniroot(prof_p1, c(est[1], hi_bound1))$root, error = function(e) NA)
  
  ci2_low  <- tryCatch(uniroot(prof_p2, c(max(1e-5, est[2] * 0.2), est[2]))$root, error = function(e) NA)
  ci2_high <- tryCatch(uniroot(prof_p2, c(est[2], est[2] * 3))$root, error = function(e) NA)
  
  list(
    ci = rbind(c(ci1_low, ci1_high), c(ci2_low, ci2_high)),
    prof_p1 = prof_p1,
    cutoff = cutoff
  )
}