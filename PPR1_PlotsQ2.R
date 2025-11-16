
##Packages----------------
library(dplyr)
library(ggplot2)
library(plotly)
library(expsmooth)
library(tidyverse)

#Import data--------------
monthly.murders <- read.csv("C:/Users/erinb/OneDrive/uni/Y3_uni/MA3PPR/PPR 1/UScrime - monthly murders.csv")

#formatting time series--------------
#making a months sequence
months <- seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"),by = "month")

#removing year and date columns
monthly.murders.num <- monthly.murders[, -c(1, 2)]

#for scaling plots
ymax <- as.numeric(max(unlist(monthly.murders.num), na.rm = TRUE))
ymin <- 0

#making the time series
murders_list <- lapply(monthly.murders.num, function(x) {
  ts(x, start = c(1994, 1), frequency = 12)
})


#SMA forecast---------------------

#Helpers
sma_forecast <- function(y, dates, k = 12, level = 0.95) {
  n <- length(y)
  n_train <- floor(n/2)
  
  y_train <- y[1:n_train]
  y_test  <- y[(n_train+1):n]
  d_test  <- dates[(n_train+1):n]
  
  # trailing SMA on training for residual sd
  w <- rep(1/k, k)
  sma_train <- stats::filter(y_train, w, sides = 1)
  res <- y_train - sma_train
  res <- res[!is.na(res)]
  s   <- stats::sd(res, na.rm = TRUE)
  
  z <- stats::qnorm((1 + level)/2)
  
  # one-step-ahead forecasts for the test half
  H <- length(y_test)
  yhat <- rep(NA_real_, H)
  for (h in seq_len(H)) {
    t <- n_train + h - 1                 # forecast origin
    if (t - k + 1 >= 1) {
      yhat[h] <- mean(y[(t - k + 1):t], na.rm = TRUE)
    }
  }
  
  lower <- yhat - z * s
  upper <- yhat + z * s
  
  mae  <- mean(abs(y_test - yhat), na.rm = TRUE)
  rmse <- sqrt(mean((y_test - yhat)^2, na.rm = TRUE))
  
  list(
    d_test = d_test, y_test = y_test, yhat = yhat,
    lower = lower, upper = upper, s = s,
    n_train = n_train, mae = mae, rmse = rmse
  )
}

# Panel plotting over your 34 states 
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))
k <- 12  # choose your SMA window

for (i in 1:34) {
  y <- as.numeric(monthly.murders.num[[i]])
  
  # run SMA forecasting using first half only
  fx <- sma_forecast(y, months, k = k, level = 0.95)
  
  # base plot of full actual series
  plot(months, y, type = "l", lwd = 1,
       main = paste0(i, ". ", names(monthly.murders.num)[i], " (SMA k=", k, ")"),
       xlab = "Months", ylab = "Number of Murders", xaxt = "n")
  
  # draw year ticks
  axis.Date(1,
            at = seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"), by = "year"),
            format = "%Y"
  )
  
  # shade PI on test period
  good <- !is.na(fx$yhat)  # first few may be NA until k history exists
  if (any(good)) {
    polygon(
      x = c(fx$d_test[good], rev(fx$d_test[good])),
      y = c(fx$lower[good],  rev(fx$upper[good])),
      border = NA, col = rgb(0, 0, 1, 0.15)
    )
    # forecast line
    lines(fx$d_test[good], fx$yhat[good], lwd = 1.5, col = "blue")
    # actuals (test half) on top for comparison
    lines(fx$d_test[good], fx$y_test[good], lwd = 1, col = "black")
  }
  
  # vertical line to show train/test split
  abline(v = months[fx$n_train], lty = 3, col = "grey40")
  
  # annotate error
  mtext(sprintf("MAE=%.2f  RMSE=%.2f", fx$mae, fx$rmse), side = 3, line = -1.2, cex = 0.7)
}


#SES forcast--------------------

# Simple Exponential Smoothing (SES) forecasting function
ses_forecast <- function(y, dates, level = 0.95, alpha = NULL) {
  stopifnot(length(y) == length(dates))
  n <- length(y)
  n_train <- floor(n/2)
  
  y_tr <- y[1:n_train]
  y_te <- y[(n_train+1):n]
  d_te <- dates[(n_train+1):n]
  
  # Fit SES on training to get alpha and last level
  if (is.null(alpha)) {
    hw <- HoltWinters(y_tr, beta = FALSE, gamma = FALSE)  # optimizes alpha
    alpha <- hw$alpha
    last_level <- as.numeric(tail(hw$fitted[, "level"], 1))
    
    # Training residuals = actual minus one-step-ahead fitted values
    tr_fit <- as.numeric(hw$fitted[, "xhat"])
    tr_res <- y_tr[-1] - tr_fit
  } else {
    # Manual SES on training if alpha is supplied
    L <- y_tr[1]
    tr_fit <- numeric(length(y_tr) - 1)
    for (t in 2:length(y_tr)) {
      tr_fit[t-1] <- L              # yhat_{t|t-1}
      L <- alpha * y_tr[t] + (1 - alpha) * L
    }
    last_level <- L
    tr_res <- y_tr[-1] - tr_fit
  }
  
  s <- stats::sd(tr_res, na.rm = TRUE)
  z <- stats::qnorm((1 + level)/2)
  
  # One-step-ahead rolling forecasts over the test half
  H <- length(y_te)
  yhat <- rep(NA_real_, H)
  L <- last_level
  for (h in seq_len(H)) {
    yhat[h] <- L                    # forecast y_{t+1}
    # Update level with realized y_t (now known for next step)
    L <- alpha * y_te[h] + (1 - alpha) * L
  }
  
  lower <- yhat - z * s
  upper <- yhat + z * s
  
  mae  <- mean(abs(y_te - yhat), na.rm = TRUE)
  rmse <- sqrt(mean((y_te - yhat)^2, na.rm = TRUE))
  
  list(
    d_test = d_te, y_test = y_te, yhat = yhat,
    lower = lower, upper = upper, alpha = alpha,
    n_train = n_train, mae = mae, rmse = rmse
  )
}

# Plot SES forecasts for each state
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  y <- as.numeric(monthly.murders.num[[i]])
  
  fx <- ses_forecast(y, months, level = 0.95)  # alpha auto-optimized
  
  plot(months, y, type = "l", lwd = 1,
       main = paste0(i, ". ", names(monthly.murders.num)[i],
                     sprintf(" (SES α=%.2f)", fx$alpha)),
       xlab = "Months", ylab = "Number of Murders", xaxt = "n")
  
  axis.Date(1,
            at = seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"), by = "year"),
            format = "%Y"
  )
  
  # Shade 95% prediction interval and draw forecast over test half
  good <- !is.na(fx$yhat)
  if (any(good)) {
    polygon(
      x = c(fx$d_test[good], rev(fx$d_test[good])),
      y = c(fx$lower[good],  rev(fx$upper[good])),
      border = NA, col = rgb(0, 0, 1, 0.15)
    )
    lines(fx$d_test[good], fx$yhat[good], lwd = 1.6, col = "blue")
    lines(fx$d_test[good], fx$y_test[good], lwd = 1, col = "black")
  }
  
  abline(v = months[fx$n_train], lty = 3, col = "grey40")  # train/test split
  
  mtext(sprintf("MAE=%.2f  RMSE=%.2f", fx$mae, fx$rmse),
        side = 3, line = -1.2, cex = 0.7)
}

#monthly murders by state DES--------------------------
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  
  alpha_grid <- c(0.05, 0.1, 0.2, 0.4, 0.6)
  beta_grid  <- c(0.05, 0.1, 0.2, 0.4, 0.6)
  
  hw <- HoltWinters(murders_list[[i]], alpha = 0.2, beta = 0.1, gamma = FALSE) 
  
  plot(hw,
       type = "l",
       #ylim = c(ymin, ymax),
       main = paste(i,".",names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  
}


#monthly murders by state TES--------------------------
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  
  alpha_grid <- c(0.05, 0.1, 0.2, 0.3, 0.5)
  beta_grid  <- c(0.05, 0.1, 0.2, 0.3, 0.4)
  gamma_grid <- c(0.05, 0.1, 0.2, 0.3, 0.4)
  seasonal_types <- c("additive", "multiplicative") 
  
  hw <- HoltWinters(
    murders_list[[i]],
    alpha = 0.01,            # your chosen level smoothing
    beta  = 0.05,           # set (don’t estimate) trend smoothing
    gamma = 0.1,            # set (don’t estimate) seasonal smoothing
    seasonal = "additive",  # safer with zeros
  )
  
  plot(hw,
       type = "l",
       #ylim = c(ymin, ymax),
       main = paste(i,".",names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  
}
