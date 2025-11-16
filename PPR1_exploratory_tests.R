
##Packages----------------
library(dplyr)
library(ggplot2)
library(plotly)
library(expsmooth)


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

#monthly murders by state sma---------------

par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  
  
  window_size <- 5  # length of moving average window
  
  sma <- stats::filter(murders_list[[i]], rep(1/window_size, window_size), sides = 2)
  
 plot(months, monthly.murders.num[[i]],
      type = "l",
      lwd = 1,
      #ylim = c(ymin, ymax),
      main = paste(i,".",names(monthly.murders.num)[i]),
      xlab = "Months",
      ylab = "Number of Murders")
 
 lines(months,sma, col = "red", lwd = 1.5)
}


#monthly murders by state SES--------------------------
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {

hw <- HoltWinters(murders_list[[i]], alpha = 0.2, beta = FALSE, gamma = FALSE)

plot(hw,
     type = "l",
     #ylim = c(ymin, ymax),
     main = paste(i,".",names(monthly.murders.num)[i]),
     xlab = "Months",
     ylab = "Number of Murders")

}

#monthly murders by state DES--------------------------
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  
  hw <- HoltWinters(murders_list[[i]], alpha = 0.2, gamma = FALSE) 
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
  
  #hw <- HoltWinters(murders_list[[i]], alpha = 0.2)
  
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

#monthly murders by state LOESS----------------------
par(mfrow = c(6,6), mar = c(2, 2, 2, 2))

for (i in 1:34) {
  
  # fit loess (convert months to numeric for model fitting)
  loess_fit <- loess(murders_list[[i]] ~ as.numeric(months), span = 0.3)
  
  # predict smoothed values
  smoothed <- predict(loess_fit)
  
  # plot
  plot(months, murders_list[[i]], type = "l",
       main = paste(i, ".", names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  
  # add loess-smoothed line
  lines(months, smoothed, col = "red", lwd = 2)
}