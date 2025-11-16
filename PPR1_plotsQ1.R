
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

#par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6,27,34)) {
  
  
  window_size <- 3  # length of moving average window
  
  sma <- stats::filter(murders_list[[i]], rep(1/window_size, window_size), sides = 2)

  
  #plotting
  filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_SMA.png") 
  png(filename, width = 27, height = 9, units = "cm", res = 600)  
  par(mar = c(4, 4.5, 3, 1))
  

  
 plot(months, monthly.murders.num[[i]],
      type = "l",
      lwd = 1.5,
      #ylim = c(ymin, ymax),
      main = paste(names(monthly.murders.num)[i],"- Simple Moving Average forecasting"),
      xlab = "Months (by year)",
      ylab = "Number of Murders",
      xaxt = "n",
      cex.main = 2,   
      cex.lab  = 1.6,   
      cex.axis = 1.5)
 
 lines(months,sma, col = "red", lwd = 2)
 
 axis.Date(1, at = seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"), by = "year"), format = "%Y", cex.axis = 1.5)
 
 dev.off()
}


#monthly murders by state SES--------------------------
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6,27,34)) {
  
hw <- HoltWinters(murders_list[[i]], alpha = 0.01, beta = FALSE, gamma = FALSE)

plot(hw,
     type = "l",
     lwd = 1.5,
     #ylim = c(ymin, ymax),
     main = paste(i,".",names(monthly.murders.num)[i]),
     xlab = "Months",
     ylab = "Number of Murders")

}
#monthly murders by state DES--------------------------
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6,27,34)) {
  
  
  if (i == 34) {
    x <- murders_list[[i]]
    x <- window(x, start = time(x)[2])   # remove the first observation
  } else {
    x <- murders_list[[i]]
  }
  
  hw <- HoltWinters(x, alpha = 0.2, beta = 0.05, gamma = FALSE) 
  
  plot(hw,
       type = "l",
       lwd = 2,
       #ylim = c(ymin, ymax),
       main = paste(i,".",names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  
} 

# helper: RMSE
rmse <- function(actual, pred) sqrt(mean((as.numeric(actual) - as.numeric(pred))^2, na.rm = TRUE))

par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6, 27, 34)) {
  alpha_grid <- c(seq(0.01, 0.2, by = 0.01),
                  seq(0.25, 1.0, by = 0.05))
  beta_grid  <- c(seq(0.01, 0.2, by = 0.01),
                  seq(0.25, 1.0, by = 0.05))
  
  # get the series (and drop the first obs for i == 34 like before)
  x <- murders_list[[i]]
  if (i == 34) {
    x <- window(x, start = time(x)[2])
  }
  
  n <- length(x)
  # hold out the last 12 periods (or fewer if series is short)
  h <- min(12, max(1, n - 5))
  train <- x[1:(n - h)]
  test  <- x[(n - h + 1):n]
  
  best_rmse <- Inf
  best_a <- NA_real_
  best_b <- NA_real_
  best_fit <- NULL
  
  # grid search over alpha/beta
  for (a in alpha_grid) {
    for (b in beta_grid) {
      fit <- try(HoltWinters(train, alpha = a, beta = b, gamma = FALSE), silent = TRUE)
      if (inherits(fit, "try-error")) next
      fc <- try(predict(fit, n.ahead = h), silent = TRUE)
      if (inherits(fc, "try-error")) next
      cur_rmse <- rmse(test, fc)
      if (is.finite(cur_rmse) && cur_rmse < best_rmse) {
        best_rmse <- cur_rmse
        best_a <- a
        best_b <- b
        best_fit <- fit
      }
    }
  }
  
  # safety: if all combos failed, fall back to built-in optimization
  if (is.null(best_fit)) {
    hw <- HoltWinters(x, gamma = FALSE)  # lets stats::HoltWinters choose alpha/beta
    best_label <- "auto α/β (fallback)"
  } else {
    # refit on full data using the best params
    hw <- HoltWinters(x, alpha = best_a, beta = best_b, gamma = FALSE)
    best_label <- sprintf("best α=%.2f, β=%.2f | val RMSE=%.3f", best_a, best_b, best_rmse)
  }
  
  # plot
  plot(hw,
       type = "l",
       lwd = 2,
       main = paste(i, ".", names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  mtext(best_label, side = 3, line = 0.25, cex = 0.8)
}
#monthly murders by state DES--------------------------
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))


for (i in c(6,27,34)) {

  x <- murders_list[[34]]
  x <- window(x, start = time(x)[2])  # remove first zero
  
  l0 <- mean(x[1:12])  # average of first year
  b0 <- 0              # assume flat trend to start
  
  hw <- HoltWinters(x, l.start = l0, b.start = b0,
                    alpha = 0.1, beta = 0.1, gamma = FALSE)
  
  plot(hw, main = "Hawaii (TES with manual init)")
}




#monthly murders by state TES--------------------------
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

rmse <- function(actual, pred) sqrt(mean((as.numeric(actual) - as.numeric(pred))^2, na.rm = TRUE))


for (i in c(6,27,34)) {

  if (i==34){
    hw <- HoltWinters(murders_list[[i]],alpha =0.0177,seasonal = "additive"  )
  }
  else {
    
    hw <- HoltWinters(murders_list[[i]],seasonal = "multiplicative"  )
  }

  
 plot(hw,type = "l",lwd = 2,main = paste(i,".",names(monthly.murders.num)[i]),xlab = "Months",ylab = "Number of Murders")
 
 ## --- In-sample RMSE of fitted values (lengths aligned) ---
 xhat <- as.numeric(hw$fitted[, "xhat"])     # fitted values
 actual_aligned <- tail(as.numeric(x), length(xhat))
 rmse_fit <- rmse(actual_aligned, xhat)
 print(sprintf("Series %d | In-sample RMSE: %.3f", i, rmse_fit))
}


#monthly murders by state LOESS----------------------
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6,27,34)) {
  
  
  
  # fit loess (convert months to numeric for model fitting)
  loess_fit <- loess(murders_list[[i]] ~ as.numeric(months), span = 0.1, degree = 2)
 
  # predict smoothed values
  smoothed <- predict(loess_fit)
  

  #png("LOESS_Plots.png", width = 8, height = 6, units = "in", res = 600)
   
  # plot
  plot(months, murders_list[[i]], type = "l",
       main = paste(i, ".", names(monthly.murders.num)[i]),
       xlab = "Months",
       ylab = "Number of Murders")
  
  # add loess-smoothed line
  lines(months, smoothed, col = "red", lwd = 2)
  
  #dev.off()
 
}

#18 cm