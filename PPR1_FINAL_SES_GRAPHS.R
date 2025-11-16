#Import data--------------
monthly.murders <- read.csv("C:/Users/erinb/OneDrive/uni/Y3_uni/MA3PPR/PPR 1/UScrime - monthly murders.csv")


#formatting time series--------------
#making a months sequence
months <- seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"),by = "month")

#removing year and date columns
monthly.murders.num <- monthly.murders[, -c(1, 2)]

#make ts list -----
murders_list <- lapply(monthly.murders.num, function(x) ts(x, start = c(1994, 1), frequency = 12))

#split each series into first 60 / last 60 months using the ts objects -----
train_list <- lapply(murders_list, function(x) window(x, end = time(x)[60]))
test_list  <- lapply(murders_list, function(x) window(x, start = time(x)[61]))
months_train <- window(months, end = time(months)[60])
months_test <-  window(months, start = time(months)[61])

#methods------
#-----

#SES forecasting------------------

#set which state
#i <- 6
#ideal <- 0.293486
i <- 27
ideal <- 0.25348
#i <-34
#ideal <- 0.33066

#assign data 
x_train <- train_list[[i]]
x_test  <- test_list[[i]]

#plotting
#file naming, size and resolution setting
filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_SES.png") 
png(filename, width = 27, height = 9, units = "cm", res = 600)  
par(mfrow = c(1,1),mar = c(4.2, 4.5, 3, 1),cex.main = 2, cex.lab  = 1.6,cex.axis = 1.5)

plot(murders_list[[i]],
     type = "l",
     lwd = 2,
     main = paste(names(monthly.murders.num)[i], "- Simple Exponential Smoothing and Forecasting"),
     xlab = "Months (by year)",
     ylab = "Number of Murders",
     xaxt = "n",
     cex.main = 2,
     cex.lab  = 1.6,
     cex.axis = 1.5)
axis(1, at = seq(1994, 2004, by = 1), labels = 1994:2004, cex.axis = 1.5)

#Overlay actual test values
lines(x_test)

alpha_grid <- c(0.05,0.8,ideal)

for (j in alpha_grid ){
  if (j==ideal){
    
    # setting alpha
    alpha <- j
    
    #perform smoothing
    hw <- HoltWinters(x_train, alpha = alpha, beta = FALSE, gamma = FALSE)
    
    #perform forecasting
    h <- length(x_test)
    fc <- predict(hw, n.ahead = h) 
    
    
    end_forecast <- time(x_test)[length(x_test)]
    
    #prediction intervals
    sigma2 <- mean(residuals(hw)^2, na.rm = TRUE)
    alpha_hat <- hw$alpha
    # Var_h = σ^2 * (1 + (h-1)*alpha^2)  for horizons 1..h
    i  <- 0:(h-1)
    se <- sqrt(sigma2 * (1 + i * alpha_hat^2))
    
    ## align to test window
    fc_ts <- ts(fc, start = time(x_test)[1], frequency = frequency(x_train))
    
    # RMSE vs the held-out test set
    rmse <- sqrt(mean( (as.numeric(x_test) - as.numeric(fc_ts))^2 , na.rm = TRUE))
    message(sprintf("RMSE (alpha=%.5f): %.4f", alpha, rmse))
    
    c <- qnorm(0.975)
    upper <- fc_ts + c * se
    lower <- fc_ts - c * se
    
    
  
    col<-"green"
    
    #Add fitted values from the model 
    lines(hw$fitted[, "xhat"], lwd = 2, col = col)
    
    # Add the full 60-month forecast, aligned to test start
    lines(fc_ts, lwd = 2, col = col)
    
    # Plot prediction intervals using the same time index
    polygon(c(time(fc_ts), rev(time(fc_ts))),
            c(upper, rev(lower)),
            col = adjustcolor("skyblue", alpha.f = 0.3), border = NA)
    
    # (Optional) If you want the forecast line on top again:
    lines(fc_ts, lwd = 2, col = col)
    
    
    
  }else {
    alpha <- j
    x_full <- murders_list[[i]]
    
    hw <- HoltWinters(x_full, alpha = alpha, beta = FALSE, gamma = FALSE)
    
    # pick colour
    col <- if (j == alpha_grid[2]) "red" else if (j == alpha_grid[1]) "orange" else "green"
    
    # fitted values across the full data, aligned to the full series index
    lines(hw$fitted[, "xhat"], lwd = 2, col = col)
  }
  

}


legend("topright",
       legend = c("Raw Time Series", paste0("SES-alpha:", ideal),paste0("SES-alpha:",alpha_grid[1]), paste0("SES-alpha:",alpha_grid[2])),
       col    = c("black", "green","orange", "red"),
       lty    = 1,
       lwd    = 2,
       bty    = "n",
       inset  = c(0, -0.03),
       cex    = 1.2)
       #ncol   = 2)

dev.off()