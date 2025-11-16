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
months_test <-  window(months, start = time(months)[60])

#methods------
#-----
#monthly murders by state sma + forecasting for states---------------

#i <- 6
ideal <- 6
i <- 27
#i <-34
  
  #assigning the right data
  x_train <- train_list[[i]]
  x_test <- test_list[[i]]
  
  #plotting
  #file naming, size and resolution setting
  filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_SMA.png") 
  png(filename, width = 27, height = 9, units = "cm", res = 600)  
  par(mfrow = c(1,1),mar = c(4.2, 4.5, 3, 1))
  
  
  #actual plot
  plot(months, monthly.murders.num[[i]],
       type = "l",
       lwd = 2,
       main = paste(names(monthly.murders.num)[i],"- Simple Moving Average and Forecasting"),
       xlab = "Months (by year)",
       ylab = "Number of Murders",
       xaxt = "n",
       cex.main = 2,   
       cex.lab  = 1.6,   
       cex.axis = 1.5)
  axis.Date(1, at = seq(from = as.Date("1994-01-01"), to = as.Date("2004-01-01"), by = "year"), format = "%Y", cex.axis = 1.5)
  
 
  for (j in c(4,12,ideal)){
  
    if(j== ideal){
      
      # length of moving average window
      window_size <- j
      
      #perform smoothing
      sma <- stats::filter(x_train, rep(1/window_size, window_size), sides = 1)
      if(j==4){
        col<-"red"
      } else if(j==12){
        col<- "orange"
      }else{
        col<-"green"
      }
      
      lines(months_train,sma, col = col, lwd = 2.5)
      
      forecast <- rep(tail(sma, n=1),61)
      
      # --- Accuracy vs held-out test set ---
      n <- min(length(x_test), length(forecast))  # guard in case lengths differ
      rmse <- sqrt(mean((as.numeric(x_test)[1:n] - as.numeric(forecast)[1:n])^2, na.rm = TRUE))
      mae  <- mean(abs(as.numeric(x_test)[1:n] - as.numeric(forecast)[1:n]), na.rm = TRUE)
      message(sprintf("SMA RMSE (w=%d): %.4f | MAE: %.4f", window_size, rmse, mae))
      
      lines(months_test,forecast, col = col, lwd = 2.5)
      
      
      #prediction intervals
      # Estimate sigma^2 from in-sample residuals of the causal SMA
      idx <- which(!is.na(sma))                  # valid SMA indices (first w-1 are NA)
      res <- x_train[idx] - sma[idx]             # in-sample residuals
      sigma2 <- mean(res^2)                      # MSE estimate
      
      # Standard error for all horizons (i.i.d. assumption)
      se <- sqrt(sigma2 * (1 + 1/window_size))
      
      # Build upper/lower around your flat forecast
      h <- length(forecast)
      upper <- forecast + qnorm(0.975) * se
      lower <- forecast - qnorm(0.975) * se
      
      # Plot PI as a translucent band under the forecast
      polygon(c(months_test, rev(months_test)),
              c(upper,       rev(lower)),
              col = adjustcolor("skyblue", alpha.f = 0.30), border = NA)
      
    }else{
      
      
      # length of moving average window
      window_size <- j
      
      #perform smoothing
      sma <- stats::filter(murders_list[[i]], rep(1/window_size, window_size), sides = 1)
      if(j==4){
        col<-"red"
      } else if(j==12){
        col<- "orange"
      }else{
        col<-"green"
      }
      
      lines(months,sma, col = col, lwd = 2.5)
      
    }
    
  }
  
  legend("topright",
         legend = c("Raw Time Series",paste0("SMA window:", ideal), "SMA window:12","SMA window:4" ),
         col    = c("black","green", "orange", "red"),
         lty    = 1,
         lwd    = 2,
         bty    = "n",
         inset  = c(0, -0.03),
         cex    = 1.2,
         ncol   = 2)
  
  dev.off()

