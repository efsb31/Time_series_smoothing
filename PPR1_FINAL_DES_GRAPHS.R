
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

#DES forecasting------------------

#set which state
i <- 6
ideal <- 0.09054
alpha <- 0.66048668599538
#i <- 27
#ideal <- 0.12615
#alpha <- 0.175630971370199
#i <-34
#ideal <- 3
#alpha <- 0.219533



#assign data 
x_train <- train_list[[i]]
x_test  <- test_list[[i]]

#plotting
#file naming, size and resolution setting
filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_DES.png") 
png(filename, width = 27, height = 9, units = "cm", res = 600)  
par(mfrow = c(1,1),mar = c(4.2, 4.5, 3, 1),cex.main = 2, cex.lab  = 1.6,cex.axis = 1.5)

plot(murders_list[[i]],
     type = "l",
     lwd = 2,
     main = paste(names(monthly.murders.num)[i], "- Double Exponential Smoothing and Forecasting"),
     xlab = "Months (by year)",
     ylab = "Number of Murders",
     #ylim = c(30,125),
     xaxt = "n",
     cex.main = 2,
     cex.lab  = 1.6,
     cex.axis = 1.5)
axis(1, at = seq(1994, 2004, by = 1), labels = 1994:2004, cex.axis = 1.5)


#Overlay actual test values
lines(x_test)

beta_grid <- c(0.8,ideal)

for (j in beta_grid){
  if (j==ideal){
    
    # setting beta
    beta <- j
    
    #perform smoothing
    hw <- HoltWinters(x_train, alpha = alpha, beta = beta, gamma = FALSE)
    
    #perform forecasting
    h <- length(x_test)
    fc <- predict(hw, n.ahead = h) 
    
    end_forecast <- time(x_test)[length(x_test)]
    
    #prediction intervals
    sigma2 <- mean(residuals(hw)^2, na.rm = TRUE)
    alpha_hat <- hw$alpha
    beta_hat  <- hw$beta
    
    # s_i = w' F^i g = alpha + (i+1) * beta,  i = 0..h-1
    i   <- 0:(h-1)
    s_i <- alpha_hat + (i + 1) * beta_hat
    # Var_h = σ^2 * (1 + cumsum(s_i^2))
    var_h <- sigma2 * (1 + cumsum(s_i^2))
    se    <- sqrt(var_h)
    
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
    xhat <- as.numeric(hw$fitted[, "xhat"])
    lines(ts(xhat,
             start = time(x_train)[length(x_train) - length(xhat) + 1],
             frequency = frequency(x_train)),
          lwd = 2, col = col)
    
    #Add the full 60-month forecast, aligned to test start
    lines(ts(fc,
             start = time(x_test)[1],
             frequency = frequency(x_train)),
          lwd = 2, col = col)
    
    #plotting prediction intervals
    polygon(c(time(fc), rev(time(fc))),
            c(upper, rev(lower)),
            col=adjustcolor("skyblue", alpha.f=0.3), border=NA)
    lines(fc, lwd=2, col = col)
    
    
    
    
  }else {
    beta <- j
    x_full <- murders_list[[i]]
    
    hw <- HoltWinters(x_full, alpha = alpha, beta = beta, gamma = FALSE)
    
    # pick colour
    col <- if (j == beta_grid[1]) "red" else if (j == beta_grid[2]) "orange" else "green"
    
    # fitted values across the full data, aligned to the full series index
    xhat <- as.numeric(hw$fitted[, "xhat"])
    xhat_ts <- ts(xhat,
                  start     = time(x_full)[length(x_full) - length(xhat) + 1],
                  frequency = frequency(x_full))
    
    lines(xhat_ts, lwd = 2, col = col)
    
  }
  
  
}


legend("topright",
       legend = c("Raw Time Series", paste0("DES-beta:", ideal),paste0("DES-beta:", beta_grid[1])),
       col    = c("black", "green", "red"),
       lty    = 1,
       lwd    = 2,
       bty    = "n",
       inset  = c(0, -0.03),
       cex    = 1.2,
       ncol   = 2)

dev.off()