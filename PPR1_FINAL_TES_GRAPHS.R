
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

#TES forecasting------------------

#set which state
#illinois
i <- 6
ideal <- 0.48347
alpha <- 0.362994441232025
beta <- 0.237265332870556

#texas
#i <- 27
#ideal <- 0.43125
#alpha <- 0.18192183052251
#beta <- 0.636096098673518

#hawaii
#i <-34
#ideal <- 0.12578
#alpha <- 0.123042263877115
#beta <- 0

#assign data 
x_train <- train_list[[i]]
x_test  <- test_list[[i]]

#plotting
#file naming, size and resolution setting
filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_TES.png") 
png(filename, width = 27, height = 9, units = "cm", res = 600)  
par(mfrow = c(1,1),mar = c(4.2, 4.5, 3, 1),cex.main = 2, cex.lab  = 1.6,cex.axis = 1.5)

plot(murders_list[[i]],
     type = "l",
     lwd = 2,
     main = paste(names(monthly.murders.num)[i], "- Triple Exponential Smoothing and Forecasting"),
     xlab = "Months (by year)",
     ylab = "Number of Murders",
    ylim = c(0,15),
     xaxt = "n",
     cex.main = 2,
     cex.lab  = 1.6,
     cex.axis = 1.5)
axis(1, at = seq(1994, 2004, by = 1), labels = 1994:2004, cex.axis = 1.5)


#Overlay actual test values
lines(x_test)

gamma_grid <- c(0.9,ideal)

for (j in gamma_grid){
  if (j==ideal){
    
    # setting gamma
    gamma <- j
    
    #perform smoothing
    hw <- HoltWinters(x_train, alpha = alpha, beta = beta, gamma = gamma, seasonal = "additive" )
    
    #perform forecasting
    h <- length(x_test)
    fc <- predict(hw, n.ahead = h) 
    
    end_forecast <- time(x_test)[length(x_test)]
    
    #prediction intervals
    sigma2    <- mean(residuals(hw)^2, na.rm = TRUE)
    alpha_hat <- hw$alpha
    beta_hat  <- hw$beta
    gamma_hat <- hw$gamma
    m         <- frequency(x_train)
    
    # compute SE for horizons 1..h via Var_h = σ^2 * (1 + sum_{i=0}^{h-1} (w' F^i g)^2)
    se_ets_AAA <- function(alpha, beta, gamma, m, h, sigma2){
      p <- m + 2
      F <- matrix(0, p, p)
      # level & trend
      F[1,1] <- 1; F[1,2] <- 1
      F[2,2] <- 1
      # seasonal shift for state = [ l, b, s_t, s_{t-1}, ..., s_{t-m+1} ]
      if (m > 1){
        F[3:(m+1), 4:(m+2)] <- diag(m-1)  # shift down
        F[m+2, 3] <- 1                    # wrap last
      } else {
        F[3,3] <- 1
      }
      g <- c(alpha, beta, gamma, rep(0, m-1))
      w <- c(1, 1, 1, rep(0, m-1))
      
      v <- g
      s <- numeric(h)
      for(i in 1:h){
        s[i] <- as.numeric(t(w) %*% v)  # w' F^{i-1} g
        v    <- F %*% v
      }
      sqrt(sigma2 * (1 + cumsum(s^2)))
    }
    
    se <- se_ets_AAA(alpha_hat, beta_hat, gamma_hat, m, h, sigma2)
    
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
    gamma <- j
    x_full <- murders_list[[i]]
    
    hw <- HoltWinters(x_full, alpha = alpha, beta = beta, gamma = gamma, seasonal = "additive" )
    
    # pick colour
    col <- if (j == gamma_grid[1]) "red" else if (j == gamma_grid[2]) "orange" else "green"
    
    # fitted values across the full data, aligned to the full series index
    xhat <- as.numeric(hw$fitted[, "xhat"])
    xhat_ts <- ts(xhat,
                  start     = time(x_full)[length(x_full) - length(xhat) + 1],
                  frequency = frequency(x_full))
    
    lines(xhat_ts, lwd = 2, col = col)
    
  }
  
}


legend("topleft",
       legend = c("Raw Time Series", paste0("TES-gamma:", ideal),paste0("TES-gamma:", gamma_grid[1])),
       col    = c("black", "green", "red"),
       lty    = 1,
       lwd    = 2,
       bty    = "n",
       inset  = c(0, -0.03),
       cex    = 1.2,
       ncol   = 2)

dev.off()