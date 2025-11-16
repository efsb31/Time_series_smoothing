library(fpp2)
#Import data--------------
monthly.murders <- read.csv("C:/Users/erinb/OneDrive/uni/Y3_uni/MA3PPR/PPR 1/UScrime - monthly murders.csv")


#formatting time series--------------
#making a months sequence
months <- seq(from = as.Date("1994-01-01"), to = as.Date("2003-12-01"),by = "month")

#removing year and date columns
monthly.murders.num <- monthly.murders[, -c(1, 2)]

# ----- make ts list  -----
murders_list <- lapply(monthly.murders.num, function(x) ts(x, start = c(1994, 1), frequency = 12))

# ----- split each series into first 60 / last 60 months using the ts objects -----
train_list <- lapply(murders_list, function(x) window(x, end = time(x)[60]))
test_list  <- lapply(murders_list, function(x) window(x, start = time(x)[61]))

#rmse
rmse <- function(actual, pred) sqrt(mean((as.numeric(actual) - as.numeric(pred))^2, na.rm = TRUE))


#SES forecasting
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6, 27, 34)) {
  x_train <- train_list[[i]]
  x_test  <- test_list[[i]]
  
  # Per-state alpha/beta
  if (i == 34) {        # Hawaii
    # x_train <- window(x_train, start = time(x_train)[2])  # drop first obs
    alpha <- 0.12157260062527
    beta  <- FALSE
  } else if (i == 6) {  # Illinois
    alpha <- 0.55884789
    beta  <- FALSE
  } else if (i == 27) { # Texas
    alpha <- 0.220567959240711
    beta  <- FALSE
  }
  
  
  hw <- HoltWinters(x_train, alpha = alpha, beta = beta, gamma = FALSE)
  
  h <- length(x_test)
  fc <- predict(hw, n.ahead = h) 
  
  end_forecast <- time(x_test)[length(x_test)]
  
  #Prediction intervals
  sigma2 <- mean(residuals(hw)^2, na.rm = TRUE)
  
  alpha <- hw$alpha
  
  var_h <- sigma2 * (1 + alpha^2 * ((1:h) - 1))
  se_h <- sqrt(var_h)
  c <- qnorm(0.975)  # 95% interval
  
  upper <- fc + c * se_h
  lower <- fc - c * se_h
  
  
  #Base plot covering train + full forecast horizon
  plot(x_train,
       xlim = c(time(x_train)[1], end_forecast),
       lwd = 1, xlab = "Months", ylab = "Number of Murders",
       main = paste(i, ".", names(monthly.murders.num)[i]))
  
  
  #Add fitted values from the model 
  xhat <- as.numeric(hw$fitted[, "xhat"])
  lines(ts(xhat,
           start = time(x_train)[length(x_train) - length(xhat) + 1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #Add the full 60-month forecast, aligned to test start
  lines(ts(fc,
           start = time(x_test)[1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #plotting prediction intervals
  polygon(c(time(fc), rev(time(fc))),
          c(upper, rev(lower)),
          col=adjustcolor("skyblue", alpha.f=0.3), border=NA)
  lines(fc, lwd=2)
  
  
  #Overlay actual test values
  lines(x_test)
}


#DES forecasting
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6, 27, 34)) {
  x_train <- train_list[[i]]
  x_test  <- test_list[[i]]
  
  # Per-state alpha/beta
  if (i == 34) {        # Hawaii
   # x_train <- window(x_train, start = time(x_train)[2])  # drop first obs
    alpha <- 0.12157260062527
    beta  <- 0.0448573855766806
  } else if (i == 6) {  # Illinois
    alpha <- 0.72105126289949
    beta  <- 0.0272849022263053
  } else if (i == 27) { # Texas
    alpha <- 0.220567959240711
    beta  <- 0.050432645764694
  }
  
  hw <- HoltWinters(x_train, alpha = alpha, beta = beta, gamma = FALSE)
  fc <- predict(hw, n.ahead = length(x_test))  # <-- close paren + numeric
  
  end_forecast <- time(x_test)[length(x_test)]
  
#Base plot covering train + full forecast horizon
  plot(x_train,
       xlim = c(time(x_train)[1], end_forecast),
       lwd = 1, xlab = "Months", ylab = "Number of Murders",
       main = paste(i, ".", names(monthly.murders.num)[i]))

  
   #Add fitted values from the model 
  xhat <- as.numeric(hw$fitted[, "xhat"])
  lines(ts(xhat,
           start = time(x_train)[length(x_train) - length(xhat) + 1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #Add the full 60-month forecast, aligned to test start
  lines(ts(fc,
           start = time(x_test)[1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #Overlay actual test values
  lines(x_test)
}


#TES forecasting
par(mfrow = c(3,1), mar = c(2, 2, 2, 2))

for (i in c(6, 27, 34)) {
  x_train <- train_list[[i]]
  x_test  <- test_list[[i]]
  
  # Per-state alpha/beta
  if (i == 34) {        # Hawaii
    # x_train <- window(x_train, start = time(x_train)[2])  # drop first obs
    alpha <- 0.12157260062527
    beta  <- 0.00448573855766806
    gamma <-0.198264676758073
  } else if (i == 6) {  # Illinois
    alpha <- 0.72105126289949
    beta  <- 0.00272849022263053
    gamma <-0.286429043614356
  } else if (i == 27) { # Texas
    alpha <- 0.220567959240711
    beta  <- 0.050432645764694
    gamma <-0.205713354044268
  }
  
  hw <- HoltWinters(x_train, alpha = alpha, beta = beta, gamma = gamma)
  fc <- predict(hw, n.ahead = length(x_test))  # <-- close paren + numeric
  
  end_forecast <- time(x_test)[length(x_test)]
  
  #Base plot covering train + full forecast horizon
  plot(x_train,
       xlim = c(time(x_train)[1], end_forecast),
       lwd = 1, xlab = "Months", ylab = "Number of Murders",
       main = paste(i, ".", names(monthly.murders.num)[i]))
  
  #Add fitted values from the model (in-sample)
  xhat <- as.numeric(hw$fitted[, "xhat"])
  lines(ts(xhat,
           start = time(x_train)[length(x_train) - length(xhat) + 1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #Add the full 60-month forecast, aligned to test start
  lines(ts(fc,
           start = time(x_test)[1],
           frequency = frequency(x_train)),
        lwd = 2)
  
  #Overlay actual test values   
  lines(x_test)
}