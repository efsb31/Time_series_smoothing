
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


#LOESS-----------

#i <- 6
ideal <- 0.4

#i <- 27
i <-34

span_grid <- c(0.1,0.8,ideal)

x <- murders_list[[i]]

# plot
#plotting
#file naming, size and resolution setting
filename <- paste0(gsub("[^A-Za-z0-9_]+", "_",names(monthly.murders.num)[i]),"_LOESS.png") 
png(filename, width = 27, height = 9, units = "cm", res = 600)  
par(mfrow = c(1,1),mar = c(4.2, 4.5, 3, 1))

plot(months,x,
     type = "l",
     lwd = 2,
     main = paste(names(monthly.murders.num)[i], "- LOESS"),
     xlab = "Months (by year)",
     ylab = "Number of Murders",
     xaxt = "n",
     cex.main = 2,
     cex.lab  = 1.6,
     cex.axis = 1.5)
axis.Date(1, at = seq(from = as.Date("1994-01-01"), to = as.Date("2004-01-01"), by = "year"), format = "%Y", cex.axis = 1.5)

for (j in span_grid) {
  
  span <- j
  
  # fit loess (convert months to numeric for model fitting)
  loess_fit <- loess(x ~ as.numeric(months), span = span)
  
  # predict smoothed values
  smoothed <- predict(loess_fit)

  #pick colour
  col <- if (j == span_grid[2]) "red" else if (j == span_grid[1]) "orange" else "green"
  
  # add loess-smoothed line
  lines(months, smoothed, col = col, lwd = 2)
  
  
}


legend("topright",
       legend = c("Raw Time Series", paste0("LOESS-span:", ideal),paste0("LOESS-span:", span_grid[1]),paste0("LOESS-span:", span_grid[2])),
       col    = c("black", "green","orange", "red"),
       lty    = 1,
       lwd    = 2,
       bty    = "n",
       inset  = c(0, -0.03),
       cex    = 1.2)
      # ncol   = 2)

dev.off()

#18 cm