
# BDA400 Assignment 2
# Statistical Analysis of Stock Prices

library(TTR)

# Function to calculate the statistical mode
calculate_mode <- function(x) {
  frequencies <- table(round(x, 2))
  
  if (max(frequencies) == 1) {
    return("No mode")
  }
  
  return(paste(
    names(frequencies)[frequencies == max(frequencies)],
    collapse = ", "
  ))
}

# Function to calculate basic statistics
calculate_statistics <- function(data) {
  
  closing_prices <- data[[grep("\\.Close$", names(data))]]
  closing_prices <- na.omit(closing_prices)
  
  moving_average <- SMA(closing_prices, n = 20)
  
  return(data.frame(
    Mean = round(mean(closing_prices), 2),
    Mode = calculate_mode(closing_prices),
    Median = round(median(closing_prices), 2),
    Standard_Deviation = round(sd(closing_prices), 2),
    Moving_Average_20_Day = round(tail(moving_average, 1), 2)
  ))
}

# Calculate statistics for each stock
statistics <- do.call(
  rbind,
  lapply(stocks, calculate_statistics)
)

# Display statistical results
print(statistics)
