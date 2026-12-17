# BDA400 Assignment 5
# Stock Filtering and Portfolio Summary

# Load analysis results if needed
if (!exists("analysis_results")) {
  source("analyze_stocks.R")
}

# Function to filter stock data
filter_stock_data <- function(data, start_date, end_date,
                              time_frame = "daily",
                              data_source = "Close",
                              max_rsi = NULL) {
  
  # Validate the selected time frame and price source
  time_frame <- match.arg(
    time_frame, c("daily", "weekly", "monthly")
  )
  
  data_source <- match.arg(
    data_source, c("Open", "High", "Low", "Close")
  )
  
  # Filter by date
  filtered <- data[
    data$Date >= as.Date(start_date) &
      data$Date <= as.Date(end_date), ]
  
  filtered <- filtered[order(filtered$Date), ]
  
  # Select the last available observation per period
  if (time_frame == "weekly") {
    weeks <- cut(filtered$Date, "week")
    filtered <- filtered[!duplicated(weeks,
                                     fromLast = TRUE), ]
  }
  
  if (time_frame == "monthly") {
    months <- format(filtered$Date, "%Y-%m")
    filtered <- filtered[!duplicated(months,
                                     fromLast = TRUE), ]
  }
  
  # Select the requested price source
  filtered$Selected_Price <- filtered[[data_source]]
  
  # Filter using RSI
  if (!is.null(max_rsi)) {
    filtered <- filtered[
      !is.na(filtered$RSI14) &
        filtered$RSI14 <= max_rsi, ]
  }
  
  return(filtered)
}

# Create portfolio summary
portfolio_summary <- do.call(rbind, lapply(
  names(analysis_results), function(symbol) {
    
    d <- analysis_results[[symbol]]
    
    data.frame(
      Stock = symbol,
      Observations = nrow(d),
      Latest_Close = round(tail(d$Close, 1), 2),
      SMA20 = round(tail(d$SMA20, 1), 2),
      RSI14 = round(tail(d$RSI14, 1), 2),
      Buy = sum(d$Trading_Signal == "Buy"),
      Sell = sum(d$Trading_Signal == "Sell"),
      Hold = sum(d$Trading_Signal == "Hold")
    )
  }
))

# Display and export portfolio summary
print(portfolio_summary)

write.csv(portfolio_summary,
          "portfolio_summary.csv",
          row.names = FALSE)

# Filter Apple data for the final quarter of 2025
filtered_aapl <- filter_stock_data(
  analysis_results$AAPL,
  start_date = "2025-10-01",
  end_date = "2025-12-31",
  time_frame = "daily",
  data_source = "Close",
  max_rsi = 70
)

write.csv(filtered_aapl,
          "filtered_AAPL.csv",
          row.names = FALSE)

cat("\nFiltered AAPL observations:",
    nrow(filtered_aapl), "\n")

# Demonstrate monthly snapshots for Microsoft
monthly_msft <- filter_stock_data(
  analysis_results$MSFT,
  start_date = "2025-01-01",
  end_date = "2025-12-31",
  time_frame = "monthly",
  data_source = "Open"
)

write.csv(monthly_msft,
          "monthly_MSFT.csv",
          row.names = FALSE)

cat("Monthly MSFT observations:",
    nrow(monthly_msft), "\n")

print("FILTERING COMPLETED SUCCESSFULLY")