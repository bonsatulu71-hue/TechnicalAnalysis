# Function to calculate mode
calculate_mode <- function(x) {
  x <- round(x, 2)
  x <- x[!is.na(x)]
  
  if (length(x) == 0) return(NA_real_)
  
  frequencies <- table(x)
  as.numeric(names(frequencies)[frequencies == max(frequencies)])[1]
}

# Function to calculate stock statistics
calculate_statistics <- function(stock_data) {
  
  results <- data.frame()
  
  for (symbol in names(stock_data)) {
    
    df <- stock_data[[symbol]]
    prices <- df$Adjusted
    prices <- prices[!is.na(prices)]
    
    stock_results <- data.frame(
      Stock = symbol,
      Moving_Average_20 = mean(tail(prices, 20)),
      Mean = mean(prices),
      Mode = calculate_mode(prices),
      Median = median(prices),
      Standard_Deviation = sd(prices)
    )
    
    results <- rbind(results, stock_results)
  }
  
  return(results)
}

# Calculate and display statistics
final_statistics <- calculate_statistics(stock_data)
print(final_statistics)

# Save statistics output
write.csv(
  final_statistics,
  "Assignment 2/Out put/stock_statistics.csv",
  row.names = FALSE
)