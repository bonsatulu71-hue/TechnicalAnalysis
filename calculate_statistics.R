
# BDA400 - Data Science Tools and Techniques
# Assignment 2: Technical Analysis
# Function to import stock market data

# Load quantmod package
library(quantmod)

# Create function to load stock data
load_stock_data <- function(file_path) {
  
  # Read stock symbols from portfolio.txt
  symbols <- readLines(file_path)
  
  # Remove unnecessary spaces and empty lines
  symbols <- trimws(symbols)
  symbols <- symbols[nzchar(symbols)]
  
  # Create an empty list
  stock_data <- list()
  
  # Download data for each stock
  for (symbol in symbols) {
    
    cat("Downloading stock:", symbol, "\n")
    
    stock <- getSymbols(
      symbol,
      src = "yahoo",
      auto.assign = FALSE
    )
    
    # Organize stock information into a data frame
    stock_df <- data.frame(
      Date = index(stock),
      Open = as.numeric(Op(stock)),
      High = as.numeric(Hi(stock)),
      Low = as.numeric(Lo(stock)),
      Close = as.numeric(Cl(stock)),
      Volume = as.numeric(Vo(stock)),
      Adjusted = as.numeric(Ad(stock))
    )
    
    # Store each stock separately
    stock_data[[symbol]] <- stock_df
  }
  
  # Return all stock data
  return(stock_data)
}
