library(quantmod)
library(TTR)

# Helper function to compute statistical Mode
get_mode <- function(v) {
  v <- na.omit(v)
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

# Step 5: Read portfolio.txt and load each stock as a separate data frame
load_stock_data <- function(file_path = "portfolio.txt") {
  symbols <- readLines(file_path, warn = FALSE)
  symbols <- trimws(symbols[symbols != ""])
  
  stock_list <- list()
  
  for (sym in symbols) {
    raw_xts <- getSymbols(sym, src = "yahoo", auto.assign = FALSE)
    df <- data.frame(Date = index(raw_xts), coredata(raw_xts))
    stock_list[[sym]] <- df
  }
  
  return(stock_list)
}

# Step 6: Compute moving average, mean, mode, median, and standard deviation
calculate_statistics <- function(stock_df, symbol, ma_window = 20) {
  adj_close <- na.omit(stock_df[, 7])
  sma_values <- SMA(adj_close, n = ma_window)
  latest_sma <- tail(na.omit(sma_values), 1)
  
  data.frame(
    Symbol = symbol,
    Mean = round(mean(adj_close), 2),
    Median = round(median(adj_close), 2),
    Mode = round(get_mode(round(adj_close, 2)), 2),
    Std_Dev = round(sd(adj_close), 2),
    Latest_20d_MA = round(latest_sma, 2),
    stringsAsFactors = FALSE
  )
}

# Step 7: Display data frames, statistics table, and charts
display_stock_info <- function(stock_list) {
  all_stats <- list()
  
  for (sym in names(stock_list)) {
    df <- stock_list[[sym]]
    
    cat("\n========================================\n")
    cat("STOCK DATA PREVIEW:", sym, "\n")
    cat("========================================\n")
    print(head(df, 5))
    
    all_stats[[sym]] <- calculate_statistics(df, sym)
    
    adj_close <- df[, 7]
    sma_20 <- SMA(adj_close, n = 20)
    
    plot(df$Date, adj_close, type = "l", col = "steelblue", lwd = 1.5,
         main = paste(sym, "- Adjusted Close & 20-Day Moving Average"),
         xlab = "Date", ylab = "Price (USD)")
    lines(df$Date, sma_20, col = "darkorange", lwd = 2)
    legend("topleft", legend = c("Adj. Close", "20-Day SMA"),
           col = c("steelblue", "darkorange"), lty = 1, lwd = 2)
  }
  
  summary_table <- do.call(rbind, all_stats)
  rownames(summary_table) <- NULL
  
  cat("\n========================================\n")
  cat("PORTFOLIO SUMMARY STATISTICS\n")
  cat("========================================\n")
  print(summary_table)
  
  return(summary_table)
}

# Execute the analysis
portfolio_data <- load_stock_data("portfolio.txt")
portfolio_stats <- display_stock_info(portfolio_data)
