library(quantmod)
library(TTR)

# 1. Load stock data from portfolio.txt
load_stock_data <- function(file_path = "portfolio.txt") {
  symbols <- trimws(readLines(file_path))
  symbols <- symbols[symbols != ""]
  stock_list <- list()
  
  for (sym in symbols) {
    raw_data <- getSymbols(sym, src = "yahoo", auto.assign = FALSE)
    df <- data.frame(Date = index(raw_data), coredata(raw_data))
    colnames(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    stock_list[[sym]] <- df
  }
  return(stock_list)
}

# Helper for statistical mode
get_mode <- function(v) {
  v <- na.omit(round(v, 2))
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

# 2. Compute basic statistics
calculate_statistics <- function(stock_list) {
  stats_list <- list()
  
  for (sym in names(stock_list)) {
    close_prices <- na.omit(stock_list[[sym]]$Close)
    sma_20 <- tail(SMA(close_prices, n = 20), 1)
    
    stats_list[[sym]] <- data.frame(
      Symbol = sym,
      Mean = round(mean(close_prices), 2),
      Median = round(median(close_prices), 2),
      Mode = get_mode(close_prices),
      Std_Dev = round(sd(close_prices), 2),
      SMA_20 = round(sma_20, 2)
    )
  }
  return(do.call(rbind, stats_list))
}

# 3. Display summary statistics and recent data
display_stock_info <- function(stock_list, stats_df) {
  cat("=== PORTFOLIO STATISTICS ===\n")
  print(stats_df, row.names = FALSE)
  
  cat("\n=== RECENT DATA (LAST 5 DAYS) ===\n")
  for (sym in names(stock_list)) {
    cat("\n--- Stock:", sym, "---\n")
    print(tail(stock_list[[sym]], 5))
  }
}

# Run everything
my_stocks <- load_stock_data("portfolio.txt")
my_stats <- calculate_statistics(my_stocks)
display_stock_info(my_stocks, my_stats)

# 4. Plot Closing Price & 20-Day SMA for each stock
for (sym in names(my_stocks)) {
  df <- my_stocks[[sym]]
  df$SMA_20 <- SMA(df$Close, n = 20)
  
  plot(df$Date, df$Close, type = "l", col = "blue",
       main = paste(sym, "Closing Price & 20-Day SMA"),
       xlab = "Date", ylab = "Price")
  lines(df$Date, df$SMA_20, col = "red", lwd = 2)
  legend("topleft", legend = c("Close", "20-Day SMA"),
         col = c("blue", "red"), lty = 1)
}