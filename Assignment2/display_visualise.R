# BDA400 Assignment 2 - display utilities and charts
# Student: Tongret Pwaspo
# In RStudio: Session > Set Working Directory > To Source File Location,
# then click Source.

source("stock_functions.R")

# DISPLAY UTILITIES -----------------------------------------------------------

# First and last few rows of one stock
display_data <- function(stocks, symbol, n = 5) {
  cat("\n=====", symbol, ": first", n, "rows =====\n")
  print(head(stocks[[symbol]], n), row.names = FALSE, digits = 6)
  cat("=====", symbol, ": last", n, "rows =====\n")
  print(tail(stocks[[symbol]], n), row.names = FALSE, digits = 6)
}

# A quote card similar to the Summary tab on Yahoo Finance
display_quote <- function(stocks, symbol) {
  df    <- stocks[[symbol]]
  today <- tail(df, 1)
  prev  <- df$Close[nrow(df) - 1]
  change <- today$Close - prev
  cat(sprintf("\n%s   %.2f   %+.2f (%+.2f%%)   as at %s\n", symbol, today$Close,
              change, change / prev * 100, today$Date))
  cat(sprintf("  Previous close : %.2f\n", prev))
  cat(sprintf("  Open           : %.2f\n", today$Open))
  cat(sprintf("  Day's range    : %.2f - %.2f\n", today$Low, today$High))
  cat(sprintf("  52-week range  : %.2f - %.2f\n", min(df$Low), max(df$High)))
  cat(sprintf("  Volume         : %s\n", format(today$Volume, big.mark = ",")))
  cat(sprintf("  Average volume : %s\n",
              format(round(mean(df$Volume)), big.mark = ",")))
}

# Closing price with both moving averages
plot_moving_averages <- function(stocks, symbol) {
  df <- add_moving_averages(stocks[[symbol]])
  plot(df$Date, df$Close, type = "l", lwd = 2, col = "black",
       main = paste(symbol, "closing price and moving averages"),
       xlab = "Date", ylab = "Price (USD)",
       ylim = range(df$Close, df$SMA20, df$SMA50, na.rm = TRUE))
  grid()
  lines(df$Date, df$SMA20, col = "blue", lwd = 2)
  lines(df$Date, df$SMA50, col = "red", lwd = 2)
  legend("topleft", c("Close", "SMA 20", "SMA 50"),
         col = c("black", "blue", "red"), lwd = 2, bty = "n")
}

# Candlestick chart with volume, the way traders usually view it
plot_candlestick <- function(stocks, symbol) {
  df <- stocks[[symbol]]
  x  <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  chartSeries(x, name = symbol, theme = chartTheme("white"), type = "candlesticks",
              subset = "last 6 months", TA = "addVo();addSMA(n=20,col='blue')")
}

# All stocks rebased to 100 so different price levels can be compared
plot_comparison <- function(stocks) {
  rebased <- lapply(stocks, function(df) df$Close / df$Close[1] * 100)
  colours <- c("black", "blue", "darkgreen", "orange", "red")
  dates <- stocks[[1]]$Date
  plot(dates, rebased[[1]], type = "n", ylim = range(unlist(rebased)),
       main = "Portfolio performance (start = 100)",
       xlab = "Date", ylab = "Rebased price")
  grid()
  abline(h = 100, lty = 2)
  for (i in seq_along(rebased)) lines(dates, rebased[[i]], col = colours[i], lwd = 2)
  legend("topleft", names(stocks), col = colours, lwd = 2, bty = "n", ncol = 3)
}

# How the closing prices are spread, with mean, median and mode marked
plot_distribution <- function(stocks, symbol) {
  close <- stocks[[symbol]]$Close
  hist(close, breaks = 25, col = "grey85", border = "white",
       main = paste(symbol, "distribution of closing prices"), xlab = "Close (USD)")
  abline(v = mean(close), col = "blue", lwd = 2)
  abline(v = median(close), col = "darkgreen", lwd = 2, lty = 2)
  abline(v = stat_mode(close)$values[1], col = "red", lwd = 2, lty = 3)
  legend("topright", c("Mean", "Median", "Mode"), bty = "n", lwd = 2,
         col = c("blue", "darkgreen", "red"), lty = c(1, 2, 3))
}

# Visual comparison of the statistics themselves
plot_statistics <- function(stats) {
  op <- par(mfrow = c(1, 2)); on.exit(par(op))
  m <- t(as.matrix(stats[, c("Mean", "Median", "SMA20", "Last_Close")]))
  barplot(m, beside = TRUE, names.arg = stats$Symbol, las = 2,
          col = c("grey30", "grey65", "steelblue", "orange"),
          ylim = c(0, max(m) * 1.3), main = "Price statistics (USD)")
  legend("topright", c("Mean", "Median", "SMA 20", "Last close"), bty = "n",
         fill = c("grey30", "grey65", "steelblue", "orange"), cex = 0.8)
  # SD as a percentage of the mean, so cheap and expensive shares compare fairly
  barplot(stats$Std_Dev / stats$Mean * 100, names.arg = stats$Symbol, las = 2,
          col = "steelblue", main = "Std dev as % of mean")
}

# Draw on screen and also save a PNG copy in output/
save_chart <- function(file, draw, width = 1600, height = 900) {
  draw()
  png(file.path("output", file), width = width, height = height, res = 160)
  draw()
  dev.off()
}

# RUN EVERYTHING --------------------------------------------------------------

dir.create("output", showWarnings = FALSE)

stocks <- load_stock_data()            # named list of data frames
list2env(stocks, envir = .GlobalEnv)   # also creates AAPL, MSFT, ... separately

for (s in names(stocks)) display_data(stocks, s, n = 3)
for (s in names(stocks)) display_quote(stocks, s)

stats <- calculate_all_statistics(stocks)
cat("\n===== Summary statistics (closing price, USD) =====\n")
print(stats, row.names = FALSE)
write.csv(stats, "output/summary_statistics.csv", row.names = FALSE)

for (s in names(stocks)) {
  save_chart(paste0(s, "_moving_average.png"), function() plot_moving_averages(stocks, s))
}
save_chart("NVDA_candlestick.png", function() plot_candlestick(stocks, "NVDA"))
save_chart("portfolio_comparison.png", function() plot_comparison(stocks))
save_chart("AAPL_distribution.png", function() plot_distribution(stocks, "AAPL"))
save_chart("statistics_comparison.png", function() plot_statistics(stats))
