# BDA400 Assignment 2 - functions for loading data and computing statistics
# Student: Tongret Pwaspo

suppressPackageStartupMessages({
  library(quantmod)   # getSymbols()
  library(TTR)        # SMA()
})

# 1. LOADING -----------------------------------------------------------------

# Read the ticker symbols, ignoring blank lines and stray spaces
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) stop("Cannot find ", file, ". Check your working directory.")
  symbols <- toupper(trimws(readLines(file, warn = FALSE)))
  unique(symbols[symbols != ""])
}

# Download one symbol from Yahoo and turn it into a plain data frame
download_stock <- function(symbol, from, to) {
  x <- getSymbols(symbol, src = "yahoo", from = from, to = to + 1,
                  auto.assign = FALSE)
  # adjust for splits and dividends, the same basis as the saved copies
  x <- adjustOHLC(x, use.Adjusted = TRUE)
  data.frame(Date   = index(x),
             Open   = as.numeric(Op(x)),
             High   = as.numeric(Hi(x)),
             Low    = as.numeric(Lo(x)),
             Close  = as.numeric(Cl(x)),
             Volume = as.numeric(Vo(x)))
}

# Read the saved copy in data/ (used when there is no internet)
read_saved_stock <- function(symbol, from, to, folder = "data") {
  path <- file.path(folder, paste0(symbol, ".csv"))
  if (!file.exists(path)) stop("No saved file for ", symbol)
  df <- read.csv(path)
  df$Date <- as.Date(df$Date)
  df[df$Date >= from & df$Date <= to, ]
}

# Returns a named list with one data frame per symbol.
# By default it downloads with quantmod and falls back to data/ if that fails.
# use_saved = TRUE reads data/ only, so the numbers in my report repeat exactly.
load_stock_data <- function(file = "portfolio.txt",
                            from = as.Date("2025-12-12"),
                            to   = as.Date("2026-12-11"),
                            use_saved = FALSE) {
  stocks <- list()
  for (symbol in read_portfolio(file)) {
    df <- tryCatch({
      if (use_saved) {
        read_saved_stock(symbol, from, to)
      } else {
        tryCatch(download_stock(symbol, from, to),
                 error = function(e) {
                   message(symbol, ": download failed, using saved copy")
                   read_saved_stock(symbol, from, to)
                 })
      }
    }, error = function(e) {
      message("Skipping ", symbol, ": ", conditionMessage(e))
      NULL
    })

    if (!is.null(df)) {
      df <- na.omit(df)            # drop any incomplete trading days
      rownames(df) <- NULL
      stocks[[symbol]] <- df
      cat(sprintf("Loaded %-5s : %d rows (%s to %s)\n", symbol, nrow(df),
                  min(df$Date), max(df$Date)))
    }
  }
  stocks
}

# 2. STATISTICS --------------------------------------------------------------

# R's mode() gives the storage type, not the statistical mode, so I wrote one.
# Prices rarely repeat to the cent, so they are rounded to whole dollars first.
# If several values tie, all of them are returned.
stat_mode <- function(x, digits = 0) {
  counts <- table(round(x, digits))
  list(values = as.numeric(names(counts)[counts == max(counts)]),
       count  = as.integer(max(counts)))
}

# Adds 20-day and 50-day simple moving average columns to a stock data frame
add_moving_averages <- function(df) {
  df$SMA20 <- SMA(df$Close, n = 20)
  df$SMA50 <- SMA(df$Close, n = 50)
  df
}

# Takes ONE stock data frame and returns a one-row data frame of statistics
calculate_statistics <- function(df, symbol = "") {
  stopifnot(is.data.frame(df), nrow(df) >= 50)
  close <- df$Close
  m  <- stat_mode(close)
  ma <- add_moving_averages(df)

  data.frame(
    Symbol     = symbol,
    Days       = length(close),
    Mean       = round(mean(close), 2),
    Median     = round(median(close), 2),
    Mode       = paste(m$values, collapse = ", "),
    Mode_Count = m$count,
    Std_Dev    = round(sd(close), 2),
    SMA20      = round(tail(ma$SMA20, 1), 2),
    SMA50      = round(tail(ma$SMA50, 1), 2),
    Min        = round(min(close), 2),
    Max        = round(max(close), 2),
    Last_Close = round(tail(close, 1), 2),
    Change_Pct = round((tail(close, 1) / close[1] - 1) * 100, 2)
  )
}

# Runs calculate_statistics() on every stock and stacks the rows
calculate_all_statistics <- function(stocks) {
  do.call(rbind, Map(calculate_statistics, stocks, names(stocks)))
}
