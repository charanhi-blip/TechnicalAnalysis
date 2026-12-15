# BDA400 Assignment 2 - Technical Analysis using R (Preliminary Stage)
library(quantmod)
library(TTR)

# 1. Read portfolio.txt and load one data frame per symbol
load_stock_data <- function(file = "portfolio.txt", from = Sys.Date() - 365) {
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != ""]
  stocks <- list()
  for (s in symbols) {
    x <- tryCatch(getSymbols(s, src = "yahoo", from = from, auto.assign = FALSE),
                  error = function(e) { message("Could not load ", s, ": ", conditionMessage(e)); NULL })
    if (is.null(x)) next
    df <- data.frame(Date = index(x), coredata(x))
    names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    stocks[[s]] <- na.omit(df)
  }
  stocks
}

# 2. Statistics on closing prices
get_mode <- function(x) {          # most frequent price, rounded to whole dollars
  x <- round(x)
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

calculate_statistics <- function(df, n = 20) {
  data.frame(
    MovingAvg20 = tail(SMA(df$Close, n = n), 1),
    Mean = mean(df$Close),
    Median = median(df$Close),
    Mode = get_mode(df$Close),
    StdDev = sd(df$Close)
  )
}

# 3. Display utilities
display_data <- function(stocks, rows = 6) {
  for (s in names(stocks)) {
    cat("\n=====", s, "- first and last", rows, "rows =====\n")
    print(head(stocks[[s]], rows), row.names = FALSE)
    cat("...\n")
    print(tail(stocks[[s]], rows), row.names = FALSE)
  }
}

plot_stock <- function(df, symbol, n = 20) {
  plot(df$Date, df$Close, type = "l", xlab = "Date", ylab = "Close (USD)",
       main = paste(symbol, "closing price"))
  lines(df$Date, SMA(df$Close, n = n), col = "blue")
  abline(h = mean(df$Close), col = "red", lty = 2)
  legend("topleft", c("Close", "20-day average", "Mean"),
         col = c("black", "blue", "red"), lty = c(1, 1, 2), bty = "n")
}

# 4. Run
stocks <- load_stock_data()
stopifnot(length(stocks) > 0)
for (s in names(stocks)) assign(paste0(s, "_df"), stocks[[s]])   # separate data frames

display_data(stocks)

statistics <- do.call(rbind, lapply(stocks, calculate_statistics))
cat("\n===== Statistics =====\n")
print(round(statistics, 2))

for (s in names(stocks)) {
  plot_stock(stocks[[s]], s)
  chartSeries(xts(stocks[[s]][, 2:6], order.by = stocks[[s]]$Date),
              name = s, theme = chartTheme("white"), TA = "addVo();addSMA(20)")
}

barplot(statistics$StdDev, names.arg = rownames(statistics),
        main = "Standard deviation of closing price", ylab = "USD")
