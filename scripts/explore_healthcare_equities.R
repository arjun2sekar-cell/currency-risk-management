library(tidyverse)
library("QRM")
library(xts)

utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)

clean_stock_data <- function(ticker) {
  path <- data_path(paste0(ticker, ".csv"))
  df <- read_csv(path) |> tail(-2)
  
  colnames(df)[1] <- "Date"
  df$Date <- as.Date(df$Date, "%Y-%m-%d")
  df$Close <- as.numeric(df$Close)
  df <- df[c("Date", "Close")]
  
  ts_obj <- timeSeries(
    data = df[, "Close", drop = FALSE],
    charvec = df$Date
  )
  
  ts_aligned <- alignDailySeries(ts_obj, method = "before")
  returns <- diff(log(df$Close))
  
  plot(df$Date, df$Close, type = "l", main = paste0(ticker, " Close Price"))
  plot(df$Date[-1], returns, type = "l", main = paste0(ticker, " Returns"))
  
  # ➜ Return data (important for total plots)
  tibble(Ticker = ticker, Date = df$Date[-1], Close = df$Close[-1], Return = returns)
}

tickers <- c("TMO", "GEHC", "LLY") 

all_data <- lapply(tickers, clean_stock_data)
all_data <- bind_rows(all_data)

plot(NULL,
     xlim = range(all_data$Date),
     ylim = range(all_data$Close),
     xlab = "Date", ylab = "Price",
     main = "All Stock Prices")

cols <- rainbow(length(tickers))

for (i in seq_along(tickers)) {
  df <- all_data[all_data$Ticker == tickers[i], ]
  lines(df$Date, df$Close, col = cols[i], lwd = 2)
}

legend("topleft", legend = tickers, col = cols, lwd = 2)

plot(NULL,
     xlim = range(all_data$Date),
     ylim = range(all_data$Return, na.rm = TRUE),
     xlab = "Date", ylab = "Log Return",
     main = "All Stock Returns")

cols <- rainbow(length(tickers))

for (i in seq_along(tickers)) {
  df <- all_data[all_data$Ticker == tickers[i], ]
  lines(df$Date, df$Return, col = cols[i], lwd = 1.5)
}

legend("topleft", legend = tickers, col = cols, lwd = 2)
