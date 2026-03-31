library(tidyverse)

utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)
base_path <- data_path()

get_returns <- function(file) {
  df <- read.csv(file.path(base_path, file)) |> tail(-2)
  colnames(df)[1] <- "Date"
  df$Date <- as.Date(df$Date, "%Y-%m-%d")
  prices <- as.numeric(df$Close)
  
  tibble(
    Date = df$Date[-1],
    Return = diff(log(prices))
  )
}

hkd_usd     <- get_returns("HKDUSD.csv")      # HKD/USD
usd_sgd     <- get_returns("SGDUSD.csv")      # USD/SGD

hk_tickers <- c(
  "0700.HK",  # Tencent
  "9988.HK",  # Alibaba
  "1810.HK",  # Xiaomi
  "1211.HK"  # BYD
)

sgx_tickers <- c("BS6.SI", "J36.SI", "F34.SI")


results1 <- lapply(hk_tickers, function(ticker) {
  
  equity <- get_returns(paste0(ticker, ".csv"))
  
  df <- reduce(
    list(equity, hkd_usd, usd_sgd),
    inner_join,
    by = "Date"
  )
  
  colnames(df) <- c("Date", "r_equity", "r_HKDUSD", "r_USDSGD")
  
  # SGD return
  df <- df |> 
    mutate(r_SGD = r_equity + r_HKDUSD + r_USDSGD)
  
  tibble(
    Ticker = ticker,
    Correlation_with_USDSGD = cor(df$r_SGD, df$r_USDSGD)
  )
})

# Correlations
cor_table <- bind_rows(results1)
cor_table

results2 <- lapply(sgx_tickers, function(t) {
  
  stock <- get_returns(paste0(t, ".csv"))
  colnames(stock)[2] <- "r_stock"
  
  fx <- usd_sgd
  colnames(fx)[2] <- "r_USDSGD"
  
  df <- inner_join(stock, fx, by="Date")
  
  tibble(
    Ticker = t,
    Correlation_with_USDSGD = cor(df$r_stock, df$r_USDSGD)
  )
})


cor_table2 <- bind_rows(results2) |>
  mutate(Correlation_with_USDSGD = round(Correlation_with_USDSGD, 3))

cor_table2
