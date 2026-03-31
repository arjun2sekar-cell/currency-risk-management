# Hedged with SGD denominated, China exposed stocks.
library(tidyverse)
library(xts)

utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)
base_path <- data_path()
options(xts.warn_dplyr_breaks_lag = FALSE)

clean_stock_data <- function(ticker, base_path) {
  path <- file.path(base_path, paste0(ticker, ".csv"))
  df <- read.csv(path) |> tail(-2)
  
  colnames(df)[1] <- "Date"
  df$Date  <- as.Date(df$Date, "%Y-%m-%d")
  df$Close <- as.numeric(df$Close)
  
  tibble(
    Ticker = ticker,
    Date   = df$Date[-1],
    Return = diff(log(df$Close))
  )
}

unhedged_tickers <- c(
  "ADBE","SNPS","NVDA","NEM",
  "SPAL.L","AVD","LLY","TMO"
)

hedge_tickers <- c("BS6.SI","J36.SI")

all_tickers <- c(unhedged_tickers, hedge_tickers)

all_data <- lapply(all_tickers, clean_stock_data, base_path = base_path) |>
  bind_rows()

# Align dates 
# Get unique dates per ticker as plain vectors
date_list <- split(all_data$Date, all_data$Ticker)
date_list <- lapply(date_list, as.character)

# Intersection of all date vectors
valid_dates <- Reduce(intersect, date_list)

# Convert back to Date
valid_dates <- as.Date(valid_dates)

# Filter
all_data <- all_data[all_data$Date %in% valid_dates, ]

# UNHEDGED 

unhedged_mat <- data.frame(Date = unique(all_data$Date))

for (t in unhedged_tickers) {
  unhedged_mat[[t]] <-
    all_data[all_data$Ticker == t, "Return"] |> pull()
}

w_unhedged <- rep(1/length(unhedged_tickers), length(unhedged_tickers))
R_unhedged <- as.numeric(as.matrix(unhedged_mat[,-1]) %*% w_unhedged)

unhedged_portfolio_returns <- tibble(
  Date = valid_dates,
  R_unhedged = R_unhedged
)

# HEDGED
china_mat <- data.frame(Date = unique(all_data$Date))

for (t in hedge_tickers) {
  china_mat[[t]] <-
    all_data[all_data$Ticker == t, "Return"] |> pull()
}

R_china <- rowMeans(china_mat[,-1])

alpha_hedge <- 0.25   # hedge weight TBD

hedge_df <- tibble(
  Date = valid_dates,
  R_unhedged = unhedged_portfolio_returns$R_unhedged,
  R_china = R_china
)

hedge_df <- hedge_df |>
  mutate(
    R_hedged = (1 - alpha_hedge) * R_unhedged +
      alpha_hedge * R_china
  )

hedge_df |>
  mutate(
    CU_unhedged = cumsum(R_unhedged),
    CU_hedged   = cumsum(R_hedged)
  ) |>
  select(Date, CU_unhedged, CU_hedged)
