library(tidyverse)

utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)
base_path <- data_path()

get_ret <- function(ticker, base_path) {
  df <- read.csv(file.path(base_path, paste0(ticker, ".csv"))) |> tail(-2)
  colnames(df)[1] <- "Date"
  df$Date  <- as.Date(df$Date, "%Y-%m-%d")
  df$Close <- as.numeric(df$Close)
  
  tibble(
    Ticker = ticker,
    Date   = df$Date[-1],
    Return = diff(log(df$Close))
  )
}

equity_tickers <- c("ADBE","SNPS","NVDA","NEM","SPAL.L","AVD","LLY","TMO")
hedge_tickers  <- c("BS6.SI","J36.SI")
fx_ticker      <- "SGDUSD"     
alpha_hedge    <- 0.25
V0             <- 100000

all_tickers <- c(equity_tickers, hedge_tickers, fx_ticker)

all_data <- lapply(all_tickers, get_ret, base_path=base_path) |> bind_rows()

date_list <- split(all_data$Date, all_data$Ticker) |> lapply(as.character)
valid_dates <- Reduce(intersect, date_list) |> as.Date()
all_data <- all_data[all_data$Date %in% valid_dates, ]

make_mat <- function(tickers) {
  mat <- data.frame(Date = valid_dates)
  for (t in tickers) {
    mat[[t]] <- all_data[all_data$Ticker == t, "Return"] |> pull()
  }
  mat
}

eq_mat <- make_mat(equity_tickers)
hx_mat <- make_mat(hedge_tickers)
fx_vec <- all_data[all_data$Ticker == fx_ticker, "Return"] |> pull()  

R_equity_unh <- as.numeric(as.matrix(eq_mat[,-1]) %*% rep(1/length(equity_tickers), length(equity_tickers)))
R_fx_unh <- as.numeric(fx_vec)

# unhedged portfolio in SGD base currency
R_unhedged <- R_equity_unh + R_fx_unh

# hedged portfolio
R_china <- rowMeans(hx_mat[,-1])
R_hedged     <- (1 - alpha_hedge)*R_unhedged + alpha_hedge*R_china

R_equity_hed <- (1 - alpha_hedge)*R_equity_unh + alpha_hedge*R_china
R_fx_hed <- (1 - alpha_hedge)*R_fx_unh

# Loss
loss_df <- tibble(
  Date = valid_dates,
  
  R_unhedged = R_unhedged,
  R_hedged   = R_hedged,
  
  L_unhedged = -V0 * R_unhedged,
  L_hedged   = -V0 * R_hedged,
  
  L_equity_unh = -V0 * R_equity_unh,
  L_fx_unh     = -V0 * R_fx_unh,
  
  L_equity_hed = -V0 * R_equity_hed,
  L_fx_hed     = -V0 * R_fx_hed
)

loss_df

emp_VaR <- function(L, p) quantile(L, probs = p, type = 1)
emp_ES  <- function(L, p) mean(L[L >= emp_VaR(L, p)])

p_levels <- c(0.90, 0.95, 0.99)

emp_compare <- tibble(
  p = p_levels,
  
  VaR_unhedged = sapply(p_levels, emp_VaR, L = loss_df$L_unhedged),
  ES_unhedged  = sapply(p_levels, emp_ES,  L = loss_df$L_unhedged),
  
  VaR_hedged = sapply(p_levels, emp_VaR, L = loss_df$L_hedged),
  ES_hedged  = sapply(p_levels, emp_ES,  L = loss_df$L_hedged)
)

emp_compare

library(ismev)

gpd_risk <- function(L, m_q, p_levels = c(0.90,0.95,0.99)) {
  
  m <- quantile(L, probs = m_q, type = 1)
  exceed <- L[L > m] - m
  
  fit <- gpd.fit(exceed, threshold = 0, show = FALSE)
  xi <- fit$mle[1]
  beta <- fit$mle[2]
  
  Fu <- mean(L <= m)
  
  VaR <- sapply(p_levels, function(p)
    m + (beta/xi)*(((1-p)/(1-Fu))^(-xi) - 1)
  )
  
  ES <- sapply(VaR, function(v)
    (v + beta - xi*m)/(1 - xi)
  )
  
  tibble(
    threshold = m_q,
    p = p_levels,
    VaR = VaR,
    ES = ES,
    xi = xi
  )
}

