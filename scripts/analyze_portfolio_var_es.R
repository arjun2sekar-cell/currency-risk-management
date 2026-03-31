library(ismev)
library(timeSeries)
library(xts)
library(tibble)
library(dplyr)
library(fitdistrplus)
library(tidyverse)
library(corrplot)

rm(list = ls())
utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)

options(xts.warn_dplyr_breaks_lag = FALSE)


stock.selection <- c("ADBE","SNPS","NVDA","NEM", "SPAL.L", "AVD", "LLY", "GEHC", "TMO") 


clean_stock_data <- function(ticker) {
  path <- data_path(paste0(ticker, ".csv"))
  df <- read.csv(path) |> tail(-2)
  
  colnames(df)[1] <- "Date"
  df$Date <- as.Date(df$Date, "%Y-%m-%d")
  df$Close <- as.numeric(df$Close) 
  df <- df[c("Date", "Close")]
  returns <- diff(log(df$Close))
  
  
  plot(df$Date, df$Close, type = "l", main = paste0(ticker, " Close Price"))
  plot(df$Date[-1], returns, type = "l", main = paste0(ticker, " Returns"))
  
  # ➜ Return data (important for total plots)
  tibble(Ticker = ticker, Date = df$Date[-1], Close = df$Close[-1], Return = returns)
}

tickers <- c("ADBE","SNPS","NVDA","NEM","SPAL.L", "AVD", "LLY", "TMO", "GEHC", "SGDUSD", "USD", "SP500") 

all_data <- lapply(tickers, clean_stock_data)

all_data <- bind_rows(all_data)

# Count occurrences of each date
date_counts <- table(all_data$Date)

# Keep only dates that appear 3 times (once per ticker)
valid_dates <- names(date_counts[date_counts == length(tickers)])

# Filter the dataframe
all_data <- all_data[all_data$Date %in% valid_dates, ]





################################################################################


#Calculate initial shares

V_0 <- 1000

lambda <- V_0/9

shares <- c()

day0_df <- all_data[all_data$Date == valid_dates[1],]
day0_exchange_rate <- as.numeric(day0_df[day0_df$Ticker == "SGDUSD",][,3])

for (i in stock.selection){
  
  stock_data <- day0_df[day0_df$Ticker == i,]
  spot_price <- as.numeric(stock_data$Close)
  shares <- c(shares, lambda/(spot_price * day0_exchange_rate))
}

shares_df <- data.frame(DAY0 = shares)


#Initialize portfolio value

unhedged_port_value_process <- c(V_0)


#Portfolio value process

for (j in valid_dates[-1]){
  
  #Calculate tomorrow's portfolio value
  
  value <- 0
  
  tmw_df <- all_data[all_data$Date == j,]
  tmw_exchange_rate <- as.numeric(tmw_df[tmw_df$Ticker == "SGDUSD",][,3])
  
  for (i in seq_along(stock.selection)){
    
    tmw_stock_data <- tmw_df[tmw_df$Ticker == stock.selection[i],]
    tmw_spot_price <- as.numeric(tmw_stock_data$Close)
    
    value <- value + shares[i] * tmw_spot_price * tmw_exchange_rate
  }
  
  #Calculate new shares
  
  shares <- c()
  lambda <- value/9
  
  for (i in stock.selection){
    
    tmw_stock_data <- tmw_df[tmw_df$Ticker == i,]
    tmw_spot_price <- as.numeric(tmw_stock_data[,3])
    
    shares <- c(shares, lambda/(tmw_spot_price * tmw_exchange_rate))
  }
  
  shares_df <- cbind(shares_df, data.frame(Shares = shares))
  unhedged_port_value_process <- append(unhedged_port_value_process, value)
}



#Loss for unhedged portfolio

loss_unhedged <- c()

for (i in seq_along(unhedged_port_value_process)){
  loss <- unhedged_port_value_process[i] - unhedged_port_value_process[i+1]
  
  loss_unhedged <- append(loss_unhedged, loss)
}

loss_unhedged <- head(loss_unhedged, -1)





################################################################################


#Calculate VaR and ES using Pareto distribution on extreme data


pareto_VaR <- function(alpha, dist){
  
  u <- as.numeric(quantile(dist, probs = alpha, type = 1))
  
  pareto <- gpd.fit(dist, threshold = u)
  
  psi <- pareto$mle[1]
  beta <- pareto$mle[2]
  F_inverse <- pareto$nexc/nrow(dist)
  
  var <- u + (beta/psi) * ( ((1 - alpha)/F_inverse)^(-psi) - 1)
  
  return(var)
}

pareto_ES <- function(alpha, dist){
  
  u <- as.numeric(quantile(dist, probs = alpha, type = 1))
  
  pareto <- gpd.fit(dist, threshold = alpha)
  
  psi <- pareto$mle[1]
  beta <- pareto$mle[2]
  F_inverse <- pareto$nexc/nrow(dist)
  
  VaR_alpha <- u + (beta/psi) * ( ((1 - alpha)/F_inverse)^(-psi) - 1)
  
  return((VaR_alpha + beta - (psi * u))/(1 -psi))
}


pareto_VaR(0.75, loss_unhedged)
pareto_ES(0.75, loss_unhedged)

pareto_VaR(0.90, loss_unhedged)
pareto_ES(0.90, loss_unhedged)

pareto_VaR(0.95, loss_unhedged)
pareto_ES(0.95, loss_unhedged)

pareto_VaR(0.99, loss_unhedged)
pareto_ES(0.99, loss_unhedged)





################################################################################

#Risk transmission pairs

uport_with_factors <- data.frame(loss_unhedged = loss_unhedged)

factors <- c("ADBE","SNPS","NVDA","NEM","SPAL.L", "AVD", "LLY", "TMO", "GEHC", "SGDUSD", "SP500", "USD")


for (i in factors){
  
  stock_data <- all_data[all_data$Ticker == i,]
  return <- stock_data[,4]
  return <- return[-1,]
  colnames(return) <- i
  
  uport_with_factors <- cbind(uport_with_factors, return)
  
}



empirical_cdf <- function(x) {
  rank(x, ties.method = "average") / (length(x) + 1)
}

copula_factors <- apply(uport_with_factors, 2, empirical_cdf)

copula_factors_df <- data.frame(copula_factors)

copula_factors_corr <- cor(copula_factors_df, method = "spearman")

corrplot(copula_factors_corr, method="number", type="upper",
         title="Spearman Correlations: Returns",
         mar=c(0,0,2,0))


#First Pair (Unhedged Portfolio and SP500)

UP_SP500 <- data.frame(copula_factors_df$loss_unhedged, copula_factors_df$SP500)
colnames(UP_SP500) <- c("loss_unhedged", "SP500")

message("t-copula fitting from qrmtools has been omitted in this portfolio version.")
print(head(UP_SP500))
