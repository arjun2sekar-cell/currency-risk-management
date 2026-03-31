library("QRM")

#Import data

nvidia_df <- read.csv("NVDA.csv")
adobe_df <- read.csv("ADBE.csv")
snps_df <- read.csv("SNPS.csv")

#Function that gets the data we want from the stocks and makes a time series out of them

get_data <- function(stock){
  
  stock <- stock[c("Price", "Close")]
  stock <- stock[-(1:2),]
  names(stock)[1] <- "Date"
  stock <- transform(stock, Close = as.numeric(Close))
  stock <- as.timeSeries(stock)
  stock_ts <- alignDailySeries(stock, method = "before")
  
}

#Get the data of the stocks we want

nvidia_ts <- get_data(nvidia_df)
adobe_ts <- get_data(adobe_df)
snps_ts <- get_data(snps_df)

#Bin all time series together so we can interpret them

stocks <- cbind(nvidia_ts[,1], adobe_ts[,1], snps_ts[,1])

#Rename columns

names(stocks)[1] <- "NVDA" 
names(stocks)[2] <- "ADBE"
names(stocks)[3] <- "SNPS"

#Compute log-returns

log_prices <- log(stocks)
returns <- diff(log_prices)[-1,]

#Plot sotck prices and log-returns

plot(stocks)
plot(returns)

#Eliminate dates when the market is closed

X <- as.matrix(returns)

X <- X[X[,1]!=0 & X[,2] !=0 & X[,3] !=0, ]

cat("Final number of observations:", nrow(X), "\n")

pairs(X)

