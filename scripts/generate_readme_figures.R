library(tidyverse)

utils_path <- if (file.exists(file.path("scripts", "utils.R"))) {
  file.path("scripts", "utils.R")
} else {
  "utils.R"
}
source(utils_path)

project_root <- get_project_root()
figures_dir <- file.path(project_root, "figures")
dir.create(figures_dir, showWarnings = FALSE, recursive = TRUE)

read_returns <- function(ticker) {
  df <- read.csv(data_path(paste0(ticker, ".csv"))) |> tail(-2)
  colnames(df)[1] <- "Date"
  df$Date <- as.Date(df$Date, "%Y-%m-%d")
  df$Close <- as.numeric(df$Close)

  tibble(
    Ticker = ticker,
    Date = df$Date[-1],
    Return = diff(log(df$Close))
  )
}

equity_tickers <- c("ADBE", "SNPS", "NVDA", "NEM", "SPAL.L", "AVD", "LLY", "TMO")
hedge_tickers <- c("BS6.SI", "J36.SI")
fx_ticker <- "SGDUSD"
alpha_hedge <- 0.25
V0 <- 100000

all_tickers <- c(equity_tickers, hedge_tickers, fx_ticker)
all_data <- bind_rows(lapply(all_tickers, read_returns))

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

R_equity_unh <- as.numeric(as.matrix(eq_mat[, -1]) %*% rep(1 / length(equity_tickers), length(equity_tickers)))
R_unhedged <- R_equity_unh + fx_vec
R_china <- rowMeans(hx_mat[, -1])
R_hedged <- (1 - alpha_hedge) * R_unhedged + alpha_hedge * R_china

cumulative_df <- tibble(
  Date = valid_dates,
  Unhedged = cumsum(R_unhedged),
  Hedged = cumsum(R_hedged)
) |>
  pivot_longer(cols = c(Unhedged, Hedged), names_to = "Portfolio", values_to = "CumulativeReturn")

cumulative_plot <- ggplot(cumulative_df, aes(Date, CumulativeReturn, color = Portfolio)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Unhedged" = "#b53a2d", "Hedged" = "#1d6f8c")) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Hedged Portfolio Reduced Currency-Driven Volatility",
    subtitle = "Cumulative returns for USD-exposed equities versus a partially hedged portfolio",
    x = NULL,
    y = "Cumulative return"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.title = element_blank())

ggsave(
  filename = file.path(figures_dir, "cumulative-returns.png"),
  plot = cumulative_plot,
  width = 10,
  height = 6,
  dpi = 160
)

loss_df <- tibble(
  Date = valid_dates,
  Unhedged = -V0 * R_unhedged,
  Hedged = -V0 * R_hedged
)

emp_var <- function(x, p) as.numeric(quantile(x, probs = p, type = 1))
emp_es <- function(x, p) mean(x[x >= emp_var(x, p)])
p_levels <- c(0.90, 0.95, 0.99)

risk_metrics <- tibble(
  Confidence = rep(p_levels, each = 4),
  Portfolio = rep(c("Unhedged", "Unhedged", "Hedged", "Hedged"), times = length(p_levels)),
  Metric = rep(c("VaR", "ES", "VaR", "ES"), times = length(p_levels)),
  Value = c(
    unlist(lapply(p_levels, function(p) c(emp_var(loss_df$Unhedged, p), emp_es(loss_df$Unhedged, p)))),
    unlist(lapply(p_levels, function(p) c(emp_var(loss_df$Hedged, p), emp_es(loss_df$Hedged, p))))
  )
) |>
  mutate(Confidence = paste0(Confidence * 100, "%")) |>
  arrange(Confidence, Portfolio, Metric)

# Rebuild into the intended order after vector assembly
risk_metrics <- bind_rows(lapply(p_levels, function(p) {
  tibble(
    Confidence = paste0(p * 100, "%"),
    Portfolio = c("Unhedged", "Unhedged", "Hedged", "Hedged"),
    Metric = c("VaR", "ES", "VaR", "ES"),
    Value = c(
      emp_var(loss_df$Unhedged, p),
      emp_es(loss_df$Unhedged, p),
      emp_var(loss_df$Hedged, p),
      emp_es(loss_df$Hedged, p)
    )
  )
}))

risk_plot <- ggplot(risk_metrics, aes(Confidence, Value, fill = Portfolio)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  facet_wrap(~ Metric, scales = "free_y") +
  scale_fill_manual(values = c("Unhedged" = "#b53a2d", "Hedged" = "#1d6f8c")) +
  labs(
    title = "Tail Risk Falls After Hedging",
    subtitle = "Empirical Value at Risk and Expected Shortfall across confidence levels",
    x = "Confidence level",
    y = "Loss"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.title = element_blank())

ggsave(
  filename = file.path(figures_dir, "risk-metrics.png"),
  plot = risk_plot,
  width = 10,
  height = 6,
  dpi = 160
)
