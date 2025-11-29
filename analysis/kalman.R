library(IBrokers)
library(dlm)
library(dplyr)
library(tidyr)
library(ggplot2)
library(data.table)

# --- 1. Funktioner til IB API ---
historical_data <- function(conn, equity, barSize, duration, ...) {
  dat <- data.table::as.data.table(
    IBrokers::reqHistoricalData(
      conn     = conn,
      Contract = equity,
      barSize  = barSize,
      duration = duration,
      ...
    )
  )
  return(dat)
}

conn_func <- function(clientId, port, ...) {
  IBrokers::twsConnect(
    clientId = clientId, 
    port = port, 
    ...
  )
}

# --- 2. Hent Data ---
# Sørg for at TWS eller IB Gateway kører
tws <- conn_func(clientId = 1, port = 4002)
spy <- IBrokers::twsEquity(symbol = "SPY")

prices <- historical_data(
  conn     = tws, 
  equity   = spy, 
  barSize  = "1 day", 
  duration = "2 Y" # Vi tager 2 år for at få flere trades
)

# Luk forbindelsen pænt
close(tws) 

# --- 3. Preprocessing og Model Setup ---
df_mod <- prices |> 
  dplyr::mutate(log_close = log(SPY.Close)) |> 
  dplyr::select(index, log_close) 

# Beregn baseline varians for skalering
raw_var <- var(diff(df_mod$log_close), na.rm = TRUE)

# Model 1: Fast Filter (Lav støj-straf -> Følger tæt)
# Højere dW/dV ratio
mod_fast <- dlm::dlmModPoly(
  order = 1, 
  dV    = raw_var * 5,   
  dW    = raw_var * 0.8
)

# Model 2: Slow Filter (Høj støj-straf -> Udglatter meget)
# Lavere dW/dV ratio
mod_slow <- dlm::dlmModPoly(
  order = 1, 
  dV    = raw_var * 150, 
  dW    = raw_var * 0.2
)

# --- 4. Kør Filtre ---
filt_fast <- dlm::dlmFilter(df_mod$log_close, mod_fast)
filt_slow <- dlm::dlmFilter(df_mod$log_close, mod_slow)

# --- 5. Saml Resultater og Signaler ---
results <- df_mod |>
  dplyr::mutate(
    Observed    = exp(log_close),
    # Drop m0 og transformer tilbage
    Fast_Filter = exp(as.numeric(dlm::dropFirst(filt_fast$m))),
    Slow_Filter = exp(as.numeric(dlm::dropFirst(filt_slow$m))),
    
    # Generer Signal: Long hvis Fast > Slow, ellers Short
    Signal      = dplyr::if_else(Fast_Filter > Slow_Filter, "Long", "Short")
  )

# --- 6. Backtest (Beregning af Afkast) ---
backtest <- results |>
  dplyr::arrange(index) |>
  dplyr::mutate(
    # Markedsafkast (Log returns)
    market_return = log_close - dplyr::lag(log_close),
    
    # Position: 1 for Long, -1 for Short
    position = dplyr::if_else(Signal == "Long", 1, -1),
    
    # VIGTIGT: Lag positionen 1 dag. 
    # Signalet ved lukketid i dag bestemmer afkastet i morgen.
    prev_position = dplyr::lag(position, 1),
    
    # Strategi afkast
    strategy_return = prev_position * market_return
  ) |>
  tidyr::drop_na() |> # Fjern de første rækker med NA pga. lag
  dplyr::mutate(
    # Equity Curves (Start indeks 100)
    Equity_BuyHold  = 100 * exp(cumsum(market_return)),
    Equity_Strategy = 100 * exp(cumsum(strategy_return))
  )

# --- 7. Visualisering: Signaler ---
# Forbereder data til plot 1
plot_signals <- results |>
  tidyr::pivot_longer(
    cols = c(Observed, Fast_Filter, Slow_Filter),
    names_to = "Type",
    values_to = "Price"
  )

plot1 <- ggplot2::ggplot(plot_signals, ggplot2::aes(x = index, y = Price, color = Type)) +
  ggplot2::geom_line(data = dplyr::filter(plot_signals, Type == "Observed"), 
                     color = "grey85", linewidth = 0.5) +
  ggplot2::geom_line(data = dplyr::filter(plot_signals, Type != "Observed"), 
                     linewidth = 0.8) +
  ggplot2::scale_color_manual(values = c("Fast_Filter" = "darkgreen", "Slow_Filter" = "darkred")) +
  ggplot2::labs(title = "Kalman Filter Crossover", y = "Price", x = NULL) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "bottom")

# --- 8. Visualisering: Performance (Equity Curve) ---
plot_perf <- backtest |>
  dplyr::select(index, Equity_BuyHold, Equity_Strategy) |>
  tidyr::pivot_longer(-index, names_to = "Strategy", values_to = "Value")

plot2 <- ggplot2::ggplot(plot_perf, ggplot2::aes(x = index, y = Value, color = Strategy)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::scale_color_manual(values = c("Equity_BuyHold" = "grey", "Equity_Strategy" = "blue")) +
  ggplot2::labs(title = "Strategy Performance vs. Buy & Hold", y = "Indexed Value (100)", x = NULL) +
  ggplot2::theme_minimal() +
  ggplot2::theme(legend.position = "bottom")

# Print plots
print(plot1)
print(plot2)

# Print slutresultat
final_stats <- backtest |>
  dplyr::summarise(
    Total_Return_BuyHold = (last(Equity_BuyHold)/100 - 1) * 100,
    Total_Return_Strategy = (last(Equity_Strategy)/100 - 1) * 100
  )
print(final_stats)
