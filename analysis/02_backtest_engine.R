library(quantmod)
library(urca)
library(PerformanceAnalytics)
library(jsonlite)

# ==============================================================================
# 1. STRATEGI FUNKTIONEN (MOTOREN)
# ==============================================================================

run_coint_strategy <- function(price_data, 
                               entry_z = 2.0, 
                               exit_z = 0.5, 
                               lookback_days = 252, 
                               rebalance_freq = "weeks") {
  
  # Sikr at vi arbejder med log priser
  log_prices <- log(price_data)
  n_assets <- ncol(log_prices)
  
  # Find rebalanseringspunkter
  ep <- endpoints(log_prices, on = rebalance_freq)
  start_index <- which(ep > lookback_days)[1]
  
  if (is.na(start_index)) return(NULL) # Ikke nok data
  
  # Beholdere
  oos_z_scores <- xts(numeric(0), order.by = as.Date(character(0)))
  oos_returns  <- xts(numeric(0), order.by = as.Date(character(0)))
  
  # --- WALK FORWARD LOOP ---
  for(i in start_index:(length(ep)-1)) {
    
    # Definer vinduer
    train_end   <- ep[i]
    train_start <- max(1, train_end - lookback_days)
    test_start  <- ep[i] + 1
    test_end    <- ep[i+1]
    
    if(test_start > test_end) next
    
    data_train <- log_prices[train_start:train_end, ]
    data_test  <- log_prices[test_start:test_end, ]
    
    # Johansen Test (Robusthed)
    jotest <- tryCatch({
      ca.jo(data_train, type = "trace", K = 2, ecdet = "const")
    }, error = function(e) return(NULL))
    
    if(is.null(jotest)) next
    
    # Udtræk vægte
    raw_weights <- jotest@V[, 1]
    norm_weights <- raw_weights / raw_weights[1]
    
    weights <- norm_weights[1:n_assets]
    intercept <- norm_weights[n_assets + 1]
    
    # Statistik på træning (Mean/Std)
    spread_train <- (as.matrix(data_train) %*% weights) + intercept
    mu_train <- mean(spread_train)
    sd_train <- sd(spread_train)
    
    # Beregn Z-Score på Test Data
    spread_test <- (as.matrix(data_test) %*% weights) + intercept
    z_test <- (spread_test - mu_train) / sd_train
    
    # Gem Z-score
    oos_z_scores <- rbind(oos_z_scores, xts(z_test, order.by = index(data_test)))
    
    # Beregn Portfolio Return (Basket)
    asset_ret_test <- diff(data_test)
    asset_ret_test[1, ] <- 0
    port_ret_test <- (asset_ret_test %*% weights)
    oos_returns <- rbind(oos_returns, xts(port_ret_test, order.by = index(data_test)))
  }
  
  # --- SIGNAL GENERERING ---
  signals <- oos_z_scores
  signals[] <- 0
  curr_pos <- 0
  z_vals <- as.numeric(oos_z_scores)
  
  for(k in 1:length(z_vals)) {
    z <- z_vals[k]
    if(is.na(z)) { signals[k] <- 0; next }
    
    if(curr_pos == 0) {
      if(z < -entry_z) curr_pos <- 1
      else if(z > entry_z) curr_pos <- -1
    } else if(curr_pos == 1) {
      if(z > -exit_z) curr_pos <- 0
    } else if(curr_pos == -1) {
      if(z < exit_z) curr_pos <- 0
    }
    signals[k] <- curr_pos
  }
  
  # --- BEREGN PERFORMANCE ---
  lagged_signals <- lag(signals, 1)
  merged <- merge(lagged_signals, oos_returns, join = "inner")
  colnames(merged) <- c("Signal", "Return")
  merged <- na.omit(merged)
  
  strategy_ret <- merged$Signal * merged$Return
  
  # Beregn Metrics
  sharpe <- SharpeRatio.annualized(strategy_ret)
  max_dd <- maxDrawdown(strategy_ret)
  trades <- strategy_ret[strategy_ret != 0]
  win_rate <- if(length(trades)>0) length(which(trades > 0))/length(trades) else 0
  
  # Returner en liste med alt vi skal bruge
  return(list(
    metrics = c(Sharpe = as.numeric(sharpe), MaxDD = as.numeric(max_dd), WinRate = as.numeric(win_rate)),
    returns = strategy_ret,
    params = c(Entry=entry_z, Exit=exit_z)
  ))
}

# ==============================================================================
# 2. EKSEKVERING & OPTIMERING
# ==============================================================================

# Definer Tickers (Prøv evt at ændre disse for at finde bedre sektorer)
my_tickers <- c("CVX", "XOM", "COP")
my_tickers <- c("NVDA", "TSM")

print("Henter data én gang for alle...")
data_env <- new.env()
# Hent 5 års data for at have masser at arbejde med
getSymbols(my_tickers, src = "yahoo", from = Sys.Date() - (365*5), env = data_env)
prices <- do.call(merge, lapply(my_tickers, function(t) Ad(get(t, envir = data_env))))
prices <- na.omit(prices)

# --- A. KØR ENKELT TEST (Din nuværende setup) ---
print("------------------------------------------------")
print("Kører basis backtest (Entry=2.0, Exit=0.5)...")
res <- run_coint_strategy(prices, entry_z = 2.0, exit_z = 0.5, lookback_days = 252)

print(paste("Sharpe:", round(res$metrics["Sharpe"], 2)))
print(paste("Drawdown:", round(res$metrics["MaxDD"] * 100, 2), "%"))

charts.PerformanceSummary(res$returns, main="Walk-Forward: CVX/XOM/COP")


# --- B. GRID SEARCH (OPTIMERING) ---
# Nu prøver vi at finde de bedste parametre automatisk
print("------------------------------------------------")
print("Starter Optimering (Leder efter bedste Entry/Exit)...")

entry_range <- seq(1.5, 3.0, by = 0.5) # Prøv 1.5, 2.0, 2.5, 3.0
exit_range  <- seq(0.0, 1.0, by = 0.5) # Prøv 0.0, 0.5, 1.0

results_df <- data.frame()

for(e in entry_range) {
  for(x in exit_range) {
    # Skip ugyldige kombinationer (hvor entry er lavere end exit)
    if(e <= x) next
    
    cat(sprintf("Tester Entry: %.1f / Exit: %.1f ... ", e, x))
    
    try({
      test_res <- run_coint_strategy(prices, entry_z = e, exit_z = x)
      
      # Gem resultat
      results_df <- rbind(results_df, data.frame(
        Entry = e,
        Exit = x,
        Sharpe = round(test_res$metrics["Sharpe"], 2),
        MaxDD = round(test_res$metrics["MaxDD"], 2),
        WinRate = round(test_res$metrics["WinRate"], 2)
      ))
      cat(sprintf("Sharpe: %.2f\n", test_res$metrics["Sharpe"]))
    }, silent=TRUE)
  }
}

print("------------------------------------------------")
print("TOP 5 PARAMETER SÆT:")
# Sorter efter højeste Sharpe
sorted_res <- results_df[order(-results_df$Sharpe), ]
print(head(sorted_res, 5))
