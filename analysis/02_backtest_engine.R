library(quantmod)
library(urca)
library(PerformanceAnalytics)
library(jsonlite)

# ==============================================================================
# 1. KONFIGURATION (RET HER FOR AT TESTE NYE IDEER)
# ==============================================================================

# "Global Super Majors" (Oliegiganter)
my_tickers <- c("KO", "PEP")

# Andre ideer du kan teste (bare udkommenter ovenstående og brug disse):
# my_tickers <- c("NVDA", "TSM")                # Tech Supply Chain
# my_tickers <- c("JPM", "BAC", "WFC", "C")     # US Storbanker
# my_tickers <- c("PEP", "KO")                  # Cola vs Pepsi

# Backtest Parametre
ENTRY_Z <- 2.15        # Gå ind når spreadet er 1.5 standardafvigelser væk
EXIT_Z  <- 0.5        # Gå ud når det kommer tilbage til 0.5
LOOKBACK_DAYS <- 252  # Brug 1 års historik til at finde hedge ratios
# REBALANCE_FREQ <- "weeks" # Genberegn hedge ratios hver uge
REBALANCE_FREQ <- "hours" # Genberegn hedge ratios hver uge

print(paste("Starter 100% ærlig Walk-Forward Backtest på:", paste(my_tickers, collapse=", ")))

# ==============================================================================
# 2. DATA HENTNING
# ==============================================================================

data_env <- new.env()
# Vi henter 5 års data for at have masser af historik til testen
# start_date <- Sys.Date() - (365*2)
start_date <- Sys.Date() - 7 

tryCatch({
  getSymbols(my_tickers, src = "yahoo", from = start_date, env = data_env,
  periodicity = "5minutes")
}, error = function(e) { stop(paste("Kunne ikke hente data:", e)) })

# Rens og saml data
prices_list <- list()
for(tk in my_tickers) {
  if(exists(tk, envir = data_env)) {
    prices_list[[tk]] <- quantmod::Cl(get(tk, envir = data_env))
  }
}

if(length(prices_list) < length(my_tickers)) {
  stop("Mangler data for nogle aktier. Tjek tickers.")
}

prices <- do.call(merge, prices_list)
prices <- na.omit(prices)
colnames(prices) <- my_tickers
log_prices <- log(prices)

# ==============================================================================
# 3. STRATEGI FUNKTION (WALK-FORWARD MOTOR)
# ==============================================================================

run_honest_backtest <- function(data, entry, exit, lookback, freq) {
  n_assets <- ncol(data)
  ep <- endpoints(data, on = freq)
  start_index <- which(ep > lookback)[1]
  
  if (is.na(start_index)) return(NULL) 
  
  # Beholdere til Out-of-Sample resultater
  oos_z_scores <- xts(numeric(0), order.by = as.Date(character(0)))
  oos_returns  <- xts(numeric(0), order.by = as.Date(character(0)))
  
  # Progress bar
  pb <- txtProgressBar(min = start_index, max = length(ep)-1, style = 3)
  
  for(i in start_index:(length(ep)-1)) {
    setTxtProgressBar(pb, i)
    
    # 1. TRÆNING (HISTORISK DATA)
    train_end   <- ep[i]
    train_start <- max(1, train_end - lookback)
    
    d_train <- data[train_start:train_end, ]
    
    # Johansen Test (Find relationen i fortiden)
    jotest <- tryCatch({
      ca.jo(d_train, type = "trace", K = 2, ecdet = "const")
    }, error = function(e) return(NULL))
    
    if(is.null(jotest)) next # Ingen cointegration denne uge -> ingen handel
    
    # Udtræk vægte
    raw_weights <- jotest@V[, 1]
    norm_weights <- raw_weights / raw_weights[1] # Normaliser til første aktiv
    
    weights <- norm_weights[1:n_assets]
    intercept <- norm_weights[n_assets + 1]
    
    # Beregn statistikken (Mean/Std) på træningsdata
    spread_train <- (as.matrix(d_train) %*% weights) + intercept
    mu_train <- mean(spread_train)
    sd_train <- sd(spread_train)
    
    if(is.na(sd_train) || sd_train == 0) next
    
    # 2. TEST (FREMTIDIG DATA - UDEN AT KIGGE!)
    test_start  <- ep[i] + 1
    test_end    <- ep[i+1]
    if(test_start > test_end) next
    
    d_test <- data[test_start:test_end, ]
    
    # Beregn Z-score på NY data med GAMLE parametre
    spread_test <- (as.matrix(d_test) %*% weights) + intercept
    z_test <- (spread_test - mu_train) / sd_train
    
    oos_z_scores <- rbind(oos_z_scores, xts(z_test, order.by = index(d_test)))
    
    # Beregn Basket Return
    asset_ret_test <- diff(d_test)
    asset_ret_test[1, ] <- 0
    port_ret_test <- (asset_ret_test %*% weights)
    oos_returns <- rbind(oos_returns, xts(port_ret_test, order.by = index(d_test)))
  }
  close(pb)
  
  if(length(oos_z_scores) == 0) return(NULL)

  # 3. GENERER SIGNALER
  signals <- oos_z_scores
  signals[] <- 0
  curr_pos <- 0
  z_vals <- as.numeric(oos_z_scores)
  
  for(k in 1:length(z_vals)) {
    z <- z_vals[k]
    if(is.na(z)) { signals[k] <- 0; next }
    
    if(curr_pos == 0) {
      if(z < -entry) curr_pos <- 1       # Long
      else if(z > entry) curr_pos <- -1  # Short
    } else if(curr_pos == 1) {
      if(z > -exit) curr_pos <- 0        # Close Long
    } else if(curr_pos == -1) {
      if(z < exit) curr_pos <- 0         # Close Short
    }
    signals[k] <- curr_pos
  }
  
  # 4. SAML RESULTATER
  lagged_signals <- lag(signals, 1) # Vigtigt: Handel sker næste dag
  merged <- merge(lagged_signals, oos_returns, join = "inner")
  colnames(merged) <- c("Signal", "Return")
  merged <- na.omit(merged)
  
  strategy_ret <- merged$Signal * merged$Return
  colnames(strategy_ret) <- "Strategy"
  
  return(strategy_ret)
}

# ==============================================================================
# 4. KØR TEST OG VIS RESULTAT
# ==============================================================================

print("Kører backtest...")
results <- run_honest_backtest(log_prices, ENTRY_Z, EXIT_Z, LOOKBACK_DAYS, REBALANCE_FREQ)

if(!is.null(results)) {
  
  # 1. PLOT (Manuelt for at undgå 'periodicity' fejl)
  # Vi beregner væksten: cumprod(1 + afkast)
  cumulative_ret <- cumprod(1 + results)
  plot(cumulative_ret, main = paste("Intraday (5m) Backtest:", paste(my_tickers, collapse="/")), 
       ylab = "Vækst af $1", major.ticks = "days", col = "blue")
  
  # 2. STATISTIK (Med manuel skalering)
  # Scale = Antal 5-min bars på et år (ca. 19656 for aktier)
  bars_per_year <- 12 * 6.5 * 252 
  
  sharpe <- SharpeRatio.annualized(results, scale = bars_per_year)
  
  # MaxDrawdown er uafhængig af tidsskala
  max_dd <- maxDrawdown(results)
  
  # Annualized Return kræver også scale
  ann_ret <- Return.annualized(results, scale = bars_per_year)
  
  print("------------------------------------------------")
  print(paste("Sharpe Ratio:", round(sharpe, 2)))
  print(paste("Årligt Afkast (Est.):", round(ann_ret * 100, 2), "%"))
  print(paste("Max Drawdown:", round(max_dd * 100, 2), "%"))
  print("------------------------------------------------")
  
} else {
  print("Ingen handler eller fejl i beregningen.")
}
