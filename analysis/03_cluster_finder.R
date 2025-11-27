library(quantmod)
library(urca)
library(PerformanceAnalytics)
library(cluster)

# ==============================================================================
# 1. KONFIGURATION & UNIVERS
# ==============================================================================

tickers <- c(
  # Energi / Olie
  "XOM", "CVX", "COP", "SLB", "EOG", "VLO", "MPC", "PSX", "HES", "OXY", "HAL", "BKR",
  # Tech / Semi
  "NVDA", "AMD", "INTC", "TSM", "AVGO", "QCOM", "TXN", "MU", "ADI", "LRCX",
  # Banker
  "JPM", "BAC", "WFC", "C", "GS", "MS", "USB", "PNC",
  # Defensive / Consumer
  "KO", "PEP", "PG", "CL", "COST", "WMT"
)

# Backtest Parametre
LOOKBACK_DAYS <- 252
ENTRY_Z <- 2.0
EXIT_Z  <- 0.5

print(paste("Scanner", length(tickers), "aktier..."))

# ==============================================================================
# 2. DATA HENTNING
# ==============================================================================

data_env <- new.env()
# Hent 3 års data
tryCatch({
  getSymbols(tickers, src = "yahoo", from = Sys.Date() - (365*3), env = data_env)
}, error = function(e) { print(paste("Data download fejl:", e)) })

# Rens data
valid_tickers <- tickers[tickers %in% ls(data_env)]
prices <- do.call(merge, lapply(valid_tickers, function(t) Ad(get(t, envir = data_env))))
prices <- na.omit(prices)
colnames(prices) <- valid_tickers

# Log priser til analyse
log_prices <- log(prices)

# ==============================================================================
# 3. CLUSTERING (Reducer søgefeltet)
# ==============================================================================

print("Kører Clustering...")

# Beregn korrelationsmatrix
returns <- diff(log_prices)[-1,]
cor_mat <- cor(returns)
dist_mat <- as.dist(1 - cor_mat)
hc <- hclust(dist_mat)

# Løsere threshold (h=0.85) giver større grupper
groups <- cutree(hc, h = 0.85)

print(paste("Fandt", length(unique(groups)), "clusters."))
print(table(groups)) 

# ==============================================================================
# 4. JOHANSEN & BACKTEST ENGINE
# ==============================================================================

test_basket <- function(basket_tickers, data_log_prices) {
  
  pair_data <- data_log_prices[, basket_tickers]
  
  # A. SCREENING
  jotest_full <- tryCatch({
    ca.jo(pair_data, type = "trace", K = 2, ecdet = "const")
  }, error = function(e) return(NULL))
  
  if(is.null(jotest_full)) return(NULL)
  
  # Krav: Test statistic > Critical Value (10%)
  # Safety check for NA i teststat
  if(is.na(jotest_full@teststat[2]) || jotest_full@teststat[2] < jotest_full@cval[2, 1]) return(NULL)
  
  # B. WALK-FORWARD BACKTEST
  ep <- endpoints(pair_data, on = "weeks")
  start_idx <- which(ep > LOOKBACK_DAYS)[1]
  if(is.na(start_idx)) return(NULL)
  
  oos_returns <- xts(numeric(0), order.by = as.Date(character(0)))
  
  for(i in start_idx:(length(ep)-1)) {
    train_end <- ep[i]
    train_start <- max(1, train_end - LOOKBACK_DAYS)
    test_start <- ep[i] + 1
    test_end <- ep[i+1]
    
    if(test_start > test_end) next
    
    d_train <- pair_data[train_start:train_end, ]
    d_test  <- pair_data[test_start:test_end, ]
    
    # Johansen på træning
    jo_train <- tryCatch({ ca.jo(d_train, type="trace", K=2, ecdet="const") }, error=function(e) NULL)
    if(is.null(jo_train)) next
    
    # Udtræk vægte
    w_raw <- jo_train@V[,1]
    w_norm <- w_raw / w_raw[1]
    weights <- w_norm[1:length(basket_tickers)]
    intercept <- w_norm[length(basket_tickers)+1]
    
    # Z-score parametre
    spr_train <- (as.matrix(d_train) %*% weights) + intercept
    mu <- mean(spr_train, na.rm=TRUE)
    sigma <- sd(spr_train, na.rm=TRUE)
    
    # Safety Check: Hvis sigma er 0 eller NA, spring over
    if(is.na(sigma) || sigma == 0) next
    
    # Test Signal
    spr_test <- (as.matrix(d_test) %*% weights) + intercept
    z_test <- (spr_test - mu) / sigma
    
    # Håndter NA i Z-score
    if(any(is.na(z_test))) z_test[is.na(z_test)] <- 0
    
    # Signal
    sigs <- ifelse(z_test < -ENTRY_Z, 1, ifelse(z_test > ENTRY_Z, -1, 0))
    sig_lag <- lag(xts(sigs, order.by=index(d_test)), 1)
    
    # Afkast
    ret_test <- diff(d_test)
    ret_test[1,] <- 0
    port_ret <- (ret_test %*% weights)
    
    strat_ret <- sig_lag * port_ret
    oos_returns <- rbind(oos_returns, strat_ret)
  }
  
  if(length(oos_returns) < 50) return(NULL) # For lidt data
  
  oos_returns <- na.omit(oos_returns)
  
  # Beregn Sharpe (med safety check for flad kurve)
  sharpe <- tryCatch({
    SharpeRatio.annualized(oos_returns)
  }, error = function(e) NA)
  
  if(is.na(sharpe)) return(NULL)
  
  return(list(
    Sharpe = as.numeric(sharpe),
    Tickers = paste(basket_tickers, collapse="/")
  ))
}

# ==============================================================================
# 5. EXECUTION LOOP (2, 3, 4 AKTIVER)
# ==============================================================================

results <- data.frame(Basket=character(), Sharpe=numeric(), Size=numeric(), stringsAsFactors=FALSE)
unique_groups <- unique(groups)

print("Starter scanning af baskets (størrelse 2 til 4)...")

for(g in unique_groups) {
  cluster_tickers <- names(groups[groups == g])
  n_tickers <- length(cluster_tickers)
  
  if(n_tickers < 2) next
  
  print(paste("Scanner Cluster", g, "med", n_tickers, "aktier."))
  
  # Begræns til max 4 for at spare tid
  max_size <- min(n_tickers, 4) 
  
  for(basket_size in 2:max_size) {
    
    # Sikkerhed: Hvis klyngen er kæmpe (>12), spring over quad-kombinationer for at spare tid
    if(n_tickers > 12 && basket_size > 3) {
       # print("Skipper size 4 i stor klynge")
       next
    }
    
    combos <- combn(cluster_tickers, basket_size)
    num_combos <- ncol(combos)
    
    for(k in 1:num_combos) {
      basket <- combos[, k]
      
      # Kør testen (med tryCatch så hele loopet ikke crasher på én fejl)
      res <- tryCatch({
        test_basket(basket, log_prices)
      }, error = function(e) return(NULL))
      
      if(!is.null(res)) {
        results <- rbind(results, data.frame(Basket=res$Tickers, Sharpe=res$Sharpe, Size=basket_size))
        
        # Print kun "gode" fund live (Safety Check: !is.na)
        if(!is.na(res$Sharpe) && res$Sharpe > 1.0) {
           cat(sprintf("   >>> FUNDET [%d]: %s | Sharpe: %.2f\n", basket_size, res$Tickers, res$Sharpe))
        }
      }
    }
  }
}

# ==============================================================================
# 6. RESULTATER
# ==============================================================================

print("------------------------------------------------")
print("TOP 15 STRATEGIER (SORTERET EFTER SHARPE):")
print("------------------------------------------------")

results <- na.omit(results)
if(nrow(results) > 0) {
  final_ranking <- results[order(-results$Sharpe), ]
  print(head(final_ranking, 15))
  
  # Gem
  write.csv(final_ranking, "analysis/potential_baskets.csv", row.names=FALSE)
  print("Resultater gemt i 'analysis/potential_baskets.csv'")
} else {
  print("Ingen profitable baskets fundet med nuværende parametre.")
}
