library(quantmod)
library(urca)
library(PerformanceAnalytics)
library(cluster)

# ==============================================================================
# 1. KONFIGURATION: KRYPTO UNIVERS
# ==============================================================================

# Vi bruger Yahoo tickers for krypto (format: Ticker-USD)
tickers <- c(
  "BTC-USD", "ETH-USD", "BNB-USD", "SOL-USD", "XRP-USD", "ADA-USD", 
  "DOGE-USD", "TRX-USD", "DOT-USD", "MATIC-USD", "LTC-USD", "SHIB-USD",
  "AVAX-USD", "UNI-USD", "LINK-USD", "XLM-USD", "ATOM-USD", "XMR-USD"
)

# Krypto er volatilt, så vi kræver skrappere entry, men accepterer hurtigere trades
LOOKBACK_DAYS <- 180  # Kortere lookback (krypto ændrer sig hurtigt)
ENTRY_Z <- 2        # Højere krav til entry (større elastik)
EXIT_Z  <- 0.0
MAX_HALF_LIFE <- 30   # Vi vil have hurtige trades (under 2 uger)

print(paste("Scanner", length(tickers), "Krypto-par..."))
stats <- list(checked=0, passed_johansen=0, passed_all=0)

# ==============================================================================
# 2. DATA HENTNING
# ==============================================================================

data_env <- new.env()
# Hent 2 års data (Krypto historie er kortere relevant)
tryCatch({
  getSymbols(tickers, src = "yahoo", from = Sys.Date() - (365), env = data_env,
  periodicity = "5minutes")
}, error = function(e) { print(paste("Data download fejl:", e)) })

valid_tickers <- c()
prices_list <- list()

for(tk in tickers) {
  if(exists(tk, envir = data_env)) {
    p <- quantmod::Cl(get(tk, envir = data_env))
    # Rens for NA og manglende data
    if(sum(is.na(p)) < 50 && nrow(p) > 500) { 
       prices_list[[tk]] <- p
       valid_tickers <- c(valid_tickers, tk)
    }
  }
}

prices <- do.call(merge, prices_list)
prices <- na.omit(prices)
colnames(prices) <- valid_tickers
log_prices <- log(prices)

print(paste("Valide assets:", length(valid_tickers)))

# ==============================================================================
# 3. CLUSTERING (FIND SAMMENHÆNGE)
# ==============================================================================

print("Kører Clustering...")
returns <- diff(log_prices)[-1,]
cor_mat <- cor(returns)
dist_mat <- as.dist(1 - cor_mat)
hc <- hclust(dist_mat)
groups <- cutree(hc, h = 0.5) # Strammere clustering for krypto

print(paste("Fandt", length(unique(groups)), "clusters."))

# ==============================================================================
# 4. ANALYSE FUNKTION
# ==============================================================================

test_crypto_basket <- function(basket_tickers, data_log_prices) {
  
  pair_data <- data_log_prices[, basket_tickers]
  
  # A. SCREENING (JOHANSEN)
  jotest <- tryCatch({
    ca.jo(pair_data, type = "trace", K = 2, ecdet = "const")
  }, error = function(e) return(NULL))
  
  if(is.null(jotest)) return(NULL)
  
  # Krypto kræver stærkere bevis: 5% level
  idx <- length(basket_tickers)
  if(is.na(jotest@teststat[idx]) || jotest@teststat[idx] < jotest@cval[idx, 1]) return(NULL)
  
  # B. HALF-LIFE
  w_raw <- jotest@V[,1]
  w_norm <- w_raw / w_raw[1]
  weights <- w_norm[1:length(basket_tickers)]
  intercept <- w_norm[length(basket_tickers)+1]
  
  spread_full <- (as.matrix(pair_data) %*% weights) + intercept
  
  y_lag <- lag(spread_full, 1)
  y_diff <- diff(spread_full)
  reg_data <- na.omit(merge(y_diff, y_lag))
  
  if(nrow(reg_data) < 100) return(NULL)
  
  ou_model <- lm(reg_data[,1] ~ reg_data[,2])
  lambda <- -coef(ou_model)[2]
  half_life <- log(2) / lambda
  
  if(is.na(half_life) || lambda <= 0 || half_life > MAX_HALF_LIFE) return(NULL)
  
  # C. BACKTEST (Simpel Walk-Forward)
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
    
    # Genberegn Johansen
    jo_train <- tryCatch({ ca.jo(d_train, type="trace", K=2, ecdet="const") }, error=function(e) NULL)
    if(is.null(jo_train)) next
    
    w_n <- jo_train@V[,1] / jo_train@V[1,1]
    ws <- w_n[1:length(basket_tickers)]
    intc <- w_n[length(basket_tickers)+1]
    
    spr_train <- (as.matrix(d_train) %*% ws) + intc
    mu <- mean(spr_train, na.rm=TRUE)
    sigma <- sd(spr_train, na.rm=TRUE)
    if(is.na(sigma) || sigma == 0) next
    
    spr_test <- (as.matrix(d_test) %*% ws) + intc
    z_test <- (spr_test - mu) / sigma
    
    sigs <- ifelse(z_test < -ENTRY_Z, 1, ifelse(z_test > ENTRY_Z, -1, 0))
    sig_lag <- lag(xts(sigs, order.by=index(d_test)), 1)
    
    ret_test <- diff(d_test)
    ret_test[1,] <- 0
    port_ret <- (ret_test %*% ws)
    
    oos_returns <- rbind(oos_returns, sig_lag * port_ret)
  }
  
  if(length(oos_returns) < 50) return(NULL)
  oos_returns <- na.omit(oos_returns)
  sharpe <- tryCatch({ SharpeRatio.annualized(oos_returns) }, error = function(e) NA)
  
  if(is.na(sharpe)) return(NULL)
  
  return(list(
    Sharpe = as.numeric(sharpe),
    HalfLife = as.numeric(half_life),
    Tickers = paste(basket_tickers, collapse="/")
  ))
}

# ==============================================================================
# 5. EXECUTION LOOP
# ==============================================================================

results <- data.frame(Basket=character(), Sharpe=numeric(), HalfLife=numeric(), Size=numeric(), stringsAsFactors=FALSE)
unique_groups <- unique(groups)

print("Starter Crypto Scan (Par og Tripler)...")

for(g in unique_groups) {
  cluster_tickers <- names(groups[groups == g])
  n_tickers <- length(cluster_tickers)
  
  if(n_tickers < 2) next
  
  print(paste("Klynge", g, ":", n_tickers, "coins"))
  
  # Max size 3 for crypto
  max_size <- min(n_tickers, 3)
  
  for(basket_size in 2:max_size) {
    combos <- combn(cluster_tickers, basket_size)
    num_combos <- ncol(combos)
    
    for(k in 1:num_combos) {
      basket <- combos[, k]
      stats$checked <- stats$checked + 1
      
      res <- tryCatch({ test_crypto_basket(basket, log_prices) }, error = function(e) return(NULL))
      
      if(!is.null(res)) {
        stats$passed_all <- stats$passed_all + 1
        results <- rbind(results, data.frame(Basket=res$Tickers, Sharpe=res$Sharpe, HalfLife=res$HalfLife, Size=basket_size))
        
        if(res$Sharpe > 0) {
           cat(sprintf("   >>> CRYPTO FUNDET: %s | Sharpe: %.2f | HL: %.1f d\n", res$Tickers, res$Sharpe, res$HalfLife))
        }
      }
    }
  }
}

# ==============================================================================
# 6. RESULTAT
# ==============================================================================

print("------------------------------------------------")
results <- na.omit(results)
if(nrow(results) > 0) {
  final_ranking <- results[order(-results$Sharpe), ]
  print(head(final_ranking, 15))
  write.csv(final_ranking, "analysis/crypto_baskets.csv", row.names=FALSE)
} else {
  print("Ingen krypto-kandidater fundet.")
}
