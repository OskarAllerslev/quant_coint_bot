library(quantmod)
library(urca)
library(jsonlite)

# --- 1. SETUP ---
# tickers <- c("CVX", "XOM", "COP") # Energi Sektor Basket
# tickers <- c("BTC-USD", "ETH-USD") # Energi Sektor Basket
 tickers <- c("ETH-USD", "SOL-USD") # Energi Sektor Basket
start_date <- Sys.Date() - 180    # 1 års lookback
config_path <- "config/strategy_params.json"

print(paste("Henter data for:", paste(tickers, collapse=", ")))

# --- 2. HENT DATA (Yahoo Finance) ---
# Vi bruger 'Ad' (Adjusted Close) til beregningerne
data_env <- new.env()
getSymbols(tickers, src = "yahoo", from = start_date, env = data_env)

# Saml data i en data.frame
prices <- do.call(merge, lapply(tickers, function(t) Ad(get(t, envir = data_env))))
prices <- na.omit(prices)
colnames(prices) <- tickers

# --- 3. JOHANSEN TEST (URCA) ---
# Vi bruger log-priser for bedre statistisk robusthed
log_prices <- log(prices)

# Kør Johansen Test (Trace test)
jotest <- ca.jo(log_prices, type = "trace", K = 2, ecdet = "const")

# Vis resultater (For din egen skyld i konsollen)
# summary(jotest)

# --- 4. UDTRÆK HEDGE RATIOS ---
# Første eigenvector er den stærkeste cointegration vektor
# Vi normaliserer så første aktiv (CVX) har vægt 1
raw_weights <- jotest@V[, 1]
norm_weights <- raw_weights / raw_weights[1]

# vi finder vægte og konstant
n_assets <- length(tickers)
asset_weights <- norm_weights[1:n_assets]
intercept <- norm_weights[n_assets + 1]


# Beregn det historiske spread for at finde Mean og Std Dev
spread_series <- (as.matrix(log_prices) %*% asset_weights) + intercept
spread_mean <- mean(spread_series)
spread_std  <- sd(spread_series)

# Half-life beregning (Mean reversion hastighed) - Ornstein-Uhlenbeck
# Simpel version: Regress spread på lagged spread
spread_lag <- lag(spread_series, 1)
spread_diff <- diff(spread_series)
df_reg <- na.omit(data.frame(y = spread_diff, x = spread_lag[-length(spread_lag)])) # Fix length mismatch
ou_model <- lm(y ~ x, data = df_reg)
lambda <- -coef(ou_model)["x"]
half_life <- log(2) / lambda

print("--- KALIBRERING FÆRDIG ---")
print(paste("Hedge Ratios:", paste(round(norm_weights, 4), collapse = ", ")))
print(paste("Spread Mean:", round(spread_mean, 4)))
print(paste("Spread Std:", round(spread_std, 4)))
print(paste("Half-Life (dage):", round(half_life, 2)))

# --- 5. GEM TIL JSON (SÅ PYTHON KAN LÆSE DET) ---
# Vi gemmer alt Python skal bruge for at handle
export_list <- list(
  last_updated = as.character(Sys.time()),
  tickers = tickers,
  # Vi bruger as.numeric for at fjerne navne fra vektoren
  hedge_ratios = as.numeric(norm_weights), 
  spread_mean = as.numeric(spread_mean),
  spread_std = as.numeric(spread_std),
  entry_z_score = 2.0,
  exit_z_score = 0.5,
  use_log_prices = TRUE # Vigtigt flag da vi regnede på log
)
base::unlink("config/strategy_params.json")
write_json(export_list, config_path, pretty = TRUE, auto_unbox = TRUE)
print(paste("Parametre gemt i", config_path))
