import ccxt
import time
import pandas as pd
import numpy as np
import json
import os

exchange = ccxt.bybit()

CONFIG_FILENAME = "config/strategy_params.json"



def load_config():
    paths_to_try = [CONFIG_FILENAME, "../" + CONFIG_FILENAME]

    for path in paths_to_try:
        if os.path.exists(path):
            with open(path, "r") as f:
                return json.load(f)
    print(f"Kunne ikke ifnde {CONFIG_FILENAME}")
    return None


def yahoo_to_ccxt_ticker(yahoo_ticker):
    """Oversætter 'BTC-USD' (Yahoo) til 'BTC/USDT' (Bybit/CCXT)"""
    # Fjern "-USD" og tilføj "/USDT"
    # Juster evt. hvis du handler futures (f.eks. BTC/USDT:USDT)
    clean = yahoo_ticker.replace("-USD", "")
    return f"{clean}/USDT"


def get_current_prices(tickers):
    """Henter live priser for en liste af tickers"""
    prices = []
    for t in tickers:
        ccxt_symbol = yahoo_to_ccxt_ticker(t)
        try:
            ticker_data = exchange.fetch_ticker(ccxt_symbol)
            prices.append(ticker_data['last'])
        except Exception as e:
            print(f"[DATA FEJL] Kunne ikke hente {ccxt_symbol}: {e}")
            prices.append(None)
        # Lille pause for at være høflig overfor API'et
        time.sleep(0.1) 
    return prices




def run_bot():
    print("--- STARTER CRYPTO BOT (CCXT) ---")
    
    # 1. Indlæs strategi fra R
    params = load_config()
    if not params: return

    r_tickers = params['tickers']
    hedge_ratios = np.array(params['hedge_ratios'])
    mean = params.get('spread_mean', 0.0) # Fallback til 0 hvis mangler
    std = params.get('spread_std', 1.0)   # Fallback til 1
    
    print(f"Strategi: {r_tickers}")
    print(f"Vægte:    {hedge_ratios}")

    while True:
        # 2. Hent Priser
        prices = get_current_prices(r_tickers)
        
        if None not in prices:
            # 3. Beregn Z-Score (Bruger Log-priser som i R)
            log_prices = np.log(np.array(prices))
            
            # Håndter Intercept (hvis R har givet os 1 vægt mere end antal aktiver)
            intercept = 0.0
            calc_weights = hedge_ratios
            
            if len(hedge_ratios) == len(prices) + 1:
                calc_weights = hedge_ratios[:-1] # De første N er vægte
                intercept = hedge_ratios[-1]     # Den sidste er konstant
            
            # Spread = (Price1*w1 + Price2*w2 ...) + Intercept
            spread = np.dot(log_prices, calc_weights) + intercept
            
            # Z-Score
            z_score = (spread - mean) / std
            
            # 4. Print Status
            price_str = " | ".join([f"{t}: {p:.2f}" for t, p in zip(r_tickers, prices)])
            print(f"{price_str}")
            print(f"Spread: {spread:.4f} | Z-Score: {z_score:.4f}")
            print("-" * 40)
            
        else:
            print("Mangler data... prøver igen.")

        time.sleep(5)


if __name__ == "__main__":
    run_bot()