import ccxt
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from datetime import datetime, timedelta

# ==============================================================================
# 1. KONFIGURATION (VOLATILE PAIR)
# ==============================================================================

# Vi skifter til ETH vs SOL for at få nok volatilitet til at slå gebyrerne
SYMBOL_A = 'ETH/USDT'
SYMBOL_B = 'SOL/USDT'

TIMEFRAME = '1h'       
LOOKBACK_DAYS =180 
ENTRY_Z = 0.3          # JUSTERET: Lidt lavere threshold for at fange flere trades
EXIT_Z = 0.0           
TRADING_FEE = 0.000   # 0.10% fee

print(f"--- STARTER PRO KALMAN BACKTEST: {SYMBOL_A} vs {SYMBOL_B} ---")

# ==============================================================================
# 2. DATA HENTNING
# ==============================================================================

def fetch_data(symbol, timeframe, days):
    print(f"Henter data for {symbol}...")
    exchange = ccxt.binance()
    since = exchange.parse8601((datetime.now() - timedelta(days=days)).strftime('%Y-%m-%d %H:%M:%S'))
    
    all_ohlcv = []
    while since < exchange.milliseconds():
        try:
            ohlcv = exchange.fetch_ohlcv(symbol, timeframe, since, limit=1000)
            if len(ohlcv) == 0: break
            all_ohlcv += ohlcv
            since = ohlcv[-1][0] + 1
        except: break
            
    df = pd.DataFrame(all_ohlcv, columns=['timestamp', 'open', 'high', 'low', 'close', 'volume'])
    df['timestamp'] = pd.to_datetime(df['timestamp'], unit='ms')
    df.set_index('timestamp', inplace=True)
    return df['close']

try:
    price_a = fetch_data(SYMBOL_A, TIMEFRAME, LOOKBACK_DAYS)
    price_b = fetch_data(SYMBOL_B, TIMEFRAME, LOOKBACK_DAYS)
except:
    print("Fejl i datahentning"); exit()

df = pd.concat([price_a, price_b], axis=1).dropna()
df.columns = ['A', 'B']

# ==============================================================================
# 3. KALMAN FILTER (LOG PRICES)
# ==============================================================================
x = np.log(df['B'].values)
y = np.log(df['A'].values)

# --- TUNING HER ---
# Vi gør delta meget mindre for at gøre filteret "stivere" (mindre reaktivt).
# Det tvinger spreadet til at udvide sig (højere Z-score) før filteret tilpasser sig.
delta = 1e-5 # 0.00001 (Var 0.0001)
Vw = delta / (1 - delta) * np.eye(2)
Ve = 0.001

beta = np.zeros(len(df))
error = np.zeros(len(df))
Q = np.zeros(len(df))

P = np.zeros((2, 2))
R = np.zeros((2, 2))
beta_curr = np.zeros(2) 

for t in range(len(df)):
    xt = np.array([x[t], 1.0])
    y_hat = np.dot(xt, beta_curr)
    e_t = y[t] - y_hat
    error[t] = e_t
    
    Q_t = np.dot(np.dot(xt, R), xt.T) + Ve
    Q[t] = Q_t
    
    K = np.dot(R, xt.T) / Q_t
    beta_curr = beta_curr + K * e_t
    R = R - np.outer(K, np.dot(xt, R)) + Vw
    
    beta[t] = beta_curr[0]

df['hedge_ratio'] = beta
df['spread'] = error
df['z_score'] = df['spread'] / np.sqrt(Q)

# Fjern opvarmning
df = df.iloc[50:].copy()

# ==============================================================================
# 4. BACKTEST
# ==============================================================================
print("Beregner profit...")

df['ret_A'] = df['A'].pct_change()
df['ret_B'] = df['B'].pct_change()

# Signaler
df['position'] = 0
df.loc[df['z_score'] < -ENTRY_Z, 'position'] = 1  
df.loc[df['z_score'] > ENTRY_Z, 'position'] = -1 
df.loc[abs(df['z_score']) < 0.2, 'position'] = 0  

# State machine logic
pos = 0
pos_list = []
z_vals = df['z_score'].values
for z in z_vals:
    if pos == 0:
        if z < -ENTRY_Z: pos = 1
        elif z > ENTRY_Z: pos = -1
    elif pos == 1:
        if z > -EXIT_Z: pos = 0
    elif pos == -1:
        if z < EXIT_Z: pos = 0
    pos_list.append(pos)

df['position'] = pos_list
df['position_lag'] = df['position'].shift(1).fillna(0)

# BEREGN PnL
capital_split = 1 + df['hedge_ratio'].abs()
df['strategy_ret'] = df['position_lag'] * (df['ret_A'] - df['hedge_ratio'].shift(1) * df['ret_B']) / capital_split

# Fees
df['trades'] = df['position'].diff().abs()
fee_cost = df['trades'] * TRADING_FEE 
df['strategy_net'] = df['strategy_ret'] - fee_cost.fillna(0)

# Benchmark (50/50 Buy & Hold)
df['benchmark_ret'] = (0.5 * df['ret_A'] + 0.5 * df['ret_B'])

# Vækst
df['equity_strategy'] = (1 + df['strategy_net']).cumprod()
df['equity_benchmark'] = (1 + df['benchmark_ret']).cumprod()

# ==============================================================================
# 5. RESULTATER
# ==============================================================================
final_strat = df['equity_strategy'].iloc[-1]
final_bench = df['equity_benchmark'].iloc[-1]
total_trades = df['trades'].sum()

print("-" * 40)
print(f"RESULTAT (1 år): {SYMBOL_A} vs {SYMBOL_B}")
print("-" * 40)
print(f"Strategi Slutværdi: ${final_strat:.2f} ({(final_strat-1)*100:.1f}%)")
print(f"Benchmark Slutværdi:${final_bench:.2f} ({(final_bench-1)*100:.1f}%)")
print(f"Antal Handler:      {int(total_trades)}")
print("-" * 40)

plt.figure(figsize=(12, 8))
plt.subplot(2, 1, 1)
plt.plot(df.index, df['equity_strategy'], label='Cointegration Bot (Log Kalman)', color='green', linewidth=2)
plt.plot(df.index, df['equity_benchmark'], label='Buy & Hold (50/50)', color='gray', alpha=0.5)
plt.title(f'Strategi vs Buy & Hold: {SYMBOL_A} / {SYMBOL_B}')
plt.ylabel('Vækst af $1')
plt.legend(); plt.grid(True)

plt.subplot(2, 1, 2)
plt.plot(df.index, df['z_score'], label='Kalman Z-Score (Stivere)', color='blue', alpha=0.6)
plt.axhline(y=ENTRY_Z, color='r', ls='--'); plt.axhline(y=-ENTRY_Z, color='g', ls='--')
plt.legend(); plt.grid(True)
plt.tight_layout(); plt.show()