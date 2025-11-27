import json
import csv
import numpy as np
import asyncio
from ib_insync import *
import os
import datetime
import math
import yfinance as yf
import pandas as pd # Husk pandas til reindex
import nest_asyncio
nest_asyncio.apply()

# ==============================================================================
#  KONFIGURATION
# ==============================================================================

# VÆLG DIN DATAKILDE HER: "YAHOO" eller "IBKR"
# "YAHOO": God til Paper Trading (forsinket/gratis live data)
# "IBKR":  Brug KUN hvis du har købt Live Market Data abonnement hos IBKR
DATA_SOURCE = "YAHOO" 

DRY_RUN = False            # False = Live/Paper (Rigtige ordrer sendes)
RESET_LOG_ON_START = True # True = Slet logfil ved start (Godt til test), False = Behold historik
ALLOCATION_PCT = 0.20      # Vi bruger 20% af kontoens værdi pr. trade
MIN_CASH_REQUIRED = 2000   # Sikkerhedsbuffer (USD)

CONFIG_PATH = "config/strategy_params.json"
IB_PORT = 4002 
CLIENT_ID = 2025

class CointegrationBot:
    def __init__(self):
        self.ib = IB()
        self.params = {}
        self.contracts = []
        self.tickers = []
        self.is_running = True
        self.current_position = 0 
        self.account_id = None
        
        self.net_liquidation = 0.0
        self.available_funds = 0.0
        self.virtual_pos = {} 
        self.virtual_cash = 100000.0 

        if not os.path.exists("logs"): os.makedirs("logs")
        
        # Slet gammel log hvis konfigureret
        log_file = "logs/trading_log.csv"
        if RESET_LOG_ON_START and os.path.exists(log_file):
            try:
                os.remove(log_file)
                print(f"[SYSTEM] Logfil '{log_file}' er nulstillet.")
            except Exception as e:
                print(f"[SYSTEM] Kunne ikke nulstille logfil: {e}")

    def log_data_to_csv(self, z_score, spread_val, pnl, exposure):
        try:
            log_file = "logs/trading_log.csv"
            file_exists = os.path.isfile(log_file)
            with open(log_file, "a", newline='') as f:
                writer = csv.writer(f)
                if not file_exists:
                    writer.writerow(["timestamp", "z_score", "spread", "pnl", "exposure", "position"])
                writer.writerow([
                    datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
                    round(z_score, 6), round(spread_val, 6), round(pnl, 2),
                    round(exposure, 2), self.current_position
                ])
        except Exception: pass

    def load_config(self):
        try:
            with open(CONFIG_PATH, 'r') as f: self.params = json.load(f)
            print(f"[CONFIG] Indlæst fra fil. Hedge Ratios: {self.params['hedge_ratios']}")
        except FileNotFoundError:
            print(f"[CRITICAL] Config mangler: {CONFIG_PATH}"); self.is_running = False

    async def run(self):
        print("="*60)
        print(f"STARTER PRO TRADING BOT")
        print(f"MODE: {'SIMULATION (DRY RUN)' if DRY_RUN else 'LIVE TRADING'}")
        print(f"DATA KILDE: {DATA_SOURCE}")
        print("="*60)

        # 1. FORBINDELSE (Kun til ordrer og balance hvis Yahoo, ellers alt)
        try:
            await self.ib.connectAsync('127.0.0.1', IB_PORT, clientId=CLIENT_ID)
            print("[SYSTEM] Forbundet til IBKR!")
            await asyncio.sleep(1)
        except Exception as e:
            print(f"[FATAL] Kunne ikke forbinde: {e}"); return

        self.account_id = self.ib.managedAccounts()[0]
        print(f"[KONTO]  Aktiv Konto: {self.account_id}")
        
        if self.account_id.startswith('U') and not self.account_id.startswith('DU'):
            print("! ADVARSEL ! LIVE KONTO DETEKTERET !"); await asyncio.sleep(2)

        self.ib.client.reqAccountUpdates(True, self.account_id)
        
        # Hvis vi bruger IBKR data, skal vi sætte data type
        if DATA_SOURCE == "IBKR":
            self.ib.reqMarketDataType(1) # 1 = Live, 3 = Delayed
        else:
            self.ib.reqMarketDataType(3) # Delayed er fint til bare at holde forbindelsen i live
        
        # 2. STRATEGI
        self.load_config()
        self.tickers = self.params['tickers']
        
        self.contracts = [Stock(symbol, 'SMART', 'USD') for symbol in self.tickers]
        print("[SYSTEM] Validerer kontrakter hos IBKR...")
        self.contracts = await self.ib.qualifyContractsAsync(*self.contracts)
        
        for t in self.tickers: self.virtual_pos[t] = 0

        # 3. RESUME LOGIC
        if not DRY_RUN:
            print("[SYSTEM] Tjekker eksisterende positioner...")
            await self.sync_initial_position()
            pos_text = "NEUTRAL"
            if self.current_position == 1: pos_text = "LONG SPREAD"
            elif self.current_position == -1: pos_text = "SHORT SPREAD"
            print(f"[RESUME] Status: {pos_text}")

        # Bestem loop hastighed (Yahoo er langsommere)
        loop_delay = 10 if DATA_SOURCE == "YAHOO" else 5
        print(f"\n[SYSTEM] Bot er KLAR. Henter data fra {DATA_SOURCE} hver {loop_delay}s...")
        
        # 4. MAIN LOOP
        while self.is_running:
            await self.update_account_info() 
            await self.check_signal() 
            await asyncio.sleep(loop_delay) 

    async def sync_initial_position(self):
        portfolio = self.ib.portfolio()
        if not self.tickers: return
        primary_ticker = self.tickers[0]
        primary_pos = next((p for p in portfolio if p.contract.symbol == primary_ticker), None)
        if primary_pos and primary_pos.position != 0:
            self.current_position = 1 if primary_pos.position > 0 else -1
        else:
            self.current_position = 0

    async def update_account_info(self):
        if DRY_RUN:
            self.net_liquidation = self.virtual_cash; self.available_funds = self.virtual_cash; return
        try:
            summary = await self.ib.accountSummaryAsync(self.account_id)
            for item in summary:
                if item.account == self.account_id:
                    if item.tag == 'NetLiquidation': self.net_liquidation = float(item.value)
                    elif item.tag == 'AvailableFunds': self.available_funds = float(item.value)
        except Exception: pass

    def calculate_dynamic_quantities(self, current_prices, hedge_ratios):
        target_exposure = self.net_liquidation * ALLOCATION_PCT
        weights = np.array(hedge_ratios)
        if len(weights) > len(current_prices): weights = weights[:-1] 
        
        unit_cost_usd = sum(abs(w) * p for w, p in zip(weights, current_prices))
        if unit_cost_usd == 0: return [], 0

        num_units = target_exposure / unit_cost_usd
        quantities = [int(math.floor(num_units * abs(w))) for w in weights]
        return quantities, unit_cost_usd * num_units
    
    def calculate_exposure(self, current_prices):
        gross_exposure = 0.0
        for i, contract in enumerate(self.contracts):
            qty = 0
            if DRY_RUN: qty = self.virtual_pos.get(contract.symbol, 0)
            else:
                pos = next((p for p in self.ib.portfolio() if p.contract.symbol == contract.symbol), None)
                if pos: qty = pos.position
            gross_exposure += abs(qty) * current_prices[i]
        return gross_exposure

    # --- DATAKILDE 1: YAHOO FINANCE (UPDATED - NU MED FAST INFO) ---
    def get_prices_from_yahoo(self):
        try:
            # Vi bruger Tickers objektet til at hente snapshot data
            # Dette er hurtigere og mere "live" end download()
            tickers_obj = yf.Tickers(" ".join(self.tickers))
            prices = []
            
            for ticker_symbol in self.tickers:
                # fast_info indeholder den absolut nyeste pris
                ticker = tickers_obj.tickers[ticker_symbol]
                
                # Prøv at hente last_price
                try:
                    price = ticker.fast_info.get('last_price')
                except:
                    price = None

                # Fallback til history hvis fast_info fejler
                if price is None or np.isnan(price):
                     hist = ticker.history(period="1d", interval="1m")
                     if not hist.empty:
                         price = hist['Close'].iloc[-1]
                
                if price:
                    prices.append(float(price))
                else:
                    prices.append(np.nan)
            
            return prices
        except Exception as e:
            print(f"[DATA ERROR] Yahoo fejlede: {e}")
            return []

    # --- DATAKILDE 2: IBKR NATIVE (Robust) ---
    async def get_prices_from_ibkr(self):
        prices = []
        for c in self.contracts:
            # Vi bruger reqHistoricalDataAsync for at omgå snapshot-problemer på Paper
            # På rigtig Live konto kan man skifte til reqTickersAsync
            try:
                bars = await self.ib.reqHistoricalDataAsync(
                    c, endDateTime='', durationStr='60 S', barSizeSetting='1 min', 
                    whatToShow='TRADES', useRTH=False, formatDate=1
                )
                if bars: prices.append(bars[-1].close)
                else: prices.append(np.nan)
            except: prices.append(np.nan)
        return prices

    async def check_signal(self):
        # A. HENT PRISER BASERET PÅ KILDE
        prices = []
        
        if DATA_SOURCE == "YAHOO":
            # Kør Yahoo i en separat tråd for ikke at blokere
            loop = asyncio.get_event_loop()
            prices = await loop.run_in_executor(None, self.get_prices_from_yahoo)
        elif DATA_SOURCE == "IBKR":
            prices = await self.get_prices_from_ibkr()
        
        if not prices or len(prices) != len(self.tickers) or any(np.isnan(p) or p <= 0 for p in prices):
            print(f"[DATA] Venter på data fra {DATA_SOURCE}...")
            return

        # B. BEREGN Z-SCORE
        if self.params.get('use_log_prices', False): calc_prices = np.log(np.array(prices))
        else: calc_prices = np.array(prices)

        all_weights = np.array(self.params['hedge_ratios'])
        coeffs = all_weights[:-1] if len(all_weights) > len(prices) else all_weights
        intercept = all_weights[-1] if len(all_weights) > len(prices) else 0.0
        
        spread_val = np.dot(calc_prices, coeffs) + intercept
        z_score = (spread_val - self.params['spread_mean']) / self.params['spread_std']

        # C. STATISTIK
        exposure = self.calculate_exposure(prices)
        if DRY_RUN: real_pnl = self.virtual_cash - 100000 
        else:
             active_syms = [c.symbol for c in self.contracts]
             real_pnl = sum(p.unrealizedPNL for p in self.ib.portfolio() if p.contract.symbol in active_syms)

        timestamp = datetime.datetime.now().strftime("%H:%M:%S")
        price_str = " | ".join([f"{t}:{p:.2f}" for t, p in zip(self.tickers, prices)])
        
        # --- PRINT MED KILDE INDIKATOR ---
        print(f"[{timestamp}] [SRC: {DATA_SOURCE}] {price_str}")
        print(f"           Z: {z_score:+.4f} | PnL: {real_pnl:+.2f} $ | Bal: {self.net_liquidation:.0f} $ | Pos: {self.current_position}")

        self.log_data_to_csv(z_score, spread_val, real_pnl, exposure)

        # D. SIGNALER
        entry_z = self.params['entry_z_score']
        exit_z = self.params['exit_z_score']

        if self.current_position == 0:
            if z_score < -entry_z: self.try_execute("LONG", coeffs, prices)
            elif z_score > entry_z: self.try_execute("SHORT", coeffs, prices)
        elif self.current_position != 0 and abs(z_score) < exit_z:
            print(">>> TAKE PROFIT SIGNAL <<<")
            self.execute_close(coeffs)

    def try_execute(self, direction, weights, current_prices):
        qtys, est_cost = self.calculate_dynamic_quantities(current_prices, weights)
        if est_cost < 100: return
        if not DRY_RUN and self.available_funds < (est_cost * 0.5) + MIN_CASH_REQUIRED:
            print(f"[SKIP] Ikke nok midler! Kræver {est_cost*0.5:.0f}")
            return

        print(f">>> SIGNAL: {direction} SPREAD (Est. Value: ${est_cost:.0f}) <<<")
        self.execute_basket(direction, weights, qtys)
        self.current_position = 1 if direction == "LONG" else -1

    def execute_basket(self, direction, weights, quantities):
        print(f"\n--- EKSEKVERER ({'SIM' if DRY_RUN else 'LIVE'}) ---")
        for i, contract in enumerate(self.contracts):
            qty = quantities[i]
            if qty == 0: continue
            w = weights[i]
            action = ''
            if direction == "LONG": action = 'BUY' if w > 0 else 'SELL'
            elif direction == "SHORT": action = 'SELL' if w > 0 else 'BUY'

            if DRY_RUN:
                print(f"   [SIM] {action} {qty} {contract.symbol}")
            else:
                order = MarketOrder(action, qty)
                if self.account_id: order.account = self.account_id
                self.ib.placeOrder(contract, order)
                print(f"   [LIVE] {action} {qty} {contract.symbol}")
        print("---------------------------------------\n")

    def execute_close(self, weights):
        print("\n--- LUKKER POSITIONER ---")
        if DRY_RUN: self.current_position = 0; return

        for pos in self.ib.portfolio():
            if pos.contract.symbol in self.tickers and pos.position != 0:
                action = 'SELL' if pos.position > 0 else 'BUY'
                qty = abs(pos.position)
                contract = next((c for c in self.contracts if c.symbol == pos.contract.symbol), None)
                if contract:
                    order = MarketOrder(action, qty)
                    if self.account_id: order.account = self.account_id
                    self.ib.placeOrder(contract, order)
                    print(f"   [LIVE] {action} {qty} {contract.symbol}")
        self.current_position = 0
        print("-------------------------\n")

if __name__ == '__main__':
    bot = CointegrationBot()
    try:
        asyncio.run(bot.run())
    except KeyboardInterrupt:
        print("\n[SYSTEM] Stopping bot..."); bot.ib.disconnect()
