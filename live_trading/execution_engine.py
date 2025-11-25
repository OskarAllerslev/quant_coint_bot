import json
import numpy as np
import asyncio
from ib_insync import *
import os
import datetime
# Fix til Positron/Jupyter loops
import nest_asyncio
nest_asyncio.apply()

# --- SETUP ---
CONFIG_PATH = "config\\strategy_params.json"
IB_PORT = 4001 # Ret til 7497 hvis du bruger TWS, 4001 for Gateway
CLIENT_ID =3 

class CointegrationBot:
    def __init__(self):
        self.ib = IB()
        self.params = {}
        self.contracts = []
        self.tickers = []
        self.is_running = True
        self.current_position = 0 
        self.account_id = ""

    def load_config(self):
        with open(CONFIG_PATH, 'r') as f:
            self.params = json.load(f)
        print(f"[CONFIG] Indlæst. Hedge Ratios: {self.params['hedge_ratios']}")

    async def run(self):
        # 1. Forbind
        try:
            print(f"[SYSTEM] Forbinder til port {IB_PORT}...")
            await self.ib.connectAsync('127.0.0.1', IB_PORT, clientId=CLIENT_ID)
            print("[SYSTEM] Forbundet!")
        except Exception as e:
            print(f"[ERROR] Kunne ikke forbinde: {e}")
            return

        # 2. Opsætning
        self.ib.reqMarketDataType(3) # Delayed data
        self.load_config()
        
        # Hent konto ID (Vigtigt for at se balance)
        self.account_id = self.ib.managedAccounts()[0]
        
        # PRINT KONTO STATUS VED START
        await self.print_account_summary()

        # 3. Kontrakter
        self.tickers = self.params['tickers']
        self.contracts = [Stock(symbol, 'SMART', 'USD') for symbol in self.tickers]
        
        print("[SYSTEM] Validerer kontrakter...")
        self.contracts = await self.ib.qualifyContractsAsync(*self.contracts)
        
        # 4. Data stream
        for contract in self.contracts:
            self.ib.reqMktData(contract, '', False, False)
        
        print("[SYSTEM] Bot aktiv. Tryk Ctrl+C for at stoppe.")
        print("-" * 60)
        
        # 5. Loop
        while self.is_running:
            await asyncio.sleep(5) 
            self.check_signal()

    async def print_account_summary(self):
        """Henter og printer kontoens totale værdi"""
        print(f"[KONTO] Henter data for konto: {self.account_id}...")
        
        # Vi beder om 'NetLiquidation' (Total værdi) og 'TotalCashValue'
        summary = await self.ib.accountSummaryAsync(self.account_id)
        
        # Find værdierne i listen
        net_liq = next((v.value for v in summary if v.tag == 'NetLiquidation'), 'N/A')
        cash = next((v.value for v in summary if v.tag == 'TotalCashValue'), 'N/A')
        buying_power = next((v.value for v in summary if v.tag == 'BuyingPower'), 'N/A')
        
        print(f"   >>> KONTO STATUS ({self.account_id}) <<<")
        print(f"   Total Værdi (Equity): {net_liq} USD")
        print(f"   Fri Kontantbeholdning: {cash} USD")
        print(f"   Købekraft: {buying_power} USD")
        print("-" * 60)

    def get_portfolio_pnl(self):
        """Beregner samlet urealiseret PnL for alle positioner"""
        pnl = 0.0
        portfolio = self.ib.portfolio()
        for item in portfolio:
            pnl += item.unrealizedPNL
        return pnl

    def check_signal(self):
        # 1. Hent priser
        prices = []
        for contract in self.contracts:
            ticker = self.ib.ticker(contract)
            price = ticker.marketPrice()
            prices.append(price)
        
        if any(np.isnan(p) or p <= 0 for p in prices):
            print(f"[DATA] Venter på priser... {prices}")
            return

        # 2. Log transform?
        if self.params.get('use_log_prices', False):
            calc_prices = np.log(np.array(prices))
        else:
            calc_prices = np.array(prices)

        # 3. Beregn Spread (Håndter intercept korrekt)
        all_weights = np.array(self.params['hedge_ratios'])
        intercept = 0.0
        coeffs = all_weights
        
        if len(all_weights) == len(calc_prices) + 1:
            coeffs = all_weights[:-1]
            intercept = all_weights[-1]
        
        spread_val = np.dot(calc_prices, coeffs) + intercept
        
        # 4. Z-Score
        mu = self.params['spread_mean']
        sigma = self.params['spread_std']
        z_score = (spread_val - mu) / sigma

        # 5. Hent PnL
        current_pnl = self.get_portfolio_pnl()

        # 6. Print Status Linje
        timestamp = datetime.datetime.now().strftime("%H:%M:%S")
        # Farvekoder i output (Positiv PnL = Godt)
        pnl_str = f"{current_pnl:+.2f}"
        
        print(f"[{timestamp}] Spread: {spread_val:.3f} | Z: {z_score:+.2f} | PnL: {pnl_str} USD | Pos: {self.current_position}")

        # --- HANDELS LOGIK ---
        entry_z = self.params['entry_z_score']
        exit_z = self.params['exit_z_score']

        if self.current_position == 0 and z_score < -entry_z:
            print(">>> SIGNAL: LONG SPREAD <<<")
            self.execute_trade("LONG", coeffs)
            self.current_position = 1
        
        elif self.current_position == 0 and z_score > entry_z:
            print(">>> SIGNAL: SHORT SPREAD <<<")
            self.execute_trade("SHORT", coeffs)
            self.current_position = -1
        
        elif self.current_position != 0 and abs(z_score) < exit_z:
            print(">>> SIGNAL: CLOSE POSITION (Take Profit) <<<")
            self.execute_trade("CLOSE", coeffs)
            self.current_position = 0

    def execute_trade(self, direction, weights):
        base_qty = 10 
        trades = []
        print("\n--- EKSEKVERER ORDRER ---")
        
        for i, contract in enumerate(self.contracts):
            w = weights[i]
            qty = round(abs(w * base_qty))
            if qty == 0: continue

            action = ''
            if direction == "CLOSE":
                # LUKNING (Simplificeret: Vi lukker alt vi har i porteføljen for denne ticker)
                # I en rigtig bot skal dette være mere præcist
                pos = next((p for p in self.ib.portfolio() if p.contract.symbol == contract.symbol), None)
                if pos and pos.position != 0:
                    action = 'SELL' if pos.position > 0 else 'BUY'
                    qty = abs(pos.position) # Luk hele positionen
                else:
                    continue # Ingen position at lukke
            
            elif direction == "LONG":
                action = 'BUY' if w > 0 else 'SELL'
            elif direction == "SHORT":
                action = 'SELL' if w > 0 else 'BUY'

            # Opret Ordre
            order = MarketOrder(action, qty)
            trade = self.ib.placeOrder(contract, order)
            trades.append(trade)
            print(f"   -> {action} {qty} {contract.symbol}")
        
        print("-------------------------\n")
        return trades

if __name__ == '__main__':
    bot = CointegrationBot()
    try:
        asyncio.run(bot.run())
    except KeyboardInterrupt:
        print("\n[SYSTEM] Stopping bot (User Interrupt)...")
        bot.ib.disconnect()
        print("[SYSTEM] Disconnected.")