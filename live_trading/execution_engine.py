import json
import csv
import numpy as np
import asyncio
from ib_insync import *
import os
import datetime
import math
import nest_asyncio
nest_asyncio.apply()

# ==============================================================================
#  PRODUCTION CONFIGURATION
# ==============================================================================

DRY_RUN = False            # False = Live/Paper (Rigtige ordrer sendes)
ALLOCATION_PCT = 0.20      # Vi bruger 20% af kontoens værdi pr. trade
MIN_CASH_REQUIRED = 2000   # Sikkerhedsbuffer (USD)

CONFIG_PATH = "config/strategy_params.json"
# VIGTIGT: Ret portnummer. 7497 (Paper TWS), 4002 (Paper Gateway)
IB_PORT = 4002 
CLIENT_ID = 10# Unikt ID for denne bot

class CointegrationBot:
    def __init__(self):
        self.ib = IB()
        self.params = {}
        self.contracts = []
        self.tickers = []
        self.is_running = True
        self.current_position = 0 
        self.account_id = None
        
        # Konto data placeholders
        self.net_liquidation = 0.0
        self.buying_power = 0.0
        self.available_funds = 0.0

        # Virtuel tracking (kun til DRY_RUN)
        self.virtual_pos = {} 
        self.virtual_cash = 100000.0 

        # Sørg for at log-mappen findes
        if not os.path.exists("logs"):
            os.makedirs("logs")

    def log_data_to_csv(self, z_score, spread_val, pnl, exposure):
        """Gemmer data til en CSV fil så Dashboardet kan læse det"""
        log_file = "logs/trading_log.csv"
        file_exists = os.path.isfile(log_file)
        
        try:
            with open(log_file, "a", newline='') as f:
                writer = csv.writer(f)
                # Skriv header hvis filen er ny
                if not file_exists:
                    writer.writerow(["timestamp", "z_score", "spread", "pnl", "exposure", "position"])
                
                # Skriv data
                writer.writerow([
                    datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
                    round(z_score, 4),
                    round(spread_val, 4),
                    round(pnl, 2),
                    round(exposure, 2),
                    self.current_position
                ])
        except Exception as e:
            print(f"[LOG ERROR] Kunne ikke skrive til CSV: {e}")

    def load_config(self):
        try:
            with open(CONFIG_PATH, 'r') as f:
                self.params = json.load(f)
            print(f"[CONFIG] Parametre indlæst. Hedge Ratios: {self.params['hedge_ratios']}")
        except FileNotFoundError:
            print(f"[CRITICAL] Kunne ikke finde config filen: {CONFIG_PATH}")
            self.is_running = False

    async def run(self):
        print("="*60)
        print(f"STARTER PRO TRADING BOT (Smart Resume & Logging Active)")
        print("="*60)

        # 1. FORBINDELSE
        try:
            await self.ib.connectAsync('127.0.0.1', IB_PORT, clientId=CLIENT_ID)
            print("[SYSTEM] Forbundet til IBKR!")
            await asyncio.sleep(1) # Opvarmning
        except Exception as e:
            print(f"[FATAL] Forbindelsesfejl: {e}")
            return

        # 2. ACCOUNT SETUP
        self.account_id = self.ib.managedAccounts()[0]
        print(f"[KONTO]  Aktiv Konto: {self.account_id}")
        
        # ADVARSEL HVIS LIVE
        if self.account_id.startswith('U') and not self.account_id.startswith('DU'):
            print("! ADVARSEL ! LIVE KONTO DETEKTERET !")
            await asyncio.sleep(2)

        # Brug client-niveau kald for at undgå async deadlock/freeze
        self.ib.client.reqAccountUpdates(True, self.account_id)
        self.ib.reqMarketDataType(3) 
        
        # 3. STRATEGI SETUP
        self.load_config()
        self.tickers = self.params['tickers']
        self.contracts = [Stock(symbol, 'SMART', 'USD') for symbol in self.tickers]
        
        print("[SYSTEM] Validerer kontrakter...")
        self.contracts = await self.ib.qualifyContractsAsync(*self.contracts)
        
        # Virtuel init
        for t in self.tickers: self.virtual_pos[t] = 0

        # --- TJEK EKSISTERENDE POSITIONER (AUTO-RESUME) ---
        if not DRY_RUN:
            print("[SYSTEM] Synkroniserer eksisterende positioner fra portefølje...")
            await self.sync_initial_position()
            pos_text = "NEUTRAL"
            if self.current_position == 1: pos_text = "LONG SPREAD"
            elif self.current_position == -1: pos_text = "SHORT SPREAD"
            print(f"[RESUME] Genoptager med status: {pos_text}")
        # --------------------------------------------------

        # 4. DATA STREAM
        print("[SYSTEM] Starter data stream...")
        for contract in self.contracts:
            self.ib.reqMktData(contract, '', False, False)
        
        print("\n[SYSTEM] Bot er KLAR og kører loop...")
        
        # 5. MAIN LOOP
        while self.is_running:
            await self.update_account_info() 
            await asyncio.sleep(5) 
            self.check_signal()

    async def sync_initial_position(self):
        """Finder ud af om vi allerede er i markedet ved genstart"""
        portfolio = self.ib.portfolio()
        
        # Tjek vores primære aktiv (den første i listen)
        primary_ticker = self.tickers[0]
        primary_pos = next((p for p in portfolio if p.contract.symbol == primary_ticker), None)
        
        if primary_pos and primary_pos.position != 0:
            # Gæt retning baseret på primær aktiv
            if primary_pos.position > 0:
                self.current_position = 1
            else:
                self.current_position = -1
        else:
            self.current_position = 0

    async def update_account_info(self):
        """Henter live konto-tal via AccountSummary (Polling)"""
        if DRY_RUN:
            self.net_liquidation = self.virtual_cash
            self.available_funds = self.virtual_cash
            return

        try:
            summary = await self.ib.accountSummaryAsync(self.account_id)
            for item in summary:
                if item.account == self.account_id:
                    if item.tag == 'NetLiquidation':
                        self.net_liquidation = float(item.value)
                    elif item.tag == 'AvailableFunds': 
                        self.available_funds = float(item.value)
        except Exception as e:
            # Ignorer fejl i enkelte kald, prøver igen om 5 sek
            pass

    def calculate_dynamic_quantities(self, current_prices, hedge_ratios):
        # 1. Target Exposure
        target_exposure = self.net_liquidation * ALLOCATION_PCT
        
        # 2. Unit Cost
        weights = np.array(hedge_ratios)
        if len(weights) > len(current_prices): weights = weights[:-1] 
        
        unit_cost_usd = sum(abs(w) * p for w, p in zip(weights, current_prices))
        if unit_cost_usd == 0: return [], 0

        # 3. Units
        num_units = target_exposure / unit_cost_usd
        
        # 4. Quantities
        quantities = []
        for w in weights:
            qty = math.floor(num_units * abs(w)) 
            quantities.append(int(qty))
            
        return quantities, unit_cost_usd * num_units
    
    def calculate_exposure(self, current_prices):
        """Hjælpefunktion til at beregne nuværende eksponering"""
        gross_exposure = 0.0
        for i, contract in enumerate(self.contracts):
            qty = 0
            if DRY_RUN:
                qty = self.virtual_pos.get(contract.symbol, 0)
            else:
                pos = next((p for p in self.ib.portfolio() if p.contract.symbol == contract.symbol), None)
                if pos: qty = pos.position
            gross_exposure += abs(qty) * current_prices[i]
        return gross_exposure

    def check_signal(self):
        # A. HENT PRISER
        prices = [self.ib.ticker(c).marketPrice() for c in self.contracts]
        if any(np.isnan(p) or p <= 0 for p in prices): return

        # B. BEREGN Z-SCORE
        if self.params.get('use_log_prices', False):
            calc_prices = np.log(np.array(prices))
        else:
            calc_prices = np.array(prices)

        all_weights = np.array(self.params['hedge_ratios'])
        coeffs = all_weights[:-1] if len(all_weights) > len(prices) else all_weights
        intercept = all_weights[-1] if len(all_weights) > len(prices) else 0.0
        
        spread_val = np.dot(calc_prices, coeffs) + intercept
        z_score = (spread_val - self.params['spread_mean']) / self.params['spread_std']

        # C. STATISTIK (PnL & Exposure)
        exposure = self.calculate_exposure(prices)
        
        if DRY_RUN:
             real_pnl = self.virtual_cash - 100000 
        else:
             active_syms = [c.symbol for c in self.contracts]
             real_pnl = sum(p.unrealizedPNL for p in self.ib.portfolio() if p.contract.symbol in active_syms)

        # D. LOGGING & PRINT
        timestamp = datetime.datetime.now().strftime("%H:%M:%S")
        print(f"[{timestamp}] Z: {z_score:+.2f} | PnL: {real_pnl:+.2f} $ | Bal: {self.net_liquidation:.0f} $ | Exp: {exposure:.0f} $ | Pos: {self.current_position}")

        # Gem til CSV (til Dashboard)
        self.log_data_to_csv(z_score, spread_val, real_pnl, exposure)

        # E. HANDELS SIGNALER
        entry_z = self.params['entry_z_score']
        exit_z = self.params['exit_z_score']

        if self.current_position == 0:
            if z_score < -entry_z:
                self.try_execute("LONG", coeffs, prices)
            elif z_score > entry_z:
                self.try_execute("SHORT", coeffs, prices)
        
        elif self.current_position != 0 and abs(z_score) < exit_z:
            print(">>> TAKE PROFIT SIGNAL <<<")
            self.execute_close(coeffs)

    def try_execute(self, direction, weights, current_prices):
        """Tjekker margin og beregner størrelse før handel"""
        qtys, est_cost = self.calculate_dynamic_quantities(current_prices, weights)
        
        if est_cost < 100: 
            print(f"[SKIP] Trade for lille (${est_cost:.0f}). Øg ALLOCATION_PCT.")
            return

        if not DRY_RUN and self.available_funds < (est_cost * 0.5) + MIN_CASH_REQUIRED:
            print(f"[SKIP] Ikke nok midler! Kræver ca {est_cost*0.5:.0f}, har {self.available_funds:.0f}")
            return

        print(f">>> SIGNAL: {direction} SPREAD (Est. Value: ${est_cost:.0f}) <<<")
        self.execute_basket(direction, weights, qtys)
        
        self.current_position = 1 if direction == "LONG" else -1

    def execute_basket(self, direction, weights, quantities):
        print(f"\n--- EKSEKVERER ({'SIMULERING' if DRY_RUN else 'LIVE'}) ---")
        
        for i, contract in enumerate(self.contracts):
            qty = quantities[i]
            if qty == 0: continue
            w = weights[i]
            sym = contract.symbol

            action = ''
            if direction == "LONG":
                action = 'BUY' if w > 0 else 'SELL'
            elif direction == "SHORT":
                action = 'SELL' if w > 0 else 'BUY'

            if DRY_RUN:
                print(f"   [SIM] {action} {qty} {sym}")
                cost = qty * 100 
                if action == 'BUY': self.virtual_cash -= cost
                else: self.virtual_cash += cost
            else:
                order = MarketOrder(action, qty)
                if self.account_id: order.account = self.account_id
                self.ib.placeOrder(contract, order)
                print(f"   [LIVE] {action} {qty} {sym}")
        print("---------------------------------------\n")

    def execute_close(self, weights):
        print("\n--- LUKKER POSITIONER ---")
        
        if DRY_RUN:
            print("   [SIM] Alle positioner lukket.")
            self.current_position = 0
            return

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
        print("\n[SYSTEM] Stopping bot...")
        bot.ib.disconnect()