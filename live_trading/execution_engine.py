import json
import numpy as np
import asyncio
from ib_insync import *
import os
import datetime
import nest_asyncio
nest_asyncio.apply()

# --- SIKKERHEDS SETUP ---
DRY_RUN = True  # True = Simulering (ingen penge tabt), False = Live Trading

# --- CONFIG ---
CONFIG_PATH = "config/strategy_params.json" # Husk at tjekke stien (../ eller ./)
IB_PORT = 4001 # 4001 (Gateway) eller 7496 (Live TWS)
CLIENT_ID = 11 

class CointegrationBot:
    def __init__(self):
        self.ib = IB()
        self.params = {}
        self.contracts = []
        self.tickers = []
        self.is_running = True
        self.current_position = 0 
        
        # --- VIRTUEL PORTEFØLJE ---
        self.virtual_pos = {} 
        self.virtual_avg_cost = {} 
        self.realized_pnl = 0.0

    def load_config(self):
        with open(CONFIG_PATH, 'r') as f:
            self.params = json.load(f)
        print(f"[CONFIG] Indlæst. Hedge Ratios: {self.params['hedge_ratios']}")
        
        # Vis Half-Life fra config hvis den findes (så du husker tålmodigheden!)
        if 'half_life' in self.params:
            print(f"[CONFIG] Forventet Half-Life: {self.params['half_life']:.1f} dage")

    async def run(self):
        try:
            print(f"[SYSTEM] Forbinder til port {IB_PORT} (Live Data)...")
            await self.ib.connectAsync('127.0.0.1', IB_PORT, clientId=CLIENT_ID)
            print("[SYSTEM] Forbundet!")
        except Exception as e:
            print(f"[ERROR] Kunne ikke forbinde: {e}")
            return

        self.ib.reqMarketDataType(3) 
        self.load_config()
        
        # Init virtuelle beholdninger
        self.tickers = self.params['tickers']
        for t in self.tickers:
            self.virtual_pos[t] = 0
            self.virtual_avg_cost[t] = 0.0

        # Kontrakter
        self.contracts = [Stock(symbol, 'SMART', 'USD') for symbol in self.tickers]
        print("[SYSTEM] Validerer kontrakter...")
        self.contracts = await self.ib.qualifyContractsAsync(*self.contracts)
        
        # Data stream
        for contract in self.contracts:
            self.ib.reqMktData(contract, '', False, False)
        
        mode_str = "!!! SIMULATION MODE (DRY RUN) !!!" if DRY_RUN else ">>> LIVE TRADING MODE <<<"
        print("=" * 70)
        print(f"STATUS: {mode_str}")
        print("=" * 70)
        
        while self.is_running:
            await asyncio.sleep(5) 
            self.check_signal()

    def calculate_virtual_pnl(self, current_prices):
        """Beregner PnL for vores 'fake' portefølje"""
        unrealized_pnl = 0.0
        for i, contract in enumerate(self.contracts):
            sym = contract.symbol
            qty = self.virtual_pos.get(sym, 0)
            avg_cost = self.virtual_avg_cost.get(sym, 0.0)
            cur_price = current_prices[i]
            
            if qty != 0:
                val_diff = (cur_price - avg_cost) * qty
                unrealized_pnl += val_diff
        return self.realized_pnl + unrealized_pnl

    def calculate_exposure(self, current_prices):
        """
        Beregner Brutto Eksponering (Gross Exposure).
        Det er den samlede værdi af aktier du kontrollerer (Long + Short).
        Dette tal afgør dit kapitalkrav (Margin).
        """
        gross_exposure = 0.0
        
        for i, contract in enumerate(self.contracts):
            sym = contract.symbol
            qty = 0
            
            if DRY_RUN:
                qty = self.virtual_pos.get(sym, 0)
            else:
                # Hvis live, hent rigtig position
                pos = next((p for p in self.ib.portfolio() if p.contract.symbol == sym), None)
                if pos: qty = pos.position

            # Vi bruger absolute value (abs), da shorting også kræver kapital
            # Eksponering = Antal * Pris
            gross_exposure += abs(qty) * current_prices[i]
            
        return gross_exposure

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

        # 2. Matematik (Z-Score)
        if self.params.get('use_log_prices', False):
            calc_prices = np.log(np.array(prices))
        else:
            calc_prices = np.array(prices)

        all_weights = np.array(self.params['hedge_ratios'])
        intercept = 0.0
        coeffs = all_weights
        
        if len(all_weights) == len(calc_prices) + 1:
            coeffs = all_weights[:-1]
            intercept = all_weights[-1]
        
        spread_val = np.dot(calc_prices, coeffs) + intercept
        
        mu = self.params['spread_mean']
        sigma = self.params['spread_std']
        z_score = (spread_val - mu) / sigma

        # 3. Statistik (PnL og Exposure)
        exposure = self.calculate_exposure(prices)
        
        if DRY_RUN:
            pnl_val = self.calculate_virtual_pnl(prices)
            pnl_label = "Sim PnL"
        else:
            pnl_val = sum([p.unrealizedPNL for p in self.ib.portfolio()])
            pnl_label = "Real PnL"

        timestamp = datetime.datetime.now().strftime("%H:%M:%S")
        
        # Vi printer nu både Z-Score, PnL og Eksponering
        # Exp = Hvor mange USD du "leger med" totalt
        print(f"[{timestamp}] Z: {z_score:+.2f} | {pnl_label}: {pnl_val:+.2f} $ | Exp: {exposure:.0f} $ | Pos: {self.current_position}")

        # 4. Signaler
        entry_z = self.params['entry_z_score']
        exit_z = self.params['exit_z_score']

        if self.current_position == 0 and z_score < -entry_z:
            print(">>> SIGNAL: LONG SPREAD <<<")
            self.execute_basket("LONG", coeffs, prices)
            self.current_position = 1
        
        elif self.current_position == 0 and z_score > entry_z:
            print(">>> SIGNAL: SHORT SPREAD <<<")
            self.execute_basket("SHORT", coeffs, prices)
            self.current_position = -1
        
        elif self.current_position != 0 and abs(z_score) < exit_z:
            print(">>> SIGNAL: CLOSE POSITION (Take Profit) <<<")
            self.execute_basket("CLOSE", coeffs, prices)
            self.current_position = 0

    def execute_basket(self, direction, weights, fill_prices):
        base_qty = 10 
        print(f"\n--- EKSEKVERER ({'SIMULERING' if DRY_RUN else 'LIVE'}) ---")
        
        for i, contract in enumerate(self.contracts):
            sym = contract.symbol
            w = weights[i]
            qty = round(abs(w * base_qty))
            if qty == 0: continue

            # Bestem retning
            action = ''
            qty_signed = 0 

            if direction == "CLOSE":
                if DRY_RUN:
                    current_qty = self.virtual_pos.get(sym, 0)
                    if current_qty == 0: continue
                    
                    entry = self.virtual_avg_cost.get(sym, 0)
                    exit_price = fill_prices[i]
                    trade_pnl = (exit_price - entry) * current_qty
                    self.realized_pnl += trade_pnl
                    
                    print(f"   [SIM] Lukker {current_qty} {sym} @ {exit_price:.2f} (PnL: {trade_pnl:.2f})")
                    self.virtual_pos[sym] = 0
                    self.virtual_avg_cost[sym] = 0.0
                    continue
                else:
                    # Live logic (som før)
                    pos = next((p for p in self.ib.portfolio() if p.contract.symbol == contract.symbol), None)
                    if pos and pos.position != 0:
                        action = 'SELL' if pos.position > 0 else 'BUY'
                        qty = abs(pos.position)
                    else:
                        continue

            elif direction == "LONG":
                action = 'BUY' if w > 0 else 'SELL'
                qty_signed = qty if w > 0 else -qty
            elif direction == "SHORT":
                action = 'SELL' if w > 0 else 'BUY'
                qty_signed = -qty if w > 0 else qty

            # Udfør
            if DRY_RUN:
                self.virtual_pos[sym] = self.virtual_pos.get(sym, 0) + qty_signed
                self.virtual_avg_cost[sym] = fill_prices[i]
                print(f"   [SIM] {action} {qty} {sym} @ {fill_prices[i]:.2f}")
            else:
                order = MarketOrder(action, qty)
                # order.account = "DIN_KONTO_ID" # Husk dette ved live
                self.ib.placeOrder(contract, order)
                print(f"   [LIVE] {action} {qty} {sym}")
        
        print("-------------------------------------------\n")

if __name__ == '__main__':
    bot = CointegrationBot()
    try:
        asyncio.run(bot.run())
    except KeyboardInterrupt:
        print("\n[SYSTEM] Stopping bot...")
        bot.ib.disconnect()