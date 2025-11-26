import streamlit as st
import pandas as pd
import plotly.express as px
import plotly.graph_objects as go
import json
import time

# --- SETUP ---
st.set_page_config(page_title="Quant EIS Dashboard", layout="wide", page_icon="📈")
LOG_FILE = "logs/trading_log.csv"
CONFIG_FILE = "config/strategy_params.json"

# --- SIDEBAR (Config Info) ---
st.sidebar.title("Strategy Config")
try:
    with open(CONFIG_FILE, 'r') as f:
        config = json.load(f)
    st.sidebar.success("Config Loaded")
    st.sidebar.write(f"**Tickers:** {', '.join(config['tickers'])}")
    st.sidebar.write("**Hedge Ratios:**")
    st.sidebar.code(str(config['hedge_ratios']))
    
    # Vis thresholds
    entry_z = config['entry_z_score']
    exit_z = config['exit_z_score']
except:
    st.sidebar.error("Could not load config")
    entry_z = 2.0
    exit_z = 0.5

# --- MAIN DASHBOARD ---
st.title("⚡ Cointegration Live Monitor")

# Placeholder til live opdateringer
placeholder = st.empty()

while True:
    try:
        # Læs de sidste 200 datapunkter fra loggen
        df = pd.read_csv(LOG_FILE)
        df['timestamp'] = pd.to_datetime(df['timestamp'])
        df = df.tail(200) # Vis kun seneste historik for performance
        
        last_row = df.iloc[-1]
        
        with placeholder.container():
            # 1. KPI RÆKKE (Top Metrics)
            kpi1, kpi2, kpi3, kpi4 = st.columns(4)
            
            # Farvekodning af Z-Score
            z_val = last_row['z_score']
            z_color = "normal"
            if z_val > entry_z: z_color = "inverse" # Short signal zone
            if z_val < -entry_z: z_color = "off"    # Long signal zone (grøn i streamlit metrics)

            kpi1.metric("Z-Score", f"{z_val:.2f}", delta_color=z_color)
            kpi2.metric("Total PnL ($)", f"{last_row['pnl']:.2f}")
            kpi3.metric("Exposure ($)", f"{last_row['exposure']:.0f}")
            
            pos_map = {0: "NEUTRAL", 1: "LONG SPREAD", -1: "SHORT SPREAD"}
            kpi4.metric("Position", pos_map.get(last_row['position'], "UNKNOWN"))

            # 2. GRAFER
            col_chart1, col_chart2 = st.columns(2)

            with col_chart1:
                st.subheader("Z-Score Monitor")
                
                # Plotly Graf for Z-Score
                fig_z = go.Figure()
                
                # Selve Z-score linjen
                fig_z.add_trace(go.Scatter(x=df['timestamp'], y=df['z_score'],
                                    mode='lines', name='Z-Score', line=dict(color='#636EFA')))
                
                # Threshold linjer (Entry/Exit)
                fig_z.add_hline(y=entry_z, line_dash="dot", line_color="red", annotation_text="Short Entry")
                fig_z.add_hline(y=-entry_z, line_dash="dot", line_color="green", annotation_text="Long Entry")
                fig_z.add_hline(y=exit_z, line_dash="dot", line_color="gray")
                fig_z.add_hline(y=-exit_z, line_dash="dot", line_color="gray")
                
                fig_z.update_layout(height=400, margin=dict(l=0, r=0, t=30, b=0))
                st.plotly_chart(fig_z, use_container_width=True)

            with col_chart2:
                st.subheader("Spread Value & PnL")
                # Vi bruger to y-akser her
                fig_s = go.Figure()
                
                fig_s.add_trace(go.Scatter(x=df['timestamp'], y=df['spread'],
                                    mode='lines', name='Spread', line=dict(color='orange')))
                
                fig_s.update_layout(height=400, margin=dict(l=0, r=0, t=30, b=0))
                st.plotly_chart(fig_s, use_container_width=True)

            # Raw Data Table (kan foldes sammen)
            with st.expander("Se rå data log"):
                st.dataframe(df.sort_values(by='timestamp', ascending=False).head(10))

        # Vent 2 sekunder før refresh (Streamlit refresher automatisk loopen)
        time.sleep(2)
        
    except FileNotFoundError:
        st.warning("Venter på data... Start din Trading Bot først!")
        time.sleep(2)
    except Exception as e:
        # st.error(f"Fejl i dashboard: {e}")
        time.sleep(2)