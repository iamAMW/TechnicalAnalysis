"""Independent reference calculations and charts of saved historical data.
Not an R/Shiny execution record. AI-assisted development."""
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
from matplotlib.patches import Rectangle
from matplotlib.lines import Line2D
BASE=Path(__file__).resolve().parents[1]; OUT=BASE/"evidence"
logs=[]
def check(label,ok):
    assert ok,label
    logs.append("PASS: "+label)
def rsi(p,n=14):
    d=p.diff().iloc[1:]; g=d.clip(lower=0); l=(-d).clip(lower=0)
    a,b=g.iloc[:n].mean(),l.iloc[:n].mean(); y=pd.Series(np.nan,index=p.index)
    for i in range(n,len(p)):
        if i>n:a=(a*(n-1)+g.iloc[i-1])/n;b=(b*(n-1)+l.iloc[i-1])/n
        y.iloc[i]=50 if a==b==0 else 100 if b==0 else 100*a/(a+b)
    return y
def crosses(a,b):
    return np.select([(a>b)&(a.shift(1)<=b.shift(1)),(a<b)&(a.shift(1)>=b.shift(1))],["Buy","Sell"],default="Hold")
def agg(x,frame="Daily",basis="Adjusted"):
    d=x.copy()
    if basis=="Adjusted":
        d[["Open","High","Low","Close"]]=d[["Open","High","Low","Close"]].mul(d.Adjusted/d.Close,axis=0)
    if frame=="Daily":return d
    k=d.Date.dt.to_period("W-SUN" if frame=="Weekly" else "M")
    return d.groupby(k).agg(Date=("Date","last"),Open=("Open","first"),High=("High","max"),Low=("Low","min"),Close=("Close","last"),Volume=("Volume","sum"),Adjusted=("Adjusted","last")).reset_index(drop=True)
def compute(d,short=20,long=50,period=14,strategy="MA",lower=30,upper=70):
    z=d.copy();p=z.Close
    z["ShortMA"]=p.rolling(short).mean();z["LongMA"]=p.rolling(long).mean()
    z["RSI"]=rsi(p,period);z["MACD"]=p.ewm(span=12,adjust=False).mean()-p.ewm(span=26,adjust=False).mean()
    z["MACDSignal"]=z.MACD.ewm(span=9,adjust=False).mean();z["Histogram"]=z.MACD-z.MACDSignal
    if strategy=="MA":sig=crosses(z.ShortMA,z.LongMA);ready=z.ShortMA.notna()&z.LongMA.notna()
    elif strategy=="MACD":sig=crosses(z.MACD,z.MACDSignal);ready=pd.Series(np.arange(len(z))>=34,index=z.index)
    else:
        buy=crosses(z.RSI,pd.Series(lower,index=z.index))=="Buy";sell=crosses(z.RSI,pd.Series(upper,index=z.index))=="Sell"
        sig=np.select([buy,sell],["Buy","Sell"],default="Hold");ready=z.RSI.notna()
    z["Ready"]=ready;z["Signal"]=np.where(ready&ready.shift(1,fill_value=False),sig,"Hold")
    return z
check("SMA hand example",np.allclose(pd.Series([1,2,3,4,5]).rolling(3).mean().dropna(),[2,3,4]))
check("EMA hand example",np.allclose(pd.Series([10,13,16]).ewm(span=2,adjust=False).mean(),[10,12,44/3]))
check("Wilder RSI hand example",np.allclose(rsi(pd.Series([10,12,11,14]),2).dropna(),[200/3,800/9]))
check("Equality and true crossover semantics",list(crosses(pd.Series([0,2,1,0,2]),pd.Series([1]*5)))==["Hold","Buy","Hold","Sell","Buy"])
check("No cross across missing values",list(crosses(pd.Series([0,np.nan,2]),pd.Series([1]*3)))==["Hold"]*3)
summ=[];data={}
for sym in ["AAPL","MSFT","KO"]:
    x=pd.read_csv(BASE/"data"/f"{sym}_prices.csv",parse_dates=["Date"])
    check(f"{sym} 250 sorted unique OHLCV bars",len(x)==250 and x.Date.is_unique and x.Date.is_monotonic_increasing and np.isfinite(x[["Open","High","Low","Close","Volume","Adjusted"]]).all().all())
    d=agg(x.drop(columns="SMA"));data[sym]=d
    check(f"{sym} adjusted OHLC consistency",np.allclose(d.Close,x.Adjusted) and (d.High>=d[["Open","Close","Low"]].max(axis=1)).all() and (d.Low<=d[["Open","Close"]].min(axis=1)).all())
    z=compute(d)
    check(f"{sym} 231 SMA values reconcile to Assignment 2 R results",np.allclose(z.ShortMA,x.SMA,equal_nan=True,atol=1e-8))
    check(f"{sym} indicator warm-up and RSI range",z.ShortMA.first_valid_index()==19 and z.LongMA.first_valid_index()==49 and z.RSI.first_valid_index()==14 and z.RSI.dropna().between(0,100).all())
    check(f"{sym} MACD histogram identity",np.allclose(z.Histogram,z.MACD-z.MACDSignal))
    for frame in ["Weekly","Monthly"]:
        a=agg(x,frame,"Close")
        check(f"{sym} {frame.lower()} OHLCV aggregation",a.Volume.sum()==x.Volume.sum() and a.Close.iloc[-1]==x.Close.iloc[-1] and a.Open.iloc[0]==x.Open.iloc[0] and a.High.max()==x.High.max() and a.Low.min()==x.Low.min())
    for strat in ["MA","MACD","RSI"]:
        z=compute(d,strategy=strat)
        check(f"{sym} {strat} no premature flags and valid labels",z.loc[~z.Ready,"Signal"].eq("Hold").all() and z.Signal.isin(["Buy","Sell","Hold"]).all())
        counts=z.Signal.value_counts()
        summ.append(dict(Symbol=sym,Strategy=strat,Bars=len(z),Buy=int(counts.get("Buy",0)),Sell=int(counts.get("Sell",0)),Hold=int(counts.get("Hold",0)),Last=z.Signal.iloc[-1]))
        z.to_csv(OUT/f"{sym}_{strat}_reference.csv",index=False)
summary=pd.DataFrame(summ);summary.to_csv(OUT/"signal_counts_reference.csv",index=False)
# Independent chart rendering on the exact historical series (not a Shiny screenshot).
def chart(z,sym,kind,short,long,subtitle,overlays=True):
    fig,axs=plt.subplots(3 if overlays else 1,1,figsize=(9,6.1 if overlays else 3.5),
        sharex=True,gridspec_kw={"height_ratios":[2.0,1,1]} if overlays else None,layout="constrained")
    ax=axs[0] if overlays else axs
    x=mdates.date2num(z.Date)
    if kind=="Candlestick":
        width=max(.4,np.median(np.diff(x))*.64)
        for i,row in enumerate(z.itertuples()):
            col="#168779" if row.Close>=row.Open else "#cb5a56"
            ax.vlines(x[i],row.Low,row.High,color=col,lw=.65)
            ax.add_patch(Rectangle((x[i]-width/2,min(row.Open,row.Close)),width,max(abs(row.Close-row.Open),.01),facecolor=col,edgecolor=col,lw=.3))
        ax.autoscale()
    elif kind=="Area":
        ax.fill_between(x,z.Close.to_numpy(),color="#b5d8d3",alpha=.78);ax.plot(x,z.Close,color="#173c51",lw=1.2)
    else:ax.plot(x,z.Close,color="#173c51",lw=1.4)
    if overlays:
        ax.plot(x,z.ShortMA,color="#e38e37",label=f"SMA {short}",lw=1.5)
        ax.plot(x,z.LongMA,color="#7255a1",label=f"SMA {long}",lw=1.5)
    for label,color,marker in [("Buy","#16845f","^"),("Sell","#b43d3d","v")]:
        e=z[z.Signal==label]; y=e.Low if label=="Buy" else e.High
        ax.scatter(e.Date,y,marker=marker,c=color,s=55,zorder=6,label=label)
        for t,v in zip(e.Date,y):
            ax.annotate(label,(t,v),xytext=(0,-9 if label=="Buy" else 9),textcoords="offset points",ha="center",va="top" if label=="Buy" else "bottom",fontsize=7,color=color,weight="bold")
    ax.set_ylabel("Price (USD)");ax.set_title(f"{sym} | {kind} chart",loc="left",fontsize=13,weight="bold")
    ax.legend(loc="upper left",frameon=False,ncol=4,fontsize=8)
    if overlays:
        axs[1].plot(x,z.RSI,color="#155e75",lw=1.2);axs[1].axhline(30,ls="--",color="#bc874a",lw=.8);axs[1].axhline(70,ls="--",color="#bc874a",lw=.8);axs[1].set_ylabel("RSI 14");axs[1].set_ylim(0,100)
        w=max(.4,np.median(np.diff(x))*.64)
        axs[2].bar(x,z.Histogram,width=w,color=np.where(z.Histogram>=0,"#67ad9d","#dd9285"),alpha=.75)
        axs[2].plot(x,z.MACD,color="#224e70",label="MACD",lw=1.1);axs[2].plot(x,z.MACDSignal,color="#d77942",label="Signal",lw=1.1);axs[2].legend(loc="upper left",frameon=False,ncol=2,fontsize=8);axs[2].set_ylabel("MACD (USD)")
    for a in (axs if overlays else [ax]):
        a.grid(axis="y",color="#dce5e9",lw=.6);a.spines[["top","right"]].set_visible(False);a.tick_params(labelsize=9);a.xaxis_date()
    axis=axs[-1] if overlays else ax;axis.xaxis.set_major_locator(mdates.AutoDateLocator(minticks=4,maxticks=7));axis.xaxis.set_major_formatter(mdates.DateFormatter("%b %Y"))
    fig.savefig(OUT/subtitle,dpi=165);plt.close(fig)
a=compute(data["AAPL"]);chart(a,"AAPL","Candlestick",20,50,"AAPL_daily_candlestick.png")
ms=compute(agg(pd.read_csv(BASE/"data/MSFT_prices.csv",parse_dates=["Date"]),"Weekly","Close"),5,12)
chart(ms,"MSFT weekly (raw close)","Line",5,12,"MSFT_weekly_line.png")
ko=compute(agg(pd.read_csv(BASE/"data/KO_prices.csv",parse_dates=["Date"]),"Monthly"),2,4)
chart(ko,"KO monthly","Area",2,4,"KO_monthly_area.png",False)
check("Three independent chart types exported",all((OUT/f).stat().st_size>10000 for f in ["AAPL_daily_candlestick.png","MSFT_weekly_line.png","KO_monthly_area.png"]))
(OUT/"verification.txt").write_text("INDEPENDENT REFERENCE CHECKS (Python; not R Shiny execution)\n"+"\n".join(logs)+f"\n\n{len(logs)} checks passed.\n693 complete SMA values agree with saved Assignment 2 R results.\nR and Shiny unavailable in preparation environment. R runtime checks are provided in test_dashboard.R.\n")
print(summary.to_string(index=False));print(f"{len(logs)} checks passed")
