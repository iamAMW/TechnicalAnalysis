"""Independent Python reference calculation, not an R execution transcript.
AI assistance: ChatGPT drafted this verification script."""
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
BASE=Path(__file__).resolve().parents[1]
OUT=BASE/"evidence"
logs=[]
def check(label, condition):
    assert condition, label
    logs.append("PASS: "+label)
def wilders(s, p):
    x=s.to_numpy(); d=np.diff(x); g=np.maximum(d,0); l=np.maximum(-d,0)
    r=np.full(len(x),np.nan)
    if len(x)<=p:return pd.Series(r,index=s.index)
    a=g[:p].mean(); b=l[:p].mean()
    for i in range(p,len(x)):
        if i>p: a=((p-1)*a+g[i-1])/p; b=((p-1)*b+l[i-1])/p
        r[i]=50 if a==b==0 else 100 if b==0 else 100*a/(a+b)
    return pd.Series(r,index=s.index)
def cross(a,b):
    up=(a>b)&(a.shift(1)<=b.shift(1)); down=(a<b)&(a.shift(1)>=b.shift(1))
    return np.select([up,down],["Up","Down"],default="None")
def analyze(df,source):
    df=df.copy(); p=df["Price"]=df[source]
    df["SMA20"]=p.rolling(20).mean()
    df["EMA12"]=p.ewm(span=12,adjust=False).mean()
    df["EMA26"]=p.ewm(span=26,adjust=False).mean()
    df["MACD"]=df.EMA12-df.EMA26
    df["Signal"]=df.MACD.ewm(span=9,adjust=False).mean()
    df["Histogram"]=df.MACD-df.Signal
    df["SD20"]=p.rolling(20).std(ddof=0)
    df["RegressionSlope"]=[np.nan if i<19 else np.polyfit(np.arange(1,min(i+1,21)+1),p.iloc[max(0,i-20):i+1],1)[0] for i in range(len(p))]
    df["RSI14"]=wilders(p,14)
    r=df.RSI14; lo,hi=r.min(),r.max()
    norm=(r-lo)/(hi-lo) if hi!=lo else r.where(r.isna(),0.5)
    df["StochK"]=norm.rolling(3).mean()
    df["StochD"]=df.StochK.rolling(3).mean()
    df["PriceCross"]=cross(p,df.SMA20)
    df["MACDCross"]=cross(df.MACD,df.Signal)
    df["MACDCrossunder"]=df.MACDCross=="Down"
    df["Screen"]=(p>df.SMA20)&(r<70)
    ready=r.notna()&df.SMA20.notna()
    df["Rule"]=np.select([ready&(df.MACDCrossunder|(r>70)),ready&(df.MACDCross=="Up")&df.Screen],["Sell","Buy"],default="Hold")
    return df
check("Simple moving average hand example",np.allclose(pd.Series([1,2,3,4,5]).rolling(3).mean().dropna(),[2,3,4]))
check("EMA seed and recurrence hand example",np.allclose(pd.Series([10,13,16]).ewm(span=2,adjust=False).mean(),[10,12,44/3]))
m=pd.Series([10,13,16]).ewm(span=2,adjust=False).mean()-pd.Series([10,13,16]).ewm(span=3,adjust=False).mean()
sig=m.ewm(span=2,adjust=False).mean()
check("MACD hand example, all components",np.allclose(m,[0,1/2,11/12]) and np.allclose(sig,[0,1/3,13/18]) and np.allclose(m-sig,[0,1/6,7/36]))
check("Population standard deviation hand example",np.isclose(np.std([1,2,3,4,5]),np.sqrt(2)))
check("Linear regression hand example",np.allclose(np.polyfit([1,2,3,4],[4,6,8,10],1),[2,2]))
r=wilders(pd.Series([10,12,11,14,12]),2)
check("Wilder RSI hand example",np.allclose(r.iloc[2:],[200/3,800/9,800/17]))
k=((r-r.min())/(r.max()-r.min())).rolling(2).mean()
check("StochRSI hand example",np.allclose(k.dropna(),[.734375,.5]) and np.allclose(k.rolling(2).mean().dropna(),[.6171875]))
check("RSI flat and monotonic",all(np.allclose(wilders(pd.Series(v),2).dropna(),res) for v,res in [([7]*5,50),(list(range(5)),100),(list(range(5,0,-1)),0)]))
c=cross(pd.Series([0,2,1,0,2]),pd.Series([1]*5))
check("Both directional crossing functions hand example",list(c)==["None","Up","None","Down","Up"] and list(c=="Down")==[False,False,False,True,False])
summ=[]; tables={}
for sym in ["AAPL","MSFT","KO"]:
    orig=pd.read_csv(BASE/"data"/f"{sym}_prices.csv",parse_dates=["Date"])
    check(f"{sym} data integrity (250 sorted unique dates, finite OHLCV)",len(orig)==250 and orig.Date.is_monotonic_increasing and orig.Date.is_unique and np.isfinite(orig[["Open","High","Low","Close","Volume","Adjusted"]]).all().all())
    z=analyze(orig.drop(columns="SMA"),"Adjusted")
    tables[sym]=z
    check(f"{sym} all 231 complete SMA windows match original Assignment 2 R output",np.allclose(orig.SMA,z.SMA20,atol=1e-8,equal_nan=True))
    check(f"{sym} EMA recurrence",np.allclose(z.EMA12.iloc[1:],(2/13)*z.Price.iloc[1:].to_numpy()+(11/13)*z.EMA12.iloc[:-1].to_numpy()))
    check(f"{sym} latest SD20 independently from population variance",np.isclose(z.SD20.iloc[-1],np.std(z.Price.iloc[-20:],ddof=0)))
    check(f"{sym} latest regression independently from centered covariance",np.isclose(z.RegressionSlope.iloc[-1],np.cov(np.arange(1,22),z.Price.iloc[-21:],ddof=0)[0,1]/np.var(np.arange(1,22))))
    check(f"{sym} RSI and StochRSI ranges and histogram identity",z.RSI14.dropna().between(0,100).all() and z.StochK.dropna().between(0,1).all() and z.StochD.dropna().between(0,1).all() and np.allclose(z.Histogram,z.MACD-z.Signal))
    check(f"{sym} warm-up alignment",z.SMA20.first_valid_index()==19 and z.RSI14.first_valid_index()==14 and z.StochK.first_valid_index()==16 and z.StochD.first_valid_index()==18)
    z.to_csv(OUT/f"{sym}_reference.csv",index=False)
    last=z.iloc[-1]
    fields=["Price","SMA20","EMA12","EMA26","MACD","Signal","Histogram","SD20","RegressionSlope","RSI14","StochK","StochD","Screen"]
    summ.append(dict(Symbol=sym,Date=last.Date.date(),Observations=len(z),**{f:last[f] for f in fields},Buy=int((z.Rule=="Buy").sum()),Sell=int((z.Rule=="Sell").sum())))
pd.DataFrame(summ).to_csv(OUT/"latest_reference_summary.csv",index=False)
d=tables["AAPL"]; q=d.loc[d.Date.between("2025-10-01","2025-12-31")].copy()
groups=q.Date.dt.to_period("W-SUN")
weekly=q.groupby(groups).agg(Date=("Date","last"),Open=("Open","first"),High=("High","max"),Low=("Low","min"),Close=("Close","last"),Volume=("Volume","sum"),Adjusted=("Adjusted","last")).reset_index(drop=True)
check("Weekly aggregation retains total volume and last closing price",weekly.Volume.sum()==q.Volume.sum() and weekly.Close.iloc[-1]==q.Close.iloc[-1])
analyze(weekly,"Close").to_csv(OUT/"AAPL_weekly_close_reference.csv",index=False)
fig,ax=plt.subplots(3,1,figsize=(8.3,6),sharex=True,layout="constrained")
for k,color in [("Price","#294c60"),("SMA20","#e77a4f"),("EMA12","#22897c")]: ax[0].plot(d.Date,d[k],label=k,color=color,lw=1.2)
ax[0].legend(frameon=False,ncol=3,fontsize=8); ax[0].set_ylabel("USD"); ax[0].set_title("AAPL | historical technical indicators",loc="left",weight="bold")
ax[1].plot(d.Date,d.MACD,label="MACD",color="#294c60"); ax[1].plot(d.Date,d.Signal,label="Signal",color="#e77a4f"); ax[1].axhline(0,color="#9aa1a5",lw=.8); ax[1].legend(frameon=False,ncol=2,fontsize=8); ax[1].set_ylabel("USD")
ax[2].plot(d.Date,d.RSI14,color="#294c60"); ax[2].axhline(30,ls="--",color="#e77a4f"); ax[2].axhline(70,ls="--",color="#e77a4f"); ax[2].set_ylim(0,100);ax[2].set_ylabel("RSI (14)")
for a in ax:
    a.spines[["top","right"]].set_visible(False); a.grid(axis="y",color="#dce1e4",lw=.5)
fig.savefig(OUT/"AAPL_reference_chart.png",dpi=170);plt.close(fig)
(OUT/"independent_verification.txt").write_text("Independent Python reference check (not R runtime evidence)\nSource: saved Assignment 2 CSVs; 2025 dates.\n"+"\n".join(logs)+f"\n\n{len(logs)} reference checks passed. 693 SMA points reconciled with prior R outputs.\nNew R scripts not executed in this environment. Run test_indicators.R in RStudio.\n")
print(pd.DataFrame(summ).round(4).to_string(index=False)); print(len(logs),"checks passed; weekly rows",len(weekly))
