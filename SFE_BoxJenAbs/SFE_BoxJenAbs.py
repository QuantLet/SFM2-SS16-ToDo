"""One-day absolute DAX return forecasts. Run with the supplied Yahoo Finance snapshot."""
from pathlib import Path
import numpy as np
import pandas as pd
from statsmodels.tsa.arima.model import ARIMA
from statsmodels.tsa.stattools import adfuller, acf, pacf
from statsmodels.stats.diagnostic import acorr_ljungbox

root = Path(__file__).resolve().parent
price = pd.read_csv(root/'GDAXI.csv', names=['date','close'],parse_dates=['date'],index_col=0).close
assert price.index.is_monotonic_increasing and price.index.is_unique and (price>0).all()
signed = 100*np.log(price/price.shift()).dropna()
r = abs(signed)
train, test = r.loc[:'2025'], r.loc['2026']
x, y = train.to_numpy(), test.to_numpy()
print(len(price),len(x),len(y),train.index[-1],test.index[0],test.index[-1])
print('Last two closes',price.tail(2),r.iloc[-1])
for a in (np.log(price.loc[:'2025']), x):
    print('ADF',adfuller(a,regression='c',autolag='AIC')[:3])
print('Absolute return lags one and two',acf(x,nlags=1)[1],acf(x,nlags=2)[2])
print('Zero,mean RMSE',np.sqrt(np.mean(y**2)),np.sqrt(np.mean((y-x.mean())**2)))
fits = {}
for p in range(3):
    for q in range(3):
        model=ARIMA(x,order=(p,0,q),trend='c').fit(method_kwargs={'maxiter':1000})
        if not model.mle_retvals['converged']:
            raise RuntimeError((p,q))
        fits[p,q]=model
        print(p,q,model.aic,model.bic,model.params)
assert all(min(fits,key=lambda k:getattr(fits[k],crit))==(1,2) for crit in ("aic","bic"))
for criterion in ['aic','bic']:
    order=min(fits,key=lambda k:getattr(fits[k],criterion))
    m=fits[order]
    print(criterion,order,m.params)
    # Filter forward with fixed training coefficients. Each predicted mean uses only earlier returns.
    pred=m.extend(y).get_prediction().predicted_mean
    assert np.isclose(pred[0],m.forecast()[0])
    print('RMSE',np.sqrt(np.mean((y-pred)**2)), 'first',pred[0],y[0])
    for v, df in [(m.resid,sum(order)), (m.resid**2,0)]:
        print(acorr_ljungbox(v,lags=[12],model_df=df))

from scipy.stats import norm
from statsmodels.stats.sandwich_covariance import cov_hac
import statsmodels.api as sm
benchmarks={'ARMA':pred,'Mean':x.mean(),'Median':np.median(x),'Yesterday':np.r_[x[-1],y[:-1]],'Zero':0}
for label,f in benchmarks.items():
    print(label,'RMSE',np.sqrt(np.mean((y-f)**2)),'MAE',np.mean(abs(y-f)))
print('forecast range',pred.min(),pred.max(), 'mean median', x.mean(),np.median(x))
for power in [1,2]:
    diff=abs(y-pred)**power-abs(y-x.mean())**power
    reg=sm.OLS(diff,np.ones(len(y))).fit()
    se=np.sqrt(cov_hac(reg,nlags=5)[0,0])
    print(power,'loss gap',diff.mean(), 'HAC se',se,'p',2*norm.sf(abs(diff.mean()/se)), 'cumulative',diff.sum())
print('final errors',m.resid[-2:],x[-1],y.max(),test.idxmax(),pred[y.argmax()])
# Check the ARMA recursion explicitly, updating with realised data only after forecasting.
mu,phi,t1,t2,_=m.params
errors=list(m.resid[-2:])
for i,actual in enumerate(y):
    last=x[-1] if i==0 else y[i-1]
    forecast=mu+phi*(last-mu)+t1*errors[-1]+t2*errors[-2]
    assert abs(forecast-pred[i])<1e-6
    errors.append(actual-forecast)
print('RMSE gain vs persistence',1-np.linalg.norm(y-pred)/np.linalg.norm(y-benchmarks['Yesterday']))
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.dates as md
plt.rcdefaults()
plt.rcParams.update({'font.size':17,'axes.spines.top':False,'axes.spines.right':False,
                     'mathtext.fontset':'stix','axes.linewidth':1.2})
blue,red,green='#0b4574','#d9374c','#2b6519'
def save(fig,filename):
    fig.savefig(root/filename, dpi=220,transparent=True)
    plt.close(fig)
fig,axes=plt.subplots(1,2,figsize=(11,5.3),sharey=True)
fig.subplots_adjust(left=.10,right=.98,bottom=.18,top=.85,wspace=.14)
for a,title,values in zip(axes,['ACF','PACF'],[acf(x,nlags=20),pacf(x,nlags=20,method='ywm')]):
    for sign in (-1,1):
        a.axhline(sign*1.96/np.sqrt(len(x)),ls='--',color=red,lw=1.6)
    a.axhline(0,color='black',lw=1)
    a.vlines(range(1,21),0,values[1:],lw=3.5,color=blue)
    a.set(title=title,xlabel='Lag in trading days',xlim=(.5,20.5),xticks=[1,5,10,15,20])
save(fig,'DAX_dependence.png')

fig,a=plt.subplots(figsize=(11,5.3))
fig.subplots_adjust(left=.10,right=.97,bottom=.245,top=.95)
a.plot(test.index,y,color=blue,lw=1.6,label='Absolute return')
a.plot(test.index,pred,color=red,lw=2.6,label='ARMA(1,2)')
a.axhline(x.mean(),color=green,ls='--',lw=1.8,label='Training mean')
a.set_ylabel('Absolute return (%)')
a.annotate('8 April',xy=(test.idxmax(),y.max()),xytext=(24,-5),textcoords='offset points',color=blue)
a.legend(loc='upper center',bbox_to_anchor=(.5,-.13),frameon=False,ncol=3,fontsize=15)
a.xaxis.set_major_locator(md.MonthLocator(interval=2))
a.xaxis.set_major_formatter(md.DateFormatter('%b'))
a.set_xlim(pd.Timestamp('2026-01-01'),pd.Timestamp('2026-12-31'))
save(fig,'DAX_forecasts.png')

fig,axes=plt.subplots(2,1,figsize=(11,5.3),sharex=True)
fig.subplots_adjust(left=.15,right=.965,bottom=.13,top=.94,hspace=.22)
for a,pow_,label in zip(axes,[2,1],['Squared (pp²)','Absolute (pp)']):
    gap=np.cumsum(abs(y-pred)**pow_-abs(y-x.mean())**pow_)
    a.axhline(0,color='black',lw=1)
    a.plot(test.index,gap,color=blue,lw=2.5)
    a.scatter(test.index[-1],gap[-1],s=65,color=red,zorder=3)
    a.set_ylabel(label,fontsize=15)
axes[1].xaxis.set_major_locator(md.MonthLocator(interval=2))
axes[1].xaxis.set_major_formatter(md.DateFormatter('%b'))
axes[1].set_xlim(pd.Timestamp('2026-01-01'),pd.Timestamp('2026-12-31'))
save(fig,'DAX_losses.png')

import hashlib
from PIL import Image
reference = {'DAX_dependence.png': '957e6449fe26422754924528049b9341ea2aeaa3dd36bfd80aaf0678ce06bb55', 'DAX_forecasts.png': '668075d971d8656878e276edd521e8d5089416e4840c89122e34c7fe7df5ed92', 'DAX_losses.png': '2b3b2c534d4cf1e819c263c4b305973a48f8b04dd8479a51b1c601108952024b'}
for name,digest in reference.items():
    with Image.open(root/name) as image:
        rgba=image.convert('RGBA')
        if rgba.getchannel('A').getextrema()!=(0,255) or hashlib.sha256(rgba.tobytes()).hexdigest()!=digest:
            raise ValueError(f'{name} differs from Keynote. Check input data, font renderer and dependencies.')
        print(name, 'matches all Keynote pixels')
