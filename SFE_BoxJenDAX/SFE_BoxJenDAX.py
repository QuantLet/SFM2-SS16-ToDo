"""One-day DAX return forecasts. Run with the supplied Yahoo Finance snapshot."""
from pathlib import Path
import numpy as np
import pandas as pd
from statsmodels.tsa.arima.model import ARIMA
from statsmodels.tsa.stattools import adfuller, acf, pacf
from statsmodels.stats.diagnostic import acorr_ljungbox

root = Path(__file__).resolve().parent
price = pd.read_csv(root/'GDAXI.csv', names=['date','close'],parse_dates=['date'],index_col=0).close
assert price.index.is_monotonic_increasing and price.index.is_unique and (price>0).all()
r = 100*np.log(price/price.shift()).dropna()
train, test = r.loc[:'2025'], r.loc['2026']
x, y = train.to_numpy(), test.to_numpy()
print(len(price),len(x),len(y),train.index[-1],test.index[0],test.index[-1])
print('Last two closes',price.tail(2),r.iloc[-1])
for a in (np.log(price.loc[:'2025']), x):
    print('ADF',adfuller(a,regression='c',autolag='AIC')[:3])
print('Return and absolute return lag one',acf(x,nlags=1)[1],acf(abs(x),nlags=1)[1])
print('Zero,mean RMSE',np.sqrt(np.mean(y**2)),np.sqrt(np.mean((y-x.mean())**2)))
fits = {}
for p in range(3):
    for q in range(3):
        model=ARIMA(x,order=(p,0,q),trend='c').fit(method_kwargs={'maxiter':1000})
        if not model.mle_retvals['converged']:
            raise RuntimeError((p,q))
        fits[p,q]=model
        print(p,q,model.aic,model.bic,model.params)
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

# Check the full forecast path against the explicit centred AR(2) recursion.
ar=fits[2,0]
mu,phi1,phi2,_=ar.params
past=np.r_[x[-2:],y]-mu
fore=mu+phi1*past[1:-1]+phi2*past[:-2]
np.testing.assert_allclose(fore,ar.extend(y).get_prediction().predicted_mean,atol=1e-8)
mean=fits[0,0].params[0]
loss=np.cumsum((y-fore)**2-(y-mean)**2)
print('Loss difference at end',loss[-1], 'range',loss.min(),loss.max())
print('Last two training returns',x[-2:])
print('ACF of squared residuals at lag one',acf(ar.resid**2,nlags=1)[1])
print('Last training close',price.loc[:'2025'].iloc[-1], 'first test close',price.loc['2026'].iloc[0])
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

fig,(a,b)=plt.subplots(2,1,figsize=(11,5.3),sharex=True)
fig.subplots_adjust(left=.135,right=.975,bottom=.115,top=.96,hspace=.22)
for ax,v in [(a,price),(b,r)]:
    ax.plot(v.loc[:'2025'],lw=1.6 if ax==a else 1.0,color=blue)
    ax.plot(v.loc['2026'],lw=1.8 if ax==a else 1.2,color=red)
    ax.margins(x=.012)
a.set(ylabel='DAX',yticks=[10000,16000,22000])
b.set(ylabel=r'$r_t$ (%)',yticks=[-10,0,10])
b.xaxis.set_major_locator(md.YearLocator())
b.xaxis.set_major_formatter(md.DateFormatter('%Y'))
a.text(.02,.84,'Estimation',color=blue,transform=a.transAxes)
a.text(.82,.05,'Test',color=red,transform=a.transAxes)
save(fig,'DAX_returns.png')

fig,axes=plt.subplots(1,2,figsize=(11,5.3),sharey=True)
fig.subplots_adjust(left=.105,right=.98,bottom=.18,top=.84,wspace=.14)
for ax,v,title in zip(axes,[x,abs(x)],['Daily returns','Absolute daily returns']):
    for sign in (-1,1):
        ax.axhline(sign*1.96/np.sqrt(len(x)),ls='--',color=red,lw=1.5)
    ax.axhline(0,color='black',lw=1)
    ax.vlines(range(1,21),0,acf(v,nlags=20)[1:],lw=3.6,color=blue)
    ax.set(title=title,xlabel='Lag in trading days',xlim=(.5,20.5),xticks=[1,5,10,15,20])
axes[0].set_ylabel('ACF')
save(fig,'DAX_acf.png')

fig,a=plt.subplots(figsize=(11,5.3))
fig.subplots_adjust(left=.105,right=.965,bottom=.16,top=.94)
a.axhline(0,lw=1.3,color='black')
a.plot(test.index,loss,color=blue,lw=2.8)
a.scatter(test.index[-1],loss[-1],color=red,s=75,zorder=3)
a.set(ylabel='Cumulative loss difference (pp²)')
a.xaxis.set_major_locator(md.MonthLocator(interval=2))
a.xaxis.set_major_formatter(md.DateFormatter('%b'))
a.set_xlim(pd.Timestamp('2026-01-01'),pd.Timestamp('2026-12-31'))
a.text(.02,.91,'Above zero favours the mean',transform=a.transAxes,color=green)
save(fig,'DAX_loss.png')

# Compare all four colour channels against the embedded Keynote plot files.
import hashlib
from PIL import Image
reference = {
    'DAX_acf.png': '11831e55dea398100e2a237d8c6f64286dcf2204731c857f2be197a55d44bcae',
    'DAX_loss.png': '898cb484df3149786e971fd713e7ba85a79cd72c847d6ee568966105bac889c2',
    'DAX_returns.png': 'c974a2ecb7415c4a641256e4d5ae445a4a1038c90bedca51685febf92de0f3c3',
}
for name,digest in reference.items():
    with Image.open(root/name) as image:
        rgba=image.convert('RGBA')
        if rgba.getchannel('A').getextrema()!=(0,255) or hashlib.sha256(rgba.tobytes()).hexdigest()!=digest:
            raise ValueError(f'{name} differs from Keynote. Check input data, font renderer and dependencies.')
        print(name, 'matches all Keynote pixels')
