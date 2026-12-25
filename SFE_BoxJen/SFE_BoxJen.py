"""Run python SFE_BoxJen.py beside series.csv. R script regenerates the data."""
from pathlib import Path
import numpy as np
from scipy.stats import chi2
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
plt.rcdefaults()
from statsmodels.tsa.stattools import acf,pacf,adfuller
from statsmodels.stats.diagnostic import acorr_ljungbox
from statsmodels.tsa.arima.model import ARIMA
root=Path(__file__).resolve().parent
y,e=np.loadtxt(root/'series.csv',skiprows=1,delimiter=',').T
print('ADF with constant, trend and 17 lags',adfuller(y,maxlag=17,autolag=None,regression='ct')[:5])
print(acorr_ljungbox(e,lags=[12],model_df=3))
print('Critical value',chi2.ppf(.95,9))
m=ARIMA(y,order=(2,0,1)).fit()
print('Mean, AR, MA, variance',m.params,'AIC, BIC',m.aic,m.bic)
print(m.get_forecast(5).summary_frame())
blue,red='#0b4574','#d9374c'
plt.rcParams.update({'font.size':18,'axes.spines.top':False,'axes.spines.right':False,'mathtext.fontset':'stix'})
def save(f,name):
    f.savefig(root/(name+'.png'),transparent=True,dpi=240)
    plt.close(f)
f,a=plt.subplots(figsize=(11,5.3))
f.subplots_adjust(left=.095,right=.95,bottom=.18,top=.95)
a.plot(np.arange(1,5001),y,color=blue,lw=.82)
a.set(xlim=(0,5000),xlabel='$t$',ylabel='$y_t$',yticks=[-4,-2,0,2,4])
save(f,'ts')
for v,name in [(y,'acf_pacf'),(e,'best_resid')]:
    f,axes=plt.subplots(1,2,figsize=(11,5))
    f.subplots_adjust(left=.11,right=.98,bottom=.2,top=.88,wspace=.36)
    for a,title,vals in zip(axes,['ACF','PACF'],[acf(v,nlags=12),pacf(v,nlags=12,method='ywm')]):
        a.set(title=title,xlabel='Lag',xticks=[1,3,6,9,12],xlim=(.5,12.5),ylim=(-.53,.73) if name=='acf_pacf' else (-.045,.045))
        a.axhline(0,color='black',lw=1)
        for h in [-1,1]:a.axhline(h*1.96/np.sqrt(len(v)),ls='--',color=red,lw=1.6)
        a.vlines(range(1,13),0,vals[1:],color=blue,lw=4)
    save(f,name)
# Contrast ARMA(2,0) and ARMA(2,1) under the same Gaussian likelihood.
for q in [0,1]:
    candidate=ARIMA(y,order=(2,0,q)).fit()
    print('ARMA', (2,q), 'AIC',candidate.aic,'BIC',candidate.bic)
    print(acorr_ljungbox(candidate.resid,lags=[12],model_df=2+q))

# Compare decoded pixels, including alpha, with the three source Keynote assets.
# PNG compression and metadata may differ between platforms.
import hashlib
from PIL import Image
expected = {
    'ts.png': '8359ee39d48b96841299f94688335b0572630aaf32c1d132bc27cd4027db95a9',
    'acf_pacf.png': 'a21829f1a5c2b6f8d13cb83d6d8595447c2225c38a6eb20243091f02020bb6d6',
    'best_resid.png': '57fff1cb8ebc9e2898e8bed43f6f9764ec0611d063980921fd3eac3f3563da61',
}
for filename, digest in expected.items():
    with Image.open(root / filename) as image:
        pixels = image.convert('RGBA')
        if pixels.getchannel('A').getextrema() != (0,255):
            raise ValueError(f'{filename} is missing the expected transparency')
        if hashlib.sha256(pixels.tobytes()).hexdigest() != digest:
            raise ValueError(f'{filename} differs from Keynote. Check series.csv, fonts and rendering versions.')
        print(filename, pixels.size, 'matches Keynote exactly')
