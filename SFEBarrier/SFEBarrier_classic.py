"""Reproduce the original SFEBarrier illustrations and the two DAX examples.
SFEBarrier_shocks.csv was generated in R with set.seed(3) followed by
write.table(matrix(rnorm(2000),ncol=2),file="SFEBarrier_shocks.csv",
            sep=",",col.names=FALSE,row.names=FALSE).
The original QuantLet uses dt=1 for every shock and rescales the horizontal
axis to [0,1]. These are schematic paths, not calibrated one-year GBM paths.
DAX.csv is the adjacent SFE6 snapshot of Yahoo Finance closes.
"""
from pathlib import Path
import matplotlib as mpl
mpl.use('Agg')
import matplotlib.pyplot as plt
import numpy as np
root=Path(__file__).resolve().parent
blue,red='#0B4574','#D9374C'
shocks=np.loadtxt(root/'SFEBarrier_shocks.csv',delimiter=',')
paths=200*np.exp((.05-.5*.03**2)+.03*shocks.cumsum(axis=0))
paths[0]=200
t=np.arange(1,1001)/1000
dates,prices=np.loadtxt(root/'DAX.csv',delimiter=',',dtype=str).T
prices=prices.astype(float)
for i,B in enumerate([100,300,125,275,22500,22500],213):
    fig=plt.figure(figsize=(9,6))
    a=fig.add_axes([.16,.19,.80,.74])
    a.tick_params(labelsize=16,length=6,pad=6)
    if i<217:
        a.plot([0,1],[B,B],color='black',lw=2)
        c,d=(blue,red) if i<215 else (red,blue)
        for y in paths.T:
            hit=np.flatnonzero(y<=B if i in (213,215) else y>=B)
            k=hit[0] if hit.size else len(y)
            a.plot(t[:k+1],y[:k+1],c=c,lw=2.15)
            if hit.size:a.plot(t[k:],y[k:],c=d,lw=2.15)
        a.set_xlabel(r'$t$',fontsize=20)
        a.set_ylabel('Asset Price',fontsize=18)
    else:
        idx=np.arange(len(prices)) if i==217 else np.flatnonzero(np.char.startswith(dates,'2026-03'))
        a.axhline(B,c='black',lw=2)
        a.plot(idx,prices[idx],lw=2.5,color=blue)
        hits=idx[prices[idx]<=B]
        a.scatter(hits,prices[hits],s=90,c=red,zorder=3)
        ticks=idx[[0,40,82,124,168,212,-1]] if i==217 else idx[[0,5,10,14,19,-1]]
        a.set_xticks(ticks,['Jan','Feb','Apr','Jun','Aug','Oct','Dec'] if i==217 else [str(int(dates[x][-2:])) for x in ticks])
        a.set_yticks([22500,23500,24500,25500,26500] if i==217 else [22500,23000,23500,24000,24500])
        a.set_xlabel('2026' if i==217 else 'March 2026',fontsize=18)
        a.set_ylabel('DAX',fontsize=18)
        a.margins(y=.10)
    fig.savefig(root/f'SFEBarrier_{i}.png',transparent=True,dpi=180)
    plt.close(fig)
