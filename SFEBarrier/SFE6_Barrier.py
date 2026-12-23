"""SFE6 chapter 33. Run with Python from the directory containing this file."""
from pathlib import Path
import numpy as np
from scipy.integrate import quad
from scipy.stats import norm
import matplotlib as mpl
mpl.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.transforms import Affine2D
import os
os.environ['SOURCE_DATE_EPOCH']='1797984000'
base=Path(__file__).resolve().parent
B,R,G='#0B4574','#D9374C','#666666'
S,K,H,T,r,sigma=100,100,90,1,.05,.2
def payoff(z):
    return np.maximum(100*np.exp(.03+.2*z)-100,0)
def survival(x,h=90):
    return np.maximum(0,-np.expm1(-2*np.log(100/h)*np.log(x/h)/.04))
def density(z,h=90):
    return np.exp(-r)*payoff(z)*survival(100+payoff(z),h)*norm.pdf(z)
def price(h):
    return quad(density,-.15,10,args=(h,))[0]
vanilla=100*norm.cdf(.35)-100*np.exp(-r)*norm.cdf(.15)
do=price(H)
def mc():
    rng=np.random.default_rng(3306)
    values=[]
    for _ in range(40):
        paths=100*np.exp(np.cumsum(.03/252+.2/np.sqrt(252)*rng.standard_normal((5000,252)),axis=1))
        x=paths[:,-1]
        y=np.exp(-r)*np.maximum(x-100,0)
        values.append([y*(paths[:,k-1::k].min(1)>90) for k in (252,63,21,7,1)]+[y*survival(x)])
    return np.concatenate(values,axis=1)
dax=np.loadtxt(base/'DAX.csv',delimiter=',',dtype=str)
dates=dax[:,0];cl=dax[:,1].astype(float)
ends=np.flatnonzero(np.r_[[a[:7]!=b[:7] for a,b in zip(dates,dates[1:])],True])
if __name__=='__main__':
    samples=mc()
    print(vanilla,do,vanilla-do,price(95),survival(110),price(90*np.exp(-.5826*.2/np.sqrt(252))),samples.mean(1),samples.std(1)/np.sqrt(200000))
    print(ends,cl[ends].min())
def plot(f,i):
    a=f.add_axes([.107,.22,.85,.66])
    a.spines[['right','top']].set_visible(False)
    a.tick_params(labelsize=16,length=4,pad=6)
    def line(x,y,c=B,**kw):
        a.plot(x,y,color=c,lw=3.3,**kw)
    def level(h):
        a.axhline(h,ls='--',c=G,lw=2)
    def legend():
        a.legend(frameon=False,fontsize=15,ncol=3,loc='lower center',bbox_to_anchor=(.5,1.0),borderaxespad=.12)
    def bars(labels,vals,colors,unit='Payoff',precision=0):
        a.barh(labels,vals,color=colors,height=.47)
        a.set_xlim(0,max(vals)*1.23)
        for k,v in enumerate(vals):
            a.annotate(f'{v:,.{precision}f}',(v,k),xytext=(7,0),textcoords='offset points',va='center',fontsize=17,color=colors[k])
        a.set_xlabel(unit,fontsize=16)
    if i in (2,4,5,6,7,8,9,11,24):
        up=i in (5,7,9)
        t=np.arange(9)
        y=np.array([100,105,114,120,125,116,111,113,110] if up else [100,98,94,90,85,91,99,106,110])
        h=120 if up else 90
        if i==24:
            t=np.arange(5);y=[100,96,90,104,108]
        if i==11:y=[100,98,94,90,85,88,84,82,80]
        level(h)
        if i in (4,5):
            line(t,y,B,label='Stock price')
            line(t,(np.maximum if up else np.minimum).accumulate(y),R,ls='--',label='Running maximum' if up else 'Running minimum')
            legend()
        else:
            if i not in (11,24):line(t,[100,103,101,97,96,100,107,105,110],B)
            line(t,y,R,marker='o' if i==24 else None,ms=9)
            ix=2 if i==24 else 3
            a.scatter(ix,h,s=106,color=R,zorder=4)
            a.annotate('Touch at '+str(h),(ix,h),xytext=(-130,-29 if up else 21) if i==24 else (18,-25 if up else 13),textcoords='offset points',size=16)
        a.set_xticks(t if i==24 else [0,2,4,6,8])
        a.set_xlabel('Day' if i==24 else 'Time step',size=16)
        a.set_ylabel('Stock price',size=16)
        a.set_yticks(([100,110,120] if up else [80,90,100] if i==11 else [90,100,110]))
        a.margins(y=.12)
    elif i==3:
        line([75,100,125],[0,0,25]);a.scatter(110,10,c=R,s=95,zorder=5)
        a.set(xlabel='Stock price at expiry',ylabel='Call payoff')
    elif i in (10,25):
        a.barh([0,1],[10,0] if i==10 else [8,0],height=.42,color=B,label='Down-and-out')
        a.barh(1,10 if i==10 else 8,height=.42,color=R,label='Down-and-in')
        a.set_yticks([0,1],['No hit','Hit'] if i==10 else ['Skip day 2','All days'])
        a.set_xlim(0,10 if i==10 else 8);a.set_xlabel('Combined payoff',size=16);legend()
        a.set_position([.17,.22,.78,.66])
    elif i==12:bars(['No hit','Hit'],[10,12],[B,R])
    elif i in (13,14):
        x=np.arange(len(cl));idx=x if i==13 else x[np.char.startswith(dates,'2026-03')]
        level(22500);line(idx,cl[idx])
        hits=idx[cl[idx]<=22500]
        a.scatter(hits,cl[hits],s=85,color=R,zorder=4)
        if i==13:
            a.scatter(ends,cl[ends],s=62,color=B,zorder=4,edgecolors='white',label='Month-end or expiry')
            a.scatter([],[],s=65,c=R,label='Daily hit');legend()
            a.set_xticks([0,*ends[1::2]],['2 Jan','Feb','Apr','Jun','Aug','Oct','21 Dec'])
            a.set_yticks([22500,24500,26500])
        else:
            q=idx[[0,5,10,14,19,-1]]
            a.set_xticks(q,[str(int(dates[k][-2:]))+' Mar' for k in q])
            a.set_yticks([22500,23500,24500])
        a.set_ylabel('DAX',size=16);a.margins(x=.02,y=.13)
    elif i==15:
        a.set_position([.19,.22,.76,.66])
        bars(['Daily','Month-end'],[0,cl[-1]-24500],[R,B],'Payoff in DAX points',2)
    elif i==16:
        z=np.random.default_rng(42).standard_normal((4,252));level(90)
        for x,c in zip(z,[B,R,'#438778','#846099']):line(np.arange(253)/252,100*np.exp(np.r_[0,np.cumsum(.03/252+.2/np.sqrt(252)*x)]),c)
        a.set(xlabel='Time in years',ylabel='Stock price')
    elif i==17:
        x=np.linspace(90,160,301);line(x,survival(x));a.scatter(110,survival(110),c=R,s=96,zorder=4)
        a.set(xlabel='Stock price at expiry',ylabel='Survival probability',ylim=(0,1))
    elif i==18:
        x=np.linspace(-1,4,401);line(x,density(x));a.fill_between(x,density(x),color=B,alpha=.19)
        a.set(xlabel='Standard normal shock',ylabel='Price density')
    elif i==19:
        a.set_position([.225,.22,.72,.66])
        bars(['Down-and-in','Down-and-out','Vanilla'],[vanilla-do,do,vanilla],[R,B,G],'Call price',4)
    elif i==20:
        x=np.linspace(65,100,81);y=np.array([price(h) for h in x])
        line(x,y,label='Down-and-out');line(x,vanilla-y,R,label='Down-and-in');legend()
        a.set(xlabel='Lower barrier',ylabel='Call price')
    elif i in (21,22,23):
        means=samples.mean(1);se=samples.std(1,ddof=1)/np.sqrt(samples.shape[1])
        if i==21:
            line(range(5),means[:5],marker='o',ms=9);level(do)
            a.set_xticks(range(5),['1','4','12','36','252']);a.set_xlabel('Checks per year')
            a.set_ylim(8.5,10.6)
        elif i==22:
            h=np.linspace(88,91,61);line(h,[price(v) for v in h])
            adj=90*np.exp(-.5826*.2/np.sqrt(252))
            a.scatter([adj,90],[price(adj),do],c=[R,B],s=94,zorder=3)
            a.annotate('Adjusted barrier',(adj,price(adj)),xytext=(12,15),textcoords='offset points',fontsize=16)
            a.set_xlabel('Continuous lower barrier')
        else:
            level(do)
            for x,k,c in [(0,4,R),(1,5,B)]:a.errorbar(x,means[k],yerr=1.96*se[k],color=c,capsize=12,lw=3,fmt='o',ms=9)
            a.set_xticks([0,1],['Daily checks','Brownian bridge']);a.set_xlim(-.6,1.6)
            a.text(-.54,do+.014,'Continuous price',fontsize=15)
        a.set_ylabel('Call price')
    elif i==26:
        a.axis('off')
        for k,(u,v) in enumerate([('Franke, Härdle and Hafner (2019)','Statistics of Financial Markets, 5th ed., Springer'),('Broadie, Glasserman and Kou (1997)','A Continuity Correction for Discrete Barrier Options, Math. Finance 7, 325–348'),('Zhang (1998)','Exotic Options, 2nd ed., World Scientific')]):
            a.text(.0,.84-.36*k,u,transform=a.transAxes,color=B,size=17,weight='bold')
            a.text(.0,.70-.36*k,v,transform=a.transAxes,size=15)
    a.xaxis.label.set_size(16);a.yaxis.label.set_size(16)

def render(i,foot):
    f=plt.figure(figsize=(900/72,640/72),dpi=72)
    pt=Affine2D().scale(1/900,1/640)+f.transFigure
    plot(f,i)
    for ax in f.axes:
        x,y,w,h=ax.get_position().bounds
        ax.set_position([x,(92+275*y)/640,w,275*h/640])
    t=f.text(5,20,foot,size=13,va='center',transform=pt)
    assert t.get_window_extent(f.canvas.get_renderer()).x1<685
    f.text(828,20,'SFEBarrier',va='center',ha='right',size=18,color=B,transform=pt)
    q=f.add_axes([690/900,6/640,29/900,29/640]);q.imshow(plt.imread(base/'SFE6_QuantLet.png'));q.axis('off')
    f.add_artist(mpl.lines.Line2D([727,828],[8,8],transform=pt,color=B,lw=.8))
    for ext in ('pdf','png'):
        f.savefig(base/f'{i}.{ext}',transparent=True,dpi=144)
    plt.close(f)
if __name__=='__main__':
    from barriertext import slides
    for i,row in enumerate(slides,2):
        render(i,row[-1])
