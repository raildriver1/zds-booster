"""Build the optional RA3 stereo mixer's mono sources. Local RA3 recordings only.
Usage: python RA3MixBank.py <simulator>/data/ra-3/01801/sounds <empty-output-folder>
Requires numpy, scipy and soundfile. Original clips are never modified.
"""
import numpy as np
from pathlib import Path
from scipy.signal import butter,sosfilt,resample_poly,iirpeak,lfilter
import soundfile as sf
import sys,math
base=Path(sys.argv[1])/'ra3-head'
out=Path(sys.argv[2])
out.mkdir(exist_ok=True,parents=True)
S=32000
rng=np.random.default_rng(180301)
def sec(t): return round(t*S)
def timeline(duration):return np.arange(sec(duration))/S
def read(name,st=0,length=None):
    a,s=sf.read(base/(name+'.wav'),always_2d=True)
    a=a[int(s*st):None if length is None else int((st+length)*s)].mean(1)
    g=math.gcd(S,s)
    return resample_poly(a,S//g,s//g)
def band(x,lo,hi,n=2):
    return sosfilt(butter(n,[lo,hi],fs=S,btype='bandpass',output='sos'),x)
def rms(x):return np.mean(x*x)**.5
def norm(x):return x/max(1e-8,rms(x))
def noise(sec_,lo,hi):
    return norm(band(rng.normal(size=sec(sec_)),lo,hi))
def band_stop_component(x,hz,q):
    return lfilter(*iirpeak(hz,q,fs=S),x)
def reson(x,hz,q):
    return norm(lfilter(*iirpeak(hz,q,fs=S),x))
def fade(x,attack,tail):
    y=x.copy()
    for part,t in ((y,attack),(y[::-1],tail)):
        part[:sec(t)]*=np.sin(np.linspace(0,np.pi/2,sec(t)))**2
    return y
def save(name,x,gain=.135,xf=0,attack=.005,tail=.04):
    x=x-x.mean()
    if xf:
        k=min(len(x)//3,sec(xf))
        # Equal-power splice. Keep the final point immediately before the first.
        a=np.linspace(0,np.pi/2,k)
        x=np.r_[x[k:-k], x[-k:]*np.cos(a)+x[:k]*np.sin(a)]
    else:x=fade(x,attack,tail)
    y=norm(x)*gain
    if np.max(abs(y))>.87:
        y=.96*np.tanh(y/.96)
    assert np.isfinite(y).all() and len(y)>128
    sf.write(out/(name+'.wav'),y,S,subtype='PCM_16')
    print('%-23s %4.2fs  %.3f %.3f'%(name,len(y)/S,rms(y),max(abs(y))))
# Preserve the tonal orders of the installed recordings but remove the
# 15-16 Hz offset and sub-rumble that used most of the available headroom.
for src,lo,lvl,xf in [('disel-work-nominal',32,.178,.43),('disel-work-high',36,.155,.57),
                      ('fuel_pump',95,.125,.095),('ra3_airmotor',36,.14,.24),
                      ('ra3_fan',70,.14,.36),('sand',140,.14,.3),
                      ('epk',340,.13,.29),('tifon',140,.182,.34),('svistok',215,.16,.32)]:
    x=read(src,0,5.25)
    x=band(x,lo,10300)
    if src.startswith('disel'):
        if src.endswith('high'):
            # The cabin mic has a narrow resonance at 306Hz.
            x=x-.78*band_stop_component(x,306,5)
        x=norm(x)+.39*norm(band(x,102,2050))+.13*norm(band(x,1300,5200))
    if src=='ra3_airmotor':x=norm(x)+.5*noise(len(x)/S,180,2100)
    if src in ['svistok','tifon','epk']:x=x[sec(.24):-sec(.18)]
    save(src,x,lvl,xf)
start=read('disel-start',0,3.8)
x=band(start,33,8700)
t=np.arange(len(x))/S
x=norm(x)+.39*norm(band(x,115,3000))
# Mechanical starter brushes and run-up, faded out as the recorded idle catches.
rot=2*np.pi*(79*t+32*t*t)
x+=(.21*np.sin(rot)+.12*np.sin(2.07*rot)+.13*noise(len(t)/S,700,3900))*np.clip(t*6,0,1)*np.clip(1.95-t,0,1)
save('disel-start',x,.138,tail=.28)
save('disel-stop',band(read('disel-stop'),36,8400),.13,tail=.10)
x=read('disel-work-high')
save('turbo',norm(band(x,805,4520,4))+.66*noise(len(x)/S,700,4200),.14,.36)
x=read('disel-work-nominal')
save('block',norm(band(x,63,275))+.23*norm(band(x,790,2900)),.15,.3)
# Local running samples contain engine bleed, especially near 50 Hz.
# Reduce that component so that a train can coast independently of engine speed.
for src in '5-10 10-20 20-30 30-40 40-45 50-60 60-70 70-80 80-90 90-110 120-~'.split():
    x=read(src,.31,6.6)
    save(src,norm(band(x,70,5700))+.26*norm(band(x,530,5100)),.125,.55)
for src,lvl in [('km',.135),('relay',.125),('switcher',.125),('tumbler',.115),('passdoor',.127),('blok_beep_3',.095)]:
    save(src,band(read(src),100,11200),lvl,attack=.001,tail=.014)
for src,lo,hi in [('395_2',145,4300),('395_5',230,3550),('395_vypusk',115,5500)]:
    x=read(src,.09,3.1)
    if src=='395_5':
        x=norm(band(x,180,2540,5))+.81*noise(len(x)/S,220,1550)+.58*noise(len(x)/S,650,4300)
    else:x=norm(band(x,lo,hi,3))+.44*noise(len(x)/S,320,1650)
    save(src,x,.128,.175)
save('pb_brake',band(read('pb_brake'),180,5400),.136,tail=.16)
# Flow, sliding doors, windscreen and rolling contact. Additional effects are
# approximations, separated from the unmodified recordings for easy replacement.
t=timeline(3.9)
x=noise(3.9,220,2100)
save('wind',noise(3.9,62,490)+.39*x+.16*noise(3.9,1200,4800),.146,.52)
save('shoe',x*.7+noise(3.9,610,5300)*.34+.42*reson(x,960,34)+.18*reson(x,2130,79),.13,.37)
save('flange',.53*x+reson(x,1610,160)*(.7+.24*np.sin(9*t))+.39*reson(x,2475,104),.125,.5)
save('slide',noise(3.9,180,1400)+.39*reson(x,390,21)+.41*noise(3.9,1900,5100),.145,.24)
save('rubber',noise(3.9,120,560)+.26*reson(x,325,12)+.48*noise(3.9,860,3400),.145,.23)
save('vent',noise(3.9,410,3150)*np.exp(-7*t)+.18*x*np.exp(-11*t),.054,attack=.012,tail=.06)
for i in [0,1]:
    t=timeline(.39)
    x=noise(.39,110,5200)
    y=.74*noise(.39,660,6000)*np.exp(-114*t)+.85*noise(.39,70,450)*np.exp(-47*t)
    for hz,dec,w in [(84,20,.62),(172,34,.5),(380,32,.245),(723,20,.125),(1230,22,.083),(2670,24,.062)]:
        y+=w*np.exp(-dec*t)*np.sin(2*np.pi*t*hz*(1+.024*i))
    y+=.22*reson(x,208,10)*np.exp(-12*t)
    save('joint'+str(i),y,.109,attack=.00065,tail=.03)
t=timeline(.32)
y=noise(.32,70,320)*np.exp(-20*t)+noise(.32,650,2450)*np.exp(-53*t)
save('latch',y,.114,attack=.0015,tail=.04)

# Alternate local takes have less cabin isolation. If alternate recordings
# are not installed the original head clips also work as source material.
for src,name in [('disel-work-nominal','exterior-idle'),('disel-work-high','exterior-load'),
                 ('tifon','horn-attack'),('svistok','whistle-attack')]:
    alt=next(iter(sorted(base.glob(src+' *.wav'))),None)
    x=read(alt.stem if alt else src)
    if src.startswith('disel'):
        x=band(x,66,7200)
        save(name,norm(x)+.22*norm(band(x,760,4500)),.15,.26)
    else:
        save(name,band(x[:sec(.24)],170,6800),.138,attack=.002,tail=.131)

