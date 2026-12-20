"""Original stereo cue timeline, sampled once to share the game and capture audio."""
from pathlib import Path
import numpy as np, wave
from scipy import signal
rate=44100
N=int(20.5*rate)
mix=np.zeros((N,2))
rng=np.random.default_rng(512)
def event(start,length,level,freq=None,bands=(47,485),attack=.01,tail=3.,sweep=0,pan=0):
    i=int(rate*start); n=min(N-i,int(rate*length))
    if n<4:return
    t=np.arange(n)/rate;u=t/length
    gain=(1-np.exp(-t/attack))*np.exp(-u*tail)*np.minimum(1,(1-u)*15)
    if freq is None:
        snd=signal.sosfilt(signal.butter(3,bands,fs=rate,btype='bandpass',output='sos'),rng.normal(size=n))
        snd/=np.max([.0001,np.std(snd)])
    else:snd=np.sin(2*np.pi*t*(freq+.5*u*sweep))
    mix[i:i+n]+=((level*snd*gain)[:,None])*np.array([1-pan,1+pan])
for at in [0,1.86,10.08,16.93]:
    for r in [1,1.485,2.01,2.61,3.11,4.5,6.08]:
        event(at,5,.18/r,82.41*r,sweep=-.14*r,tail=3.7)
        event(at+.017,4,.119/r,83.3*r,tail=4.4,pan=.23)
    event(at,1.39,.146,bands=(63,320),tail=5)
for at in np.arange(1.97,13.2,.49):
    event(at,.62,.293,129,attack=.003,tail=7,sweep=-107)
    event(at,.312,.139,bands=(126,1401),tail=7)
for at,s in [(2.32,2.57),(4.54,2.11),(8.76,2.6)]:
    event(at,s,.147,48,sweep=118,attack=.48,tail=.94)
    event(at,s,.19,bands=(43,390),attack=.49,tail=1,pan=-.31)
    event(at+.37,s,.088,bands=(480,2300),attack=.67,tail=1.6,pan=.51)
for i in range(20):
    at=3.85+.32*i
    hz=82.41*[1,1.5,2,2.24,3,4,3,2][i%8]
    event(at,1.37,.063,hz,attack=.067,tail=4,pan=.2*(-1)**i)
for i in range(5):
    event(10.78,2.64,.065/(i+1),75*(i+1),sweep=721*(i+1),attack=.68,tail=0)
for at in [13.34,13.42]:
    event(at,2.46,.16,902,sweep=-799,attack=.006,tail=.6)
    event(at,2.53,.106,bands=(1700,6400),tail=2)
for at in [13.75,14.19,14.89,15.33,15.76]:
    event(at,3.7,.61,68,sweep=-52,tail=5)
    event(at,3.34,.41,bands=(32,178),tail=4)
    event(at,2.314,.248,bands=(238,2360),tail=5)
for j in range(79):
    event(13.7+rng.uniform(0,4.25),rng.uniform(.15,.72),.107,bands=(550,3400),tail=6,pan=rng.uniform(-.85,.85))
event(15.8,4.7,.142,bands=(42,371),tail=2)
event(16.4,4.1,.043,bands=(1800,7200),tail=3.5)
for offset,mul in [(.153,.154),(.317,.061),(.512,.051)]:
    n=int(rate*offset);mix[n:]+=mix[:-n,::-1]*mul
mix[-rate:]*=np.linspace(1,0,rate)[:,None]
with wave.open(str(Path(__file__).resolve().parents[1]/'reports'/'Impact.wav'),'wb') as out:
    out.setparams((2,2,rate,0,'NONE','NONE'))
    out.writeframes((np.tanh(mix*1.32)*27700).astype('<i2').tobytes())
