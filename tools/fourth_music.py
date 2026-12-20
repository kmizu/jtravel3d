"""筑嶺四号 / 青い街の発進令. Original score, station PA and synchronized Foley."""
import numpy as np, mido, tinysoundfont as tsf, soundfile as sf
from pathlib import Path
from scipy import signal
import sys
R=44100
beat=60/150
n=round(37*R)
out=Path(__file__).resolve().parents[1]/'reports'
sf2=sys.argv[1]
parts={'Trumpets':(56,.087,-.1),'Brass':(61,.066,.18),'Trombones':(57,.038,-.18),
       'Violins':(48,.052,-.46),'Choir':(52,.039,.25),'Guitar':(30,.057,.45),
       'Bass':(34,.098,0),'Kettles':(47,.049,-.16),'Bells':(14,.033,.39),'Drums':(0,.107,0)}
score={p:[] for p in parts}
def note(p,t,notes,d=.38,v=110):
    for k in ([notes] if isinstance(notes,int) else notes):
        score[p].append((t,k,d,min(v,126)))

# 23 bars, D minor changing to D major as the machine leaves the shaft.
chords={'d':(38,53,57,62),'g':(31,55,58,62),'a':(33,52,57,61),'f':(29,53,57,60),'b':(34,53,58,62),'c':(36,55,60,64),'D':(38,54,57,62),'G':(31,55,59,62),'e':(40,55,59,64)}
progress='d d b a d g b a d c b a D G D a b c D G e a D'.split()
melody=['62 - 57 60 62 - 65 64','62 - - 57 55 57 58 60','62 65 70 - 69 67 65 62','64 - 61 64 69 - - 0',
'74 - - 69 71 69 66 62','67 71 74 - 76 - 74 71','69 - 66 69 74 - - 69','76 73 69 64 69 - 71 73',
'74 77 74 - 70 - 69 65','67 - 72 76 79 - - 76','78 - 74 69 66 69 74 -','71 74 79 - 78 76 74 71',
'76 - - 71 67 - 64 67','69 73 76 - 81 79 76 73','74 - - - - - - 0']
for j,h in enumerate(progress):
 t=4*j
 b,*triad=chords[h]
 full=j>=8;last=j==22
 note('Choir',t,triad,3.94,79 if full else 58)
 note('Kettles',t,b+12,.82,119 if full else 81)
 if j in (0,2,4,6,8,12,16,20,22):
    note('Bells',t,triad[-1]+12,1.72,114)
    note('Drums',t,49,.78,107)
 if j<8:
    for k in range(8):
        note('Violins',t+k/2,triad[k%3],.328,65+3*j)
        if j>=2:note('Bass',t+k/2,b+12*(k%2),.38,89)
    if j>=5:
        note('Trombones',t,triad[:2],2.78,96)
        for k in range(3):note('Brass',t+k*1.5,[b+12,b+19],.42,100+k*8)
 else:
    line=melody[j-8].split()
    for k,v in enumerate(line):
        if v in ['0','-']:continue
        l=1
        while k+l<8 and line[k+l]=='-':l+=1
        tick=t+k/2
        midi=int(v)
        note('Trumpets',tick,midi,.49*l-.035,122 if k%2==0 else 108)
        note('Brass',tick+.018,midi-12,.468*l,116)
        note('Violins',tick+.022,midi if midi>70 else midi+12,.49*l,115)
    for k in ([0] if last else [0,1.5,2,3.5]):
        note('Trombones',t+k,[b+12,triad[1]],3.18 if last else .38,121)
    for k in range(1 if last else 8):
        note('Bass',t+k/2,b+[0,12,0,7,12,0,7,10][k],3.42 if last else .44,114)
        note('Guitar',t+k/2,[b+12,b+19],3.45 if last else .37,120 if k%2==0 else 84)
 if j>=3:
    for k in range(1 if last else 8):
        note('Drums',t+k*.5,51 if full else 42,.2,87 if k%2==0 else 64)
        if k in (0,3,4,7):note('Drums',t+k*.5,36,.26,122)
        if k in (2,6):note('Drums',t+k*.5,38,.3,121 if full else 86)
    if j in [4,7,11,15,19,21]:
        for k,p in enumerate([48,47,45,43]):note('Drums',t+3+.25*k,p,.16,107+k*5)
midi=mido.MidiFile(ticks_per_beat=480)
mix=np.zeros((n,2))
for i,(name,(program,level,pan)) in enumerate(parts.items()):
    tr=mido.MidiTrack();midi.tracks.append(tr)
    if i==0:tr.append(mido.MetaMessage('set_tempo',tempo=mido.bpm2tempo(150)))
    tr.append(mido.MetaMessage('track_name',name=name))
    tr.append(mido.Message('program_change',channel=i,program=program))
    sy=tsf.Synth(samplerate=R)
    bank=sy.sfload(sf2)
    sy.program_select(0,bank,128 if i==9 else 0,program,i==9)
    events=[]
    for t,k,d,v in score[name]:events.extend([(t,v,k),(t+d,0,k)])
    stem=np.zeros((n,2),'f')
    last=0;tick=0
    for t,v,k in sorted(events)+[(37/beat,0,1)]:
        at=round(t*beat*R)
        if at>last:sy.generate_simple(at-last,memoryview(stem[last:at]).cast('B'))
        last=at
        if at>=n:break
        if v:sy.noteon(0,k,v)
        else:sy.noteoff(0,k)
        tr.append(mido.Message('note_on' if v else 'note_off',channel=i,note=k,velocity=v,time=round(t*480)-tick))
        tick=round(t*480)
    if not np.any(stem):raise ValueError(name)
    stem=signal.sosfilt(signal.butter(2,38 if name in ['Bass','Drums'] else 105,fs=R,btype='highpass',output='sos'),stem,axis=0)
    vol=np.percentile(np.sqrt((stem**2).reshape(-1,8820).mean(axis=1)),90)
    mix+=stem*np.array([1-pan,1+pan])*level/max(.0001,vol)
for s,g in [(.035,.128),(.079,.096),(.147,.072),(.314,.055)]:
    d=round(R*s);mix[d:]+=mix[:-d,::-1]*g
mix[-R:]*=np.linspace(1,0,R)[:,None]
midi.save(out/'Chikurei.mid')
sf.write(out/'Chikurei.wav',np.tanh(mix*1.54)*.894,R)

rng=np.random.default_rng(704)
fx=np.zeros_like(mix)
def layer(start,x,g,pan=0):
 i=round(start*R);N=min(n-i,len(x))
 if N>0:fx[i:i+N]+=x[:N,None]*g*np.array([1-pan,1+pan])
def snd(at,d,f1,f2,noise,g,pan=0,hit=False):
 t=np.arange(round(R*d))/R;u=t/d
 phase=2*np.pi*(t*f1+t*u*(f2-f1)*.5)
 x=np.sin(phase)+.45*np.sin(2.02*phase)+.18*np.sin(3.05*phase)
 if noise:
    w=signal.sosfilt(signal.butter(2,noise,fs=R,btype='lowpass',output='sos'),rng.normal(size=len(t)))
    x=.43*x+w/(w.std()+1e-8)*.73
 env=np.exp(-6*u)*np.minimum(1,t*330) if hit else np.minimum(1,t*16)*np.minimum(1,(d-t)*9)
 layer(at,x*env,g,pan)
def clang(at,pan=0):
 snd(at,1.16,137,31,420,.392,pan,True)
 snd(at,.27,1700,250,6500,.219,pan,True)
 snd(at+.082,.52,455,432,None,.05,pan,True)
for i in range(4):snd(.08+i*.68,.37,717,717,None,.068)
snd(3.33,3.7,75,49,540,.088)
snd(6.8,1.29,141,1300,0,.069)
# Spring escapement and the pair of steam whistles on the shoulders.
for i in range(36):
 a=5.14+2.47*(.5-np.sin(np.arcsin(1-2*(i+.5)/36)/3))
 snd(a,.11,2600 if i%3 else 1500,473,5400,.11 if i%3 else .17,.32*(-1)**i,True)
for a in [7.96,20.54,21.22]:
 snd(a,.67,214,155,6700,.093)
 for k in [392,494,587]:
    snd(a,.43 if a<21 else .78,k*.953,k*1.01,None,.046)
clang(8.01)
for i in range(3):
 for p in [-.56,.56]:
    a=9+.85*i+(.22 if p>0 else 0)
    snd(a,.5,510,70,2800,.102,p)
    clang(a+.36,p)
for t in [12,15.3,20.54,22.54,28.5,33]:clang(t)
snd(12,3.4,25,63,139,.166)
snd(14.1,6.3,29,86,227,.13)
for j in range(16):snd(15.1+.31*j,.34,89,42,240,.13,(-1)**j*.42,True)
snd(22.6,2.8,64,142,760,.21)
snd(24.55,3.87,91,48,530,.095)
snd(28.5,4.49,107,66,1630,.095)
for j in range(17):snd(28.5+.251*j,.25,554,43,6100,.15,(-1)**j*.41,True)
for j in range(6):
 for delta in [0,.103]:snd(33.09+.53*j+delta,.3,148,37,3000,.146,j*.19-.5,True)
for start,file in zip([.06,3.57,10.1,20.22,33.28,6.69],range(6)):
 x,rate=sf.read(out/('PA%d.wav'%file))
 x=signal.resample_poly(x,R,rate)
 x=signal.sosfilt(signal.butter(2,(190,4800),fs=R,btype='band',output='sos'),x)
 x=np.tanh(2.55*x/max(abs(x)))
 layer(start,x,.41)
 for d,g in [(.059,.074),(.135,.049),(.218,.037)]:layer(start+d,x,g)
 a=round(start*R);b=a+len(x)
 mix[a:b]*=.49;fx[a:b]*=.85
fx[-R:]*=np.linspace(1,0,R)[:,None]
sf.write(out.parent/'maps'/'fourth.wav',np.tanh(1.44*mix+fx*1.43)*.888,R)
