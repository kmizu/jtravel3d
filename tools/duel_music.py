"""両雄、上り線にて / Encounter. Original battle fugue, 160 bpm. Render with GeneralUser GS."""
import numpy as np, mido, tinysoundfont as tsf, soundfile as sf
from pathlib import Path
from scipy import signal
import sys
R=44100
beat=60/160
n=round(42*R)
out=Path(__file__).resolve().parents[1]/'reports'
sf2=sys.argv[1]
parts={'Trumpets':(56,.087,-.1),'Brass':(61,.066,.18),'Trombones':(57,.038,-.18),
       'Violins':(48,.052,-.46),'Choir':(52,.039,.25),'Guitar':(30,.077,.45),
       'Bass':(34,.098,0),'Kettles':(47,.049,-.16),'Bells':(14,.033,.39),'Drums':(0,.107,0)}
score={p:[] for p in parts}
def note(p,t,notes,d=.38,v=110):
    for k in ([notes] if isinstance(notes,int) else notes):
        score[p].append((t,k,d,min(v,126)))


# Bronze in G minor, the works crew responds a fifth higher. Two-bar caesura, then a whole-step lift.
keys={'g':(31,55,58,62),'e':(39,55,58,63),'f':(29,53,57,60),'d':(38,54,57,62),'m':(38,53,57,62),'b':(34,53,58,62),'c':(36,55,60,63),'a':(33,52,57,60),'F':(29,53,57,60),'G':(31,55,59,62),'E':(40,52,56,59),'A':(33,52,57,61)}
harmony='g e m d g f e d g c f b e c d d g d a F G E a F G E a A'.split()
tune=[
'55 - 62 67 - 70 69 67','63 - - 62 60 58 55 -',
'74 - 69 72 74 - 77 76','74 69 66 - 69 - 74 -',
'79 - - 77 74 70 74 77','81 - 79 77 72 - 69 72',
'70 74 75 - 79 - 82 -','81 78 74 69 66 69 74 78',
'79 - 74 77 79 - 82 81','79 75 72 67 72 74 75 79',
'81 - 84 - 81 77 72 69','70 74 77 - 82 - - 81',
'79 - 75 74 70 67 70 74','75 - 79 - 84 82 79 75',
'78 - - 74 69 - 74 -','78 74 69 66 62 66 69 74',
'55 - - 62 67 - 70 -','69 66 62 - 0 64 68 71',
'81 - 76 79 81 - 84 83','81 - 77 76 72 - 77 81',
'83 81 79 74 71 74 79 83','80 - 83 - 88 - - -',
'84 - - 83 81 - 76 72','77 - 81 - 84 83 81 77',
'79 74 71 - 79 81 83 86','88 - 83 80 76 80 83 -',
'81 - 76 79 81 - 84 83','81 - - - - - - -']
for j,h in enumerate(harmony):
 t=j*4
 b,*triad=keys[h]
 last=j==27
 rest=j in (0,1,16,17)
 note('Choir',t,triad,3.84,112 if rest or j>=18 else 78)
 line=tune[j].split()
 for k,v in enumerate(line):
    if v in ['-','0']: continue
    l=1
    while k+l<8 and line[k+l]=='-':l+=1
    pitch=int(v);u=t+k*.5
    note('Trombones' if rest else 'Trumpets',u,pitch,.495*l-.034,119)
    note('Brass',u+.017,pitch-12,.46*l,108)
    if j in (8,9,12,13,18,19,22,23,26,27):note('Guitar',u+.03,pitch-12,.46*l,121)
    if rest or j>=18:note('Violins',u+.018,pitch+12 if rest else pitch,.49*l,118)
 if j in (0,2,4,6,8,10,12,14,16,18,21,23,24,26,27):
    note('Bells',t,triad[-1]+12,2.39,120)
    note('Drums',t,49,.55,119)
 for k in ([0] if last else [0,1.5,2,3.5]):
    note('Kettles',t+k,b+12,.47,119)
    if not rest:note('Trombones',t+k,[b+12,b+19],3.25 if last else .28,115)
 for k in range(1 if last else 8):
    u=t+k/2
    if not rest and j<18:
        note('Violins',u,triad[[0,2,1,2,0,2,1,0][k]]+12,.314,102)
    note('Bass',u,b+[0,12,0,7,0,12,7,12][k],3.5 if last else .435,115)
    if rest: continue
    if j not in (8,9,12,13,18,19,22,23,26,27):
        note('Guitar',u,[b+12,b+19],.39 if k in (0,3,6) else .16,116)
        if k in (1,4,5):note('Guitar',u+.25,b+12,.15,94)
    note('Drums',u,51 if j>=8 else 42,.18,93 if k%2==0 else 69)
    if k in (0,3,4,7):note('Drums',u,36,.22,124)
    if k in (2,6):note('Drums',u,38,.24,123)
    if k in (0,4) and j>=18:note('Drums',u+.25,36,.21,101)
 if j in (1,3,7,11,13,15,17,20,22,25,26):
    for k,p in enumerate([38,38,50,48,47,45,43,41]):note('Drums',t+2+.25*k,p,.15,94+4*k)
midi=mido.MidiFile(ticks_per_beat=480)
mix=np.zeros((n,2))
for i,(name,(program,level,pan)) in enumerate(parts.items()):
    tr=mido.MidiTrack();midi.tracks.append(tr)
    if i==0:tr.append(mido.MetaMessage('set_tempo',tempo=mido.bpm2tempo(160)))
    tr.append(mido.MetaMessage('track_name',name=name))
    tr.append(mido.Message('program_change',channel=i,program=program))
    sy=tsf.Synth(samplerate=R)
    bank=sy.sfload(sf2)
    sy.program_select(0,bank,128 if i==9 else 0,program,i==9)
    events=[]
    for t,k,d,v in score[name]:events.extend([(t,v,k),(t+d,0,k)])
    stem=np.zeros((n,2),'f')
    last=0;tick=0
    for t,v,k in sorted(events)+[(42/beat,0,1)]:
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
midi.save(out/'Encounter.mid')
sf.write(out/'Encounter.wav',np.tanh(mix*1.54)*.894,R)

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

# Cast bell, venting boilers, coupling locks, rocket fist, rotating tunnel shield, opposed beams.
for p,v in [(147,.14),(295,.081),(401,.057),(632,.045),(888,.029)]:
 snd(.035,4.3,p,p*.998,None,v,-.35,True)
snd(.12,2.85,210,48,430,.071,-.38)
snd(3,2.91,90,176,1700,.082,.46)
for t in [3.35,3.72,4.47,5.23,6.,9.,15.,16.5,24.,25.5,40.5]:clang(t,.24 if t<6 else 0)
for hit in [12,21,31.5,34.5,36]:
 snd(hit-1.44,1.47,75,852,0,.068,.31)
 snd(hit-.6,.6,2500,90,4500,.15,-.25)
 clang(hit)
 snd(hit,2.55,92,24,360,.28,0,True)
 snd(hit+.09,1.6,910,147,4100,.14,0,True)
for k in range(27):snd(16.55+k*.15,.24,163,56,1130,.064,.39,True)
for t,d,pan in [(10.93,1,.72),(18,3,-.52),(27,7.5,-.54),(28.5,6,.54),(34.5,1.54,0)]:
 snd(t,d,187,36,1020,.092,pan)
 snd(t,d,418 if pan<0 else 331,165,0,.047,pan)
for k in range(18):snd(36+rng.random()*1.49,.95,237,44,1000,.119,rng.uniform(-.8,.8),True)
snd(36,4.4,94,30,330,.18,0,True)
fx[-R:]*=np.linspace(1,0,R)[:,None]
sf.write(out.parent/'maps/duel.wav',np.tanh(mix*1.38+fx)*.929,R)

