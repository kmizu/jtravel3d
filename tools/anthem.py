"""天翔ける金剛神: original 12-bar tokusatsu cue in G minor for the guardian timeline."""
import numpy as np, mido, tinysoundfont as tsf, soundfile as sf
from pathlib import Path
from scipy import signal
import sys
R=44100
beat=60/144
n=round(20.5*R)
out=Path(__file__).resolve().parents[1]/'reports'
sf2=sys.argv[1]
parts={'Trumpets':(56,.087,-.1),'Brass':(61,.066,.18),'Trombones':(57,.038,-.18),
       'Violins':(48,.052,-.46),'Choir':(52,.039,.25),'Guitar':(30,.057,.45),
       'Bass':(34,.098,0),'Kettles':(47,.049,-.16),'Bells':(14,.033,.39),'Drums':(0,.107,0)}
score={p:[] for p in parts}
def note(p,t,notes,d=.38,v=110):
    for k in ([notes] if isinstance(notes,int) else notes):
        score[p].append((t,k,d,min(v,126)))
# Each step is one eighth note. The horns answer on the off-beats.
lead=[
'0 0 55 62 67 - 70 69','67 - 62 65 66 - 62 66',
'67 - - 62 70 - 72 74','75 - 74 72 70 - 67 65',
'70 - 74 70 77 - - 75','74 72 70 67 69 - 66 62',
'63 - - 65 67 - 70 72','74 74 0 74 75 74 72 69',
'79 - - - 77 75 74 72','70 72 74 - 75 74 70 67',
'72 - 75 72 74 72 69 66','79 - - - - - 0 0']
harmony={
'gm':(31,[55,58,62]),'eb':(39,[55,58,63]),'f':(41,[57,60,65]),
'd':(38,[54,57,60,62]),'cm':(36,[55,60,63]),'bb':(34,[53,58,62]),'g':(31,[55,59,62,67])}
seq='gm gm gm d gm gm eb f bb eb f d cm cm d d gm gm eb bb cm d g g'.split()
for j,line in enumerate(lead):
    words=line.split()
    for i,a in enumerate(words):
        if a in ('0','-'):continue
        k=int(a);t=j*4+i/2;l=1
        while i+l<8 and words[i+l]=='-':l+=1
        note('Trumpets',t,k,.49*l-.043,120 if i%2==0 else 103)
        note('Brass',t+.014,k-12,.48*l-.026,114)
        if j>=2:note('Violins',t+.019,k+12 if k<74 else k,.502*l,98)
        if j in [2,4,8,11] and i==0:note('Bells',t,k,1.42,103)
for i,chord in enumerate(seq):
    t=i*2;b,h=harmony[chord]
    if i==23:break
    final=i==22
    for k in [0,.5,1,1.5] if not final else [0]:
        note('Bass',t+k,b+([0,12,7,12][int(k*2)] if i%2 else [0,0,12,7][int(k*2)]),2.4 if final else .452,118 if k==0 else 105)
    for k in ([0,1.5] if i%2==0 else [0,.75,1.5]) if not final else [0]:
        note('Guitar',t+k,[b+12,b+19],2.8 if final else (.52 if k==0 else .274),115)
    for k in ([0,1.5] if i%2==0 else [.5,1]) if not final else [0]:
        note('Trombones',t+k,[b+12,h[1]],2.83 if final else .324,112)
    note('Choir',t,h,3.1 if final else 1.95,84 if i<16 else 115)
    if i<4 or i in [12,14,18,22]:
        note('Kettles',t,b+12,.75,121)
        note('Brass',t,h,2.61 if final else .394,119)
    if i in (0,4,8,12,16,22):
        note('Drums',t,49,1.15,115)
    for k in [0,.5,1,1.5] if not final else [0]:
        note('Drums',t+k,51 if i>=16 else 42,.22,89 if k%1==0 else 69)
    note('Drums',t,36,.38,126)
    if not final:
        note('Drums',t+1,38,.34,123)
        note('Drums',t+1.5,36,.25,106)
        if i%2:note('Drums',t+.75,36,.2,106)
    if i in [3,11,15,21]:
        for j,key in enumerate([38,38,45,43]):note('Drums',t+1+j*.25,key,.15,90+9*j)
note('Drums',33,57,.92,122)
note('Kettles',33,43,.87,126)
midi=mido.MidiFile(ticks_per_beat=480)
mix=np.zeros((n,2))
for i,(name,(program,level,pan)) in enumerate(parts.items()):
    tr=mido.MidiTrack();midi.tracks.append(tr)
    if i==0:tr.append(mido.MetaMessage('set_tempo',tempo=mido.bpm2tempo(144)))
    tr.append(mido.MetaMessage('track_name',name=name))
    tr.append(mido.Message('program_change',channel=i,program=program))
    sy=tsf.Synth(samplerate=R)
    bank=sy.sfload(sf2)
    sy.program_select(0,bank,128 if i==9 else 0,program,i==9)
    events=[]
    for t,k,d,v in score[name]:events.extend([(t,v,k),(t+d,0,k)])
    stem=np.zeros((n,2),'f')
    last=0;tick=0
    for t,v,k in sorted(events)+[(20.5/beat,0,1)]:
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
midi.save(out/'Kongojin.mid')
sf.write(out/'Kongojin.wav',np.tanh(mix*1.54)*.894,R)
effects,rate=sf.read(out/'Impact.wav')
assert rate==R and effects.shape==mix.shape
sf.write(out.parent/'maps'/'guardian.wav',np.tanh(mix*1.56+effects*.68)*.877,R)

