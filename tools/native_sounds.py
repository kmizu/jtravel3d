"""Short original mallet, die and station bell cues for Raylib."""
import math, struct, wave, random
from pathlib import Path
base=Path(__file__).resolve().parents[1]/'maps'
rng=random.Random(13)
for name,notes,gap,duration in [('press',[830,1318],.048,.115),('depart',[659,587,784],.13,.35),('arrive',[523,659,784,1046],.118,.45),('roll',[320,440,350,560,480,394,675],.075,.095),('coin',[1174,1760],.083,.31)]:
    samples=[0]*int(44100*(len(notes)*gap+duration))
    for j,freq in enumerate(notes):
        for i in range(int(44100*duration)):
            t=i/44100
            v=min(t*320,1)*math.exp(-5*t/duration)*min(1,(duration-t)*240)
            p=t*math.tau*freq
            sound=math.sin(p)+.32*math.sin(p*2.01)+.12*math.sin(p*3.99)
            if name=='roll':sound=.75*sound+.65*rng.uniform(-1,1)
            samples[int(j*gap*44100)+i]+=int(7250*v*sound)
    with wave.open(str(base/(name+'.wav')),'wb') as out:
        out.setparams((1,2,44100,0,'NONE','NONE'))
        out.writeframes(struct.pack('<%dh'%len(samples),*samples))
