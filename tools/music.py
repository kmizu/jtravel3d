"""Original stereo board scores. Run with NumPy, SciPy and ffmpeg."""
import numpy as np
from scipy.signal import lfilter
from pathlib import Path
import subprocess
SR = 44100
P = np.pi * 2
root = Path(__file__).resolve().parents[1]
# Bass notes, upper voicings and two eight-bar themes. Each cell lasts an eighth.
chords = {
 'C':(36,60,64,67,71), 'G':(43,59,62,67,69), 'Am':(45,60,64,67,69),
 'Em':(40,59,62,64,67), 'F':(41,60,64,65,69), 'Dm':(38,60,62,65,69),
 'G7':(43,59,62,65,69), 'E7':(40,59,62,64,68), 'D7':(38,60,62,66,69)
}
tracks=[
 ('rail',120,'C G Am Em F C Dm G7','F G Em Am Dm D7 G7 G7',[
 '64 67 72 - 76 - 74 72','71 - 67 - 0 62 67 71','72 76 81 - 79 76 72 -','71 - - 67 64 - 0 67',
 '69 72 77 - 76 72 69 67','64 - 67 72 - 67 64 -','62 65 69 - 72 - 74 72','71 - 69 67 - - 0 62',
 '69 - 72 77 - 76 77 81','79 - - 74 71 - 74 79','76 - 74 71 - 67 71 74','72 - - 76 81 - 79 76',
 '77 - 72 69 65 - 69 72','74 72 69 66 - 69 74 -','71 74 77 79 - 81 79 77','74 - - 71 67 - 0 67']),
 ('coast',100,'F Em Dm C F E7 Am G7','Dm G7 C Am F Em Dm G7',[
 '0 72 76 79 - 76 72 -','71 - 67 64 - - 0 64','65 69 72 - - 69 65 62','64 - - 67 72 - 0 67',
 '69 - 72 76 - 77 79 -','80 - 76 71 - 68 71 76','81 - - 79 76 - 72 69','67 - 71 74 - - 0 67',
 '65 - 69 72 - 74 76 77','79 - - 77 74 - 71 67','0 67 72 76 - 79 84 -','81 - 79 76 - - 0 72',
 '77 76 72 - 69 72 76 -','74 - 71 67 64 - - 67','69 - 65 62 - 65 69 72','71 69 67 - 62 - 0 67'])
]
def render(name,bpm,verse,bridge,tune,key=0,lead='lead',groove=0):
    coast = name=='coast' or groove in (1,3)
    region=name.startswith('bgm')
    rng = np.random.default_rng(31415+bpm)
    unit=60/bpm
    size=round(SR*unit*(64 if region else 128))
    out=np.zeros((size+SR*4,2))
    def add(beat,dur,pitch,vol,pan,part):
        start=round(beat*unit*SR)
        length=dur*unit
        t=np.arange(round(SR*(length+.18)))/SR
        f=440*2**((pitch+key-69)/12)
        x=P*f*t
        env=np.minimum(1,t/.008)*np.exp(-np.maximum(0,t-length)*33)
        if part=='lead':
            y=x+.062*np.sin(P*5.4*t)*np.minimum(1,t*4)
            a=(np.sin(y)+.28*np.sin(2*y)+.14*np.sin(3*y))*np.minimum(1,t/.026)*np.exp(-t*1.05)
            a+=.26*np.sin(x*4.01)*np.exp(-t*14)
        elif part=='reed':
            y=x+.16*np.sin(P*4.7*t)*np.minimum(1,t*3)
            a=(np.sin(y)+.38*np.sin(3*y)+.13*np.sin(5*y))*np.minimum(1,t/.05)*np.exp(-t*.55)
        elif part=='pluck':
            y=x+.19*np.sin(2*x)*np.exp(-t*13)-1.8*np.exp(-t*68)
            a=(np.sin(y)+.6*np.sin(2*y)+.37*np.sin(3*y)+.28*np.sin(5*y))*np.exp(-t*4.2)
        elif part=='keys':
            a=np.sin(x+1.45*np.exp(-t*6)*np.sin(x*2.002))*np.exp(-t*3.2)
        elif part=='bell':
            a=(np.sin(x)+.37*np.sin(x*3.985)*np.exp(-t*12)+.15*np.sin(x*6.05))*np.exp(-t*4)
        elif part=='bass':
            a=(np.sin(x)+.46*np.sin(2*x)+.22*np.sin(3*x))*np.exp(-t*2.7)
        elif part=='pad':
            a=(np.sin(.998*x)+np.sin(1.002*x))*.48*np.minimum(1,t/.21)
        elif part=='kick':
            a=np.sin(P*(53*t+2.8*(1-np.exp(-39*t))))*np.exp(-t*17)
        else:
            noise=rng.normal(0,1,len(t))
            if part=='hat':
                a=np.diff(noise,prepend=0)*np.exp(-t*48)
            else:
                a=(lfilter([.35,.35],[1,-.26],noise)+.38*np.sin(P*t*185))*np.exp(-t*21)
        out[start:start+len(t)]+= (a*env*vol)[:,None]*np.sqrt([1-pan,1+pan])
    harmony=verse+' '+bridge if region else verse+' '+verse+' '+bridge+' '+verse
    for bar,ch in enumerate(harmony.split()):
        time=4*bar
        b,*c=chords[ch]
        section=bar//8*(2 if region else 1)
        line=tune[bar%8+(8 if section==2 else 0)].split()
        if bar==31: line='71 74 77 - 74 71 67 62'.split()
        for j,s in enumerate(line):
            if s in ('-','0'):continue
            n=int(s)
            k=j+1
            while k<8 and line[k]=='-':k+=1
            dur=.5*(k-j)
            when=time+j/2+(.045 if j%2 and not coast else 0)
            add(when,dur*.85,n,.195,-.09,'keys' if section==1 else lead)
            if section in (1,3) or coast or (region and section==2):
                add(when,dur,n+12,.053,.29,'bell')
            if (section==3 or (region and bar>=12)) and j%2==0:
                add(when,dur*.87,max(i for i in c+[v-12 for v in c]+[v+12 for v in c] if i<=n-3),.075,.32,'lead')
        for j,n in enumerate(c):
            if section>=1 or coast or groove==2:add(time,3.75,n,.032,(-1)**j*.52,'pad')
            for at in ([1,3] if groove==2 else [0,.75,2,2.75] if groove==3 else [0,1.5,2.5] if coast else [.5,1.5,2.5,3.5]):
                add(time+at+.009*j,.49,n,.047,-.38,'keys')
        for j in range(8):
            add(time+j/2,.12,0,.025 if j%2 else .014,.41,'hat')
            if section!=0 or j%2 or groove==2:
                add(time+j/2,.29,c[[0,1,2,3,2,1,3,2][j]]+12,.047,.5,'bell')
        for j,at in enumerate([0,1.75,2.5] if groove==3 else [0,2] if groove==2 else [0,1.5,2,3.5] if coast else [0,1,2,3]):
            add(time+at,.71,b+[0,7,12,7][j],.19 if j%2==0 else .118,0,'bass')
        for at in ([0,1.5,2.5] if coast else [0,2]):add(time+at,.35,0,.205,0,'kick')
        for at in ([3] if groove==2 else [1,3]):add(time+at,.29,0,.06 if groove==2 else .103,-.15,'snare')
        if bar%8==7:
            for j in (1,2,3):add(time+3+j/4,.15,0,.05+j*.015,.2,'snare')
    out[:len(out)-size]+=out[size:]
    out=out[:size]
    dry=out.copy()
    for ms,g in [(31,.09),(58,.085),(103,.07),(153,.052),(238,.042),(351,.035)]:
        out+=np.roll(dry[:,::-1],int(SR*ms/1000),axis=0)*g
    out=np.tanh(out*1.34)*.94
    print(name,len(out)/SR,np.max(abs(out)),np.mean(out**2)**.5)
    subprocess.run(['ffmpeg','-loglevel','error','-y','-f','f32le','-ar',str(SR),'-ac','2','-i','-','-b:a','96k' if region else '128k',str(root/'assets'/(name+'.mp3'))],input=out.astype('<f4').tobytes(),check=True)
if __name__=='__main__':
    for t in tracks:render(*t)
