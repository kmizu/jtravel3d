// PCM effects and film cues. The stereo board tracks are bundled MP3s.
let audio,unlocked=false,theme='',backing=null
const sounds=new Map(),voices=new Set(),rate=24000
function unlock(){
  unlocked=true
  try{
    if(!audio||audio.state==='closed')audio=new (window.AudioContext||window.webkitAudioContext)()
    if(audio.state!=='running')audio.resume().catch(()=>{})
  }catch{audio=null}
}
function pcm(duration,notes){
  const data=new Float32Array(Math.ceil(rate*duration))
  for(const [note,offset,len,vol,timbre=0] of notes){
    if(!note)continue
    const w=2*Math.PI*440*2**((note-69)/12),pos=Math.round(rate*offset)
    const count=Math.min(len*rate,data.length-pos)
    for(let i=0;i<count;i++){
      const t=i/rate,a=t*w
      const env=Math.min(1,t/.008)*Math.exp(-3.8*t/len)*Math.min(1,(count-i)/240)
      data[pos+i]+=vol*env*(Math.sin(a)+timbre*Math.sin(2*a)+.09*Math.sin(3*a))
    }
  }
  return data
}
function wav(data){
  const buf=new ArrayBuffer(44+data.length*2),v=new DataView(buf)
  const word=(index,txt)=>{for(let i=0;i<txt.length;i++)v.setUint8(index+i,txt.charCodeAt(i))}
  word(0,'RIFF');v.setUint32(4,buf.byteLength-8,true);word(8,'WAVEfmt ')
  v.setUint32(16,16,true);v.setUint16(20,1,true);v.setUint16(22,1,true)
  v.setUint32(24,rate,true);v.setUint32(28,rate*2,true);v.setUint16(32,2,true)
  v.setUint16(34,16,true);word(36,'data');v.setUint32(40,data.length*2,true)
  data.forEach((x,i)=>v.setInt16(44+2*i,Math.max(-1,Math.min(1,x))*32767,true))
  return URL.createObjectURL(new Blob([buf],{type:'audio/wav'}))
}
function stopVoice(v){
  if(!v)return
  if(v.pause)v.pause()
  else v.stop()
  voices.delete(v)
}
function stopSounds(){
  for(const v of voices)stopVoice(v)
  backing=null
}
function play(key,make,volume=1,loop=false){
  if(!unlocked||!prefs.sound)return
  if(!sounds.has(key))sounds.set(key,{data:make()})
  const clip=sounds.get(key)
  let voice
  if(audio?.state==='running'){
    if(!clip.buffer){
      clip.buffer=audio.createBuffer(1,clip.data.length,rate)
      clip.buffer.copyToChannel(clip.data,0)
    }
    voice=audio.createBufferSource()
    voice.buffer=clip.buffer
    const gain=audio.createGain()
    gain.gain.value=volume
    voice.mix=gain.gain
    voice.connect(gain).connect(audio.destination)
    voice.loop=loop
    voice.start()
  }else{
    // A suspended Web Audio context must not swallow the first button press.
    if(!clip.url)clip.url=wav(clip.data)
    voice=new Audio(clip.url)
    voice.volume=volume;voice.loop=loop
    voice.play().catch(()=>{
      if(!voices.delete(voice))return
      const message='音声がブロックされています。Chromeなどで開いてお試しください。'
      if($('audioNote'))$('audioNote').textContent=message
      else toast(message)
    })
  }
  voices.add(voice)
  voice.onended=()=>voices.delete(voice)
  return voice
}
const sequences={strike:[76,70,65,58],block:[60,72,79,84],success:[72,76,79,84,79,84],tap:[76,81],move:[58,65],cash:[83,88,91],
  bad:[60,56,53,48],card:[67,72,76,79],finish:[60,64,67,72,76,79,84,79,84]}
function cue(name){
  const seq=sequences[name],step=name==='move'?.053:.10,len=name==='move'?.14:.39
  play(name,()=>pcm(seq.length*step+len,seq.map((n,i)=>[n,i*step,len,.34,.24])),prefs.sfx/100)
}
function diceTick(i){
  play('roll'+i,()=>pcm(.09,[[70+i,0,.09,.25,.35]]),prefs.sfx/100)
}
// Eight bars of a bouncing 2/4 departure march and a slower 4/4 closing song.
function compose(end){
  const tune=end?
    [76,0,74,72,67,0,64,0,69,72,76,79,77,0,0,0,76,0,72,69,67,0,64,67,74,0,71,67,69,71,72,74,
     76,0,79,81,84,0,83,79,77,0,76,72,74,0,69,71,72,76,79,0,74,0,71,0,72,0,0,0,0,0,0,0]:
    [67,72,76,79,84,0,79,76,77,81,79,77,76,0,72,0,69,72,77,81,84,81,79,77,76,74,71,67,74,0,79,0,
     72,76,79,84,83,79,76,72,74,77,81,84,86,0,83,0,84,79,76,72,74,76,77,79,84,0,79,0,84,0,0,0]
  const interval=end?.25:.132,notes=[],roots=end?[48,41,45,43,48,41,43,48]:[48,48,41,43,48,50,43,48]
  tune.forEach((pitch,i)=>{
    const root=roots[i>>3],time=i*interval
    if(pitch)notes.push([pitch,time,interval*(end?4.8:2.6),.22,end?.13:.36])
    if(i%2===0)notes.push([root+(i%4?7:0),time,interval*3,.16,.32])
    if(i%2===1)notes.push([root+12+(i%4===1?(root===45||root===50?3:4):7),time,interval*2,.09,.16])
  })
  return pcm(tune.length*interval+.5,notes)
}
const regionalTunes=['白樺の朝','みちのく小唄','光の環状線','雲の上の駅','夕暮れの小径','瀬戸のさざ波','清流を越えて','火の国囃子','珊瑚の休日']
const trackNames={auto:'地域で切り替え',mix:'定番2曲を交互に',rail:'レール日和',coast:'潮風ライン'}
regionalTunes.forEach((name,i)=>trackNames['bgm'+i]=regions[i]+'・'+name)
let playingTrack='rail',regionTrack='rail',fading=null
function setRegion(t){
  const id='bgm'+t.region
  regionTrack=id
  if(theme!=='board'||prefs.track!=='auto'||playingTrack===id&&backing||!unlocked||!prefs.sound||!prefs.music||document.hidden)return
  const old=backing
  stopVoice(fading)
  fading=old
  startTrack(id)
  if(!old?.pause)return
  const next=backing,volume=old.volume
  next.volume=0
  const start=performance.now()
  function fade(t){
    if(fading!==old||backing!==next||!voices.has(old)){stopVoice(old);return}
    const k=Math.min(1,Math.max(0,(t-start)/640))
    old.volume=volume*(1-k)
    next.volume=prefs.bgm/100*k
    if(k<1)requestAnimationFrame(fade)
    else{stopVoice(old);fading=null}
  }
  requestAnimationFrame(fade)
}
function mixMusic(){
  if(!backing)return
  const level=prefs.bgm/100
  if(backing.mix)backing.mix.setTargetAtTime(level,audio.currentTime,.02)
  else backing.volume=level
}
function startTrack(id){
  playingTrack=id
  const src=typeof embeddedMusic!=='undefined'?embeddedMusic[id]:'assets/'+id+'.mp3'
  const voice=new Audio(src)
  voices.add(voice)
  backing=voice
  mixMusic()
  voice.loop=prefs.track!=='mix'
  voice.onended=()=>{
    voices.delete(voice)
    if(backing===voice&&theme==='board'&&prefs.music&&prefs.sound){
      startTrack(id==='rail'?'coast':'rail')
    }
  }
  if($('nowPlaying'))$('nowPlaying').textContent=trackNames[id]
  voice.play().catch(()=>{
    if(backing!==voice)return
    voices.delete(voice)
    backing=null
    toast('音楽を再生できません。設定からBGMをオンにしてください。')
  })
}
function musicFor(name){
  stopVoice(fading);fading=null
  stopVoice(backing);backing=null
  theme=name
  if(!unlocked||!prefs.sound||!prefs.music||!name||document.hidden)return
  if(name==='board')startTrack(prefs.track==='auto'?regionTrack:prefs.track==='mix'?(playingTrack==='coast'?'coast':'rail'):prefs.track)
  else backing=play(name,()=>compose(name==='ending'),prefs.bgm/100)
}
document.addEventListener('visibilitychange',()=>{
  if(document.hidden){
    for(const v of voices)if(v!==backing)stopVoice(v)
    if(backing?.pause)backing.pause()
    else {stopVoice(backing);backing=null}
  }else if(unlocked&&theme==='board'&&prefs.music&&prefs.sound){
    if(prefs.track==='auto'&&playingTrack!==regionTrack)musicFor(theme)
    else if(backing?.paused)backing.play().catch(()=>musicFor(theme))
    else if(!backing)musicFor(theme)
  }
})

// A struck temple bell, rocket exhaust, fly-by, charge, beam and delayed rubble.
function summonSfx(){
  const out=new Float32Array(Math.ceil(rate*13.6))
  let seed=73
  const noise=()=>((seed=Math.imul(1664525,seed)+1013904223>>>0)/2147483648-1)
  function layer(offset,len,amp,fn){
    const start=Math.round(offset*rate),end=Math.min(out.length,start+Math.round(len*rate))
    for(let i=start;i<end;i++){
      const t=(i-start)/rate
      out[i]+=amp*fn(t,t/len)*Math.min(1,t*175,(end-i)/470)
    }
  }
  function bell(start,f,vol){
    for(const [harm,gain] of [[1,1],[1.006,.47],[2.06,.45],[2.78,.25],[4.23,.16],[6.43,.11]]){
      layer(start,4.1,vol*gain,t=>Math.sin(2*Math.PI*f*harm*t)*Math.exp(-t*(.72+harm*.22)))
    }
  }
  function roar(start,len,amp,decay){
    let lo=0
    layer(start,len,amp,(t,u)=>{
      lo+=.09*(noise()-lo)
      return (lo+.074*noise()+.12*Math.sin(6.283*t*(58+8*Math.sin(21*t))))*(decay?Math.exp(-u*3.4):Math.sin(u*Math.PI))
    })
  }
  bell(0,128,.25);bell(.48,192,.14);bell(1,256,.1)
  roar(1.06,3.5,1.05,false)
  layer(1.45,2.04,.17,(t,u)=>Math.sin(6.283*t*(43+125*u*u))*Math.sin(Math.PI*u))
  roar(3.43,3.6,.59,false)
  for(let i=0;i<7;i++)bell(3.65+i*.44,[196,220,261.6,293.7,392,440,523][i],.061)
  layer(6.53,1.25,.17,(t,u)=>u*Math.sin(6.283*t*(115+455*u*u)))
  roar(7.72,2.21,1.34,false)
  layer(7.72,1.76,.19,(t,u)=>Math.sin(6.283*t*355+5*Math.sin(142*t))*(1-u))
  roar(9.25,3.15,2.36,true)
  layer(9.25,2.14,.68,t=>Math.sin(6.283*(41*t+6*(1-Math.exp(-19*t))))*Math.exp(-t*2.1))
  for(let i=0;i<34;i++)roar(9.42+1.97*(.5+.5*noise()),.22,.56,true)
  bell(11.86,96,.22)
  return out.map(x=>Math.tanh(x*1.5)*.94)
}
