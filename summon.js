// The special card is separate from inventory. Only roll() applies damage.
// Watching the film again, skipping it or restoring the save cannot reapply it.
function summonCard(){
  const p=here()
  return btn('summon',img('daibutsu')+'<div><small>特別カード　'+(p.launched?'使用済み':'1試合に1回')+'</small><b>大仏発進</b><small>指定駅の全物件を壊滅</small></div>'+icon('right'),'row summonCard',null,!!cardIssue(state,'daibutsu'))
}
function summonList(){
  if(cardIssue(state,'daibutsu'))return
  const rows=cities.map(id=>{
    const hit=damage(state,id)
    const total=hit.loss.reduce((a,b)=>a+b,0)
    const owners=state.players.filter(p=>hit.loss[p.id]).map(face).join('')
    return {id,total,owners,own:hit.loss[here().id]}
  }).sort((a,b)=>b.total-a.total)
  show('targetCity','大仏発進　標的を選ぶ','<p>資産の被害額が大きい順です。駅を選ぶと、発射前に被害の内訳を確認できます。</p>'+
    rows.map(({id,total,owners,own})=>btn('cityTarget:'+id,'<div><b>'+id+'駅</b><small>'+areas[nodes[id].area]+(own?' ・ 自社物件あり':'')+'</small></div>'+owners+'<em>'+(destroyed(state,id)?'壊滅済み':total?money(total):'未購入')+'</em>'+icon('right'),'row',null,destroyed(state,id))).join(''),minor('cards','手札へ'))
}
function damageList(hit){
  return state.players.map(p=>'<div class="harm">'+face(p)+'<b>'+p.name+'</b><div>資産 '+delta(-hit.loss[p.id])+'<small>年間収益 '+delta(-hit.revenue[p.id])+'</small></div></div>').join('')
}
function summonConfirm(id){
  if(cardIssue(state,'daibutsu')||!cities.includes(id)||destroyed(state,id))return
  show('launchCheck',id+'駅を破壊しますか？',
    '<div class="launchArt">'+img('daibutsu')+'<div>奈良駅から発進<b>'+id+'駅へ</b></div></div>'+
    '<p>'+nodes[id].shops.map(i=>properties[i].name).join(' ・ ')+'</p>'+damageList(damage(state,id))+
    '<p class="debt">自社分を含む全3物件が試合終了まで無効になります。まもり笛では防げません。発射後は元に戻せません。</p>',minor('summon','戻る')+primary('launch:'+id,'大仏を発進！'))
}
function ruinsInfo(city){
  const hit=state.ruins[city]
  return '<div class="smoulder">壊滅　全物件無効</div><p>'+state.players[hit.by].name+'の大仏が直撃。試合終了まで購入・改装はできません。</p>'+
    nodes[city].shops.map(i=>'<div class="harm"><s>'+properties[i].name+'</s><span>0円 ／ 0円</span></div>').join('')
}

const summonTime=13.5
async function summonAssets(){
  const sprites={}
  await Promise.all(['daibutsu','geo-pagoda','japan','geo-castle'].map(async key=>{
    const image=new Image();image.src=art(key)
    await image.decode();sprites[key]=image
  }))
  return sprites
}
async function summonSequence(id){
  let sprites
  try{sprites=await summonAssets()}catch(e){console.error(e)}
  const veil=document.createElement('section')
  veil.className='summonFilm'
  veil.innerHTML='<canvas aria-label="奈良駅から'+id+'駅へ飛ぶ巨大大仏"></canvas><button class="skipFilm">スキップ ≫</button><div class="impactReport" hidden><div class="cream"><h2>'+id+'駅　壊滅！</h2><p>全3物件の資産価値・収益がゼロになりました。</p>'+damageList(state.ruins[id])+'<footer><button class="minor">もう一度見る</button><button class="confirm">出発する</button></footer></div></div>'
  document.body.append(veil)
  const canvas=veil.querySelector('canvas'),report=veil.querySelector('.impactReport'),skip=veil.querySelector('.skipFilm')
  const [replay,done]=report.querySelectorAll('button')
  const context=canvas.getContext('2d',{alpha:false})
  let raf,sound,finished=false
  const silence=()=>{cancelAnimationFrame(raf);stopVoice(sound);sound=null}
  function result(){
    silence()
    report.hidden=false;skip.hidden=true
    cue('bad');done.focus()
  }
  function start(){
    report.hidden=true;skip.hidden=false
    if(!sprites||!context)return result()
    const draw=makeSummonScene(canvas,sprites,id)
    sound=play('summon',summonSfx,prefs.sfx/100)
    const start=performance.now()
    function frame(now){
      const t=Math.max(0,(now-start)/1000)
      try{draw(Math.min(t,summonTime))}catch(e){console.error(e);result();return}
      if(t>=summonTime)result()
      else raf=requestAnimationFrame(frame)
    }
    raf=requestAnimationFrame(frame)
  }
  if(backing)backing.volume=prefs.bgm*.0012
  await new Promise(resolve=>{
    skip.onclick=result;replay.onclick=start
    const key=e=>{if(e.key==='Escape'&&report.hidden){e.preventDefault();result()}}
    document.addEventListener('keydown',key)
    done.onclick=()=>{
      if(finished)return
      finished=true
      silence();document.removeEventListener('keydown',key)
      veil.remove();mixMusic();resolve()
    }
    skip.focus()
    if(reduced&&sprites&&context){makeSummonScene(canvas,sprites,id)(summonTime);result()}
    else start()
  })
}

// Time-based rendering keeps the same cuts and impact timing at different frame rates.
function makeSummonScene(canvas,sprites,id){
  const c=canvas.getContext('2d')
  const origin=nodes.奈良,goal=nodes[id],network=new Path2D(railD)
  let seed=403
  const rand=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296)
  const tau=Math.PI*2,clamp=x=>Math.max(0,Math.min(1,x))
  const ease=x=>(x=clamp(x),x*x*(3-2*x)),mix=(a,b,t)=>a+(b-a)*t
  const flecks=Array.from({length:310},()=>[rand(),rand(),rand(),rand()])
  const rubble=Array.from({length:138},()=>[rand()>.5?1:-1,rand(),rand(),rand(),rand()])
  let W,H,X,Y,t,small
  function rect(x,y,w,h,col){c.fillStyle=col;c.fillRect(x,y,w,h)}
  function gradient(y,h,stops){
    const g=c.createLinearGradient(0,y,0,y+h)
    stops.forEach((v,i)=>g.addColorStop(i/(stops.length-1),v));return g
  }
  function disc(x,y,r,col,ry=r){
    c.beginPath();c.ellipse(x,y,r,ry,0,0,tau);c.fillStyle=col;c.fill()
  }
  function glow(x,y,r,col){
    const g=c.createRadialGradient(x,y,0,x,y,r)
    g.addColorStop(0,col);g.addColorStop(1,col.slice(0,7)+'00')
    rect(x-r,y-r,2*r,2*r,g)
  }
  function ring(x,y,r,col,line=2,squash=1){
    c.beginPath();c.ellipse(x,y,r,r*squash,0,0,tau)
    c.strokeStyle=col;c.lineWidth=line;c.stroke()
  }
  function path(points,color,width=0){
    c.beginPath();for(const [x,y] of points)c.lineTo(x,y)
    if(width){c.strokeStyle=color;c.lineWidth=width;c.stroke()}
    else{c.closePath();c.fillStyle=color;c.fill()}
  }
  function caption(txt,x,y,size,color='#fff7cf',max=W*.92){
    c.save()
    c.font='900 '+size+'px Maru,"Yu Gothic",sans-serif'
    c.textAlign='center';c.textBaseline='middle';c.lineJoin='round'
    c.lineWidth=size*.18;c.strokeStyle='#140e27';c.strokeText(txt,x,y,max)
    c.fillStyle=color;c.fillText(txt,x,y,max);c.restore()
  }
  function hero(x,y,w,fire,halo=1){
    const h=w*sprites.daibutsu.height/sprites.daibutsu.width
    const jewel=[x,y-h*.421]
    c.save()
    c.translate(x,y-h*.13)
    glow(0,0,w*.83,'#ff9e13ec')
    if(halo){
      c.save()
      c.rotate(t*.32)
      for(let i=0;i<48;i++){
        c.rotate(tau/48)
        const r=w*(i%2?.64:.78)
        path([[0,0],[-w*.018,r],[w*.028,r]],'#ffdf7438')
        if(!(i%2)){
          c.beginPath()
          c.ellipse(0,w*.36,w*.067,w*.20,0,0,tau)
          c.strokeStyle='#ffe9a0d9';c.lineWidth=1.4;c.stroke()
        }
      }
      for(const r of [.415,.431,.56,.571])ring(0,0,w*r,'#ffeb9fbd',w*.004)
      c.restore()
    }
    c.restore()
    if(fire)for(const p of [-.347,0,.347]){
      const sx=x+p*w,sy=y+h*.46,r=w*.05,k=w*fire*(.84+.1*Math.sin(81*t+p*16))
      c.save();c.translate(sx,sy)
      for(const [f,col] of [[1.6,'#ff711b'],[1,'#ffe76a'],[.58,'#fffef6']]){
        path([[-r*f,0],[r*f,0],[0,k*f*.91]],gradient(0,k*f*.91,[col,col+'b0',col+'00']))
      }
      c.restore()
      glow(sx,sy,r*3,'#fff691')
    }
    c.drawImage(sprites.daibutsu,x-w/2,y-h/2,w,h)
    glow(...jewel,w*.065,'#fff57a')
    return jewel
  }
  function sky(){
    rect(0,0,W,H,gradient(0,H,['#03082a','#362064','#c3474d','#ffb638','#180d23']))
    for(const [u,v,r] of flecks)disc(u*W,v*H*.58,1.5*r,'#fff9dcad')
    for(let i=0;i<4;i++){
      const points=[[0,H]]
      for(let x=0;x<=W+8;x+=8)
        points.push([x,H*(.6+.052*i)+Math.sin(.012*x+i*9)*32+Math.cos(.024*x+i)*17+Math.sin(x*11)*4])
      path([...points,[W,H]],['#764255','#482642','#291935','#14132a'][i])
    }
    rect(0,H*.77,W,H*.23,gradient(H*.77,H*.23,['#36243d','#070719']))
  }
  function dust(){
    for(const [u,v,r,b] of flecks){
      const y=(v*H+H*8-t*(15+65*b))%H
      rect(u*W+Math.sin(t+v*85)*25,y,1+2*r,2+5*r,r>.55?'#ffdb75ad':'#ff723599')
    }
  }
  function lift(){
    sky()
    const rise=clamp((t-2.06)/1.46)**3
    const w=Math.min(W*.76,H*(.64+.054*t))
    const y=H*(.48-.037*ease(t/2)-rise)
    const jewel=hero(X,y,w,.65*ease((t-1.32)/.7))
    if(t<2.1){
      glow(...jewel,w*(.045+.02*Math.sin(7*t)),'#ffd252dd')
      rect(X-w*.33,jewel[1],w*.66,1.8,'#fff4b6ce')
    }
    for(const [u,v,r,k] of flecks.slice(0,85)){
      const d=clamp((t-1.2)*.69-k*.45)
      if(d>0)disc(X+(u-.5)*W*d,H*(.76-v*.13*d),d*H*(.04+r*.11),'#ffc46650')
    }
    for(const [f,h] of [[.09,.48],[.91,.37]]){
      const a=H*h* (small?.65:1)
      c.drawImage(sprites['geo-pagoda'],W*f-a*.48,H*.83-a,a*.96,a)
    }
    dust()
    if(t<1.3)caption('奈 良 駅    /    特 別 指 令',X,.094*H,23,'#ffe097')
    const size=Math.min(W*.108,H*.10)*(1+.22*Math.exp(-8*t))
    caption('大 仏 発 進',X,H*.81,size,gradient(H*.75,H*.12,['#fffdeb','#ffe692','#ff861c']))
    caption('標的　'+id+'駅',X,H*.91,27)
  }
  function beam(a,b,force){
    if(force<=0)return
    if(small)force*=.6
    c.save()
    c.globalCompositeOperation='lighter'
    for(const [w,col] of [[83,'#ff371632'],[45,'#ff652878'],[22,'#ffcc57'],[11,'#fffced']]){
      path([a,b],col,w*force)
    }
    for(let i=0;i<5;i++){
      const pts=[a]
      for(let j=1;j<19;j++){
        const p=j/19
        pts.push([mix(a[0],b[0],p)+Math.sin(j*23+t*65+i)*30*force,mix(a[1],b[1],p)+Math.cos(i*6+j*4+t*43)*23*force])
      }
      path([...pts,b],'#ffe09c',1.6)
    }
    glow(...a,56*force,'#ffe98e')
    glow(...b,140*force,'#ffae23')
    c.restore()
  }
  function flight(after=false){
    const p=ease((t-3.65)/3.23),arc=Math.sin(p*Math.PI)
    const dx=goal.x-origin.x,dy=goal.y-origin.y
    const distance=Math.hypot(dx,dy)
    const z=after?1.72:mix(1.65,Math.min(4.1,Math.max(.46,970/(1+distance))),arc)
    const focusX=mix(origin.x,goal.x,p),focusY=mix(origin.y,goal.y,p)
    const where=x=>[X+(x.x-focusX)*z,Y+(x.y-focusY)*z+H*.14]
    const [gx,gy]=where(goal)
    const [nx,ny]=where(origin)
    rect(0,0,W,H,'#045990')
    c.save()
    c.translate(nx,ny);c.scale(z,z);c.translate(-origin.x,-origin.y)
    c.drawImage(sprites.japan,0,0)
    c.lineJoin='round'
    c.strokeStyle='#47273a';c.lineWidth=10;c.stroke(network)
    c.strokeStyle='#ffd495';c.lineWidth=4;c.stroke(network)
    c.restore()
    rect(0,0,W,H,'#08073070')
    for(const n of expressStops){
      const [x,y]=where(n)
      if(x<0||x>W||y<0||y>H)continue
      disc(x,y,6,'#fffaf0')
      if(n.shops.length&&n!==origin&&n!==goal&&Math.hypot(x-gx,y-gy)>110&&Math.hypot(x-nx,y-ny)>90)
        caption(n.name,x,y-16,Math.min(20,15*z+4))
    }
    if(!after){
      c.save()
      c.setLineDash([10,8]);c.lineDashOffset=-t*68
      if(origin!==goal)path([[nx,ny],[gx,gy]],'#fff495',4)
      c.restore()
      if(Math.hypot(gx-nx,gy-ny)>105||p<.5)caption('奈良駅',nx,ny+36,25)
    }
    if(after){
      crater(gx,gy,Math.min(100,W*.19))
      caption(id+'駅',gx,gy-100,35)
      caption('全 物 件　壊 滅',X,H*.31,Math.min(82,W*.097),'#ffcd65')
      caption('資産価値  0円　／　年間収益  0円',X,H*.83,28)
      dust();return
    }
    const r=41+7*Math.cos(9*t)
    ring(gx,gy,r,'#ffefb8',4)
    ring(gx,gy,r+7,'#f13525',3)
    for(const k of [-1,1]){
      path([[gx+k*25,gy],[gx+k*60,gy]],'#ffc33c',4)
      path([[gx,gy+k*25],[gx,gy+k*60]],'#ffc33c',4)
    }
    if(p>.49)caption(id+'駅',gx,gy+84,30)
    const ax=X-(small?.22:.18)*W*p+arc*Math.min(70,W*.08)+(distance<90?Math.sin(p*tau)*.15*W:0)
    const ay=Y-H*(.105+.035*arc)
    const w=Math.min(H*.31,W*.38)*(1+.24*arc)
    disc(X,Y+H*.14,w*.51,'#1d062e66',w*.14)
    for(const [u,v,q] of flecks.slice(0,110)){
      const x=u*W,y=v*H
      path([[x,y],[x+q*arc*66*dx/(Math.hypot(dx,dy)||1),y+q*arc*66*dy/(Math.hypot(dx,dy)||1)]],'#fff6c37a',1.6)
    }
    const jewel=hero(ax,ay,w,.34,0)
    if(t>6.5)glow(...jewel,6+(small?34:57)*ease((t-6.5)/1.24),'#fff68e')
    beam(jewel,[gx,gy],ease((t-7.72)/.16))
    caption(t<6.74?'奈良発　▶　'+id+'駅へ':'照準固定　'+id+'駅',X,H*.12,34,'#ffe791')
  }
  function crater(x,y,r){
    disc(x,y,r*1.15,'#4c2527',r*.48)
    ring(x,y,r,'#fa6026',5,.39);disc(x,y,r*.92,'#1b1221',r*.35)
    for(const [u,v,k] of flecks.slice(0,42)){
      disc(x+r*Math.cos(tau*u)*v,y+r*.33*Math.sin(tau*u)*v,3+k*8,k>.85?'#ff9130':'#473137',k*4+1)
    }
  }


  // Perspective camera: a box is projected from eight corners. Fragments move in
  // world space with independent angular velocity, gravity and a damped bounce.
  function town(){
    sky()
    const elapsed=t-9.25
    const fall=Math.max(0,elapsed),boom=ease(fall/.22)
    const shake=fall?Math.exp(-2.9*fall)*22:0
    c.save();c.translate(shake*Math.sin(t*101),shake*Math.cos(82*t))
    const ground=.77*H,k=Math.min(1.28,W/805)
    const project3=(x,y,z)=>{
      const q=820/(820+z)
      return [X+x*k*q,ground-(y+.23*z)*k*q]
    }
    function box(x,y,z,w,h,d,front,side,roof,angle=0){
      const cs=Math.cos(angle),sn=Math.sin(angle)
      const points=[]
      for(const v of [0,h])for(const u of [-1,1])for(const b of [-1,1]){
        const a=u*w/2,l=b*d/2
        points.push(project3(x+a*cs-l*sn,y+v,z+a*sn+l*cs))
      }
      const quad=(indices,col)=>path(indices.map(i=>points[i]),col)
      quad([4,5,7,6],roof)
      quad(cs>0?[0,2,6,4]:[1,3,7,5],front)
      quad(sn*820+cs*x>0?[0,1,5,4]:[2,3,7,6],side)
    }
    const buildings=[[-380,170,68,118],[-273,116,93,186],[-139,177,116,156],[105,146,127,149],[245,145,100,188],[376,92,94,115],
      [-180,37,110,98],[171,44,114,95],[0,0,218,116]]
    for(const [x,z,w,h] of buildings){
      const delay=Math.abs(x)/1010
      const f=clamp((elapsed-delay)/.37)
      if(f>=1)continue
      const height=h*(1-f*f),station=x===0,depth=75
      box(x,0,z,w,height,depth,station?'#fff1d0':'#937770','#3e394d','#ebbb80')
      for(let col=0;col<Math.floor(w/24);col++){
        for(let a=10;a<height-25;a+=27){
          box(x-w*.5+14+col*24,a,z-39,15,17,2,station?'#174264':(col+a)%3===0?'#553e59':'#ffd07a','#483546','#89604b')
        }
      }
      box(x,height,z,w+9,9,depth+7,'#6d9aac','#20314a','#a2b7b9')
      if(station&&elapsed<.095){
        box(0,height-36,-41,w+8,38,10,'#0e535f','#15162e','#ffbf47')
        const [px,py]=project3(0,height-17,-50)
        caption(id+'駅',px,py,Math.max(16,26*k),'#ffef9d',w*k)
        box(0,0,-48,66,47,22,'#141e31','#242036','#2c5669')
        box(0,47,-57,107,6,49,'#f8a846','#664138','#ffda7c')
      }
    }
    for(let j=0;j<3;j++){
      const z=-150-91*j
      for(let x=-920;x<920;x+=33)box(x,0,z,15,4,64,'#693c34','#231934','#ac7146')
      for(let side of [-1,1])box(0,4,z+side*19,2100,4,5,'#463138','#241837','#e3bd82')
    }
    const ax=X-(small?.24:.21)*W
    const jewel=hero(ax,H*(.32-.08*ease(fall/2)),Math.min(W*.46,H*.42),.26)
    const target=project3(0,57*(1-boom),-34)
    if(elapsed<.55)beam(jewel,target,.9+Math.sin(t*78)*.12)
    if(elapsed<0){
      glow(...target,120+35*Math.sin(t*33),'#ffb32b')
      for(const [u,v,k] of flecks.slice(0,115)){
        const r=140*((100+v-t*1.6)%1)
        disc(target[0]+r*Math.cos(tau*u),target[1]+r*Math.sin(tau*u),1+k*3,'#fff4b9')
      }
    }else{
      crater(X,ground,130*k*boom)
      for(const [v,b,j] of flecks.slice(0,62)){
        const age=clamp((fall-j*.62)/2.7)
        if(!age)continue
        const x=X+(v-.5)*Math.min(760,W)*(age+.42)
        const y=ground-H*(age*(.25+b*.24)+.05*b)
        c.save();c.globalAlpha=.85*(1-age*.87)
        const r=Math.min(W*.15,115)*(age+.5)*(.7+j)
        const fire=c.createRadialGradient(x,y+r*.31,0,x,y,r)
        fire.addColorStop(0,age<.22?'#fff79a':age<.4?'#ff8026':'#422c48')
        fire.addColorStop(.56,age<.22?'#ff7821':age<.4?'#a1280f':'#3d2039')
        fire.addColorStop(1,age<.22?'#ff460000':'#33122a00')
        rect(x-r,y-r,2*r,2*r,fire)
        c.restore()
      }
      // Tongues of flame and embers persist after the pressure wave.
      for(const [u,v,b] of flecks.slice(0,90)){
        const x=X+(u-.5)*Math.min(W*.81,670)*boom
        const k=(b+fall*(.99+v*.9))%1
        const y=ground-12-(35+98*v)*k
        const h=24*(1-k)*boom
        c.save();c.globalCompositeOperation='lighter'
        glow(x,y,h*2,'#ff490ed4')
        path([[x-h*.44,y],[x+h*.4,y],[x+h*.28*Math.sin(t*15+u*90),y-h*2.6]],gradient(y-h*2,h*2,['#ff240000','#ff6200aa','#ffe350d9']))
        c.restore()
      }
      for(let i=0;i<3;i++){
        const age=fall-i*.135
        if(age>0&&age<1){
          c.save();c.globalAlpha=1-age
          ring(X,ground,age*W*.93,'#fff3aa',14-age*12,.23);c.restore()
        }
      }
      for(const [dir,u,v,j,q] of rubble){
        const gravity=835,vy=235+445*v
        const age=fall-u*.29
        if(age<0)continue
        const launch=2*vy/gravity
        const a=Math.max(0,age-launch)
        const height=age<=launch?age*(vy-.5*gravity*age):Math.max(0,a*(vy*.24-.5*gravity*a))
        const travel=Math.min(launch,age)+Math.min(.32,a)*.4
        const r=5+j*17
        const x=dir*(u*78+travel*(50+370*u)),z=travel*(q-.55)*415
        box(x,height,z,r,r*.77,r*1.43,v>.6?'#72322b':'#372538','#20152a',q>.67?'#ffb34d':'#935447',travel*(6+j*10))
      }
      c.save()
      c.globalCompositeOperation='lighter'
      glow(X,ground-60,Math.min(W*.9,680)*Math.exp(-fall*1.78),'#fff681')
      for(const [v,b,j] of flecks){
        const age=fall*.88-b*.77
        if(age<0||age>1.62)continue
        const x=X+Math.cos(v*tau)*age*W*.68,y=ground-age*(j+.25)*H*1.1+age*age*H*.58
        path([[x,y],[x+(x-X)*.05,y+(y-ground)*.035]],'#ff9f27',2+j*2)
      }
      c.restore()
      if(fall<.32)rect(-50,-50,W+100,H+100,'rgba(255,249,194,'+(.84*(1-fall/.32))+')')
      if(fall>.38)caption(id+'駅　直撃！',X,H*.86,Math.min(W*.083,61),'#ffde6c')
    }
    dust()
    c.restore()
  }
  return function draw(time){
    const dpr=Math.min(window.devicePixelRatio||1,1.5)
    const w=Math.round((canvas.clientWidth||innerWidth)*dpr),h=Math.round((canvas.clientHeight||innerHeight)*dpr)
    if(canvas.width!==w||canvas.height!==h){canvas.width=w;canvas.height=h}
    H=720;W=H*w/h;X=W/2;Y=H/2;small=W<750;t=time
    c.setTransform(h/H,0,0,h/H,0,0)
    c.save()
    if(t<3.45)lift()
    else if(t<8.38)flight()
    else if(t<11.9)town()
    else flight(true)
    c.restore()
    const edge=c.createRadialGradient(X,Y,H*.29,X,Y,Math.hypot(X,Y))
    edge.addColorStop(0,'#11071d00');edge.addColorStop(1,'#040218ab')
    rect(0,0,W,H,edge)
    for(const cut of [3.45,8.38,11.9]){
      const d=Math.abs(cut-t)
      if(d<.14)rect(0,0,W,H,'rgba(255,228,162,'+(1-d/.14)+')')
    }
    const letter=H*.044
    rect(0,0,W,letter,'#080617');rect(0,H-letter,W,letter,'#080617')
    rect(0,H-letter,Math.min(t/summonTime,1)*W,2,'#ffd572')
  }
}
