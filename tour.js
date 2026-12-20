// Local atlas, shared by free journeys and competitive dice moves.
const tour=(()=>{
  const colors={walk:'#15836f',bus:'#de6a19',rail:'#21415b',ship:'#0273a9',air:'#7357c7'}
  const artCache={},visitedKey='rail-biyori-town-1'
  const clamp=(v,a,b)=>Math.min(b,Math.max(a,v))
  const dist=(a,b)=>Math.hypot(a.x-b.x,a.y-b.y)
  let root,canvas,c,cam,hit,grab,trip,at,plan=[],available,drive,book,boardMode=false,rate=1,tree,ground=false,frameId,summary='',prior
  let streets=null,stamps
  const points=()=>streets?.points||towns
  const byId=id=>streets?streets.lookup[id]:townById[id]
  const dest=()=>plan.at(-1)?.to||at
  const photo=t=>photos[t.hub]
  const visited=t=>t.city?stamps.has(t.id):book.has(t.code)
  function sprite(name){
    if(!artCache[name]){
      const a=artCache[name]=new Image()
      a.onload=()=>{if(canvas&&!drive)paint()}
      a.src=art(name)
    }
    return artCache[name]
  }
  function localScale(t){
    if(t.city){
      const ds=t.edges.map(({to})=>dist(t,to)).sort((a,b)=>a-b)
      return clamp(Math.min(innerWidth*.27,innerHeight*.17)/Math.max(.18,ds[Math.min(ds.length-1,1)]||.7),32,420)
    }
    const ds=t.edges.map(({to})=>dist(t,to)).sort((a,b)=>a-b)
    return clamp(Math.min(innerWidth*.31,innerHeight*.23)/Math.max(1,ds[Math.min(1,ds.length-1)]),1.6,38)
  }
  function focus(t=at,z=localScale(t)){
    cam={x:t.x,y:t.y,z}
    paint()
  }
  function fit(){
    if(!plan.length)return focus()
    const stops=[at,...plan.map(l=>l.to)]
    const xs=stops.map(t=>t.x),ys=stops.map(t=>t.y)
    const x=Math.min(...xs),y=Math.min(...ys),dx=Math.max(...xs)-x,dy=Math.max(...ys)-y
    focus({x:x+dx/2,y:y+dy/2},Math.min(localScale(at),innerWidth*.67/(dx||1),innerHeight*.37/(dy||1)))
  }
  function zoomBy(f,x=canvas.clientWidth/2,y=canvas.clientHeight*.44){
    if(!plan.length&&!streets&&f>1&&cam.z*f>=Math.min(65,localScale(at)*2.6)&&dist(cam,at)*cam.z<innerWidth*.28)return switchLayer(true)
    const z=clamp(cam.z*f,streets?1:.055,streets?1100:70)
    cam.x+=(x-canvas.clientWidth/2)*(1/cam.z-1/z)
    cam.y+=(y-canvas.clientHeight*.44)*(1/cam.z-1/z)
    cam.z=z
    paint()
  }
  function resize(){
    if(!canvas)return
    const d=Math.min(devicePixelRatio,2)
    canvas.width=Math.round(canvas.clientWidth*d)
    canvas.height=Math.round(canvas.clientHeight*d)
    paint()
  }
  function input(){
    canvas.onwheel=e=>{
      e.preventDefault()
      if(!drive)zoomBy(e.deltaY<0?1.27:1/1.27,e.clientX,e.clientY)
    }
    canvas.onpointerdown=e=>{
      if(drive||!e.isPrimary)return
      canvas.setPointerCapture(e.pointerId)
      grab={x:e.clientX,y:e.clientY,cam:{...cam}}
    }
    canvas.onpointermove=e=>{
      if(!grab||!e.isPrimary)return
      cam.x=clamp(grab.cam.x+(grab.x-e.clientX)/cam.z,0,mapWidth)
      cam.y=clamp(grab.cam.y+(grab.y-e.clientY)/cam.z,0,mapHeight)
      paint()
    }
    canvas.onpointercancel=()=>grab=null
    canvas.onpointerup=e=>{
      if(!grab||!e.isPrimary)return
      if(Math.hypot(e.clientX-grab.x,e.clientY-grab.y)<6){
        const t=hit.find(([x,y,w,h])=>Math.abs(x-e.clientX)<=w&&Math.abs(y-e.clientY)<=h)?.[4]
        if(t){unlock();cue('tap');pickStop(t)}
      }
      grab=null
    }
  }
  function pathOf(t){
    if(!t.outline){
      const path=t.outline=new Path2D()
      for(const ring of t.rings){
        for(let k=0;k<ring.length;k+=2){
          const p=project(ring[k],ring[k+1])
          if(k)path.lineTo(p.x,p.y)
          else path.moveTo(p.x,p.y)
        }
        path.closePath()
      }
    }
    return t.outline
  }
  function paint(){
    if(!cam||!canvas)return
    const d=Math.min(devicePixelRatio,2),w=canvas.clientWidth,h=canvas.clientHeight,z=cam.z
    const x0=w*.5-cam.x*z,y0=h*.44-cam.y*z,X=p=>p.x*z+x0,Y=p=>p.y*z+y0
    const inside=(p,m=0)=>X(p)>-m&&X(p)<w+m&&Y(p)>-m&&Y(p)<h+m
    const last=dest(),near=at.edges.map(e=>e.to)
    const aims=boardMode?available:null
    const target=t=>!!aims?.[t.id]
    hit=[]
    c.setTransform(d,0,0,d,0,0)
    c.fillStyle='#21bae1';c.fillRect(0,0,w,h)
    const terrain=sprite('japan')
    if(terrain.naturalWidth&&!streets)c.drawImage(terrain,x0,y0,mapWidth*z,mapHeight*z)
    if(streets)streetBackdrop(c,streets,X,Y,z,w,h,d,x0,y0,pathOf,inside)
    c.lineJoin='round'
    if(!streets&&z>=1.1){
      c.save()
      c.translate(x0,y0);c.scale(z,z)
      c.lineWidth=1.5/z
      for(const t of towns){
        if(!inside(t,z*150))continue
        c.fillStyle=t===last?'#ffe06e9e':visited(t)?'#66f9b16e':['#e7fd9650','#a8ec8050','#ecf09b60'][t.i%3]
        c.strokeStyle=t===last?'#f28d1d':'#fffce6b8'
        c.fill(pathOf(t));c.stroke(pathOf(t))
      }
      c.restore()
    }
    if(!streets)localScenery.place(c,towns,X,Y,z,inside,sprite,pathOf)
    const detail=clamp(z/3,.38,1)
    function stroke(width,color,dash=[]){
      c.lineWidth=width;c.strokeStyle=color;c.setLineDash(dash);c.stroke()
    }
    function trace(edge){
      c.moveTo(X(edge.a),Y(edge.a))
      for(const p of edge.path)c.lineTo(X(p),Y(p))
    }
    c.save()
    for(const mode of ['walk','air','ship','bus','rail']){
      if(z<1.18&&mode==='bus'||z<.48&&mode==='rail')continue
      c.beginPath()
      for(const edge of streets?.edges||network){
        if(edge.mode!==mode)continue
        if(!inside(edge.a,80)&&!inside(edge.b,80)&&
          (Math.min(X(edge.a),X(edge.b))>w||Math.max(X(edge.a),X(edge.b))<0||
           Math.min(Y(edge.a),Y(edge.b))>h||Math.max(Y(edge.a),Y(edge.b))<0))continue
        if(mode==='air'&&z>2&&edge.a!==at&&edge.b!==at)continue
        trace(edge)
      }
      c.globalAlpha=mode==='rail'?.87:mode==='bus'?.81:.7
      if(mode==='walk'){
        stroke(6,'#fffcdf');stroke(2,'#4d9d87',[2.5,4])
      }else if(mode==='rail'){
        stroke(7*detail,'#fffbeb');stroke(5*detail,colors.rail);stroke(3*detail,'#fffbe8',[7*detail,6*detail])
      }else{
        stroke(5*detail,'#fffef7')
        stroke(3*detail,colors[mode],mode==='bus'?[7,4]:[4,7])
      }
    }
    c.restore()
    localScenery.monuments(c,X,Y,z,inside,sprite)
    if(plan.length){
      c.beginPath()
      for(const leg of plan)trace(leg.edge)
      stroke(12,'#fff');stroke(9,'#ef4922');stroke(5,'#ffdf37',[12,5])
    }
    c.setLineDash([])
    const labels=[],mobile=w<640,font=mobile?13:16
    c.textAlign='center';c.textBaseline='middle'
    function dot(x,y,r,fill,rim){
      c.beginPath();c.arc(x,y,r,0,Math.PI*2)
      c.fillStyle=fill;c.fill();stroke(2,rim)
    }
    const priority=t=>t===last?9:t===at?8:target(t)?7:near.includes(t)?6:photo(t)||t.kind==='rail'?5:t.hub||t.kind==='area'?4:visited(t)?3:2
    const visible=points().filter(t=>inside(t,15)&&(z>=1.35||priority(t)>=(z<.48?5:4))).sort((a,b)=>priority(b)-priority(a)||dist(cam,a)-dist(cam,b))
    for(const t of visible.slice().reverse()){
      const high=t===last||t===at||target(t)
      const color=target(t)?({blue:'#168eff',red:'#ee353a',yellow:'#ffbe16',white:'#fff'}[nodes[t.id].type]):visited(t)?'#00b882':t.kind==='area'?'#b8ee93':t.station?'#fcfbf0':'#ffb23d'
      dot(X(t),Y(t),high?10:streets?clamp(z*.064,2,6):clamp(z*2,3,7),color,high?'#f34b12':'#183d56')
    }
    const moving=drive?.pos
    if(moving)labels.push([X(moving),Y(moving)-32,40,36])
    for(const t of visible){
      const x=X(t),y=Y(t),high=t===last||t===at
      if(!aims||target(t))hit.push([x,y,13,13,t])
      if(t===at&&moving)continue
      const name=(high||z>=1.4)?t.name:(t.station||t.name)
      if(streets&&!high&&!target(t)&&!near.includes(t)&&z<14&&t.kind!=='rail')continue
      const f=high?font+3:font
      c.font='900 '+f+'px Maru,"Yu Gothic",sans-serif'
      const u=c.measureText(name).width/2+10,v=f*.5+6
      const xx=clamp(x,u+4,w-u-4),yy=y+v+9
      if(labels.some(([ox,oy,ow,oh])=>Math.abs(xx-ox)<u+ow+3&&Math.abs(yy-oy)<v+oh+4))continue
      if(!high&&!target(t)&&z<.65&&priority(t)<5)continue
      labels.push([xx,yy,u,v])
      c.beginPath();c.roundRect(xx-u,yy-v,u*2,2*v,v*.72)
      c.fillStyle=high?'#e84225':target(t)?'#ffed91':visited(t)?'#107763':t.kind==='area'?'#e2ffce':t.kind==='bus'?'#fff2ce':'#fffff6f7'
      c.fill();stroke(high?2.5:1.5,high||visited(t)?'white':'#355249')
      c.fillStyle=high||visited(t)&&!target(t)?'#fff':'#122741'
      c.fillText(name,xx,yy+1)
      if(!aims||target(t))hit.unshift([xx,yy,u,v,t])
    }
    const p=moving||at,vehicle=drive?.leg.edge.mode||plan[0]?.edge.mode||trip.mode||(at.station?'rail':'bus')
    const im=sprite(vehicle==='walk'?'face0':'ride-'+vehicle),sz=vehicle==='walk'?44:mobile?65:86
    if(im.naturalWidth){
      c.save()
      c.translate(X(p),Y(p)-sz*.46)
      if(drive&&drive.leg.from.x>drive.leg.to.x)c.scale(-1,1)
      if(drive&&!reduced){
        const phase=performance.now()/150
        c.translate(0,Math.sin(phase)*(vehicle==='ship'?3:1.4))
        for(let k=0;k<5;k++){
          const u=(phase/4+k/5)%1
          c.globalAlpha=.75*(1-u)
          c.fillStyle='white'
          c.beginPath()
          const wave=vehicle==='ship',jet=vehicle==='air'
          c.ellipse(-sz*(.4+u*.7),wave?sz*(.23+Math.sin(k)*u*.25):jet?sz*.05:sz*(.22-u*.23),u*9+2,wave||jet?2.6:2+u*4,0,0,Math.PI*2)
          c.fill()
        }
        c.globalAlpha=1
      }
      c.shadowColor='#10314777';c.shadowBlur=5;c.shadowOffsetY=5
      c.drawImage(im,-sz/2,-sz/2,sz,sz);c.restore()
    }
  }


  const souvenirs='ミルク飴 りんごパイ 南部せんべい 笹かまぼこ きりたんぽ さくらんぼ 桃ゼリー 納豆 宇都宮餃子 焼きまんじゅう 草加せんべい 落花生 人形焼 しゅうまい 笹団子 ます寿司 金箔もなか 羽二重餅 ぶどう そば 栗きんとん お茶 ういろう 伊勢うどん 近江牛弁当 八つ橋 たこ焼き 明石焼き 柿の葉寿司 梅干し 二十世紀梨 しじみ汁 きびだんご もみじ饅頭 ふぐせんべい すだち 讃岐うどん みかんジュース 芋けんぴ 明太子 丸ぼうろ カステラ からし蓮根 かぼす チキン南蛮 さつま揚げ ちんすこう'.split(' ')
  const gift=t=>souvenirs[Number(t.code.slice(0,2))-1]
  const modes=legs=>[...new Set(legs.map(l=>l.edge.mode))]
  const kmOf=legs=>legs.reduce((n,l)=>n+l.edge.km,0)
  const km=n=>n<1?Math.max(1,Math.round(n*1000))+' m':(n<10?+n.toFixed(1):Math.round(n)).toLocaleString('ja-JP')+' km'
  const findPref=()=>new Set(towns.filter(visited).map(t=>t.pref))
  function saveTrip(){
    if(boardMode)return
    trip.pos=at.code
    trip.visits=[...book]
    trip.stamps=[...stamps]
    trip.detail=!!streets
    if(streets)trip.block=at.id
    try{localStorage.setItem(visitedKey,JSON.stringify(trip))}
    catch{summary='このブラウザでは旅を保存できません'}
  }
  function card(t){
    const src=photo(t)
    return btn('tourPhoto:'+t.i,img(src?.image||'post'+t.region)+'<small>'+(src?t.station+'駅の写真':regions[t.region]+'の絵はがき')+'</small>','postcard','',!!drive)
  }
  function postcard(t){
    const src=photo(t)
    show('postView',t.pref+'　'+t.name,img(src?.image||'post'+t.region,'postImage')+
      (src?'<p>'+t.station+'駅　'+src.year+'年　撮影 '+src.author+'</p><p><a href="'+src.source+'" target="_blank" rel="noopener noreferrer">Wikimedia Commons</a> ・ <a href="'+src.link+'" target="_blank" rel="noopener noreferrer">'+src.license+'</a> （縮小・WebP変換）</p>':
       '<p>'+regions[t.region]+'の風景を描いた地域共通のイラストです。</p>')+
      '<p>'+(t.city?t.city.pref+' '+streetKinds[t.kind]:t.kana+'　'+(t.station?t.station+'駅 '+t.line:'地域の停留所'))+'</p>'+
      '<p>♪ '+regionalTunes[t.region]+'　／　'+t.pref+'のおみやげ　'+gift(t)+'</p>')
  }
  function header(){
    const count=findPref().size
    $('tourHead').innerHTML=btn('tourExit',icon('left')+(boardMode?'急行に戻る':'タイトル'),'minor')+
      (boardMode?'<b class="cream">各駅・バス　'+steps(state)+'マス</b>':
        btn('tourBook','<b>'+count+'</b> / 47　旅の記録','minor'))+
      btn('tourSound',icon(prefs.sound&&prefs.music?'sound':'muted')+'<span>'+(prefs.sound&&prefs.music?trackNames[playingTrack]:'音楽オフ')+'</span>','minor','音楽と旅の設定')
  }
  const badge=(mode,name=vehicles[mode])=>'<span class="rideTag" style="--mode:'+colors[mode]+'">'+name+'</span>'
  function controls(){
    header()
    $('tourTools').innerHTML=circle('tourIn','plus','拡大')+circle('tourOut','minus','縮小')+circle('tourHome','target','現在地へ')
    const t=dest(),n=nodes[t.id],ready=plan.length>0
    const info=ready?modes(plan).map(m=>badge(m)).join('')+'　'+plan.length+'区間 ・ 約'+km(kmOf(plan)):
      streets?streetKinds[at.kind]+'　'+streets.points.length.toLocaleString()+'地点 ・ 訪問 '+streets.points.filter(visited).length:
      (at.station?at.station+'駅　'+(at.line||'鉄道'):'地域の停留所　'+at.edges.map(e=>vehicles[e.edge.mode]).filter((v,i,a)=>a.indexOf(v)===i).join('・'))
    const caption=boardMode?(ready?types[n.type]+'　'+(t.id===state.goal?'目的地！':'急行であと'+distance(state,t.id)+'マス'):'目的地は '+state.goal+'　色付きのマスから選ぼう'):
      ready?'行き先　'+(visited(t)?'再訪':'初めての町'):summary||(streets?streets.city.pref+'　街なかマップ':'現在地　訪問 '+book.size+' 地点')
    const town='<div class="tripPlace"><small>'+caption+'</small><strong><span>'+t.pref+'</span> '+t.name+'</strong><div>'+info+'</div></div>'
    const side=boardMode?(ready?minor('tourRoute','行程'):minor('tourBest','目的地に近い町')):ready?minor('tourRoute','行程'):minor('tourDice',img('dice')+'おまかせ')
    const go=ready?primary('tourGo','出発！'):primary('tourSearch',streets?'駅・バス停・町名':boardMode?'行き先を選ぶ':'行き先を探す')
    let neighbors
    if(boardMode){
      neighbors=Object.keys(available).map(byId).sort((a,b)=>distance(state,a.id)-distance(state,b.id)||dist(a,at)-dist(b,at)).slice(0,10)
        .map(p=>btn('tourPick:'+p.i,img(nodes[p.id].type)+p.name,'minor hop')).join('')
    }else neighbors=at.edges.slice().sort((a,b)=>a.edge.km-b.edge.km)
      .map(({to,edge})=>btn('tourHop:'+to.i,badge(edge.mode)+to.name,'minor hop')).join('')
    $('tourTools').insertAdjacentHTML('afterbegin',ready?'':btn('tourLayer',streets?'広域へ':'街なかへ','minor townZoom'))
    $('tripFoot').innerHTML='<div class="hops">'+(ready?minor('tourCancel','選び直す')+(boardMode||streets?'':minor('tourGround',ground?'陸・海を優先':'速さ優先'))+minor('tourFit','全行程を表示'):
      neighbors)+'</div><div class="ticket cream">'+card(t)+town+'<div class="ticketBtns">'+side+go+'</div></div>'
    paint()
  }
  function pickStop(t,directOnly=false){
    if(!t||drive)return
    if(modal.open)hide()
    if(boardMode){
      if(!available[t.id])return
      plan=localLegs(available[t.id],streets?.lookup)
    }else{
      if(at===t){plan=[];focus();controls();return}
      const direct=at.edges.find(e=>e.to===t)
      if(direct&&(directOnly||!(ground&&direct.edge.mode==='air')))plan=[{from:at,...direct}]
      else{
        tree??=journeyTree(at,ground)
        plan=tree(t)
      }
    }
    controls();fit()
  }
  function switchLayer(detail){
    const city=streets?.city||at
    tree=null;plan=[];summary=''
    if(detail){
      streets=streetGraph(city)
      at=streets.lookup[boardMode?here().pos:trip.block]||streets.entry
      stamps.add(at.id)
      if(boardMode){
        available=streetOptions(at.id,steps(state))
        for(const id in available)streetRegister(streets.lookup[id])
      }
    }else{
      streets=null;at=city
      if(boardMode)available=localOptions(here().pos,steps(state))
    }
    saveTrip()
    root.classList.toggle('streetView',detail)
    focus();controls()
  }
  function searchStreet(){
    const city=streets.city
    const all=boardMode?Object.keys(available).map(byId):streets.points
    const counts=Object.entries(streetKinds).map(([kind,name])=>{
      const count=all.filter(p=>p.kind===kind).length
      return count?'<option value="'+kind+'">'+name+' '+count+'</option>':''
    }).join('')
    show('tourSearch',city.name+'の街なか',
      '<div class="tourFilters"><input type="search" id="townName" aria-label="駅・バス停・町名" placeholder="駅名・バス停・町丁目"><select id="province" aria-label="地点の種類"><option value="">全種類</option>'+counts+'</select></div>'+
      '<div id="townResults"></div>',boardMode?minor('tourWide','市区町村の候補を見る'):minor('tourWide','全国から行き先を探す'))
    const norm=s=>s.normalize('NFKC').replace(/[ァ-ヶ]/g,k=>String.fromCharCode(k.charCodeAt(0)-96)).replace(/\s/g,'')
      .replace(/([一二三四五六七八九]?)(十?)([一二三四五六七八九]?)丁目/g,(_,a,b,c)=>{
        if(!a&&!b&&!c)return '丁目'
        const n=v=>' 一二三四五六七八九'.indexOf(v)
        return (b?(n(a)||1)*10+n(c):n(a)||n(c))+'丁目'
      })
    function results(limit=55){
      const q=norm($('townName').value),kind=$('province').value
      const rank=t=>norm(t.name)===q?0:norm(t.name).startsWith(q)?1:2
      const list=all.filter(t=>(!kind||t.kind===kind)&&(!q||norm(t.name).includes(q)||norm(city.name+t.name).includes(q)))
        .sort((a,b)=>(q?rank(a)-rank(b):0)||dist(a,at)-dist(b,at))
      $('townResults').innerHTML='<h3>'+list.length+' 地点　'+(boardMode?steps(state)+'マスの候補':'現在地から近い順')+'</h3>'+
        list.slice(0,limit).map(t=>btn('tourPick:'+t.i,(boardMode?img(nodes[t.id].type):'')+
          badge(t.kind==='area'?'walk':t.kind,streetKinds[t.kind])+'<b>'+t.name+'</b><small>'+
          (t===at?'現在地':(visited(t)?'✓ ':'')+km(dist(at,t)*40075/65536*Math.cos(at.lat*Math.PI/180)))+'</small>','townResult streetRow')).join('')+
        (list.length>limit?'<button class="minor" id="moreTowns">もっと見る</button>':'')
      if(!list.length&&q&&!boardMode){
        const matches=towns.filter(t=>t!==city&&norm(t.pref+t.name+t.kana).includes(q)).slice(0,15)
        if(matches.length)$('townResults').innerHTML+='<h3>広域の行き先</h3>'+matches.map(t=>btn('tourRegion:'+t.i,t.pref+'　'+t.name,'townResult')).join('')
      }
      if($('moreTowns'))$('moreTowns').onclick=()=>results(limit+80)
    }
    $('townName').oninput=$('province').onchange=()=>{results();modal.querySelector('.scroll').scrollTop=0}
    results()
    if(innerWidth>640)$('townName').focus()
  }
  function search(){
    if(streets)return searchStreet()
    const candidates=boardMode?Object.keys(available).map(id=>townById[id]).sort((a,b)=>distance(state,a.id)-distance(state,b.id)||dist(a,at)-dist(b,at)):towns
    const suggested=['白川村','海士町','与那国町','函館市','奈良市','白浜町','出雲市','松江市','小笠原村'].map(n=>towns.find(t=>t.name===n)).filter(t=>t&&t!==at)
    show('tourSearch',boardMode?steps(state)+'マスの候補　'+candidates.length+'地点':'行き先を探す',
      '<div class="tourFilters"><input type="search" id="townName" aria-label="地名や駅名" placeholder="地名・よみ・代表駅名"><select id="province" aria-label="都道府県"><option value="">全国</option>'+
      prefectures.filter(p=>!boardMode||candidates.some(t=>t.pref===p)).map(p=>'<option>'+p+'</option>').join('')+'</select></div>'+
      '<div id="townResults"></div>')
    const normalize=s=>s.normalize('NFKC').replace(/[ァ-ヶ]/g,k=>String.fromCharCode(k.charCodeAt(0)-96)).replace(/[\s　]/g,'')
    function results(limit=60){
      const q=normalize($('townName').value),pref=$('province').value
      const list=candidates.filter(t=>(!pref||t.pref===pref)&&(!q||normalize(t.pref+t.name+t.kana+t.station+'駅').includes(q)))
      if(q){
        const score=t=>[t.name,t.pref+t.name,normalize(t.kana),t.station,t.station+'駅'].includes(q)?0:t.name.startsWith(q)?1:2
        list.sort((a,b)=>score(a)-score(b))
      }
      const suggest=!q&&!pref&&!boardMode
      const row=t=>btn('tourPick:'+t.i,(boardMode?img(nodes[t.id].type):'')+'<span>'+t.pref+'</span><b>'+t.name+'</b><small>'+
        (boardMode?(t.id===state.goal?'目的地':'あと'+distance(state,t.id)+'マス'):at===t?'現在地':(visited(t)?'✓ ':'')+(t.station?t.station+'駅':'停留所'))+'</small>','townResult')
      $('townResults').innerHTML=(suggest?'<h3>おすすめの旅先</h3>'+suggested.map(row).join(''):'')+
        '<h3>'+list.length+' 地点</h3>'+list.slice(0,limit).map(row).join('')+(list.length>limit?'<button class="minor" id="moreTowns">もっと見る</button>':'')
      if($('moreTowns'))$('moreTowns').onclick=()=>results(limit+80)
    }
    $('townName').oninput=$('province').onchange=()=>{results();modal.querySelector('.scroll').scrollTop=0}
    results()
    if(innerWidth>640)$('townName').focus()
  }
  function logbook(){
    const found=findPref()
    show('tourBook','旅の記録　'+found.size+' / 47',
      '<p>街なか '+stamps.size+' 地点 ／ 市区町村 '+book.size+' / '+towns.length+'　約 '+(trip.km?km(trip.km):'0 km')+'</p>'+
      '<p>'+Object.entries(vehicles).map(([k,v])=>badge(k,v+' '+(trip.counts[k]||0))).join('')+'</p>'+
      (found.size===47?'<h3>全国制覇！ 全都道府県のおみやげを集めました</h3>':'<p>各地を訪れておみやげを集めよう</p>')+
      '<div class="gifts">'+prefectures.map((pref,i)=>{
        const list=towns.filter(t=>t.pref===pref),complete=list.filter(visited).length
        return btn('tourPref:'+i,'<b>'+pref+'</b><small>'+(complete?souvenirs[i]:'未訪問')+'</small><small>'+complete+' / '+list.length+'</small>',complete?'got':'')
      }).join('')+'</div>')
  }
  function routeList(){
    show('tourRoute',plan.length+'区間　約'+km(kmOf(plan)),'<p>'+at.pref+'　'+at.name+' 発</p>'+
      plan.map(({to,edge},i)=>btn('tourVia:'+i,badge(edge.mode)+'<span>'+to.pref+'</span><b>'+to.name+'</b><small>'+km(edge.km)+'</small>','townResult','',boardMode)).join('')+
      (boardMode?'':'<p>途中の町を押すと、そこまでの旅に変更できます。</p>'),primary('tourGo','出発！'))
  }
  function settingsPanel(){
    show('tourSound','旅の設定','<div class="pref">音楽'+minor('tourToggle',prefs.sound&&prefs.music?'オン':'オフ')+'</div>'+
      '<div class="pref">音量<input id="tourVol" type="range" min="0" max="100" value="'+prefs.bgm+'"></div>'+
      '<div class="pref">選曲<select id="tourTrack">'+Object.entries(trackNames).map(([k,v])=>'<option value="'+k+'" '+(prefs.track===k?'selected':'')+'>'+v+'</option>').join('')+'</select></div>'+
      '<p>オレンジの破線はバス、白黒の線は鉄道。海を渡るときは船や飛行機に乗り換えます。</p>'+
      '<p>「街なかへ」で駅・バス停・町丁目に移動できます。緑の点線は徒歩です。「広域へ」で市区町村同士の移動に戻れます。建物や道路、徒歩・バス経路はゲーム用のイメージです。距離は概算です。</p>'+
      '<p class="muted">街なかの地点は <a href="https://github.com/geolonia/japanese-addresses" target="_blank" rel="noopener">Geolonia 住所データ</a>、国土交通省「<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-P11-2022.html" target="_blank" rel="noopener">バス停留所（2022年）</a>」を加工（CC BY 4.0）。</p>'+
      '<p class="muted">国土交通省「国土数値情報」<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N03-2025.html" target="_blank" rel="noopener">行政区域（2025年）</a>・<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N02-2024.html" target="_blank" rel="noopener">鉄道（2024年）</a>を加工（<a href="https://creativecommons.org/licenses/by/4.0/" target="_blank" rel="noopener">CC BY 4.0</a>）。Code for Fukui「<a href="https://github.com/code4fukui/localgovjp" target="_blank" rel="noopener">localgovjp</a>」を利用。</p>')
    $('tourVol').oninput=e=>{prefs.bgm=+e.target.value;mixMusic();save()}
    $('tourTrack').onchange=e=>{prefs.track=e.target.value;prefs.music=prefs.sound=true;musicFor('board');save();header();settingsPanel()}
  }


  function start(match){
    if(match&&!isChoosing())return
    boardMode=match
    prior=theme
    streets=null
    if(match)available=localOptions(here().pos,steps(state))
    trip=(!match&&read(visitedKey))||{pos:'13101',visits:[],counts:{},km:0}
    at=match?townById[here().pos]:towns.find(t=>t.code===trip.pos)||townById['東京']
    book=new Set(trip.visits)
    stamps=new Set(trip.stamps||[])
    book.add(at.code)
    drive=tree=grab=null
    plan=[];summary=''
    root=$('tour')
    $('cinema').inert=$('game').inert=true
    root.classList.remove('streetView')
    root.hidden=false
    root.innerHTML='<canvas id="localMap" aria-label="市区町村の路線図"></canvas><div id="tourHead"></div><div id="tourTools"></div><div id="tripFoot"></div>'
    canvas=$('localMap');c=canvas.getContext('2d',{alpha:false})
    regionTrack='bgm'+at.region
    if(!backing||theme!=='board')musicFor('board')
    else setRegion(at)
    input();resize()
    if(match?nodes[here().pos].street:trip.detail!==false)return switchLayer(true)
    saveTrip();focus();controls()
    if(match){
      const candidates=Object.keys(available).map(id=>townById[id])
      const nearest=candidates.reduce((a,b)=>dist(a,at)<dist(b,at)?a:b)
      focus(at,Math.min(localScale(at),Math.min(innerWidth*.38,innerHeight*.24)/Math.max(1,dist(nearest,at))))
    }
  }
  function exit(done=false){
    cancelAnimationFrame(frameId)
    drive=canvas=cam=tree=available=grab=null
    $('cinema').inert=$('game').inert=false
    streets=null
    root.hidden=true
    root.replaceChildren()
    if(boardMode){
      if(!done)setRegion(townById[here().pos])
    }else{
      regionTrack='rail'
      musicFor(prior)
      filmSound()
    }
  }
  function go(){
    if(drive||!plan.length)return
    if(modal.open)hide()
    if(boardMode)busy=true
    drive={index:0,total:plan.length,stop:false}
    $('tourHead').innerHTML='<div class="tripMeter cream"></div>'
    $('tourTools').innerHTML=''
    advanceLeg()
  }
  function drivingHud(){
    const {leg,index,total}=drive
    $('tourHead').firstChild.innerHTML=badge(leg.edge.mode)+' '+(index+1)+' / '+total+'　'+(prefs.music&&prefs.sound?'♪ '+trackNames[playingTrack]:regions[at.region])
    $('tripFoot').innerHTML='<div class="ticket cream">'+card(at)+'<div class="tripPlace"><small>'+leg.from.pref+'　'+leg.from.name+' 発</small><strong><span>次は</span> '+leg.to.name+'</strong><div>'+leg.to.pref+' ・ '+vehicles[leg.edge.mode]+'で約'+km(leg.edge.km)+'</div></div>'+
      '<div class="ticketBtns">'+minor('tourRate','×'+rate)+(boardMode?'':minor('tourStop',drive.stop?'下車を取消':'次で降りる'))+primary('tourSkip','一気に到着')+'</div></div>'
  }
  function advanceLeg(){
    const leg=plan[drive.index],{edge,from,to}=leg
    const len=edge.lengths.at(-1)
    const duration=reduced?150:clamp(970+edge.km*16,1000,2950)
    drive.leg=leg;drive.pos=from
    const startZ=cam.z,endZ=localScale(to),midZ=Math.min(endZ,innerWidth*.52/len,innerHeight*.41/len)
    let prev=performance.now(),elapsed=0
    drivingHud()
    cue(!drive.index||edge.mode!==plan[drive.index-1].edge.mode?'card':'move')
    function frame(now){
      elapsed+=clamp(now-prev,0,100)*rate
      prev=now
      const k=clamp(elapsed/duration,0,1),u=k*k*(3-2*k)
      const d=(edge.a===from?u:1-u)*len
      let i=1
      while(i<edge.path.length-1&&edge.lengths[i]<d)i++
      const a=edge.path[i-1],b=edge.path[i],f=(d-edge.lengths[i-1])/(edge.lengths[i]-edge.lengths[i-1]||1)
      const pos=drive.pos={x:a.x+(b.x-a.x)*f,y:a.y+(b.y-a.y)*f}
      const z=midZ+(startZ-midZ)*Math.pow(1-u,5)+(endZ-midZ)*Math.pow(u,5)
      focus(pos,z)
      if(k<1)frameId=requestAnimationFrame(frame)
      else recordLeg()
    }
    frameId=requestAnimationFrame(frame)
  }
  function recordLeg(skip=false){
    const {to,edge}=plan[drive.index++]
    const first=!visited(to)
    const fresh=!streets&&first&&!findPref().has(to.pref)
    at=to
    if(streets)stamps.add(to.id)
    else {trip.block=null;book.add(to.code)}
    trip.km+=edge.km
    trip.mode=edge.mode
    trip.counts[edge.mode]=(trip.counts[edge.mode]||0)+1
    if(fresh)drive.gifts=(drive.gifts||[]).concat(gift(to))
    if(skip&&drive.index<plan.length)return
    saveTrip()
    setRegion(at)
    if(!drive.stop&&drive.index<plan.length){advanceLeg();return}
    summary=streets?(first?'初訪問！　':'到着！　')+at.city.pref:drive.gifts?.length?'おみやげ　'+drive.gifts.slice(-2).join('・')+(drive.gifts.length>2?' ほか'+(drive.gifts.length-2)+'品':''):
      (first?'新しい町！':'到着！')+'　'+book.size+' 地点訪問'
    drive=tree=null;plan=[]
    if(boardMode){
      const mode=streets?'street':true
      exit(true)
      finishArrival(at.id,mode)
    }else{
      cue('success');controls();focus()
    }
  }
  function randomWalk(){
    let t=at
    const seen=new Set([t])
    plan=[]
    const n=die()
    for(let i=0;i<n;i++){
      const fresh=t.edges.filter(e=>!seen.has(e.to))
      if(!fresh.length)break
      const {to,edge}=pick(fresh)
      plan.push({from:t,to,edge})
      seen.add(to)
      t=to
    }
    controls();fit()
  }
  function act(key,arg){
    if(key==='tourStart')return start(false)
    if(key==='tourLocal')return start(true)
    if(key==='tourStreet'){
      if(!isChoosing())return
      start(true)
      if(!streets)switchLayer(true)
      return
    }
    if(!canvas)return
    if(drive){
      if(key==='tourRate'){rate=rate===1?3:rate===3?8:1;drivingHud()}
      if(key==='tourStop'&&!boardMode){drive.stop=!drive.stop;drivingHud()}
      if(key==='tourSkip'){
        cancelAnimationFrame(frameId)
        drive.stop=false
        while(drive)recordLeg(true)
      }
      return
    }
    switch(key){
      case 'tourExit':exit();break
      case 'tourRegion':hide();switchLayer(false);pickStop(towns[+arg]);break
      case 'tourLayer':switchLayer(!streets);break
      case 'tourWide':hide();switchLayer(false);search();break
      case 'tourIn':zoomBy(1.5);break
      case 'tourOut':zoomBy(1/1.5);break
      case 'tourHome':focus();break
      case 'tourFit':fit();break
      case 'tourSearch':search();break
      case 'tourHop':pickStop(points()[+arg],true);break
      case 'tourPick':pickStop(points()[+arg]);break
      case 'tourCancel':plan=[];controls();focus();break
      case 'tourGround':ground=!ground;tree=null;pickStop(dest());break
      case 'tourGo':go();break
      case 'tourRoute':routeList();break
      case 'tourVia':hide();plan=plan.slice(0,+arg+1);controls();fit();break
      case 'tourDice':randomWalk();break
      case 'tourPhoto':postcard(points()[+arg]);break
      case 'tourSound':settingsPanel();break
      case 'tourToggle':
        prefs.music=!(prefs.music&&prefs.sound)
        if(prefs.music)prefs.sound=true
        musicFor('board');save();header();settingsPanel();break
      case 'tourBest':pickStop(byId(Object.keys(available).sort((a,b)=>distance(state,a)-distance(state,b))[0]));break
      case 'tourBook':logbook();break
      case 'tourPref':if(streets)switchLayer(false);search();$('province').value=prefectures[+arg];$('province').onchange();break
    }
  }
  window.addEventListener('resize',resize)
  function preload(){
    for(const key of ['japan','ride-rail','ride-bus','ride-air','ride-ship'])sprite(key)
  }
  return {act,preload}
})()
