// North-up Japan, with one world coordinate system for terrain, trains and stops.
const seaNames=[
  ['日本海',134.8,36.65],['太平洋',139.43,34.1],['瀬戸内海',133.55,34.21],
  ['太平洋',143.1,38.13],['日本海',138.6,39.5],['津軽海峡',141.43,41.54],
  ['太平洋',142.72,41.62],['オホーツク海',144.6,44.8],['東シナ海',129.15,31.87],
  ['太平洋',133.65,32.36],['日本海',131.94,35.65],['琵琶湖',136.09,35.31]
]
const scenic=[
  ['fuji',138.727,35.36,78],['tower',139.75,35.67,53],['torii',132.32,34.29,30],
  ['castle',134.694,34.84,45],['pagoda',135.78,35.02,46],['farm',143.19,43.32,88],
  ['sail',140.81,35.28,52],['sail',135.31,36.02,48],['sail',137.79,34.03,48],
  ['sail',129.18,33.12,54],['sail',142.27,39.44,61],['sail',141.03,44.25,62],
  ['whale',141.44,36.84,76],['whale',135.9,33.05,70],['whale',144.14,42.1,68],
  ['whale',132.8,32.69,60],['whale',137.9,37.86,66],['ferry',139.81,34.66,53],
  ['ferry',135.01,34.39,33],['ferry',139.52,41.15,49],['ferry',131.93,33.38,42]
]
function decorations(){
  return '<div class="decor" aria-hidden="true">'+
    seaNames.map(([txt,x,y])=>'<span class="seaName" style="'+place(project(x,y))+'">'+txt+'</span>').join('')+
    scenic.map(([name,x,y,w])=>'<img class="landmark '+name+'" style="'+place(project(x,y))+';width:'+w+'px" alt="" src="'+art('geo-'+name)+'">').join('')+'</div>'
}
function baseScale(){
  return innerWidth/innerHeight>=1.32?Math.min(innerWidth/1310,innerHeight/800):Math.min(innerWidth/452,innerHeight/680)
}
function camera(){
  const w=innerWidth,h=innerHeight
  sx=sy=baseScale()*zoom
  const limit=(v,max)=>max>0?max/2:Math.min(0,Math.max(max,v))
  panX=limit(panX,w-mapWidth*sx);panY=limit(panY,h-mapHeight*sy)
  board.style.transform='translate3d('+panX+'px,'+panY+'px,0) scale('+sx+')'
  const pin=Math.max(.38,Math.min(1.68,Math.max(.63,Math.min(w/1500,h/840))/sx))
  board.style.setProperty('--pin',pin)
  board.classList.toggle('local',zoom>=1.15||innerWidth<=580)
  board.classList.toggle('far',sx<.76)
  board.classList.toggle('dense',pin>1.14)
}
function centerMap(n,x=.5,y=.46){
  const k=baseScale()*zoom
  panX=innerWidth*x-n.x*k
  panY=innerHeight*y-n.y*k
  camera()
}
function focusNode(id,reset=false){
  const n=nodes[id]
  if(reset)zoom=n.area===8||id==='奈良'?1.85:n.area===7?1.42:1
  if(id==='東京'&&innerWidth/innerHeight>=1.32&&zoom===1){
    centerMap(n,.766,.43)
  }else{
    centerMap(n,.5,innerHeight>innerWidth?.47:.455)
  }
}
function zoomBy(factor,px=innerWidth*.5,py=innerHeight*.47){
  const x=(px-panX)/sx,y=(py-panY)/sy
  zoom=Math.max(.34,Math.min(3.3,zoom*factor))
  centerMap({x,y},px/innerWidth,py/innerHeight)
}
function viewArea(index){
  const group=districts[index].map(id=>nodes[id])
  const xs=group.map(n=>n.x),ys=group.map(n=>n.y)
  const left=Math.min(...xs),right=Math.max(...xs),top=Math.min(...ys),bottom=Math.max(...ys)
  const portrait=innerWidth<innerHeight
  const margin=index===7&&innerHeight<520?.40:portrait?.46:.51
  const wanted=Math.min(innerWidth*.76/(right-left+(index===8&&portrait?128:86)),innerHeight*margin/(bottom-top+25))
  zoom=Math.min(index===8?2.25:1.82,wanted/baseScale())
  inspecting=true
  centerMap({x:(left+right)/2,y:(top+bottom)/2},index===7&&!portrait?.56:.5,portrait?.46:index===7?.49:.465)
  render()
}
const place=n=>'left:'+n.x+'px;top:'+n.y+'px'
const lineD=path=>'M'+path.map(n=>n.x.toFixed(1)+' '+n.y.toFixed(1)).join('L')
const railD=lines.filter(l=>!l.ferry).map(l=>lineD(l.path)).join('')
const ferryD=lines.filter(l=>l.ferry).map(l=>lineD(l.path)).join('')
function rails(path){
  const d=path?path.slice(1).map((id,i)=>lineD(travelPaths[path[i]+':'+id])).join(''):''
  return '<svg aria-hidden="true" class="rails" viewBox="0 0 '+mapWidth+' '+mapHeight+'" fill="none" stroke-linejoin="round">'+
    '<defs><path id="network" d="'+railD+'"/></defs>'+
    [['#704322',18,'6 4'],['#ad7341',15,'5 5'],['#492d24',12],['#ffefc0',9],['#563e33',6],['#b58152',5,'5 5']].map(([c,w,dash])=>
      '<use href="#network" stroke="'+c+'" stroke-width="'+w+'" stroke-dasharray="'+(dash||'none')+'"/>').join('')+
    '<path d="'+ferryD+'" stroke="#066496" stroke-width="8"/><path d="'+ferryD+'" stroke="white" stroke-dasharray="9 6" stroke-width="5"/>'+
    (d?'<path d="'+d+'" stroke="#ff7415" stroke-width="10"/><path d="'+d+'" stroke="#ffef55" stroke-width="6" stroke-dasharray="9 6" class="route"/>':'')+'</svg>'
}
const signs={
  和歌山:[-81,-4],白浜:[-66,31],新宮:[68,35],津:[58,0],四日市:[84,6],伊勢市:[82,20],奈良:[17,49],
  伊賀上野:[-8,-37],松阪:[-46,13],御坊:[-53,0],橋本:[18,33],
  鳥取:[12,-51],松江:[13,-63],出雲市:[-65,-38],米子:[57,41],浜田:[-69,-22],
  東萩:[37,33],長門市:[-39,-30],智頭:[56,13],倉吉:[0,-36],福知山:[-8,-39],
  東京:[85,-8],京都:[-73,-45],大阪:[-69,-43],名古屋:[62,-33],静岡:[34,47],金沢:[-75,-4],
  長崎:[-61,22],博多:[-58,-30],熊本:[72,-2],鹿児島:[46,45],広島:[15,-53],岡山:[18,-48],松山:[-24,47],
  仙台:[74,-6],盛岡:[70,0],青森:[-70,0],函館:[70,-20],札幌:[-48,-48],旭川:[0,-53],帯広:[18,50]
}
function paintBoard(){
  const p=here(),choices=isChoosing()?options(state):{},path=choices[selected]
  if(!board.dataset.map){
    board.dataset.map='japan'
    board.style.backgroundImage='url('+art('japan')+')'
    board.innerHTML=decorations()+'<div id="pieces"></div>'
  }
  const content=[rails(state.used!=='jet'?path:null)]
  for(const n of expressStops.concat([...new Set(state.players.map(a=>nodes[a.pos]))].filter(n=>n.local))){
    const {id,shops}=n,aim=id===state.goal,active=selected===id&&choices[id]
    const city=shops.length>0,owner=city?state.players.find(a=>monopoly(state,a.id,id)):null
    let [dx,dy]=signs[id]||(n.local?[-86,4]:[0,34])
    const occupied=state.players.some(a=>a.pos===id)
    if(occupied&&dy<0&&Math.abs(dx)<55){
      if(id==='松江'||id==='鳥取'){dx=-12;dy=id===p.pos?-147:-89}
      else {dx=76;dy=0}
    }
    const cls='stop '+(destroyed(state,id)?'ruined ':'')+(n.local?'feeder ':'')+(n.area===8||id==='奈良'?'kii ':'')+(city?'city ':'minorStop ')+(choices[id]?'reachable ':'')+(active?'chosen ':'')+(aim?'goal ':'')+(id===p.pos?'current':'')
    const style=place(n)+';--dx:'+dx+'px;--dy:'+dy+'px'
    const sign='<span class="sign cream" '+(owner?'style="border-color:var(--p'+owner.id+');border-width:4px"':'')+'>'+(aim?img('flag'):'')+n.name+'</span>'
    content.push('<button class="'+cls+'" style="'+style+'" data-act="stop:'+id+'" aria-label="'+n.name+'駅 '+types[n.type]+(choices[id]?'に移動候補':'の情報')+'">'+img(n.type,'puck')+(destroyed(state,id)?'<i class="scar">×</i>':'')+sign+'</button>')
  }
  const others=state.players.filter(a=>a!==p&&a.pos!==p.pos)
  for(const a of others){
    const shift=others.find(b=>b!==a&&b.pos===a.pos)?(a===others[0]?-18:18):0
    content.push('<div class="pawn rival" style="'+place(nodes[a.pos])+';margin-left:'+shift+'px">'+img('train'+a.id)+'</div>')
  }
  content.push('<div class="pawn" id="train" style="'+place(nodes[p.pos])+';color:var(--p'+p.id+')">'+
    '<span class="pointer">'+icon('arrow')+'</span><i></i><i></i><i></i>'+img('train'+p.id)+'</div>')
  $('pieces').innerHTML=content.join('')
  camera()
}
// Use cumulative polyline length so a bend with many vertices does not slow a train.
function ride(from,to,jet){
  const points=jet?[nodes[from],nodes[to]]:travelPaths[from+':'+to]
  const el=$('train'),last=points.at(-1),start=points[0]
  const lengths=[0]
  for(let i=1;i<points.length;i++){
    lengths.push(lengths[i-1]+Math.hypot(points[i].x-points[i-1].x,points[i].y-points[i-1].y))
  }
  const duration=(reduced?55:Math.min(535,185+lengths.at(-1)*.53))/prefs.speed
  el.classList.toggle('west',last.x<start.x)
  const boat=!jet&&['松山:広島','広島:松山'].includes(from+':'+to)
  el.querySelector('img').src=art(jet?'ride-air':boat?'geo-ferry':nodes[from].local?'ride-bus':'train'+here().id)
  const initialX=panX,initialY=panY
  const destX=innerWidth*.5-last.x*sx,destY=innerHeight*.46-last.y*sy
  const dx=last.x*sx+panX,dy=last.y*sy+panY
  const follow=dx<innerWidth*.21||dx>innerWidth*.79||dy<innerHeight*.31||dy>innerHeight*.66
  return new Promise(resolve=>{
    const epoch=performance.now()
    let i=1
    function frame(t){
      const k=Math.min(1,Math.max(0,(t-epoch)/duration)),d=lengths.at(-1)*k
      while(i<lengths.length-1&&lengths[i]<d)i++
      const u=(d-lengths[i-1])/(lengths[i]-lengths[i-1]||1)
      const a=points[i-1],b=points[i]
      el.style.left=a.x+(b.x-a.x)*u+'px'
      el.style.top=a.y+(b.y-a.y)*u+'px'
      if(follow){
        panX=initialX+(destX-initialX)*k
        panY=initialY+(destY-initialY)*k
        camera()
      }
      if(k===1)resolve()
      else requestAnimationFrame(frame)
    }
    requestAnimationFrame(frame)
  })
}


// The overview uses leader lines to leave tightly spaced cities at their true positions.
const cityCallouts={
  旭川:[3990,255],札幌:[2720,475],帯広:[4360,1090],函館:[2670,902],
  青森:[2680,1315],盛岡:[4050,1520],仙台:[4010,1900],
  浜田:[530,2270],出雲市:[710,1970],松江:[970,1680],米子:[1220,1320],鳥取:[1840,1540],
  金沢:[2170,1860],東京:[3980,2390],静岡:[3990,2690],
  名古屋:[3980,2990],京都:[2330,2180],大阪:[2190,3750],
  岡山:[1760,3320],広島:[830,2540],松山:[1500,3620],
  和歌山:[1730,4060],白浜:[2010,4390],新宮:[2640,4510],奈良:[3060,4220],伊勢市:[3490,3920],津:[3640,3620],四日市:[3730,3310],
  博多:[830,2830],長崎:[590,3160],熊本:[870,3520],鹿児島:[1030,3910]
}
function allJapan(){
  const leaders=cities.map(id=>{
    const n=nodes[id],[x,y]=cityCallouts[id]
    return '<path d="M'+n.x+' '+n.y+'L'+x+' '+y+'"/>'
  }).join('')
  const stops=cities.map(id=>{
    const n=nodes[id],[x,y]=cityCallouts[id],goal=id===state.goal
    return '<g role="button" tabindex="0" aria-label="'+id+'駅へ移動表示" data-act="locate:'+id+'" class="atlasCity '+(destroyed(state,id)?'atlasRuins ':'')+(goal?'atlasGoal':'')+'">'+
      '<circle r="32" cx="'+n.x+'" cy="'+n.y+'"/>'+
      '<text x="'+x+'" y="'+(y+57)+'">'+id+'</text></g>'
  }).join('')
  const active=[...new Set(state.players.map(p=>p.pos))].map(id=>{
    const n=nodes[id],group=state.players.filter(p=>p.pos===id)
    return group.map((p,i)=>'<circle fill="var(--p'+p.id+')" stroke="white" stroke-width="14" cx="'+(n.x+(i-(group.length-1)/2)*80)+'" cy="'+n.y+'" r="48"/>').join('')
  }).join('')
  return '<div class="miniJapan">'+img('atlas')+'<svg viewBox="0 0 '+mapWidth+' '+mapHeight+'">'+
   '<path d="'+railD+'" fill="none" stroke="#7d3e24" stroke-width="20"/><path d="'+ferryD+'" fill="none" stroke="white" stroke-width="21" stroke-dasharray="23 14"/>'+
   '<g class="leaders">'+leaders+'</g>'+stops+'<g pointer-events="none">'+active+'</g></svg></div>'
}
function mapMenu(){
  const s=state
  const regions=[0,1,7,8,2,3,4,5,6].map(i=>btn('area:'+i,'<b>'+areas[i]+'</b><span>'+s.players.filter(p=>nodes[p.pos].area===i).map(face).join('')+(nodes[s.goal].area===i?img('flag'):'')+'</span>'+icon('right'),'areaLink'+(i===8?' kiiLink':''))).reverse().join('')
  show('atlas','全国マップ','<div class="atlasBody">'+allJapan()+'<div class="areaList">'+regions+
   '<div class="legend">'+Object.entries(types).map(([k,v])=>'<span>'+img(k)+v+'</span>').join('')+'</div>'+
   '<p class="muted">駅名か地方を選ぶと拡大します。</p></div></div>',
   minor('sources','地図の出典')+primary('goal','目的地を見る'))
}
function mapSources(){
  show('sources','地図の出典','<p>市区町村　国土交通省「<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N03-2025.html" target="_blank" rel="noopener">国土数値情報（行政区域データ）2025年</a>」を加工（<a href="https://creativecommons.org/licenses/by/4.0/" target="_blank" rel="noopener">CC BY 4.0</a>）。Code for Fukui「<a href="https://github.com/code4fukui/localgovjp" target="_blank" rel="noopener">localgovjp</a>」を利用。</p><p>駅・鉄道　国土交通省「<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N02-2024.html" target="_blank" rel="noopener">国土数値情報（鉄道データ）2024年</a>」を加工。<a href="https://creativecommons.org/licenses/by/4.0/" target="_blank" rel="noopener">CC BY 4.0</a></p>'+
  '<p>宍道湖・中海　国土交通省「<a href="https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-W09-v2_2.html" target="_blank" rel="noopener">国土数値情報（湖沼データ）2005年</a>」を加工</p>'+
  '<p>海岸線・琵琶湖　<a href="https://www.naturalearthdata.com/" target="_blank" rel="noopener">Natural Earth</a> 1:10m</p>'+
  '<p>地形　<a href="https://registry.opendata.aws/terrain-tiles/" target="_blank" rel="noopener">Mapzen Terrain Tiles</a> を加工</p>'+
  '<p class="muted">GMTED2010 and SRTM terrain data courtesy of the U.S. Geological Survey. Global ETOPO1 terrain data U.S. National Oceanic and Atmospheric Administration.</p>'+
  '<p>北を上にしたゲーム用の略図です。駅間を1マスと数えます。広島〜松山は船と港までの移動をまとめた航路です。</p>',primary('map','全国マップへ'))
}
