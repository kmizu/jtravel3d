// Decode just the current municipality. Rail connections come from N02.
// Street links are for the game, not real routes or walking directions.
vehicles.walk='徒歩'
const streetKinds={rail:'鉄道駅',bus:'バス停',area:'町・丁目',center:'中心地'}
const streetCache=new Map()
function streetGraph(city){
  if(streetCache.has(city.code))return streetCache.get(city.code)
  const raw=streetData[city.code],points=[],edges=[],lookup={}
  function add(name,kind,lon,lat,hub=false){
    const i=points.length,id=hub?city.id:'s'+city.code+'_'+i
    const p={id,i,name,kind,lon,lat,...project(lon,lat),city,code:city.code,pref:city.name,
      region:city.region,edges:[],station:kind==='rail'?name.slice(0,-1):'',hub:hub?city.hub:'',line:hub?city.line:''}
    points.push(p);lookup[id]=p
    return p
  }
  const entry=add(city.station?city.station+'駅':city.name+' 中心地',city.station?'rail':'center',city.lon,city.lat,true)
  const number=s=>{const n=parseInt(s,36);return (n%2?-1:1)*Math.floor(n/2)/100000}
  function unpack(list,kind){
    if(!list)return []
    return list.split('|').map(record=>{
      const name=record.slice(8)
      const x=city.lon+number(record.slice(0,4)),y=city.lat+number(record.slice(4,8))
      if(kind==='rail'&&name===city.station&&Math.hypot(city.lon-x,city.lat-y)<.008)return entry
      return add(name+(kind==='rail'?'駅':''),kind,x,y)
    })
  }
  const stations=unpack(raw[0],'rail')
  unpack(raw[1],'bus')
  unpack(raw[2],'area')
  // Some bus stops share a name with a railway station.
  const railNames=new Set(points.filter(p=>p.kind==='rail').map(p=>p.name))
  for(const p of points)if(p.kind==='bus'&&railNames.has(p.name))p.name+='（バス）'
  const n=points.length
  const scale=40075/65536*Math.cos(city.lat*Math.PI/180)
  function link(a,b,mode){
    if(a===b||a.edges.some(e=>e.to===b))return
    const dx=b.x-a.x,dy=b.y-a.y,len=Math.hypot(dx,dy)
    const k=mode==='rail'?0:mode==='bus'?.084:-.064
    const mid={x:a.x+dx*.5+k*dy,y:a.y+dy*.5-k*dx}
    const d=Math.max(.0002,len*Math.hypot(.5,k))
    const edge={a,b,mode,km:2*d*scale,path:[a,mid,b],lengths:[0,d,2*d]}
    edges.push(edge)
    a.edges.push({to:b,edge});b.edges.push({to:a,edge})
  }
  for(const [i,j] of raw[3])link(stations[i],stations[j],'rail')
  function connect(a,b){
    const km=Math.hypot(a.x-b.x,a.y-b.y)*scale
    const islands=['13421','46303','46304','47381','47375'].includes(city.code)
    link(a,b,islands&&km>5?'ship':km>1.35||a.kind==='bus'&&b.kind==='bus'?'bus':'walk')
  }
  // Prim's tree keeps remote villages reachable. Also join nearby bus stops,
  // platforms, and town centres to give the player a choice of routes.
  const scores=new Float64Array(n).fill(Infinity),parent=new Int32Array(n)
  let next=0
  for(let k=0;k<n;k++){
    const a=points[next]
    if(k)connect(a,points[parent[next]])
    scores[next]=-1
    let least=Infinity,d1=Infinity,d2=Infinity,db=Infinity,db2=Infinity,da=Infinity,b1,b2,bus,bus2,area
    for(let j=0;j<n;j++){
      if(a.i===j)continue
      const b=points[j],d=(b.x-a.x)**2+(b.y-a.y)**2
      if(d<d1){d2=d1;b2=b1;d1=d;b1=b}
      else if(d<d2){d2=d;b2=b}
      if(b.kind==='bus'){
        if(d<db){db2=db;bus2=bus;db=d;bus=b}
        else if(d<db2){db2=d;bus2=b}
      }
      if(b.kind==='area'&&d<da){da=d;area=b}
      if(scores[j]<0)continue
      if(d<scores[j]){scores[j]=d;parent[j]=a.i}
      if(scores[j]<least){least=scores[j];next=j}
    }
    if(b1)connect(a,b1)
    if(b2)connect(a,b2)
    if(bus&&db*scale*scale<4)connect(a,bus)
    if(a.kind==='bus'&&bus2&&db2*scale*scale<1.8)connect(a,bus2)
    if(area&&da*scale*scale<.64)connect(a,area)
    if(a!==entry&&(a.x-entry.x)**2+(a.y-entry.y)**2<.25/(scale*scale))connect(a,entry)
  }
  const graph={points,edges,lookup,entry,city}
  if(streetCache.size>=4)streetCache.delete(streetCache.keys().next().value)
  streetCache.set(city.code,graph)
  return graph
}
function streetRegister(p){
  if(!p||nodes[p.id])return
  const t=p.city,base=t.gateway.id
  const type=['blue','red','yellow','blue','yellow','red','blue'][(p.i+Number(t.code))%7]
  nodes[p.id]={id:p.id,name:p.name,type,lon:p.lon,lat:p.lat,x:p.x,y:p.y,area:nodes[base].area,
    links:[base],shops:[],local:true,street:true}
  townById[p.id]=t
  distances[p.id]={[p.id]:0}
  for(const n of expressStops)distances[p.id][n.id]=1+distances[base][n.id]
  const key=p.id+':'+base
  travelPaths[key]=[p,t,...(t===t.gateway?[]:travelPaths[t.id+':'+base].slice(1))]
  trackLength[key]=Math.hypot(p.x-t.x,p.y-t.y)+t.cost
}
function restoreStreet(id){
  const code=/^s(\d{5})_\d+$/.exec(id)?.[1]
  const t=code&&towns.find(p=>p.code===code)
  if(t)streetRegister(streetGraph(t).lookup[id])
}
function streetOptions(start,count){
  const graph=streetGraph(townById[start])
  return localOptions(start,count,graph.lookup)
}
