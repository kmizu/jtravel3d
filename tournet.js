// One stop per municipality or ward. The original express board remains playable.
const regions=['北海道','東北','関東','中部','近畿','中国','四国','九州','沖縄']
const vehicles={rail:'鉄道',bus:'バス',ship:'フェリー',air:'飛行機'}
const prefectures=[...new Set(townRows.map(r=>r[1]))]
const towns=townRows.map(([code,pref,name,kana,station,lon,lat,hub,line,rings],i)=>{
  const region=[1,7,14,23,30,35,39,46,47].findIndex(n=>+code.slice(0,2)<=n)
  return {i,id:hub||'t'+code,code,pref,name,kana,station,lon,lat,hub,line,rings,region,edges:[],...project(lon,lat)}
})
const townById=Object.fromEntries(towns.map(t=>[t.id,t]))
const network=townLinks.map(([i,j,mode,via])=>{
  const a=towns[i],b=towns[j],path=[a]
  for(let k=0;k<via.length;k+=2)path.push(project(via[k],via[k+1]))
  if(mode==='air'||mode==='ship'||mode==='bus'){
    const bend=mode==='air'?.14:mode==='ship'?.075:.055
    for(let k=1;k<12;k++){
      const u=k/12,f=Math.sin(Math.PI*u)*bend
      path.push({x:a.x+(b.x-a.x)*u+(b.y-a.y)*f,y:a.y+(b.y-a.y)*u-(b.x-a.x)*f})
    }
  }
  path.push(b)
  const lengths=[0]
  for(let k=1;k<path.length;k++)lengths.push(lengths.at(-1)+Math.hypot(path[k].x-path[k-1].x,path[k].y-path[k-1].y))
  const km=lengths.at(-1)*40075/65536*Math.cos((a.lat+b.lat)*Math.PI/360)
  const edge={a,b,path,lengths,km,mode}
  a.edges.push({to:b,edge});b.edges.push({to:a,edge})
  return edge
})
// Shortest game time. Surface mode avoids flights unless an island requires them.
function journeyTree(start,ground=false){
  const cost=new Float64Array(start.city?streetGraph(start.city).points.length:towns.length).fill(Infinity),prev=[],pending=new Set([start])
  cost[start.i]=0
  while(pending.size){
    let t
    for(const p of pending)if(!t||cost[p.i]<cost[t.i])t=p
    pending.delete(t)
    for(const {to,edge} of t.edges){
      const {mode,km}=edge
      const d=cost[t.i]+({walk:.6,rail:start.city?.7:3,bus:start.city?.6:8,ship:34,air:ground?100000:115}[mode])+km*({walk:10,rail:.78,bus:1.75,ship:1.57,air:.09}[mode])
      if(d>=cost[to.i])continue
      cost[to.i]=d
      prev[to.i]={from:t,to,edge}
      pending.add(to)
    }
  }
  return target=>{
    const result=[]
    for(let t=target;t!==start;){
      const leg=prev[t.i]
      if(!leg)throw Error(t.name+'への接続なし')
      result.unshift(leg)
      t=leg.from
    }
    return result
  }
}
const expressStops=Object.values(nodes)
function buildFeeders(){
  // Each local stop has a one-pip connection back to its nearest express stop.
  const queue=towns.filter(t=>t.hub)
  for(const t of queue){t.gateway=t;t.cost=0}
  for(const t of queue){
    for(const {to,edge} of t.edges){
      const cost=t.cost+edge.km
      if(to.cost<=cost)continue
      to.gateway=t.gateway;to.cost=cost;to.next=t
      queue.push(to)
    }
  }
  for(const t of towns){
    if(t.hub)continue
    const base=t.gateway.id
    const type=['blue','yellow','red','blue','red','yellow','blue'][Number(t.code)%7]
    nodes[t.id]={id:t.id,name:t.name,type,lon:t.lon,lat:t.lat,x:t.x,y:t.y,area:nodes[base].area,links:[base],shops:[],local:true}
    distances[t.id]={[t.id]:0}
    for(const n of expressStops)distances[t.id][n.id]=1+distances[base][n.id]
    const key=t.id+':'+base,path=travelPaths[key]=[t]
    for(let step=t;step.next;step=step.next)path.push(step.next)
    trackLength[key]=t.cost
  }
}
buildFeeders()
// Best simple shortest walks first. Permit a detour for exact rolls and reverse at dead ends.
function localOptions(start,count,lookup=townById){
  if(lookup===townById)start=townById[start].id
  let paths=[{stops:[start],cost:0}]
  for(let step=0;step<count;step++){
    const layer=new Map()
    for(const {stops,cost} of paths){
      const t=lookup[stops.at(-1)]
      for(const {to,edge} of t.edges){
        if(to.id===stops.at(-2)&&t.edges.length>1)continue
        const key=t.i*65536+to.i
        const score=cost+edge.km+(stops.includes(to.id)?5000:0)
        if(!layer.has(key)||score<layer.get(key).cost)layer.set(key,{stops:[...stops,to.id],cost:score})
      }
    }
    paths=[...layer.values()]
  }
  return Object.fromEntries(paths.sort((a,b)=>b.cost-a.cost).map(p=>[p.stops.at(-1),p.stops]))
}
function localLegs(ids,lookup=townById){
  return ids.slice(1).map((id,k)=>{
    const from=lookup[ids[k]]
    return {from,...from.edges.find(e=>e.to.id===id)}
  })
}
