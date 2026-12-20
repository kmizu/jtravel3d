// Run with node test.cjs. No build or package installation needed.
const assert=require('node:assert/strict')
const fs=require('node:fs'), vm=require('node:vm')
const code=['geodata.js','world.js','engine.js','photos.js'].map(name=>fs.readFileSync(__dirname+'/'+name,'utf8')).join('\n')
vm.runInNewContext(code+'\n;('+run.toString()+')()', {assert,console})
function run(){
  let seed=789352
  Math.random=()=>((seed=Math.imul(seed,1664525)+1013904223>>>0)/4294967296)
  const ids=Object.keys(nodes)
  assert.equal(ids.length,93)
  assert.equal(lines.length,109)
  assert.deepEqual(districts.flat().sort(),ids.slice().sort())
  assert.deepEqual(ids.filter(id=>nodes[id].links.length===1),['長崎','伊勢市'])
  assert.equal(new Set(ids.map(id=>nodes[id].code)).size,93)
  for(const id of ids){
    const n=nodes[id]
    assert.ok(n.name && n.lon>129 && n.lon<145 && n.lat>31 && n.lat<44)
    assert.ok(n.x>0 && n.x<mapWidth && n.y>0 && n.y<mapHeight)
    assert.equal(new Set(n.links).size,n.links.length)
  }
  // Independent rounded reference positions at opposite ends and major junctions.
  const anchors={東京:[139.768,35.681],京都:[135.759,34.986],大阪:[135.495,34.702],
    博多:[130.421,33.590],鹿児島:[130.564,31.602],松山:[132.751,33.840],
    青森:[140.735,40.830],札幌:[141.350,43.068],旭川:[142.358,43.763],n11:[144.382,42.991]}
  for(const [id,[lon,lat]] of Object.entries(anchors)){
    const n=nodes[id],phi=lat*Math.PI/180
    const x=(lon+180)*65536/360-215*256
    const y=(1-Math.log(Math.tan(Math.PI/4+phi/2))/Math.PI)*32768-91*256
    assert(Math.hypot(n.x-x,n.y-y)<.4,id)
  }
  assert.deepEqual(lines.filter(l=>l.ferry).map(l=>[l.a,l.b]),[['松山','広島']])
  for(const {a,b,path} of lines){
    assert.equal(path[0],nodes[a])
    assert.equal(path.at(-1),nodes[b])
    assert.equal(travelPaths[a+':'+b],path)
    assert.deepEqual(travelPaths[b+':'+a],path.slice().reverse())
    assert(path.every(n=>n.x>0&&n.x<mapWidth&&n.y>0&&n.y<mapHeight))
    assert(trackLength[a+':'+b]>0)
  }
  assert.deepEqual(routes('東京',5).名古屋.map(id=>nodes[id].name),['東京','小田原','静岡','浜松','豊橋','名古屋'])
  assert.deepEqual(routes('w1',2).w1,['w1','長崎','w1'])
  assert.equal(cities.length,32)
  assert.equal(properties.length,96)
  assert.equal(distances.東京.京都,8)
  assert.deepEqual(cities.slice(20,25),['鳥取','米子','松江','出雲市','浜田'])
  for(const id of cities){
    assert(photos[id]?.image&&photos[id]?.year&&photos[id]?.source)
    assert.equal(nodes[id].shops.length,3)
  }
  for(const chain of ['京都 福知山 豊岡 鳥取 倉吉 米子 松江 出雲市 大田市 浜田 益田 東萩 長門市 w3','益田 津和野 w4','岡山 新見 米子','w7 佐用 智頭 鳥取']){
    const stops=chain.split(' ')
    stops.slice(1).forEach((end,i)=>assert(nodes[stops[i]].links.includes(end)))
  }
  assert(travelPaths['長門市:w3'].some(n=>n.x<project(131,34).x&&n.y<project(131,34.2).y))
  assert.deepEqual(routes('岡山',4).出雲市,['岡山','新見','米子','松江','出雲市'])
  for(const start of ids){
    assert.equal(Object.keys(distances[start]).length,ids.length)
    for(let i=1;i<=18;i++){
      const paths=routes(start,i)
      assert.ok(Object.keys(paths).length)
      for(const [end,path] of Object.entries(paths)){
        assert.equal(path.length,i+1)
        assert.equal(path.at(-1),end)
        for(let k=1;k<path.length;k++){
          assert(nodes[path[k-1]].links.includes(path[k]))
          if(nodes[path[k-1]].links.length>1)assert.notEqual(path[k],path[k-2])
        }
      }
      for(const end of ids)if(distances[start][end]===i)assert(paths[end])
    }
  }
  function fixed(s,id) {
    const p=current(s)
    p.cards=['choose']
    assert(roll(s,'choose',distances[p.pos][id]))
    assert(arrive(s,id))
  }
  {
    const s=createGame(),p=current(s)
    p.cash=45000
    assert(!roll(s,'choose',7))
    fixed(s,'名古屋')
    assert(!buy(s,0))
    for(const i of nodes.名古屋.shops){assert(buy(s,i));assert(!buy(s,i));assert(!renovate(s,i))}
    assert.equal(worth(s,p),45000)
    assert.equal(dividend(s,p),16000)
    s.phase='ready';p.pos='東京'
    fixed(s,'名古屋')
    assert(renovate(s,12));assert(!renovate(s,12))
    assert.equal(worth(s,p),45000)
    assert.equal(dividend(s,p),16900)
    s.phase='ready';s.turn=1
    fixed(s,'名古屋')
    assert.equal(p.cash,45000-26200-1200+3380)
    assert.equal(current(s).cash,10000-3380)
  }
  {
    const s=createGame(),p=current(s)
    fixed(s,'c9')
    assert(shopCard(s,'express'))
    assert(!shopCard(s,'choose'))
    s.phase='ready'
    fixed(s,'静岡')
    s.phase='ready'
    fixed(s,'名古屋')
    s.phase='ready'
    fixed(s,'京都')
    assert.equal(p.stamps.length,0)
    assert.equal(p.wins,1)
    assert(s.won&&s.goal!=='京都'&&s.cloud.id!==0)
    s.phase='ready';s.turn=s.cloud.id
    current(s).cards=['sunny']
    assert(roll(s,'sunny'))
    assert.equal(s.cloud,null)
  }
  {
    const s=createGame(),p=current(s)
    s.cloud={id:0,left:3}
    s.players[1].pos='c7'
    fixed(s,'c7')
    assert.equal(s.cloud.id,1)
    assert.equal(s.cloud.left,3)
    s.turn=1;s.phase='ready';p.pos='東京'
    fixed(s,'c8')
    assert.equal(s.cloud.left,2)
    s.phase='ready';current(s).cards=['jet']
    assert(roll(s,'jet'));assert.equal(Object.keys(options(s)).length,3)
    assert(!Object.hasOwn(options(s),s.goal))
  }
  {
    const s=createGame(),p=current(s)
    s.owners.length=s.renewed.length=60
    s.owners[12]=0
    s.renewed[12]=true
    extendProperties(s)
    assert.equal(s.owners[12],0)
    assert(s.renewed[12])
    assert.equal(s.owners.length,96)
    assert(s.owners.slice(60).every(o=>o===-1))
    assert(s.renewed.slice(60).every(r=>!r))
    p.pos='京都';p.cash=200000
    for(const city of cities.slice(20,25)){
      s.phase='ready';s.goal=city
      fixed(s,city)
      assert(s.won&&s.journey.at(-1).id===city)
      for(const i of nodes[city].shops)assert(buy(s,i))
      assert(monopoly(s,0,city))
    }
    assert.equal(p.wins,5)
  }
  {
    for(const chain of ['大阪 和歌山 御坊 白浜 串本 新宮 尾鷲 松阪 津 四日市 名古屋','松阪 伊勢市','大阪 奈良 伊賀上野 四日市','和歌山 橋本 奈良']){
      const stops=chain.split(' ')
      stops.slice(1).forEach((end,i)=>assert(nodes[stops[i]].links.includes(end)))
    }
    assert.deepEqual(routes('松阪',2).松阪,['松阪','伊勢市','松阪'])
    const s=createGame(),p=current(s)
    s.owners.length=s.renewed.length=75
    s.owners[74]=1;extendProperties(s);assert.equal(s.owners[74],1)
    p.cash=400000
    for(const [from,to] of [['大阪','和歌山'],['和歌山','白浜'],['白浜','新宮'],['尾鷲','津'],['津','四日市'],['松阪','伊勢市'],['橋本','奈良']]){
      p.pos=from;s.phase='ready';s.goal=to
      fixed(s,to)
      for(const i of nodes[to].shops)assert(buy(s,i))
      assert(monopoly(s,0,to))
    }
    assert.equal(p.wins,7)
  }
  for(const key of attacks){
    const s=createGame(),[p,a,b]=s.players
    p.cards=[key,'express','bullet','guard','sunny','choose']
    const frozen=JSON.stringify(s)
    for(const v of [0,3,-1,null,'1'])assert(!roll(s,key,v))
    if(key==='swap')assert(!roll(s,key,1))
    assert.equal(JSON.stringify(s),frozen)
    a.pos='白浜';a.cards=['guard']
    assert(roll(s,key,1))
    assert(!roll(s,key,1))
    assert(!b.slow&&b.pos==='東京'&&b.cards.length===4)
    if(key==='steal')assert.equal(p.cards.length,6),assert.equal(a.cards.length,0)
    if(key==='swap')assert(p.pos==='白浜'&&a.pos==='東京'&&p.wins===0)
    if(key==='signal'){
      assert(a.slow)
      s.phase='ready';s.turn=1
      assert(!roll(s,'guard'));assert(roll(s))
      assert(steps(s)<=2&&!a.slow&&a.recovering)
      s.turn=2;s.phase='ready'
      assert(!roll(s,'signal',1))
      s.turn=1;assert(roll(s,'guard'));assert(!a.recovering)
    }
    const t=createGame()
    t.players[1].pos='奈良';t.players[1].guarded=true;t.players[0].cards=[key]
    assert(roll(t,key,1))
    assert(t.duel.blocked&&!t.players[1].guarded&&!t.players[1].slow)
    assert(t.players[0].cards.length===0&&t.players[1].cards.length===4&&t.players[1].pos==='奈良')
  }
  {
    const s=createGame(),[p,a]=s.players
    const [i,j,k]=nodes.和歌山.shops
    s.owners[i]=p.id;s.owners[j]=a.id;s.renewed[j]=true
    a.guarded=true
    const old=[worth(s,p),worth(s,a)]
    for(const city of [null,'c9','のぞみ','__proto__'])assert(!roll(s,'daibutsu',city))
    assert(!p.launched)
    assert(roll(s,'daibutsu','和歌山'))
    assert(a.guarded&&p.launched)
    assert.equal(old[0]-worth(s,p),properties[i].price)
    assert.equal(old[1]-worth(s,a),2*properties[j].price)
    assert.equal(dividendCity(s,'和歌山'),0)
    assert(!monopoly(s,p.id,'和歌山'))
    assert.equal(offer(s,'和歌山').length,0)
    for(const n of [i,j,k])assert.equal(valuation(s,properties[n]),0)
    const saved=JSON.parse(JSON.stringify(s))
    saved.players[0].pos='大阪';saved.phase='ready';saved.goal='和歌山'
    assert(!roll(saved,'daibutsu','東京'))
    fixed(saved,'和歌山')
    assert(saved.won)
    assert(!buy(saved,i)&&!renovate(saved,j))
    saved.players[1].human=true;saved.turn=1;saved.phase='ready'
    assert(!roll(saved,'daibutsu','和歌山'))
    assert(roll(saved,'daibutsu','奈良'))
    assert(!destroyed(createGame(),'和歌山'))
  }
  let turns=0,years=0,wins=0,visits=new Set(),usage=new Set()
  for(let i=0;i<120;i++){
    const s=createGame([1,3,5,10][i%4],1,i%2)
    const count=s.years*36
    for(let t=0;t<count;t++){
      const p=current(s)
      assert.equal(s.phase,'ready')
      assert.equal(s.turn,t%3)
      assert.equal(s.month,Math.floor(t/3))
      assert(cpuRoll(s))
      if(s.used)usage.add(s.used)
      assert(!roll(s))
      const end=orderedStops(s,true)[0]
      assert(arrive(s,end))
      assert(!arrive(s,end))
      visits.add(end)
      if(s.won)wins++
      cpuBuy(s)
      for(const a of s.players){
        assert(a.cards.length<=6&&a.stamps.length<3)
        assert(Number.isInteger(worth(s,a)))
      }
      const expected=s.players.map(a=>a.cash+dividend(s,a))
      finishTurn(s)
      if(t%36===35){
        assert.equal(s.phase,'accounts')
        assert.deepEqual(s.players.map(a=>a.cash),expected)
        closeYear(s)
        years++
      }
      turns++
    }
    assert.equal(s.phase,'final')
    assert(worth(s,rank(s)[0])>=worth(s,rank(s)[1]))
  }
  assert.equal(visits.size,ids.length)
  assert.deepEqual([...usage].sort(),[...new Set(deck)].sort())
  console.log('PASS', {spaces:ids.length,visits:visits.size,turns,years,wins,cards:usage.size})
}
