// Run with node tour.test.cjs
const assert=require('node:assert/strict')
const fs=require('node:fs'),vm=require('node:vm')
const files=['geodata','world','tourdata','tournet','engine','photos']
const code=files.map(n=>fs.readFileSync(__dirname+'/'+n+'.js','utf8')).join('\n')
vm.runInNewContext(code+'\n;('+check.toString()+')()',{assert,console})
function check(){
  assert.equal(towns.length,1892)
  assert.equal(new Set(towns.map(t=>t.code)).size,towns.length)
  assert.equal(prefectures.length,47)
  assert.equal(expressStops.length,93)
  const modes={}
  for(const edge of network){
    const {a,b,path,km,mode}=edge
    modes[mode]=(modes[mode]||0)+1
    assert(km>0&&Number.isFinite(km))
    assert.equal(path[0],a)
    assert.equal(path.at(-1),b)
    assert.equal(a.edges.find(r=>r.to===b).edge,edge)
    assert.equal(b.edges.find(r=>r.to===a).edge,edge)
  }
  assert.deepEqual(modes,{rail:1794,bus:2264,ship:71,air:16})
  const tokyo=townById['東京']
  const routesFromTokyo=journeyTree(tokyo)
  const ground=journeyTree(tokyo,true)
  const match=createGame()
  for(const t of towns){
    assert(t.x>=0&&t.x<mapWidth&&t.y>=0&&t.y<mapHeight,t.name)
    assert(t.rings.length>0)
    assert(t.gateway.hub)
    assert(t.edges.length)
    assert(Number.isFinite(distance(match,t.id)))
    for(const path of [routesFromTokyo(t),ground(t)]){
      let pos=tokyo
      for(const leg of path){
        assert.equal(leg.from,pos)
        assert(pos.edges.find(e=>e.to===leg.to&&e.edge===leg.edge))
        pos=leg.to
      }
      assert.equal(pos,t)
    }
    if(!t.hub){
      assert.equal(routes(t.id,1)[t.gateway.id][1],t.gateway.id)
      assert.equal(travelPaths[t.id+':'+t.gateway.id].at(-1),t.gateway)
    }
    const one=localOptions(t.id,1)
    assert.equal(Object.keys(one).length,t.edges.length)
    const s=createGame()
    current(s).pos=t.id
    s.phase='choose';s.dice=[1]
    const target=t.edges[0].to.id
    assert(arrive(s,target,true))
    assert.equal(current(s).pos,target)
    assert.equal(s.phase,'landed')
    assert(!arrive(s,target,true))
    assert.equal(JSON.parse(JSON.stringify(s)).players[0].pos,target)
  }
  for(const count of [2,6,12,18]){
    const options=localOptions(tokyo.id,count)
    assert(Object.keys(options).length)
    for(const [id,path] of Object.entries(options)){
      assert.equal(path[0],tokyo.id)
      assert.equal(path.length,count+1)
      assert.equal(path.at(-1),id)
      assert(localLegs(path).every(l=>l.to&&l.edge))
    }
  }
  assert(ground(towns.find(t=>t.name==='白川村')).some(e=>e.edge.mode==='bus'))
  assert(!ground(townById['博多']).some(e=>e.edge.mode==='air'))
  assert(routesFromTokyo(towns.find(t=>t.name==='与那国町')).some(e=>e.edge.mode==='air'))
  assert(routesFromTokyo(towns.find(t=>t.name==='海士町')).some(e=>e.edge.mode==='ship'))
  console.log('PASS',towns.length,'origins and destinations,',prefectures.length,'prefectures,',modes)
}
