const fs=require('node:fs'),assert=require('node:assert/strict'),vm=require('node:vm')
const files=['geodata','world','tourdata','tournet','streetdata','streets','engine']
vm.runInNewContext(files.map(name=>fs.readFileSync(__dirname+'/'+name+'.js','utf8')).join('\n')+'\n;('+test.toString()+')()',{assert,console})
function test(){
  let count=0,largest=0,places=0
  const kinds={}
  for(const city of towns){
    const g=streetGraph(city)
    assert(g.points.length>1,city.name)
    const queue=[g.entry],seen=new Set(queue)
    for(const p of queue){
      assert.equal(g.lookup[p.id],p)
      assert(Number.isFinite(p.x)&&Number.isFinite(p.y))
      assert(p.name.length>0)
      kinds[p.kind]=(kinds[p.kind]||0)+1
      for(const {to,edge} of p.edges){
        assert(edge.km>0)
        if(!seen.has(to)){queue.push(to);seen.add(to)}
      }
    }
    assert.equal(queue.length,g.points.length,city.name)
    count+=seen.size
    largest=Math.max(largest,seen.size)
    if(city.name.endsWith('市'))places++
    for(const id of Object.keys(streetOptions(city.id,1)))assert(g.lookup[id])
  }
  console.log('reachable',towns.length,'total',count,'cities',places,'largest',largest,kinds)
  for(const start of ['東京','松江','鳥取','京都','奈良','札幌']){
    const city=townById[start],g=streetGraph(city)
    const paths=journeyTree(g.entry)
    for(const t of g.points)if(t!==g.entry)assert.equal(paths(t).at(-1).to,t)
    for(const n of [1,3,6,18]){
      const s=createGame(),p=current(s)
      p.pos=start;s.phase='choose';s.dice=[n]
      const moves=streetOptions(start,n)
      const stop=Object.keys(moves).find(id=>id!==start)
      assert(stop)
      assert(localLegs(moves[stop],g.lookup).every(l=>l.to&&l.edge))
      assert(!arrive(s,'invalid','street'))
      assert(arrive(s,stop,'street'))
      assert.equal(p.pos,stop)
      assert.equal(townById[stop],city)
      assert.equal(nodes[stop].name,g.lookup[stop].name)
      assert(Number.isFinite(distance(s,stop)))
      assert(Object.keys(localOptions(stop,1)).length)
      assert(Object.keys(streetOptions(stop,1)).length)
      assert(routes(stop,1)[city.gateway.id])
      delete nodes[stop];delete townById[stop]
      restoreStreet(JSON.parse(JSON.stringify(s)).players[0].pos)
      assert.equal(nodes[stop].name,g.lookup[stop].name)
    }
  }
  console.log('PASS street routing, rolls, saves, returns')
}
