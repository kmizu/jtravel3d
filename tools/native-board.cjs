// Offline conversion only. The desktop game uses no JS runtime.
const fs=require('node:fs'),path=require('node:path'),vm=require('node:vm')
const root=path.join(__dirname,'..')
const data=vm.runInNewContext(['geodata','world','photos'].map(n=>fs.readFileSync(path.join(root,n+'.js'),'utf8')).join('\n')+
  '\nJSON.stringify(Object.values(nodes).map(n=>({Id:n.id,Name:n.name,Type:n.type,Links:n.links,Photo:photos[n.id]?.image||"",Credit:photos[n.id]?photos[n.id].author+" / "+photos[n.id].license:"",Shops:n.shops.map(i=>{let t=properties[i];return {Index:i,Name:t.name,Price:t.price,Profit:t.profit}})})))')
fs.writeFileSync(path.join(root,'maps','board.json'),data)
