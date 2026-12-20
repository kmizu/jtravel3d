// Offline basemap compiler. Run after fetch-terrain.cjs in its data directory.
// Project Natural Earth polygons and shade the Mapzen elevations in the same
// slippy-map grid used by world.js. No map service is involved at game time.
const fs=require('node:fs'),path=require('node:path'),sharp=require('sharp')
const W=19*256,H=20*256,count=W*H
const read=name=>JSON.parse(fs.readFileSync(name+'.json','utf8')).features
const country=read('admin_0_countries').find(f=>f.properties.ADM0_A3==='JPN').geometry
const lake=read('lakes').find(f=>f.properties.name==='Biwa Ko').geometry
function xy([lon,lat]){
  return [((lon+180)/360*256-215)*256,((1-Math.asinh(Math.tan(lat*Math.PI/180))/Math.PI)*128-91)*256].map(v=>v.toFixed(2)).join(',')
}
function rings(feature){
  const polys=feature.type==='MultiPolygon'?feature.coordinates:[feature.coordinates]
  return polys.flatMap(poly=>poly.map(ring=>'M'+ring.map(xy).join(' ')+'Z')).join('')
}
const sanin=JSON.parse(fs.readFileSync('sanin-lakes.json','utf8'))
const svg='<svg xmlns="http://www.w3.org/2000/svg" width="'+W+'" height="'+H+'"><rect width="100%" height="100%" fill="black"/><path fill="white" fill-rule="evenodd" d="'+rings(country)+'"/><path d="'+rings(lake)+'"/>'+sanin.map(g=>'<path fill-rule="evenodd" d="'+rings(g)+'"/>').join('')+'</svg>'
const clamp=n=>Math.max(0,Math.min(1,n))
const mix=(a,b,k)=>a+(b-a)*k
const gradient=[[0,183,219,106],[90,152,209,88],[400,97,183,93],[900,59,158,101],[1500,45,131,99],[2050,78,142,118],[2600,154,184,160],[3050,239,247,239]]
const shades=Array.from({length:4096},(_,z)=>{
  let i=1
  while(i<gradient.length-1&&z>gradient[i][0])i++
  const a=gradient[i-1],b=gradient[i]
  return a.slice(1).map((v,k)=>mix(v,b[k+1],clamp((z-a[0])/(b[0]-a[0]))))
})
async function compile(){
 const mask=await sharp(Buffer.from(svg)).greyscale().raw().toBuffer()
 const field=new Int16Array(count)
 for(let x=0;x<19;x++)for(let y=0;y<20;y++){
   const file=(215+x)+'-'+(91+y)+'.raw'
   const tile=fs.readFileSync(file)
   if(tile.length!==256*256*3)throw Error('Invalid terrain tile '+file)
   for(let i=0;i<65536;i++)field[(256*y+(i>>8))*W+x*256+(i&255)]=tile.readUInt16BE(i*3)-32768
 }
 const blur=s=>sharp(mask,{raw:{width:W,height:H,channels:1}}).blur(s).greyscale().raw().toBuffer()
 const near=await blur(3),coast=await blur(13),shelf=await blur(38)
 const rgb=Buffer.alloc(count*3)
 let seed=24
 function random(){seed=(Math.imul(1664525,seed)+1013904223)>>>0;return seed/4294967296}
 const dif=(i,dx)=>Math.max(0,field[i+dx])-Math.max(0,field[i-dx])
 for(let y=0,p=0;y<H;y++)for(let x=0;x<W;x++,p++){
   const z=field[p],land=mask[p]/255
   const t=clamp(.6*near[p]/128+.56*coast[p]/128+.28*shelf[p]/128)
   const sea=clamp(1+z/4500)
   const fleck=random()-.5
   const waves=1.6*Math.sin(y*.3+Math.sin(x*.055+y*.03))+fleck*3
   let r=15+30*t+sea*5+waves,g=148+57*t+sea*26+waves,b=208+14*t+sea*15+waves
   if(near[p]>4||coast[p]>5){
     const edge=near[p]>55?.8:near[p]>22?.42:Math.abs(coast[p]-43)<3?.4:Math.abs(coast[p]-17)<1.5?.25:0
     r=mix(r,231,edge);g=mix(g,255,edge);b=mix(b,251,edge)
     if(!land&&mask[p-W*3]>150){r=189;g=150;b=84}
   }
   if(land){
     const h=shades[Math.max(0,Math.min(4095,z))]
     const shade=.27*Math.tanh((dif(p,1)+dif(p,W))*.0025)+.20*Math.tanh((dif(p,4)+dif(p,W*4))*.0018)+fleck*.044
     const beach=clamp((211-near[p])*.024)
     const sand=1-.16*beach
     r=mix(r,mix(h[0]*(1+shade),255,beach)*sand,land)
     g=mix(g,mix(h[1]*(1+shade*.82),236,beach)*sand,land)
     b=mix(b,mix(h[2]*(1+shade*.46),169,beach)*sand,land)
   }
   rgb[p*3]=Math.min(255,r);rgb[p*3+1]=Math.min(255,g);rgb[p*3+2]=Math.min(255,b)
 }
 const image=sharp(rgb,{raw:{width:W,height:H,channels:3}})
 const dir=path.join(__dirname,'../assets')
 await image.clone().webp({quality:89,effort:5}).toFile(path.join(dir,'japan.webp'))
 await image.resize(1140).webp({quality:88}).toFile(path.join(dir,'atlas.webp'))
}
compile()
