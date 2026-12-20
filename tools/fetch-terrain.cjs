const fs=require('fs'),sharp=require('sharp')
async function retrieve(url,filename){
 if(fs.existsSync(filename))return
 for(let i=0;i<3;i++){
  try{
   const res=await fetch(url,{signal:AbortSignal.timeout(25000)})
   if(!res.ok)throw Error(res.status)
   fs.writeFileSync(filename,Buffer.from(await res.arrayBuffer()))
   return
  }catch(e){if(i===2)console.log(url,String(e))}
 }
}
async function run(){
 for(const name of ['admin_0_countries','lakes']){
  await retrieve('https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_'+name+'.geojson',name+'.json')
 }
 const list=[]
 for(let x=215;x<=233;x++)for(let y=91;y<=110;y++){
  list.push([x,y])
 }
 console.log(list.length)
 async function worker(){
  while(list.length){
   const [x,y]=list.pop(), f=x+'-'+y+'.raw'
   if(fs.existsSync(f))continue
   await retrieve('https://s3.amazonaws.com/elevation-tiles-prod/terrarium/8/'+x+'/'+y+'.png',f+'.png')
   if(!fs.existsSync(f+'.png'))continue
   const d=await sharp(f+'.png').removeAlpha().raw().toBuffer()
   if(d.length!==256*256*3)throw Error(d.length)
   fs.writeFileSync(f,d)
   await new Promise(r=>setTimeout(r,100))
  }
 }
 await Promise.all(Array.from({length:4},worker))
}
run()
