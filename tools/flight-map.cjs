// Run in the same Mapzen Terrarium data directory as terrain.cjs.
// The fourth channel stores height instead of opacity for the flight shader.
const fs=require('node:fs'),path=require('node:path'),sharp=require('sharp')
const out=path.join(__dirname,'..','maps')
async function build(){
 const w=19*256,h=20*256
 const rgb=await sharp(path.join(__dirname,'../assets/japan.webp')).removeAlpha().raw().toBuffer()
 const rgba=Buffer.alloc(w*h*4)
 for(let x=0;x<19;x++)for(let y=0;y<20;y++){
  const tile=fs.readFileSync((215+x)+'-'+(91+y)+'.raw')
  for(let j=0;j<65536;j++){
   let i=(y*256+(j>>8))*w+256*x+(j&255)
   rgba[i*4]=rgb[i*3];rgba[i*4+1]=rgb[i*3+1];rgba[i*4+2]=rgb[i*3+2]
   rgba[i*4+3]=Math.min(255,Math.max(0,Math.round((tile.readUInt16BE(j*3)-32768)/14)))
  }
 }
 await sharp(rgba,{raw:{width:w,height:h,channels:4}}).png().toFile(path.join(out,'islands.png'))
}
build()
