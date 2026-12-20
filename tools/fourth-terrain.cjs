// 2x2 downsampling for the works corridor. 0 = sea, 1..255 = 14 m steps.
const sharp = require('sharp'), fs = require('node:fs'), path = require('node:path')
const dir = path.resolve(__dirname,'../maps')
async function main() {
  const {data,info}=await sharp(path.join(dir,'islands.png')).raw().toBuffer({resolveWithObject:true})
  if(info.width!==4864 || info.height!==5120 || info.channels!==4) throw Error("atlas")
  const out=Buffer.alloc(2432*2560)
  for(let y=0;y<2560;y++)for(let x=0;x<2432;x++){
    let i=8*(y*4864+x)
    out[y*2432+x]=(data[i+2]-data[i]>42 && data[i+3]<2)?0:Math.min(255,1+data[i+3])
  }
  fs.writeFileSync(path.join(dir,'fourth-height.bin'),out)
}
main()
