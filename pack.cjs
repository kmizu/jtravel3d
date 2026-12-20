// Produce one portable offline HTML, with no runtime dependencies.
const fs=require('node:fs')
const path=require('node:path')
const read=f=>fs.readFileSync(path.join(__dirname,f),'utf8')
const data=name=>{
  const mime={'.mp3':'audio/mpeg','.woff2':'font/woff2','.webp':'image/webp','.ico':'image/x-icon','.png':'image/png'}[path.extname(name)]
  if(!mime) throw new Error('Unknown asset type: '+name)
  return 'data:'+mime+';base64,'+fs.readFileSync(path.join(__dirname,name)).toString('base64')
}
const entries=fs.readdirSync(path.join(__dirname,'assets')).filter(f=>f.endsWith('.webp')&&!/^area[012]\.webp$/.test(f))
const sprites=Object.fromEntries(entries.map(f=>[f.slice(0,-5),data('assets/'+f)]))
const music=Object.fromEntries(fs.readdirSync(path.join(__dirname,'assets')).filter(f=>f.endsWith('.mp3')).map(f=>[f.slice(0,-4),data('assets/'+f)]))
const css=read('style.css').replace(/url\((assets\/[^)]+)\)/g,(_,f)=>'url('+data(f)+')')
const html=read('index.html')
  .replace(/(<link rel="(?:apple-touch-)?icon"[^>]*href=")([^"]+)"/g,(_,prefix,file)=>prefix+data(file)+'"')
  .replace('<link rel="stylesheet" href="style.css">',()=>'<style>'+css+'</style>\n<!--\n'+read('assets/FONT-LICENSE.txt')+'\n-->\n<script>const embeddedArt='+JSON.stringify(sprites)+';const embeddedMusic='+JSON.stringify(music)+'</script>')
  .replace(/<script src="([^"]+)"><\/script>/g,(_,f)=>'<script>\n'+read(f)+'\n</script>')
fs.writeFileSync(path.join(__dirname,'レール日和.html'),html)
