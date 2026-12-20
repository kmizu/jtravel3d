// Rebuild with Node.js and sharp. Game and pack.cjs use only the checked-in output.
const fs = require('node:fs')
const path = require('node:path')
const sharp = require('sharp')
const root = path.resolve(__dirname, '..')
const write = (name, data) => fs.writeFileSync(path.join(root, name), data)
const master = fs.readFileSync(path.join(root,'assets/chikurei.svg'))

// A separate optical size keeps the visor and eyes distinct in a single tab.
function compact(tiny) {
  const teeth = tiny ? 'M5 12H6V14H5ZM7 12H9V14H7ZM10 12H11V14H10Z' :
    'M5.1 12H5.9V14H5.1ZM6.35 12H7.15V14H6.35ZM7.6 12H8.4V14H7.6ZM8.85 12H9.65V14H8.85ZM10.1 12H10.9V14H10.1Z'
  return Buffer.from(`<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" width="256" height="256">
  <path fill="#0a1727" d="M0 2Q0 0 2 0L3 1Q8 -1 13 1L14 0Q16 0 16 2L15 5V7L16 8V12L14 13L12 15H10L9 16H7L6 15H4L2 13L0 12V8L1 7V5Z"/>
  <path fill="#ff4927" d="M.6 1.9L1 0.6L2.4 1.1L2 2ZM15.4 1.9L15 .6L13.6 1.1L14 2ZM.4 8H1.6V12H.4ZM14.4 8H15.6V12H14.4Z"/>
  <path fill="#18b69f" d="M1 4Q2 1 8 .6Q14 1 15 4Z"/>
  <path fill="#ffc95b" d="M2 3.2H14V4H2Z"/>
  <circle cx="8" cy="2.5" r="2.1" fill="#ffcb43"/><circle cx="8" cy="2.5" r="1.65" fill="#e8361a"/>
  ${tiny ? '' : '<path stroke="#fff1a1" fill="none" stroke-width=".35" d="M6.9 1.7H9.1V3.3H6.9ZM7.7 1.8V2.4L7 2.9M8.4 1.8V2.7H9"/>'}
  <path fill="#ffe7ac" d="M2 9L4 11V14L2 12ZM14 9L12 11V14L14 12Z"/>
  <path fill="#ffae21" d="M2 5L7.6 6.7L7 7.9L2.7 6.4ZM14 5L8.4 6.7L9 7.9L13.3 6.4Z"/>
  <path fill="#fffcdc" d="M3.2 7.1L6.8 8.3A1.92 1.92 0 1 1 3.2 7.1M12.8 7.1L9.2 8.3A1.92 1.92 0 1 0 12.8 7.1"/>
  <circle cx="8" cy="10.2" r="1.08" fill="#ff4724"/>
  <path fill="#fff4c9" d="${teeth}"/>
  </svg>`)
}

async function build() {
  const icons = []
  for (const size of [16,20,24,32,40,48,64,128,256]) {
    const src = size<=32 ? compact(size<24) : master
    const png = await sharp(src).resize(size).png().toBuffer()
    if ([16,32,48,256].includes(size)) write('assets/chikurei-'+size+'.png',png)
    icons.push({size, png})
  }
  // ICONDIR / ICONDIRENTRY. Both Windows and browser decoders read PNG payloads.
  const table = Buffer.alloc(6 + 16*icons.length)
  table.writeUInt16LE(1,2)
  table.writeUInt16LE(icons.length,4)
  let offset=table.length
  icons.forEach(({size,png},i)=>{
    const p=6+i*16
    table[p]=table[p+1]=size%256
    table.writeUInt16LE(1,p+4)
    table.writeUInt16LE(32,p+6)
    table.writeUInt32LE(png.length,p+8)
    table.writeUInt32LE(offset,p+12)
    offset+=png.length
  })
  write('favicon.ico', Buffer.concat([table,...icons.map(i=>i.png)]))
  const touch = await sharp(master).resize(154).png().toBuffer()
  write('assets/apple-touch-icon.png', await sharp({
    create:{width:180,height:180,channels:3,background:'#ffcb55'}
  }).composite([{input:touch}]).png().toBuffer())
}
build().catch(err=>{ console.error(err); process.exitCode=1 })
