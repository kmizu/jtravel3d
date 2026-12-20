// Miniatures are drawn once and then placed inside district boundaries.
const localScenery=(()=>{
  const cache={}
  function village(kind){
    if(cache[kind])return cache[kind]
    const a=cache[kind]=document.createElement('canvas')
    a.width=208;a.height=144
    const g=a.getContext('2d')
    g.scale(2,2)
    g.lineWidth=1.2
    g.lineJoin='round'
    function polygon(fill,...xy){
      g.beginPath()
      for(let i=0;i<xy.length;i+=2)g.lineTo(xy[i],xy[i+1])
      g.closePath()
      g.fillStyle=fill;g.fill()
      g.strokeStyle='#243e4f55';g.stroke()
    }
    function oval(x,y,w,h,color){
      g.fillStyle=color;g.beginPath()
      g.ellipse(x,y,w,h,0,0,Math.PI*2);g.fill()
    }
    function tree(x,y,s){
      oval(x,y,11*s,4*s,'#284d354d')
      g.fillStyle='#865332';g.fillRect(x-s*2,y-9*s,s*4,10*s)
      for(let h=0;h<3;h++){
        const w=(12-h*2)*s,b=y-(4+h*7)*s
        polygon(['#186a51','#248554','#41a453'][h],x-w,b,x,b-w*1.7,x+w,b,x,b+3*s)
        polygon('#b9e65987',x-w,b,x,b-w*1.7,x,b+1)
      }
    }
    function tower(x,y,h,roof){
      const top=y-h
      polygon('#4e796d55',x-12,y-5,x+12,y-5,x+20,y,x-2,y+3)
      polygon('#fff5d0',x-12,y-3,x-12,top,x+3,top+3,x+3,y+1)
      polygon('#ceb994',x+3,y+1,x+3,top+3,x+13,top,x+13,y-3)
      polygon(roof,x-12,top,x-2,top-3,x+13,top,x+3,top+4)
      for(let k=top+6;k<y-6;k+=7){
        g.fillStyle='#49779b'
        for(let i=0;i<3;i++)g.fillRect(x-10+4*i,k+i,2.6,4)
        g.fillStyle='#406079';g.fillRect(x+5,k,6,3)
      }
      if(h<24){
        polygon(roof,x-15,top+2,x-8,top-7,x+7,top-4,x+16,top+2,x+2,top+6)
        polygon('#fff5cd',x+2,top+5,x+7,top-4,x+16,top+2)
      }
    }
    if(kind===0){
      tree(30,49,.82);tree(52,49,1.24);tree(70,56,.85);tree(41,61,.92)
    }else if(kind===1){
      tree(66,43,.87);tree(22,44,.81)
      tower(42,45,19,'#d2532a');tower(64,57,18,'#227598')
      tree(28,57,.66);tree(82,55,.72)
    }else{
      tower(34,45,30,'#b4cbd5');tower(60,54,44,'#698fbd')
      tree(76,56,.72);tower(45,59,23,'#e57239');tree(23,54,.68)
    }
    return a
  }
  const landmarks=[
    ...scenic,
    ['castle',135.526,34.687,52],['castle',136.899,35.185,53],['castle',133.05,35.475,50],
    ['castle',130.705,32.806,46],['castle',132.785,33.845,44],['pagoda',135.84,34.688,50],
    ['torii',132.686,35.402,44],['farm',133.51,35.38,50],['farm',141.24,39.81,63],
    ['sail',139.85,35.564,38],['sail',133.14,35.59,44],['sail',127.624,26.345,40]
  ].map(([name,lon,lat,size])=>({name,size,...project(lon,lat)}))
  function place(c,towns,X,Y,z,inside,sprite,pathOf){
    if(z<.55)return
    c.save()
    if(z>2){
      const scale=c.getTransform().a
      const size=Math.min(84,34+z*3)
      for(const t of towns){
        if(!inside(t,140))continue
        // The first two offsets are settlements. Farther groups are trees.
        const urban=t.name.endsWith('区')
        const rural=t.name.endsWith('村')
        for(let i=0;i<6;i++){
          const angle=t.i*14+i*2.4
          const r=(i<2?4+i*2:10+i*3)*Math.min(z,27)
          const dx=Math.cos(angle)*r,dy=Math.sin(angle)*r
          if(r<32||!c.isPointInPath(pathOf(t),(t.x+dx/z)*scale,(t.y+dy/z)*scale))continue
          const kind=i<2?(urban||!rural&&i===0?2:1):0
          c.globalAlpha=kind?.94:.77
          const w=kind?size:size*.83
          c.drawImage(village(kind),X(t)+dx-w/2,Y(t)+dy-w*.56,w,w*.69)
        }
      }
    }
    c.restore()
  }
  function monuments(c,X,Y,z,inside,sprite){
    if(z<.55)return
    for(const p of landmarks){
      if(!inside(p,120))continue
      const im=sprite('geo-'+p.name)
      if(!im.naturalWidth)continue
      const w=Math.min(112,p.size*Math.min(2.2,z*.7)),h=w*im.naturalHeight/im.naturalWidth
      c.drawImage(im,X(p)-w/2,Y(p)-h*.85,w,h)
    }
  }
  return {place,monuments}
})()

// Neighborhood view. Streets and blocks are illustrative. Each marker uses its own coordinates.
function streetBackdrop(c,graph,X,Y,z,w,h,d,x0,y0,pathOf,inside){
  c.save()
  c.translate(x0,y0);c.scale(z,z)
  for(const t of towns){
    if(t!==graph.city&&!inside(t,z*180))continue
    c.fillStyle=t===graph.city?'#b9e39a':'#9ac9a7'
    c.strokeStyle='#f8ffda';c.lineWidth=3/z
    c.fill(pathOf(t));c.stroke(pathOf(t))
  }
  c.restore()
  const rng=v=>Math.abs(Math.sin(v*1273.62)*113)%1
  c.save()
  for(const t of towns){
    if(t===graph.city||!inside(t,120))continue
    c.font='900 18px Maru,"Yu Gothic",sans-serif'
    c.fillStyle='#255141aa';c.textAlign='center'
    c.fillText(t.name,X(t),Y(t))
  }
  // Show neighboring blocks with a lighter palette at the municipality boundary.
  if(z>35){
    c.save()
    const nearby=new Path2D()
    for(const t of towns)if(t!==graph.city&&inside(t,z*85))nearby.addPath(pathOf(t))
    c.translate(x0,y0);c.scale(z,z)
    c.clip(nearby)
    c.setTransform(d,0,0,d,0,0)
    const u=Math.max(.3,Math.min(1,110/z))
    const left=Math.floor(-x0/z/u),top=Math.floor(-y0/z/u)
    for(let i=left;i<left+w/(z*u)+1;i++)for(let j=top;j<top+h/(z*u)+1;j++){
      const seed=i*73+j*397,x=x0+(i+rng(seed))*u*z,y=y0+(j+rng(seed+83))*u*z
      c.save()
      c.translate(x,y);c.rotate(.6*rng(seed+12)-.3)
      c.globalAlpha=.34
      if(rng(seed)>.44){for(let k=0;k<4;k++){
        c.fillStyle='#457f53';c.beginPath();c.arc(k*9,8*Math.sin(k+seed),6,0,Math.PI*2);c.fill()
      }}
      else for(let k=0;k<6;k++){
        c.fillStyle=k%3?'#fff6d1':'#6c9e90'
        c.fillRect(k%2*20,Math.floor(k/2)*15,14,10)
      }
      c.restore()
    }
    c.restore()
  }
  c.translate(x0,y0);c.scale(z,z)
  c.clip(pathOf(graph.city))
  c.setTransform(d,0,0,d,0,0)
  const size=Math.min(1.5,z/105)
  // Group small blocks around named places. Roads are drawn over them.
  for(const p of graph.points){
    if(!inside(p,190))continue
    const radius=Math.min(230,(p.kind==='area'?2.2:1.13)*z)
    const x=X(p),y=Y(p)
    const g=c.createRadialGradient(x,y,0,x,y,radius)
    g.addColorStop(0,'#fff1c4');g.addColorStop(.66,'#ffedbcce');g.addColorStop(1,'#fce9b800')
    c.fillStyle=g;c.fillRect(x-radius,y-radius,2*radius,2*radius)
  }
  if(z>20){
    for(const p of graph.points){
      if(!inside(p,160))continue
      c.save()
      c.translate(X(p),Y(p))
      c.rotate((rng(p.i)-.5)*.84)
      const tile=Math.min(1.55,size+.35)
      c.scale(tile,tile)
      for(let j=0;j<16;j++){
        const seed=p.i*23+j
        const x=(j%4-2)*23+2,y=(Math.floor(j/4)-2)*20+3
        if(rng(seed)<.29){
          c.fillStyle='#6ba66b88';c.beginPath();c.arc(x+4,y+4,4.8,0,Math.PI*2);c.fill()
          c.fillStyle='#89c568';c.beginPath();c.arc(x+3,y+2,4,0,Math.PI*2);c.fill()
          continue
        }
        const width=8+8*rng(seed+31),height=7+7*rng(seed+65)
        c.fillStyle='#bfad8c';c.fillRect(x+1,y+2,width,height)
        c.fillStyle=['#e9bf94','#e3a883','#f6d9a3','#9db7bc','#d2b696'][seed%5]
        c.fillRect(x,y,width,height)
        c.fillStyle='#ffffff68';c.fillRect(x,y,width,height*.45)
      }
      c.restore()
    }
  }
  c.restore()
}
