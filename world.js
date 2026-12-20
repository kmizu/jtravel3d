// Mercator, z=8. Same origin and uniform scale as tools/terrain.cjs.
const mapWidth=4864,mapHeight=5120
function project(lon,lat){
  return {x:((lon+180)/360*256-215)*256,
    y:((1-Math.asinh(Math.tan(lat*Math.PI/180))/Math.PI)*128-91)*256}
}
const areas=['九州','山陽・四国','近畿','中部','関東','東北','北海道','山陰','和歌山・三重']
const districts=[
  '長崎 w1 w2 博多 w3 熊本 w8 w9 w10 w11 w14 w15 鹿児島',
  '広島 w4 w5 w6 岡山 w12 w13 松山 新見',
  'w7 c16 大阪 京都 c12 福知山 豊岡 佐用 奈良',
  'c1 c2 金沢 c3 c4 c5 c14 c15 c11 名古屋 c13 c10 静岡',
  'c9 東京 c6 c7',
  'c8 n1 仙台 n2 盛岡 n3 青森 n5 n6',
  'n4 函館 n7 n8 札幌 n9 旭川 n10 n11 帯広 n12 n13',
  '鳥取 智頭 倉吉 米子 松江 出雲市 大田市 浜田 益田 津和野 東萩 長門市',
  '和歌山 御坊 白浜 串本 新宮 尾鷲 松阪 津 四日市 伊勢市 橋本 伊賀上野'
].map(ids=>ids.split(' '))
const types={blue:'プラス駅', red:'マイナス駅', yellow:'カード駅', white:'物件駅'}
// Keep the v2 IDs and property indices stable so existing saves still work.
// A property tuple holds name, price in 万円 and annual yield in percent.
const spaces={
  '京都':[['生八つ橋店',1000,80],['宇治茶本舗',3800,45],['町家旅館',12500,22]],
  'c1':'blue',
  'c2':'yellow',
  '金沢':[['金箔工房',1500,60],['加賀料理亭',4500,40],['庭園ホテル',9500,32]],
  'c3':'red',
  'c4':'blue',
  'c5':'yellow',
  'c6':'blue',
  '東京':[['人形焼店',1800,50],['下町劇場',8500,38],['天空タワー',30000,25]],
  'c7':'red',
  'c8':'blue',
  'c9':'yellow',
  '静岡':[['おでん横丁',800,100],['わさび農園',3000,55],['富士見茶園',7500,35]],
  'c10':'red',
  '名古屋':[['みそかつ店',1200,75],['老舗うなぎ店',5000,42],['自動車工場',20000,25]],
  'c11':'blue',
  '大阪':[['たこ焼き屋',1000,100],['お笑い劇場',6000,45],['海辺の遊園地',18000,24]],
  'c12':'yellow',
  'c13':'red',
  'c14':'blue',
  'c15':'yellow',
  'c16':'blue',
  '長崎':[['カステラ店',1000,80],['ちゃんぽん街',4000,45],['夜景ホテル',9000,35]],
  'w1':'red',
  'w2':'blue',
  '博多':[['とんこつ屋台',1000,90],['明太子工場',5200,40],['駅前百貨店',14500,28]],
  'w3':'yellow',
  'w4':'blue',
  '広島':[['お好み焼き店',1200,75],['牡蠣いかだ',3600,55],['球場',13000,30]],
  'w5':'red',
  'w6':'blue',
  '岡山':[['きび団子屋',800,100],['白桃農園',4600,50],['デニム工場',8500,36]],
  'w7':'yellow',
  'w8':'blue',
  '熊本':[['からし蓮根店',900,90],['すいか農園',3200,55],['山の温泉宿',8800,35]],
  'w9':'yellow',
  'w10':'blue',
  'w11':'red',
  '松山':[['みかん園',1000,90],['鯛めし本舗',3500,50],['温泉街',11500,30]],
  'w12':'yellow',
  'w13':'red',
  'w14':'red',
  '鹿児島':[['しろくま屋',900,100],['黒豚牧場',4200,50],['南国リゾート',11000,32]],
  'w15':'blue',
  'n1':'yellow',
  '仙台':[['ずんだ茶屋',900,90],['牛たん横丁',4400,50],['杜のホテル',10000,32]],
  'n2':'blue',
  '盛岡':[['わんこそば屋',800,100],['南部鉄器店',3500,55],['高原牧場',7500,40]],
  'n3':'red',
  'n4':'yellow',
  '青森':[['りんご園',1000,90],['ねぶた館',3800,50],['海鮮市場',8100,40]],
  'n5':'blue',
  'n6':'red',
  'n7':'blue',
  '函館':[['塩ラーメン店',900,100],['朝市食堂',3600,55],['山頂ロープウェイ',9500,32]],
  'n8':'yellow',
  '札幌':[['スープカレー店',1200,80],['雪まつり広場',5000,45],['ビール工場',14000,30]],
  'n9':'blue',
  '旭川':[['しょうゆ麺店',800,100],['家具工房',3900,50],['動物園',9800,36]],
  'n10':'red',
  'n11':'yellow',
  '帯広':[['豚丼店',900,100],['菓子工場',4000,50],['十勝大牧場',12000,35]],
  'n12':'blue',
  'n13':'red',
  '鳥取':[['砂丘らっきょう店',800,100],['二十世紀梨園',3200,50],['砂丘の展望レストラン',9600,30]],
  '米子':[['牛骨ラーメン店',1000,90],['大山の乳製品工房',4500,42],['皆生温泉旅館',12500,28]],
  '松江':[['宍道湖しじみ屋',900,100],['城下町の和菓子店',4000,50],['堀川遊覧船',10000,32]],
  '出雲市':[['出雲そば店',1100,90],['縁結びの土産店',3800,45],['参道の門前宿',14000,26]],
  '浜田':[['赤てん専門店',700,100],['のどぐろ料理店',4800,45],['石見神楽の劇場',9000,33]],
  '福知山':'yellow','豊岡':'blue','倉吉':'blue','大田市':'yellow','益田':'blue',
  '津和野':'yellow','新見':'red','佐用':'yellow','智頭':'red','東萩':'blue','長門市':'red',
  '和歌山':[['和歌山ラーメン店',900,100],['みかん農園',3800,45],['お城の見えるホテル',11800,28]],
  '白浜':[['梅干し専門店',800,100],['海中展望塔',5500,40],['白良浜の温泉宿',14500,27]],
  '新宮':[['めはり寿司店',700,100],['熊野川の川舟下り',3500,50],['紀州材の製材所',9000,33]],
  '津':[['津ぎょうざ店',800,100],['うなぎ料理店',4000,45],['ヨットハーバー',12000,28]],
  '四日市':[['とんてき食堂',1000,90],['萬古焼の窯元',4500,42],['臨海の化学工場',20000,25]],
  '伊勢市':[['伊勢うどん店',900,100],['門前の餅菓子店',4800,50],['お伊勢参りの宿',15500,26]],
  '奈良':[['柿の葉寿司店',1100,90],['奈良漬け本舗',3500,50],['古都の町家旅館',13000,28]],
  '御坊':'blue','串本':'yellow','尾鷲':'blue','松阪':'yellow','橋本':'red','伊賀上野':'yellow'
}
const nodes={},cities=[],properties=[],lines=[]
for(const [id,data] of Object.entries(spaces)){
  const [name,lon,lat,code]=locations[id]
  const area=districts.findIndex(group=>group.includes(id))
  const city=Array.isArray(data)
  nodes[id]={id,name,lon,lat,code,...project(lon,lat),area,type:city?'white':data,links:[],shops:[]}
  if(city){
    cities.push(id)
    for(const [name,price,rate] of data){
      const index=properties.length
      properties.push({index,city:id,name,price,rate,profit:Math.round(price*rate/100)})
      nodes[id].shops.push(index)
    }
  }
}
const travelPaths={},trackLength={}
for(const [key,via] of Object.entries(segments)){
  const [a,b]=key.split(':')
  const path=[nodes[a],...via.map(p=>project(...p)),nodes[b]]
  const ferry=key==='松山:広島'
  trackLength[key]=trackLength[b+':'+a]=path.slice(1).reduce((d,n,i)=>d+Math.hypot(n.x-path[i].x,n.y-path[i].y),0)
  lines.push({a,b,path,ferry})
  nodes[a].links.push(b)
  nodes[b].links.push(a)
  travelPaths[key]=path
  travelPaths[b+':'+a]=path.slice().reverse()
}
const distances={}
for (const start of Object.keys(nodes)) {
  const result=distances[start]={[start]:0}, queue=[start]
  for(const id of queue) for(const next of nodes[id].links) {
    if(next in result) continue
    result[next]=result[id]+1
    queue.push(next)
  }
}

// The previous stop, as well as the current stop, determines legal continuations.
// Keeping one route per directed edge bounds the search even for triple dice.
function routes(start,count) {
  // For equal rolls and destinations, prefer the shorter physical journey.
  let paths=[{stops:[start],length:0}]
  for(let step=0;step<count;step++) {
    const layer=new Map()
    for (const {stops,length} of paths) {
      const at=stops.at(-1)
      for(const next of nodes[at].links) {
        if(next===stops.at(-2)&&nodes[at].links.length>1)continue
        const key=at+':'+next,d=length+trackLength[key]
        if(!layer.has(key)||d<layer.get(key).length)layer.set(key,{stops:[...stops,next],length:d})
      }
    }
    paths=[...layer.values()]
  }
  paths.sort((a,b)=>b.length-a.length)
  return Object.fromEntries(paths.map(p=>[p.stops.at(-1),p.stops]))
}
