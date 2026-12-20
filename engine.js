const attacks=['signal','swap','steal']
const cards={
  daibutsu:['大仏発進','奈良の超巨大大仏を発進。指定した駅の全物件を試合終了まで無効にする。'],
  signal:['赤信号','相手の次の手番はカード禁止、出目は1か2。自分は通常通り進む。'],
  swap:['列車入れ替え','相手と現在地を交換してから、サイコロを1個振る。交換だけでは停車イベントは起きない。'],
  steal:['手札いただき','相手のカードをランダムに1枚もらい、サイコロを1個振る。'],
  guard:['まもり笛','相手のお邪魔カードを1回防ぐ。守りは使い切るまで有効。サイコロを1個振る。'],
  express:['急行','サイコロを2個振って進む。'],
  bullet:['新幹線','サイコロを3個振って進む。'],
  choose:['指定席','1〜6の好きな目を指定して進む。'],
  jet:['空の旅','目的地に近い物件駅へひとっ飛び。そこで買い物もできる。'],
  sunny:['晴れ晴れ','ついている雷雲を消し、さらにサイコロを1個振る。'],
  income:['臨時収入','2000万円を受け取り、サイコロを1個振る。'],
  safety:['安心きっぷ','サイコロを1個振る。今月は赤マスの支出が収入に変わる。']
}
const storePrices={express:1800,bullet:3600,choose:5000,signal:2400,swap:3800,steal:2200,guard:1600}
function shopCard(s,key) {
  const p=current(s),price=storePrices[key]
  if(s.phase!=='landed'||nodes[p.pos].type!=='yellow'||s.shopped||!Number.isFinite(price)||p.cash<price||p.cards.length>=6)return false
  p.cash-=price
  p.cards.push(key);s.shopped=true
  log(s,p.name+'が「'+cards[key][0]+'」を購入')
  return true
}
const deck=['express','express','express','bullet','choose','jet','sunny','income','safety','signal','swap','steal','guard']
const bonuses=[
  ['春の駅弁フェアが大盛況！','桜並木の臨時列車が満席！','連休の団体予約が入りました！'],
  ['海水浴列車が大人気！','花火大会で臨時収入！','夏祭りの屋台が大繁盛！'],
  ['紅葉列車が大人気！','秋の味覚フェアが大盛況！','鉄道写真ツアーが満席！'],
  ['温泉ツアーが大人気！','帰省ラッシュで満席！','雪まつりの臨時便が大盛況！']
]
const losses=[
  ['春の強風で運休','線路脇の草刈り費'],
  ['台風で線路を修理','冷房の故障で修理費'],
  ['落ち葉で車両が故障','大雨で橋を修理'],
  ['大雪で除雪費用が発生','凍結でポイントが故障']
]
const pick=a=>a[Math.floor(Math.random()*a.length)]
const die=()=>1+Math.floor(Math.random()*6)
function money(value) {
  const v=Math.abs(value)
  return (value<0?'−':'')+(v>=10000?Math.floor(v/10000)+'億':'')+(v%10000?v%10000+'万':v===0?'0':'')+'円'
}
const delta=v=>(v>0?'＋':'')+money(v)
const year=s=>Math.floor(s.month/12)+1
const month=s=>(s.month+3)%12+1
const season=s=>Math.floor(month(s)%12/3)
const current=s=>s.players[s.turn]
const distance=(s,id)=>distances[id][s.goal]
const worth=(s,p)=>p.cash+portfolio(s,p).reduce((a,b)=>a+valuation(s,b),0)
const rank=s=>s.players.slice().sort((a,b)=>worth(s,b)-worth(s,a))
const portfolio=(s,p)=>properties.filter(b=>!destroyed(s,b.city)&&s.owners[b.index]===p.id)
const monopoly=(s,id,city)=>id>=0&&!destroyed(s,city)&&nodes[city].shops.length>0&&nodes[city].shops.every(i=>s.owners[i]===id)
const valuation=(s,b)=>destroyed(s,b.city)?0:b.price*(s.renewed[b.index]?2:1)
const profit=(s,b)=>destroyed(s,b.city)?0:Math.round(b.profit*(s.renewed[b.index]?1.5:1))*(monopoly(s,s.owners[b.index],b.city)?2:1)
const dividend=(s,p)=>portfolio(s,p).reduce((v,b)=>v+profit(s,b),0)
const destroyed=(s,id)=>!!s.ruins?.[id]
function damage(s,id){
  const loss=s.players.map(()=>0),revenue=s.players.map(()=>0)
  for(const index of nodes[id].shops){
    const owner=s.owners[index],b=properties[index]
    if(owner<0)continue
    loss[owner]+=valuation(s,b)
    revenue[owner]+=profit(s,b)
  }
  return {loss,revenue}
}
function demolish(s,id){
  const p=current(s),hit=damage(s,id)
  p.launched=true
  s.ruins??={}
  s.ruins[id]={...hit,by:p.id,month:s.month}
  for(const i of nodes[id].shops){
    s.owners[i]=-1
    s.renewed[i]=false
  }
  const losses=s.players.filter(a=>hit.loss[a.id]).map(a=>a.name+' '+delta(-hit.loss[a.id])).join('、')
  log(s,p.name+'の大仏発進！ '+id+'駅の全物件が壊滅 '+losses)
  s.launch=id
}
function createGame(years=3,humans=1,difficulty=1) {
  const players=['あなた','うさぎ','みけ'].map((name,id)=>({
    id,name:id<humans&&humans>1?(id+1)+'P':name,human:id<humans,
    pos:'東京',cash:10000,cards:['express','choose','signal','guard'],wins:0,stamps:[]
  }))
  return {version:2,players,years,humans,difficulty,goal:'京都',previous:null,
    journey:[],month:0,turn:0,owners:properties.map(()=>-1),renewed:properties.map(()=>false),shopped:false,phase:'ready',cloud:null,
    dice:[],used:null,history:[],report:[],settlement:[],won:false}
}
// New properties are appended, so old purchases and renovation indices stay valid.
function extendProperties(s){
  while(s.owners.length<properties.length)s.owners.push(-1)
  while(s.renewed.length<properties.length)s.renewed.push(false)
}
function log(s,msg) {
  s.history.unshift(year(s)+'年目 '+month(s)+'月　'+msg)
  s.history.length=Math.min(s.history.length,120)
}
function offer(s,id=current(s).pos) {
  if(destroyed(s,id))return []
  return nodes[id].shops.filter(i=>s.owners[i]<0&&properties[i].price<=current(s).cash)
}
function buy(s,index) {
  if(s.phase!=='landed'||!offer(s).includes(index)) return false
  const b=properties[index],p=current(s)
  s.owners[index]=p.id
  s.bought.push(index)
  p.cash-=b.price
  log(s,p.name+'が'+b.city+'の'+b.name+'を購入')
  return true
}
function canRenovate(s,i){
  const p=current(s),b=properties[i]
  return s.phase==='landed'&&!destroyed(s,b.city)&&s.owners[i]===p.id&&!s.renewed[i]&&p.pos===b.city&&p.cash>=b.price&&!s.bought.includes(i)
}
function renovate(s,i){
  if(!canRenovate(s,i))return false
  const p=current(s),b=properties[i]
  s.renewed[i]=true
  p.cash-=b.price
  log(s,p.name+'が'+b.name+'を改装')
  return true
}
function flights(s) {
  const p=current(s)
  return cities.filter(id=>id!==p.pos&&id!==s.goal)
    .sort((a,b)=>distance(s,a)-distance(s,b)).slice(0,3)
}
function targetIssue(s,key,a){
  if(!a||a===current(s)||!attacks.includes(key))return '対象外'
  if(key==='signal'&&(a.slow||a.recovering))return a.slow?'赤信号中':'連続使用不可'
  if(key==='swap'&&a.pos===current(s).pos)return '同じ駅'
  if(key==='steal'&&!a.cards.length)return '手札なし'
  return ''
}
function cardIssue(s,key){
  const p=current(s)
  if(p.slow)return '赤信号中'
  if(key==='daibutsu'&&(!p.human||p.launched))return '使用済み'
  if(key==='guard'&&p.guarded)return 'すでに防御中'
  if(key==='sunny'&&s.cloud?.id!==p.id)return '雷雲なし'
  if(attacks.includes(key)&&!s.players.some(a=>!targetIssue(s,key,a)))return '対象なし'
  return ''
}
function duel(s,key,target){
  const p=current(s),a=s.players[target]
  let result='',blocked=false
  if(key==='guard'){
    p.guarded=true
    result='次のお邪魔を1回防ぎます'
  }else if(a.guarded){
    a.guarded=false
    blocked=true
    result=a.name+'のまもり笛で防いだ！'
  }else if(key==='signal'){
    a.slow=p.name
    result=a.name+'は次回カード禁止、出目は1か2！'
  }else if(key==='swap'){
    const pos=p.pos
    p.pos=a.pos;a.pos=pos
    result=p.name+'は'+nodes[p.pos].name+'へ、'+a.name+'は'+nodes[a.pos].name+'へ！'
  }else{
    const taken=pick(a.cards)
    a.cards.splice(a.cards.indexOf(taken),1)
    p.cards.push(taken)
    result=a.name+'から「'+cards[taken][0]+'」を獲得！'
  }
  const title=p.name+'の「'+cards[key][0]+'」'
  s.duel={title,result,blocked,target:key==='guard'?p.id:a.id}
  log(s,title+'　'+result)
}
function roll(s,key=null,value=null) {
  if(s.phase!=='ready') return false
  const p=current(s)
  if(key==='daibutsu'){
    if(cardIssue(s,key)||!cities.includes(value)||destroyed(s,value))return false
    demolish(s,value)
  }else if(key) {
    if(!p.cards.includes(key)||cardIssue(s,key)||(key==='choose'&&(!Number.isInteger(value)||value<1||value>6))
       ||(attacks.includes(key)&&(!Number.isInteger(value)||targetIssue(s,key,s.players[value]))))return false
    p.cards.splice(p.cards.indexOf(key),1)
    if(key==='income') p.cash+=2000
    if(key==='sunny') s.cloud=null
    if(key==='guard'||attacks.includes(key))duel(s,key,value)
    else log(s,p.name+'が「'+cards[key][0]+'」を使用')
  }
  s.used=key
  p.recovering=!!p.slow
  s.dice=p.slow?[pick([1,2])]:key==='jet'?[]:key==='choose'?[value]:Array.from({length:key==='bullet'?3:key==='express'?2:1},die)
  if(p.slow){
    log(s,p.name+'は赤信号で'+s.dice[0]+'マス')
    p.slow=null
  }
  s.phase='choose'
  return true
}
const steps=s=>s.dice.reduce((a,b)=>a+b,0)
function options(s) {
  const start=current(s).pos
  return s.used==='jet'?Object.fromEntries(flights(s).map(id=>[id,[start,id]])):routes(start,steps(s))
}
function reward(s) {
  return (6000+year(s)*2000)+(s.previous?distances[s.previous][s.goal]:8)*400
}
function awardCard(p) {
  const key=pick(deck)
  if(p.cards.length>=6) return null
  p.cards.push(key)
  return key
}
function arrive(s,id,local=false) {
  if(s.phase!=='choose'||(local&&s.used==='jet'))return false
  const choices=local==='street'?streetOptions(current(s).pos,steps(s)):local?localOptions(current(s).pos,steps(s)):options(s)
  if(!Object.hasOwn(choices,id))return false
  if(local==='street')streetRegister(streetGraph(townById[current(s).pos]).lookup[id])
  const p=current(s),n=nodes[id],report=s.report=[],q=season(s)
  const before=p.cash
  s.phase='landed'
  s.bought=[];s.shopped=false
  p.pos=id
  s.won=id===s.goal
  if(n.shops.length){
    s.journey??=[]
    s.journey.push({id,player:p.id,month:s.month,goal:s.won})
  }
  if(s.duel)report.push(s.duel.title+'　'+s.duel.result)
  let event
  if(s.won) {
    const bonus=reward(s)
    p.cash+=bonus
    p.wins++
    report.push('到着一番乗り！ 賞金 '+delta(bonus))
    const far=s.players.filter(a=>a!==p).sort((a,b)=>distance(s,b.pos)-distance(s,a.pos))
    const target=distance(s,far[0].pos)===distance(s,far[1].pos)?pick(far):far[0]
    s.cloud={id:target.id,left:3}
    report.push('いちばん遠い'+target.name+'に雷雲がついた！')
    const goals=cities.filter(c=>c!==s.previous&&distance(s,c)>=5&&!s.players.some(a=>a.pos===c))
    s.previous=id
    s.goal=pick(goals)
    report.push('次の目的地は '+s.goal+'（'+areas[nodes[s.goal].area]+'）')
  } else if(n.type==='blue'||n.type==='red') {
    const blue=n.type==='blue',positive=blue||s.used==='safety'
    const v=(die()+3)*(blue?[120,215,350,180][q]:[370,160,200,260][q])*yearFactor(s)
    p.cash+=positive?v:-v
    event=(blue?pick(bonuses[q]):positive?'安心きっぷで収入に転換！':pick(losses[q]))+' '+delta(positive?v:-v)
    report.push(event)
  } else if(n.type==='yellow') {
    const key=awardCard(p)
    if(key) report.push('「'+cards[key][0]+'」を獲得！',cards[key][1])
    else {p.cash+=1500;report.push('手札が満杯。代わりに '+delta(1500))}
  } else {
    const other=s.players.find(a=>a!==p&&monopoly(s,a.id,id))
    if(other) {
      const fee=Math.round(dividendCity(s,id)/5)
      other.cash+=fee
      p.cash-=fee
      report.push('独占料を'+other.name+'に支払い '+delta(-fee))
    }
  }
  if(!s.won&&s.cloud) {
    const host=s.players[s.cloud.id]
    const other=p===host?s.players.find(a=>a!==p&&a.pos===id):host.pos===id?p:null
    if(other) {
      s.cloud.id=other.id
      report.push('同じ駅に停車！ 雷雲が'+s.players[s.cloud.id].name+'に移った！')
    } else if(p===host) {
      const loss=(die()+3)*240*yearFactor(s)
      p.cash-=loss
      s.cloud.left--
      report.push('雷雲で修理費 '+delta(-loss)+(s.cloud.left?'（残り'+s.cloud.left+'回）':'　雷雲が消えた！'))
      if(!s.cloud.left)s.cloud=null
    }
  }
  if(!s.won&&Math.random()<0.14) {
    if(Math.random()<0.45&&p.cards.length<6){
      const key=awardCard(p)
      report.push('車掌の贈り物！「'+cards[key][0]+'」を獲得')
    } else {
      const v=1200*yearFactor(s)
      p.cash+=v
      report.push(pick(bonuses[q])+' '+delta(v))
    }
  }
  if(n.shops.length&&!p.stamps.includes(id)){
    p.stamps.push(id)
    if(p.stamps.length===3){
      p.stamps=[]
      const prize=rank(s).at(-1)===p?'choose':'express'
      const gift=p.cards.length<6
      if(gift)p.cards.push(prize)
      p.cash+=3000
      report.push('3駅スタンプ達成！ ＋3000万円'+(gift?'と「'+cards[prize][0]+'」':''))
      log(s,p.name+'がスタンプラリー達成')
    }
  }
  // Insolvency sells the smallest holding first. Any remaining debt carries forward.
  while(p.cash<0&&portfolio(s,p).length){
    const b=portfolio(s,p).sort((a,b)=>a.price-b.price)[0]
    s.owners[b.index]=-1
    const v=Math.floor(valuation(s,b)*0.8)
    s.renewed[b.index]=false
    p.cash+=v
    report.push(b.name+'を8割で売却 '+delta(v))
  }
  log(s,p.name+'が'+n.name+(n.local?'に到着':'駅に停車')+(p.cash!==before?' '+delta(p.cash-before):''))
  if(s.won)log(s,'次の目的地は'+s.goal)
  return true
}
const yearFactor=s=>1+Math.floor((year(s)-1)/2)
const dividendCity=(s,id)=>nodes[id].shops.reduce((v,i)=>v+profit(s,properties[i]),0)
function finishTurn(s) {
  if(s.phase!=='landed')return
  s.dice=[];s.used=null;s.launch=null;s.duel=null;s.won=false;s.report=[]
  s.turn=(s.turn+1)%s.players.length
  if(s.turn===0&&month(s)===3) {
    s.settlement=s.players.map(p=>{
      const v=dividend(s,p)
      p.cash+=v
      log(s,p.name+'の決算収益 '+delta(v))
      return v
    })
    s.phase='accounts'
  } else {
    if(!s.turn)s.month++
    s.phase='ready'
  }
}
function closeYear(s) {
  if(s.phase!=='accounts')return
  if(year(s)===s.years)s.phase='final'
  else {s.month++;s.phase='ready'}
}
function cpuRoll(s) {
  const p=current(s),d=distance(s,p.pos),has=k=>p.cards.includes(k)
  if(p.slow||(!s.difficulty&&Math.random()<.55))return roll(s)
  if(d<=6&&d&&has('choose'))return roll(s,'choose',d)
  if(s.cloud?.id===p.id&&has('sunny'))return roll(s,'sunny')
  const opponents=s.players.filter(a=>a!==p&&!a.guarded)
  const targets=k=>opponents.filter(a=>!targetIssue(s,k,a)).sort((a,b)=>distance(s,a.pos)-distance(s,b.pos))
  const nearer=targets('swap')[0],threat=targets('signal')[0]
  if(has('swap')&&nearer&&d-distance(s,nearer.pos)>=4)return roll(s,'swap',nearer.id)
  if(has('signal')&&threat&&distance(s,threat.pos)<=4&&d>1)return roll(s,'signal',threat.id)
  if(has('guard')&&!p.guarded&&d<=5&&s.players.some(a=>a!==p&&a.cards.some(k=>attacks.includes(k))))return roll(s,'guard')
  const rich=targets('steal').sort((a,b)=>b.cards.length-a.cards.length)[0]
  if(has('steal')&&rich&&d>2)return roll(s,'steal',rich.id)
  if(d>=10&&has('jet'))return roll(s,'jet')
  if(d>=9&&has('bullet'))return roll(s,'bullet')
  if(d>=5&&has('express'))return roll(s,'express')
  if(has('income'))return roll(s,'income')
  if(has('safety'))return roll(s,'safety')
  return roll(s)
}
function orderedStops(s,randomize=false) {
  const scores=Object.keys(options(s)).map(id=>{
    const n=nodes[id],d=distance(s,id)
    let score=-d*10
    if(!d)score+=1000
    else if(n.type==='yellow')score+=current(s).cards.length<6?13:5
    else if(n.type==='red')score+=s.used==='safety'?8:-14
    else if(n.type==='blue')score+=8
    else if(offer(s,id).length)score+=current(s).cash>5000?(randomize&&current(s).id===2?26:16):9
    else if(s.players.some(p=>p!==current(s)&&monopoly(s,p.id,id)))score-=16
    if(randomize)score+=Math.random()*(s.difficulty?10:62)
    return {id,score}
  })
  return scores.sort((a,b)=>b.score-a.score).map(a=>a.id)
}
function cpuBuy(s) {
  const p=current(s)
  if(nodes[p.pos].type==='yellow'&&p.cash>=6300&&p.cards.length<4){
    const d=distance(s,p.pos)
    if(!p.cards.includes('choose')&&d<=6)shopCard(s,'choose')
    else if(d>=9&&!p.cards.includes('bullet'))shopCard(s,'bullet')
    else if(!p.guarded&&!p.cards.includes('guard'))shopCard(s,'guard')
    else if(!p.cards.includes('swap'))shopCard(s,'swap')
  }
  const list=offer(s)
  if(!s.difficulty&&Math.random()<0.35)return
  for(const i of list) {
    const cost=properties[i].price
    if(cost<=p.cash&&(p.cash-cost>=1000||month(s)===3||cost<=2000))buy(s,i)
  }
  for(const i of nodes[p.pos].shops)if(p.cash-properties[i].price>=3000)renovate(s,i)
}
