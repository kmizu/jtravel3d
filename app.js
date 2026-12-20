const $=id=>document.getElementById(id)
const board=$('board'),modal=$('modal')
const saveName='rail-biyori-v1'
function read(key){try{return JSON.parse(localStorage.getItem(key))}catch{return null}}
let prefs={sound:true,music:true,bgm:75,track:'auto',sfx:80,speed:1,...read(saveName+'-prefs')}
let state=read(saveName)
if(Array.isArray(state?.players))for(const p of state.players)restoreStreet(p?.pos)
let hasSave=state?.version===2&&!!nodes[state.goal]&&state.players?.length===3&&state.players.every(p=>nodes[p.pos])
if(!hasSave)state=createGame()
else extendProperties(state)
let zoom=1,panX=0,panY=0,sx=1,sy=1
let selected=null,busy=false,inspecting=false,popup='',noticeTimer,drag
let moved=false
const reduced=matchMedia('(prefers-reduced-motion: reduce)').matches
const wait=ms=>new Promise(r=>setTimeout(r,Math.round(ms/prefs.speed*(reduced?.35:1))))
const art=name=>typeof embeddedArt==='undefined'?'assets/'+name+'.webp':embeddedArt[name]
const img=(name,cls='')=>'<img draggable="false" alt="" class="'+cls+'" src="'+art(name)+'">'
const face=p=>img('face'+p.id,'face')
const icons={
 sound:'<path fill="currentColor" d="M3 9h4l5-5v16l-5-5H3Z"/><path d="M16 8q4 4 0 8M19 5q7 7 0 14"/>',
 muted:'<path fill="currentColor" d="M3 9h4l5-5v16l-5-5H3Z"/><path d="m16 9 6 6m0-6-6 6"/>',
 settings:'<g stroke-width="3.8"><circle cx="12" cy="12" r="6.45"/><path d="M12 2v2m0 16v2M2 12h2m16 0h2M5 5l1.5 1.5m11 11L19 19M5 19l1.5-1.5m11-11L19 5"/></g>',
 plus:'<path d="M12 3v18M3 12h18"/>',minus:'<path d="M3 12h18"/>',
 target:'<circle cx="12" cy="12" r="8"/><circle cx="12" cy="12" r="2" fill="currentColor"/><path d="M12 2v2m0 16v2M2 12h2m16 0h2"/>',
 left:'<path d="m15 5-7 7 7 7"/>',right:'<path d="m9 5 7 7-7 7"/>',close:'<path d="m5 5 14 14M19 5 5 19"/>',
 arrow:'<path d="M7 2h10v10h5L12 23 2 12h5Z" fill="currentColor" stroke="white" stroke-width="1.7"/>'
}
const seasonMark=[
  '<path stroke="#60bff7" d="M12 2v20M3 7l18 10M3 17 21 7M9 4l3 3 3-3M9 20l3-3 3 3M3 11l4-2-1-4M21 13l-4 2 1 4M6 19l1-4-4-2M18 5l-1 4 4 2"/>',
  '',
  '<g stroke="#ff9900"><circle fill="#ffd638" cx="12" cy="12" r="6"/><path d="M12 1V3M12 21v2M1 12h2M21 12h2M4 4l1 1M19 19l1 1M4 20l1-1M19 5l1-1"/></g>',
  '<path fill="#ff7e26" stroke="#ea5420" d="M12 2L9 10 4 6 6 13 2 13 10 18 8 20 12 19 16 20 14 18 22 13 18 13 20 6 15 10Z"/><path stroke="#bc4819" d="M12 22V13"/>'
]
function calendarIcon(s){
  const mark=seasonMark[season(s)]
  return mark?'<svg class="season" viewBox="0 0 24 24" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" fill="none">'+mark+'</svg>':img('flower')
}
const icon=k=>'<svg aria-hidden="true" viewBox="0 0 24 24" stroke="currentColor" stroke-width="3" stroke-linecap="round" stroke-linejoin="round" fill="none">'+icons[k]+'</svg>'
function btn(action,body,cls='',label='',disabled=false){
  return '<button type="button" data-act="'+action+'" class="'+cls+'"'+(label?' aria-label="'+label+'" title="'+label+'"':'')+(disabled?' disabled':'')+'>'+body+'</button>'
}
const circle=(a,k,l)=>btn(a,icon(k),'cream round',l)
const primary=(a,b,disabled=false)=>btn(a,b,'confirm',null,disabled)
const minor=(a,b)=>btn(a,b,'minor')
const label=id=>nodes[id].name
const here=()=>current(state)
const isChoosing=()=>state.phase==='choose'&&here().human&&!busy
function toast(t){
  $('notice').textContent=t
  clearTimeout(noticeTimer)
  noticeTimer=setTimeout(()=>$('notice').textContent='',2300)
}
function save(){
  try{if(!filmMode){localStorage.setItem(saveName,JSON.stringify(state));hasSave=true}localStorage.setItem(saveName+'-prefs',JSON.stringify(prefs))}
  catch{toast('保存できません。この画面で続けてください')}
}
const statusBadge=a=>a.slow?'<i class="badge redSignal">赤信号</i>':a.guarded?'<i class="badge shield">守り</i>':''
function paintHud(){
  const p=here(),s=state
  $('top').innerHTML=btn('calendar',calendarIcon(s)+year(s)+'年目 <strong>'+month(s)+'</strong>月','cream date','年度とプレイ履歴')+
    btn('goal',img('flag')+'目的地 <b>'+s.goal+'</b><i></i>あと <strong>'+distance(s,p.pos)+'</strong> マス','cream dest','目的地の情報')+
    '<div>'+circle('sound',prefs.sound?'sound':'muted',prefs.sound?'音をオフ':'音をオン')+circle('settings','settings','設定と遊び方')+'</div>'
  $('players').innerHTML=s.players.map(a=>btn('player:'+a.id,face(a)+statusBadge(a)+'<b>'+a.name+'</b><span class="'+(a.cash<0?'debt ':'')+(money(a.cash).length>=8?'long':'')+'">'+money(a.cash)+'</span>'+(s.cloud?.id===a.id?img('cloud','storm'):''),'person p'+a.id+(p===a?' active':''),a.name+'の資産')).join('')
  $('tools').innerHTML=(isChoosing()&&s.used!=='jet'?btn('tourStreet','街なかへ','cream inTown')+btn('tourLocal',img('ride-bus')+'各駅・バス','cream localRide'):'')+circle('plus','plus','拡大')+circle('minus','minus','縮小')+circle('home','target','現在地へ')
}
function paintAction(){
  const el=$('action'),s=state,p=here()
  el.className=''
  if(busy||!p.human){
    el.innerHTML='<div class="cream moving">'+face(p)+p.name+(s.used?' ・ '+cards[s.used][0]:'')+(s.dice.length?'　'+steps(s)+'マス':'　'+(p.human?'出発！':'考え中…'))+'</div>'
    return
  }
  if(isChoosing()){
    const id=selected,n=nodes[id]
    el.className='pick'
    el.innerHTML='<div class="choice cream">'+circle('prev','left','前の候補')+btn('list',
     '<small>'+(s.used==='jet'?'空の旅':steps(s)+'マス進む')+'　候補一覧</small><b>'+img(n.type)+label(id)+' <em>'+(distance(s,id)?'あと'+distance(s,id):'到着！')+'</em></b>','choiceText')+
     circle('next','right','次の候補')+'</div>'+primary('move','ここへ行く')
  } else if(inspecting){
    el.innerHTML=minor('map','全国マップ')+primary('return','現在地に戻る')
  } else if(s.phase==='ready'){
    el.innerHTML=btn('dice',img('dice')+(p.slow?'1〜2マス':'サイコロ'),'big roll')+btn('cards',img('cards')+'カード','big cards')+btn('map',img('map')+'マップ','big map')
  } else el.innerHTML=''
}
function render(){
  paintBoard()
  paintHud()
  paintAction()
  $('game').classList.toggle('choosing',isChoosing())
}
function choose(id){
  selected=id
  focusNode(id)
  render()
}
function cycle(dir){
  const ids=orderedStops(state)
  choose(ids[(ids.indexOf(selected)+dir+ids.length)%ids.length])
}
function hide(){
  popup=''
  modal.close()
}
function show(kind,title,body,actions='',closable=true){
  popup=kind
  modal.className=kind
  modal.dataset.fixed=closable?'no':'yes'
  modal.innerHTML='<div class="modalTitle"><h2 id="heading">'+title+'</h2>'+(closable?circle('close','close','閉じる'):'')+'</div><div class="scroll">'+body+'</div>'+(actions?'<footer>'+actions+'</footer>':'')
  if(!modal.open)modal.showModal()
  modal.scrollTop=0
}
function stopsList(){
  const s=state
  show('list','行き先を選ぼう',orderedStops(s).map(id=>btn('select:'+id,img(nodes[id].type)+'<b>'+label(id)+'</b><small>'+areas[nodes[id].area]+'</small><em>'+(id===s.goal?'到着！':'あと'+distance(s,id))+'</em>','row'+(id===selected?' on':''))).join(''))
}
function cardMenu(){
  const list=here().cards
  const alert=here().slow?'<p class="event">'+here().slow+'の赤信号！ この手番はカード禁止です。サイコロで1か2が出ます。</p>':''
  const rows=list.map(key=>{
    const issue=cardIssue(state,key),attack=attacks.includes(key)
    const category=attack?'<em class="tag">お邪魔</em>':key==='guard'?'<em class="tag protect">防御</em>':''
    return btn('card:'+key,img('cards')+'<div><b>'+cards[key][0]+'</b>'+category+'<small>'+cards[key][1]+'</small></div>'+(issue?'<small>'+issue+'</small>':icon('right')),'row',null,!!issue)
  }).join('')
  show('deck','カード　'+list.length+' / 6',alert+summonCard()+rows)
}
function confirmCard(key){
  if(!here().cards.includes(key)||cardIssue(state,key))return
  if(attacks.includes(key)){
    const rows=state.players.filter(a=>a!==here()).map(a=>{
      const issue=targetIssue(state,key,a)
      return btn('aim:'+key+':'+a.id,face(a)+'<div><b>'+a.name+'</b>　'+label(a.pos)+'駅<small>目的地まで '+distance(state,a.pos)+'マス　手札 '+a.cards.length+'枚</small></div>'+(issue?'<small>'+issue+'</small>':a.guarded?'<em class="tag protect">守りあり</em>':icon('right')),'row',null,!!issue)
    }).join('')
    show('targetCard',cards[key][0]+'　相手を選ぶ','<p>'+cards[key][1]+'</p>'+rows+'<p class="muted">まもり笛がある相手には、守りを解除して効果は終了します。</p>',minor('cards','戻る'))
    return
  }
  show('use',img('cards')+cards[key][0],'<p>'+cards[key][1]+'</p>'+(key==='choose'?'<div class="numbers">'+[1,2,3,4,5,6].map(n=>btn('number:'+n,n,'minor')).join('')+'</div>':''),
  minor('cards','戻る')+(key==='choose'?'':primary('use:'+key,'使う')))
}
function confirmTarget(key,id){
  const a=state.players[id]
  if(!here().cards.includes(key)||cardIssue(state,key)||targetIssue(state,key,a))return
  const warning=a.guarded?'まもり笛に防がれます。相手の守りを解除し、こちらのカードを1枚使います。':cards[key][1]
  show('targetCard',cards[key][0],'<div class="versus">'+face(here())+icon('right')+face(a)+'</div><h3>'+a.name+'に仕掛けますか？</h3><p>'+warning+'</p>',minor('card:'+key,'戻る')+primary('strike:'+key+':'+id,'仕掛ける'))
}
function shopRows(city,buying=false){
  if(destroyed(state,city))return ruinsInfo(city)
  const n=nodes[city],s=state,p=here()
  return '<div class="labels"><span>物件名</span><span>価格 / 年間収益</span><span>'+(buying?'取引':'所有者')+'</span></div>'+n.shops.map(i=>{
    const b=properties[i],owner=s.players[s.owners[i]]
    const upgrade=buying&&owner===p&&!s.renewed[i]&&!s.bought.includes(i)
    return '<div class="property"><div>'+b.name+'<small>'+(s.renewed[i]?'改装済み':'収益率 '+b.rate+'%')+'</small></div><div>'+money(valuation(s,b))+'<small>'+delta(owner?profit(s,b):b.profit)+'</small></div>'+
      (upgrade?primary('renew:'+i,'改装',!canRenovate(s,i)):
      (owner?face(owner):buying?primary('buy:'+i,'買う',p.cash<b.price):'<span>空き</span>'))+'</div>'
  }).join('')
}
function station(id,goal=false){
  const n=nodes[id],s=state
  const descriptions={blue:'停まると収入！ 特に夏は稼ぎどき。',red:'停まると支出。冬の出費は特に大きいよ。',yellow:'カードを1枚獲得。手札が6枚なら1500万円に換金。'}
  show(goal?'goalInfo':'info',(goal?img('flag')+'目的地　':'')+label(id)+(n.local?'':'駅'),
   '<p>'+(n.local?townById[id].pref+'　急行接続 '+label(townById[id].gateway.id):areas[n.area]+'　現在地から '+distances[here().pos][id]+'マス')+'</p>'+
   (id===s.goal?'<p class="gold">一番乗り賞金　'+money(reward(s))+'</p>':'')+
   (n.shops.length?'<div class="stationLayout">'+stationPhoto(id)+'<div>'+shopRows(id)+'</div></div>':'<p>'+descriptions[n.type]+'</p>'),
   goal?primary('locate:'+id,'地図で見る'):'')
}
function assetMenu(index){
  const s=state,p=s.players[index],owned=portfolio(s,p)
  show('assets',face(p)+p.name+'の資産',(p.guarded?'<p>まもり笛で防御中</p>':p.slow?'<p>赤信号で次の出目は1か2</p>':'')+'<div class="facts"><b>総資産　'+money(worth(s,p))+'</b><span>持ち金　'+money(p.cash)+'</span><span>決算見込　'+delta(dividend(s,p))+'</span><span>目的地まで '+distance(s,p.pos)+'マス ／ 到着 '+p.wins+'回</span>'+
    (s.cloud?.id===p.id?'<span>雷雲　あと'+s.cloud.left+'回</span>':'')+'</div><h3>カード</h3><p>'+(p.cards.map(k=>cards[k][0]).join(' ・ ')||'なし')+'</p><h3>スタンプ　'+p.stamps.length+' / 3</h3><p>'+(p.stamps.join('・')||'異なる3駅で賞金とカード')+'</p><h3>所有物件　'+owned.length+'件</h3>'+
    (owned.map(b=>'<p>'+b.city+'　'+b.name+'　'+delta(profit(s,b))+'</p>').join('')||'<p>まだ物件はありません</p>'),minor('ranking','総資産順位')+primary('locate:'+p.pos,'地図で見る'))
}
function calendar(){
  const s=state
  show('calendar',year(s)+'年目 '+month(s)+'月 ／ '+s.years+'年間','<p>3月の決算まで あと'+(12-s.month%12)+'か月</p><h3>プレイ履歴</h3>'+
    (s.history.map(msg=>'<div class="history">'+msg+'</div>').join('')||'<p>東京から出発！ 最初の目的地は京都です。</p>'),minor('ranking','総資産順位')+primary('guide','遊び方'))
}
function score(final=false,accounts=false){
  const s=state,ranking=rank(s),leaders=ranking.filter(p=>worth(s,p)===worth(s,ranking[0]))
  const title=accounts?year(s)+'年目の決算':final?'最終結果':'総資産ランキング'
  show('scores',img(accounts?'coin':'cup')+title,(final?'<div class="winner">'+leaders.map(face).join('')+'<h3>'+leaders.map(a=>a.name).join('・')+'の優勝！</h3></div>':'')+
    (accounts?'<p>物件の年間収益を受け取りました！</p>':'')+
    ranking.map((p,i)=>'<div class="row"><b>'+(ranking.findIndex(a=>worth(s,a)===worth(s,p))+1)+'位</b>'+face(p)+'<div>'+p.name+'<small>'+(accounts?'収益 '+delta(s.settlement[p.id]):portfolio(s,p).length+'物件 ・ 到着'+p.wins+'回')+'</small></div><b>'+money(worth(s,p))+'</b></div>').join('')+
    '<p class="muted">総資産 ＝ 持ち金 ＋ 所有物件の資産価値</p>',
    accounts?primary('newyear',year(s)===s.years?'最終結果へ':'次の年へ'):final?minor('review','成績の詳細')+minor('ending','ED再生')+primary('title','タイトルへ'):'',!accounts&&!final)
}
function settings(){
  show('settings','設定・メニュー','<p class="muted">にっぽん！レール日和　／　'+state.years+'年戦</p>'+
    '<div class="pref">サウンド'+btn('sound',prefs.sound?'オン':'オフ','minor')+'</div>'+
    '<div class="pref controls"><label for="sfx">効果音</label><input type="range" min="10" max="100" step="10" id="sfx" value="'+prefs.sfx+'">'+minor('listen','試聴')+'</div><small id="audioNote" role="status"></small>'+
    '<div class="pref controls"><label for="bgm">BGM</label><input type="range" min="5" max="100" step="5" id="bgm" value="'+prefs.bgm+'">'+btn('music',prefs.music&&prefs.sound?'オン':'オフ','minor')+'</div>'+
    '<div class="pref trackPref"><label for="track">曲を選ぶ</label><select id="track">'+Object.entries(trackNames).map(([k,v])=>'<option value="'+k+'" '+(prefs.track===k?'selected':'')+'>'+v+'</option>').join('')+'</select></div>'+
    '<small class="muted">♪ <span id="nowPlaying">'+(prefs.music&&prefs.sound?trackNames[playingTrack]:'停止中')+'</span>　「地域で切り替え」は現在地に連動</small><div class="pref">進行速度'+btn('speed',prefs.speed===1?'ふつう':prefs.speed===2?'高速':'最速','minor')+'</div>'+
    '<div class="menu">'+minor('guide','遊び方')+minor('calendar','履歴')+minor('ranking','総資産順位')+minor('setup','新しいゲーム')+minor('title','タイトルへ')+minor('opening','OP再生')+'</div><p class="muted">進行はこのブラウザに自動保存されます。</p>',primary('close','ゲームに戻る'))
}
function guide(){
  show('guide','遊び方','<h3>3月の決算で総資産トップを目指そう</h3><p>毎月1人1回行動します。最終年の3月に持ち金と物件価格の合計が最も多い社長が優勝！</p><h3>サイコロかカードを選んで出発</h3><p>出目ぴったりで停まれる駅が光ります。駅を押すか、左右の矢印や候補一覧で行き先を選び「ここへ行く」で確定。終点の長崎・伊勢市を除き、同じ手番の途中で来た線路をすぐには戻れません。</p>'+
    '<h3>各駅・バスと全国ひとり旅</h3><p>出目が出たら「街なかへ」で駅・バス停・町丁目を移動できます。「各駅・バス」で市区町村の地図へ。隣町まで1マス、次の手番は主要駅まで1マスで急行に戻れます。タイトルの「全国ひとり旅」は出目に縛られず、船や飛行機にも乗れる別の旅です。訪れた町とおみやげは自動で記録します。</p>'+
    '<p>旗の駅に一番乗りで賞金！ 目的地が変わり、最も遠い人に雷雲がつきます。雷雲は3回修理費を払うと消えます。同じ駅に停まった相手に移すこともできます。</p>'+
    ['青は収入。夏はボーナスが大きくなります。','赤は支出。冬は特に要注意！','黄色はカードを1枚獲得。最大6枚。','白は物件駅。同じ街の3物件を独占すると収益が2倍になり、相手が普通に停まると年間収益の20%を受け取れます。'].map((t,i)=>'<p class="help">'+img(['blue','red','yellow','white'][i])+t+'</p>').join('')+
    '<h3>一度だけの大仏発進</h3><p>人間のプレイヤーは試合中1回、手札とは別枠で使えます。選んだ物件駅の3物件は自社分を含めて壊滅し、資産価値と収益がゼロになります。再購入も改装もできません。駅を狙うのでまもり笛では防げません。線路と停車、目的地の賞金は残ります。</p>'+
    '<h3>相手に仕掛けるには</h3><p>「カード」からお邪魔カードと相手を選びます。赤信号で次回の出目を1か2に制限し、カードを封じます。赤信号は連続で受けません。列車入れ替えは現在地を交換、手札いただきは手札を1枚奪います。まもり笛を使うと次のお邪魔を1回防げます。いずれも使用後は通常のサイコロで進みます。黄色の駅の売店でも購入できます。</p>'+
    '<h3>旅をもっと楽しむには</h3><p>異なる3つの物件駅に停まるたびにスタンプ達成！ 3000万円と、空きがあれば急行カードがもらえます。総資産が最下位なら指定席カードに変わります。黄色い駅ではさらに1枚、カードを購入できます。</p><p>自分の物件に再び停まると、購入額と同額で一度だけ改装できます。資産価値は2倍、年間収益は1.5倍です。</p><p>赤字で停車すると、安い物件から購入額の8割で自動売却します。借金が残っても続けられます。</p><h3>盤面の見方</h3><p>車掌を押すと資産、日付で履歴、目的地で賞金を確認できます。マップから全国の駅や地方を選べます。拡大すると色マスの駅名も表示されます。広島〜松山の白い破線は船で渡ります。照準ボタンで現在地に戻ります。</p>',primary('close','わかった'))
}
function setup(){
  const s=state
  const field=(title,key,labels,initial)=>'<label>'+title+'<select id="'+key+'">'+labels.map(([v,n])=>'<option value="'+v+'" '+(initial===v?'selected':'')+'>'+n+'</option>').join('')+'</select></label>'
  show('setup','新しいゲーム',
   field('遊ぶ年数','years',[[1,'1年（12ターン）'],[3,'3年（36ターン）'],[5,'5年（60ターン）'],[10,'10年（120ターン）']],s.years)+
   field('プレイヤー','humans',[[1,'1人 ＋ CPU 2人'],[2,'2人 ＋ CPU 1人'],[3,'3人で対戦']],s.humans)+
   field('CPUの強さ','level',[[0,'やさしい'],[1,'ふつう']],s.difficulty)+
   '<p class="muted">2〜3人の場合はこの画面で交代して遊びます。</p>'+(hasSave?'<p class="debt">開始すると今のセーブデータを上書きします。</p>':''),minor('cancel','キャンセル')+primary('start','東京から出発'),false)
}
function kiosk(){
  const p=here(),s=state
  if(s.shopped)return '<p class="gold">「'+cards[p.cards.at(-1)][0]+'」を購入しました！</p>'
  if(p.cards.length===6)return ''
  return '<h3>駅の売店　あと1枚買えます</h3>'+Object.entries(storePrices).map(([key,price])=>
    btn('shop:'+key,'<div>'+cards[key][0]+'<small>'+cards[key][1]+'</small></div><em>'+money(price)+'</em>','row',null,p.cash<price)).join('')
}
function celebrate(){
  if(reduced)return
  const party=document.createElement('div')
  party.className='party'
  for(let i=0;i<22;i++){
    const confetti=document.createElement('img')
    confetti.src=art(i%3?'coin':'flower')
    confetti.style.cssText='left:'+(i*37%100)+'%;animation-delay:'+(i*137%800)+'ms;animation-duration:'+(920+i*51%500)+'ms'
    party.append(confetti)
  }
  modal.append(party)
  setTimeout(()=>party.remove(),2400)
}
function landing(){
  const s=state,p=here(),n=nodes[p.pos],shop=n.shops.length>0
  const heading=s.won?img('flag')+p.pos+'に到着！':img(n.type)+label(p.pos)+(n.local?'':'駅')+(shop?'':' ・ '+types[n.type])
  const extra=shop?'<div class="wallet">'+face(p)+p.name+'　持ち金 '+money(p.cash)+'</div>'+shopRows(p.pos,true)+
   '<p class="muted">スタンプ '+p.stamps.length+' / 3　異なる3駅で賞金とカード</p>'+
   (destroyed(s,p.pos)?'':n.shops.some(i=>s.owners[i]===p.id&&!s.renewed[i]&&!s.bought.includes(i))?'<p class="muted">改装費は表示価格。資産価値2倍、収益1.5倍</p>':'')+
   '<p class="muted">'+(destroyed(s,p.pos)?'線路は通行可能です':monopoly(s,p.id,p.pos)?'独占達成！ この街の収益が2倍になりました':'3件独占で収益2倍 ・ 3月に決算')+'</p>':
   '<div class="wallet">'+face(p)+'持ち金　'+money(p.cash)+'</div>'+(n.type==='yellow'?kiosk():'')
  show('landed',heading,(n.local?'<p>'+townById[p.pos].pref+(n.street?' '+townById[p.pos].name:'')+'　次の急行は1マスで'+label(townById[p.pos].gateway.id)+'へ</p>':'')+(shop?'<div class="stationLayout">'+stationPhoto(p.pos)+'<div>':'')+s.report.map((m,i)=>'<p class="'+(!i?'event':'')+'">'+m+'</p>').join('')+extra+(shop?'</div></div>':''),
    primary('end',shop&&!destroyed(s,p.pos)?'買い物を終える':'次へ'),false)
}
function diceFace(value) {
  return '<span class="die d'+value+'">'+Array.from({length:9},(_,i)=>'<i class="'+([[4],[0,8],[0,4,8],[0,2,6,8],[0,2,4,6,8],[0,2,3,5,6,8]][value-1].includes(i)?'pip':'')+'"></i>').join('')+'</span>'
}
async function spin(){
  const s=state,fx=$('fx')
  if(s.duel){
    const hit=s.duel,a=s.players[hit.target],shield=hit.blocked||s.used==='guard'
    fx.innerHTML='<div class="cream callout clash '+(shield?'blocked':'')+'"><div class="versus">'+face(here())+(here()===a?'':icon('right')+face(a))+'</div><b>'+hit.title+'</b><div>'+hit.result+'</div></div>'
    cue(shield?'block':'strike')
    await new Promise(r=>setTimeout(r,Math.max(1000,1950/prefs.speed)))
    fx.innerHTML=''
  }
  if(s.used==='jet'){
    fx.innerHTML='<div class="cream callout">'+img('cards')+'空の旅！</div>'
    await wait(570)
  }else{
    if(!reduced&&s.used!=='choose')for(let i=0;i<8;i++){
      fx.innerHTML='<div class="spinning">'+s.dice.map(()=>diceFace(die())).join('')+'</div>'
      diceTick(i)
      await wait(65)
    }
    fx.innerHTML='<div class="rolled">'+s.dice.map(diceFace).join('')+'</div>'
    cue('tap')
    await wait(590)
  }
  fx.innerHTML=''
}
async function begin(key=null,value=null){
  if(busy||!roll(state,key,value))return
  hide()
  busy=true
  save()
  focusNode(here().pos)
  render()
  setRegion(townById[here().pos])
  if(state.launch)await summonSequence(state.launch)
  await spin()
  busy=false
  choose(orderedStops(state)[0])
}
async function travel(id){
  const s=state,route=options(s)[id]
  if(s.phase!=='choose'||!route)return
  busy=true
  inspecting=false
  selected=null
  focusNode(here().pos)
  render()
  await wait(135)
  for(let i=1;i<route.length;i++){
    cue('move')
    await ride(route[i-1],route[i],s.used==='jet')
    setRegion(townById[route[i]])
  }
  await finishArrival(id)
}
async function finishArrival(id,local=false){
  const s=state
  if(!arrive(s,id,local))throw Error('選択した経路が無効です')
  if(local){selected=null;inspecting=false;focusNode(id,true)}
  if(!here().human)cpuBuy(s)
  save()
  render()
  cue(s.won?'success':nodes[id].type==='red'&&s.used!=='safety'?'bad':nodes[id].type==='yellow'?'card':'cash')
  if(here().human){
    busy=false
    paintAction()
    landing()
    if(s.won)celebrate()
  }else await cpuReport()
}
async function cpuReport(){
  const s=state,p=here()
  const info=s.bought.map(i=>properties[i].name)
  $('fx').innerHTML='<div class="cream callout">'+stationPhoto(p.pos,true)+'<b>'+face(p)+p.name+'　'+label(p.pos)+(nodes[p.pos].local?'':'駅')+'</b>'+
   (s.report.filter(m=>m.length<28||s.won).slice(0,3).join('<br>')||'停車しました')+(info.length?'<small>購入　'+info.join('・')+'</small>':s.shopped?'<small>購入　'+cards[p.cards.at(-1)][0]+'</small>':'')+'</div>'
  await wait(s.won?2350:1160)
  $('fx').innerHTML=''
  advance()
}
function advance(){
  hide()
  finishTurn(state)
  save()
  turn()
}
async function turn(){
  const s=state,p=here()
  selected=null
  inspecting=false
  if(s.phase!=='final')setRegion(townById[p.pos])
  busy=!p.human&&['ready','choose','landed'].includes(s.phase)
  focusNode(p.pos,true)
  if(s.phase==='choose'&&p.human)choose(orderedStops(s)[0])
  else render()
  if(s.phase==='accounts'){cue('success');score(false,true);return}
  if(s.phase==='final'){cue('finish');score(true);celebrate();return}
  if(p.human){
    if(s.phase==='ready'&&p.slow&&s.humans===1)toast(p.slow+'の赤信号！ カード禁止・出目は1か2')
    if(s.phase==='landed')landing()
    else if(s.phase==='ready'&&s.humans>1){
      show('pass',face(p)+p.name+'の番です','<p>'+year(s)+'年目 '+month(s)+'月　目的地は'+s.goal+'</p>'+(p.slow?'<p class="event">赤信号！ カード禁止・出目は1か2</p>':''),primary('pass','交代して出発'),false)
    }
    return
  }
  if(s.phase==='landed'){await cpuReport();return}
  await wait(400)
  if(s.phase==='ready'){cpuRoll(s);save();focusNode(p.pos,true);render()}
  paintAction()
  await spin()
  await travel(orderedStops(s,true)[0])
}
function closePanel(){
  if(popup==='fullPhoto')return photoBack(modal.querySelector('[data-act^="photoBack:"]').dataset.act.split(':')[1])
  if(modal.dataset.fixed==='yes')return
  hide()
  if(!filmMode&&state.phase==='final')score(true)
}
function operate(action){
  const [key,arg,other]=action.split(':'),s=state
  unlock()
  if(key.startsWith('tour')){
    if(!busy||!$('tour').hidden)tour.act(key,arg)
    return
  }
  if(key==='sound'){
    prefs.sound=!prefs.sound;save()
    if(filmMode)filmSound()
    else paintHud()
    if(popup==='settings')settings()
    if(prefs.sound){musicFor(theme);cue('card')}
    else stopSounds()
    return
  }
  if(busy)return
  if(key==='listen'){
    prefs.sound=true;save();paintHud();cue('success')
    if(!backing&&prefs.music){musicFor('board');modal.querySelector('[data-act="music"]').textContent='オン'}
    modal.querySelector('[data-act="sound"]').textContent='オン'
    return
  }
  cue('tap')
  switch(key){
    case 'continue':enterBoard();break
    case 'opening':playFilm();break
    case 'ending':playFilm(true);break
    case 'title':titleScreen();break
    case 'skip':afterFilm?.();break
    case 'photo':viewPhoto(arg);break
    case 'photoBack':photoBack(arg);break
    case 'close':closePanel();break
    case 'dice':begin();break
    case 'summon':summonList();break
    case 'cityTarget':summonConfirm(arg);break
    case 'launch':begin('daibutsu',arg);break
    case 'cards':cardMenu();break
    case 'card':confirmCard(arg);break
    case 'aim':confirmTarget(arg,Number(other));break
    case 'strike':begin(arg,Number(other));break
    case 'use':begin(arg);break
    case 'number':begin('choose',Number(arg));break
    case 'prev':cycle(-1);break
    case 'next':cycle(1);break
    case 'select':hide();choose(arg);break
    case 'list':stopsList();break
    case 'move':travel(selected);break
    case 'end':advance();break
    case 'pass':hide();break
    case 'stop':
      if(isChoosing()&&Object.hasOwn(options(s),arg)){
        if(arg===selected&&nodes[arg].shops.length)station(arg)
        else choose(arg)
      }
      else station(arg)
      break
    case 'renew':
      if(renovate(s,Number(arg))){save();paintHud();landing();cue('cash')}
      break
    case 'shop':
      if(shopCard(s,arg)){save();paintHud();landing();cue('card')}
      break
    case 'buy':
      if(buy(s,Number(arg))){save();paintHud();landing();cue('cash')}
      break
    case 'map':mapMenu();break
    case 'sources':mapSources();break
    case 'area':hide();viewArea(Number(arg));break
    case 'player':assetMenu(Number(arg));break
    case 'goal':station(s.goal,true);break
    case 'locate':
      hide();inspecting=true;zoom=1.4;centerMap(nodes[arg]);render();break
    case 'plus':zoomBy(1.22);break
    case 'minus':zoomBy(1/1.22);break
    case 'return':case 'home':
      inspecting=false;focusNode(here().pos,true);render();break
    case 'guide':guide();break
    case 'ranking':score();break
    case 'review':
      show('review','成績の詳細',rank(s).map(p=>'<h3>'+p.name+'　'+money(worth(s,p))+'</h3><p>持ち金 '+money(p.cash)+' ／ 決算収益 '+money(dividend(s,p))+'</p><p>'+(portfolio(s,p).map(b=>b.name).join('、')||'所有物件なし')+'</p>').join(''),primary('close','最終結果へ'));break
    case 'calendar':calendar();break
    case 'settings':settings();break
    case 'previewMusic':
      if(theme==='board'&&prefs.music&&prefs.sound)musicFor('')
      else {prefs.music=true;prefs.sound=true;musicFor('board');save()}
      filmSound();break
    case 'music':prefs.music=!(prefs.music&&prefs.sound);if(prefs.music)prefs.sound=true;musicFor('board');save();paintHud();settings();break
    case 'speed':prefs.speed=prefs.speed===1?2:prefs.speed===2?5:1;save();settings();break
    case 'newyear':hide();closeYear(s);save();if(s.phase==='final')playFilm(true);else turn();break
    case 'setup':if(filmMode==='titleScene'&&!backing){musicFor('board');filmSound()}setup();break
    case 'cancel':hide();if(filmMode)titleScreen();else if(s.phase==='final')score(true);else settings();break
    case 'start':
      state=createGame(+$('years').value,+$('humans').value,+$('level').value)
      hide();filmMode='';save();playFilm();break
  }
}
document.addEventListener('click',e=>{
  if(moved){moved=false;return}
  const button=e.target.closest('[data-act]')
  if(button&&!button.disabled)operate(button.dataset.act)
  else if(e.target===modal){
    const r=modal.getBoundingClientRect()
    if(e.clientX<r.left||e.clientX>r.right||e.clientY<r.top||e.clientY>r.bottom)closePanel()
  }
})
modal.addEventListener('cancel',e=>{e.preventDefault();closePanel()})
document.addEventListener('keydown',e=>{
  if(!$('tour').hidden)return
  if(e.target.closest('.atlasCity')&&['Enter',' '].includes(e.key)){
    e.preventDefault();operate(e.target.closest('.atlasCity').dataset.act);return
  }
  if(busy||modal.open||e.repeat)return
  if(filmMode){if(e.key==='Escape')afterFilm?.();return}
  if(e.code==='Space'&&document.activeElement===document.body&&here().human&&state.phase==='ready'&&!inspecting){e.preventDefault();operate('dice');return}
  if(isChoosing()&&['ArrowRight','ArrowLeft'].includes(e.key)){
    e.preventDefault();cycle(e.key==='ArrowLeft'?-1:1)
  }
})
let viewW=innerWidth,viewH=innerHeight
window.addEventListener('resize',()=>{
  if(filmMode)return
  if(!inspecting)focusNode(selected||here().pos)
  else centerMap({x:(viewW*.5-panX)/sx,y:(viewH*.46-panY)/sy})
  viewW=innerWidth;viewH=innerHeight
})
document.addEventListener('pointerdown',e=>{
  moved=false
  if(!busy&&board.contains(e.target))drag=[e.clientX,e.clientY,panX,panY]
})
window.addEventListener('pointermove',e=>{
  if(!drag||busy)return
  const dx=e.clientX-drag[0],dy=e.clientY-drag[1]
  if(!moved&&Math.hypot(dx,dy)<6)return
  moved=true
  panX=drag[2]+dx;panY=drag[3]+dy;camera()
})
for(const k of ['pointerup','pointercancel','blur'])window.addEventListener(k,()=>drag=null)
$('field').addEventListener('wheel',e=>{
  if(busy||e.ctrlKey)return
  e.preventDefault();zoomBy(e.deltaY<0?1.1:1/1.1,e.clientX,e.clientY)
},{passive:false})
document.addEventListener('input',e=>{
  if(e.target.id!=='bgm')return
  prefs.bgm=Number(e.target.value)
  if(!backing){
    prefs.music=prefs.sound=true
    musicFor('board');paintHud()
    modal.querySelector('[data-act="music"]').textContent='オン'
    modal.querySelector('[data-act="sound"]').textContent='オン'
  }
  mixMusic();save()
})
document.addEventListener('change',e=>{
  if(e.target.id==='track'){
    prefs.track=e.target.value
    prefs.music=prefs.sound=true
    musicFor('board');save();paintHud();settings()
  }
  if(e.target.id==='sfx'){
    prefs.sfx=Number(e.target.value)
    operate('listen')
  }
})
titleScreen()
tour.preload()
