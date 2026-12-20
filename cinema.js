// Playback stays outside the turn state machine. Skips and replays never apply a turn twice.
let filmTimer,filmMode='',afterFilm=null
function stationPhoto(id,small=false){
  const photo=photos[id]
  if(!photo)return ''
  return '<figure class="railPhoto">'+(small?img(photo.image):btn('photo:'+id,img(photo.image)+'<span>写真を拡大</span>','enlarge',id+'駅の写真を拡大'))+
    '<figcaption>'+photo.year+'年　撮影 '+photo.author+' ・ '+photo.license+'</figcaption></figure>'
}
function viewPhoto(id){
  const src=photos[id],previous=popup
  show('fullPhoto',id+'駅',img(src.image,'actual')+
    '<p>'+src.year+'年　撮影　'+src.author+'</p><p class="muted"><a target="_blank" rel="noopener noreferrer" href="'+src.source+'">'+src.title+
    '</a>（Wikimedia Commons）<br><a target="_blank" rel="noopener noreferrer" href="'+src.link+'">'+src.license+
    '</a> ・ 縮小、WebP変換</p>',primary('photoBack:'+id,'戻る'),false)
  modal.dataset.back=previous
}
function photoBack(id){
  if(modal.dataset.back==='landed')landing()
  else station(id,modal.dataset.back==='goalInfo')
}
function stage(end=false){
  const stage=$('cinema')
  $('game').hidden=true
  stage.hidden=false
  stage.className=filmMode
  stage.style.backgroundImage='url('+art(end?'sunset':'opening')+')'
  stage.innerHTML='<div class="sparkles" aria-hidden="true">'+Array.from({length:18},(_,i)=>
    '<i style="left:'+i*53%99+'%;top:'+i*37%59+'%;animation-delay:-'+(i*251%2300)+'ms"></i>').join('')+
    '</div><div class="express">'+img('express')+'<i></i><i></i><i></i><i></i></div>'+
    '<div id="filmText" aria-live="polite"></div><div id="filmActions"></div><div id="filmSound"></div>'
  filmSound()
}
function filmSound(){
  $('filmSound').innerHTML=(filmMode==='titleScene'?btn('previewMusic',theme==='board'&&prefs.music&&prefs.sound?'♪ 音楽を止める':'♪ 音楽を聴く','minor'):'')+circle('sound',prefs.sound?'sound':'muted',prefs.sound?'音をオフ':'音をオン')
}
function titleScreen(){
  hide()
  clearTimeout(filmTimer)
  filmMode='titleScene'
  musicFor('')
  stage()
  regionTrack='rail'
  $('filmText').innerHTML='<h1><img src="'+art('logo')+'" alt="にっぽん！レール日和"></h1>'
  $('filmActions').innerHTML=(hasSave?primary('continue',state.phase==='final'?'前回の結果':'つづきから')+minor('setup','新しく遊ぶ'):primary('setup','はじめる'))+btn('tourStart',img('ride-bus')+'全国ひとり旅','minor tourStart')+minor('guide','遊び方')
}
function enterBoard(){
  clearTimeout(filmTimer)
  afterFilm=null
  filmMode=''
  $('cinema').hidden=true
  $('cinema').replaceChildren()
  $('game').hidden=false
  regionTrack='bgm'+townById[here().pos].region
  musicFor(state.phase==='final'?'':'board')
  turn()
}
function playFilm(end=false){
  hide()
  const s=state,first=rank(s)[0]
  const winners=s.players.filter(p=>worth(s,p)===worth(s,first))
  const route=['東京',...new Set((s.journey||[]).filter(j=>j.player===0&&j.id!=='東京').map(j=>j.id))]
  const towns=route.length>5?[...route.slice(0,2),'…',...route.slice(-2)]:route
  const captions=end?[
    [winners.map(face).join(''),winners.map(a=>a.name).join('・')+'の優勝！','総資産　'+money(worth(s,first))],
    [s.players[0].name+'の旅の記録',towns.join('　'),s.players[0].wins+'回の一番乗り　'+portfolio(s,s.players[0]).length+'件の物件'],
    ['乗務員',s.players.map(face).join(''),'しば駅長　うさぎ車掌　みけ機関士'],
    ['にっぽん！レール日和','ご乗車ありがとうございました','また、次の春に。']
  ]:[
    ['4月　東京駅','春風に乗って、出発！','最初の目的地は京都駅'],
    ['目指すは日本一の鉄道会社','街を巡り、物件を集めよう','勝負は'+s.years+'年後の決算で決まる'],
    ['東京発　京都ゆき','まもなく発車します！','']
  ]
  const duration=end?4100:2900
  filmMode=end?'ending':'opening'
  stage(end)
  musicFor(filmMode)
  $('filmActions').innerHTML=minor('skip',end?'結果を見る':'スキップ')
  afterFilm=enterBoard
  let index=0
  function frame(){
    if(index===captions.length){enterBoard();return}
    const [top,main,bottom]=captions[index++]
    $('filmText').innerHTML='<div class="caption"><div>'+top+'</div><strong>'+main+'</strong><div>'+bottom+'</div></div>'
    filmTimer=setTimeout(frame,duration)
  }
  frame()
}
