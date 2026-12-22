module Rail3D.Game

open System
open System.IO
open System.Collections.Generic
open Raylib_cs
open Rail3D.Transit
open Rail3D.Scene
open Rail3D.Journey
open Rail3D.View
open Rail3D.Atlas

let control (b:CBool):bool=CBool.op_Implicit b
let key k=control(R.IsKeyPressed k)
type Screen=Theater|MapView|World|Sights|ListStops of string*int[]|Info|RouteList
type Game(net:Network,trip:Trip,view:View,hud:Hud,audio:Audio.Audio,testing)=
    let cinema=Cinema.Player(hud,trip,audio,testing)
    let atlas=WorldMap.AtlasPanel(net,trip,hud,importAudio=(fun (music,effects,track)->
        audio.Prefs.Music<-music
        audio.Prefs.Effects<-effects
        audio.Prefs.Track<-track
        audio.Store()
        not audio.Failed))
    let mutable toast=0.
    let mutable message=""
    let announce text=toast<-3.;message<-text
    let togglePhoto()=announce "F4 で操作表示を戻す"
    let table=Rail3D.Board.Table(net,trip,view,hud,testing)
    let mutable screen=World
    let mutable offset=0
    let mutable stats=false
    let mutable photo=false
    let mutable quit=false
    let select i=
        if not trip.Active then
            screen<-World
            trip.Select i
            view.Home()
    let openList title points=
        offset<-0
        screen<-ListStops(title,points)
    let find()=
        match PlaceSearch.find net trip with
        | PlaceSearch.Cancel->()
        | PlaceSearch.Destination i->select i
        | PlaceSearch.All(q,items)->openList ("検索　"+q) items
    let nearby()=
        let c=net.Places[trip.Here].Town
        let a=net.Stops c |> Seq.sortBy(fun i->distance trip.XY net.Places[i].XY) |> Seq.toArray
        openList ((net.City trip.Here).Name+"　駅・バス停・町丁目") a
    let connected()=
        let linked=net.Links trip.Here |> Seq.filter(fun e -> e.Kind=0) |> Seq.map(fun e ->other e trip.Here) |> Seq.distinct |> Seq.toArray
        if linked.Length>0 then openList "このバス停からの路線" linked
        else
            let stops=net.Near(trip.XY,6000.) |> Array.filter(fun i->net.Links i |> Seq.exists(fun e->e.Kind=0))
            openList "路線バスに乗れる最寄りの停留所" stops
    let close()=screen<-World
    let progress()=
        if trip.Active then trip.Pause() elif trip.Ready then trip.Go() else nearby()
    let duel=view.Duel
    let endDuel()=
        if table.Active then table.ResolveDuel()
        duel.Stop()
    let canSkip()=not table.Active || duel.Age>=32.15f || (duel.Decided && duel.Age>=22.5f)
    let attribution()=
        let a="国土地理院 最適化ベクトルタイル・国土交通省 国土数値情報・PLATEAU 加工"
        let y=float32(R.GetScreenHeight())-20.f
        hud.Panel(4.f,y,int(hud.Measure(a,12.f))+18,20,Color(12,29,48,218),0.7f)
        hud.Text(a,13.f,y+4.f,12.f,white)
    let notices()=
        if toast>0. then
            let x=float32(R.GetScreenWidth())*0.5f
            let w=int(hud.Measure(message,17.f))+38
            hud.Panel(x-float32 w/2.f,169.f,w,36,ink,0.8f)
            hud.Center(message,x,187.f,17.f,white)
    let matsue()=
        let station=net.Find("島根県","松江市","松江駅",1)
        if trip.CanWarp station || (net.Places[trip.Here].Name="松江駅" && (net.City trip.Here).Name="松江市") then
            close()
            trip.Position station
            select(net.Find("島根県","松江市","国宝松江城大手前",1))
        else select station
    member _.Cinema=cinema
    member _.Quit=quit
    member _.Screen=screen
    member _.Nearby()=nearby()
    member _.Table=table
    member _.Photo()=photo<-not photo
    member _.Update(dt)=
        toast<-max 0. (toast-dt)
        if cinema.Active then cinema.Update dt
        elif duel.Active then
            duel.Tick dt
            if duel.Mode="versus" then
                if key KeyboardKey.A then duel.Hit 0
                if key KeyboardKey.L then duel.Hit 1
            elif duel.Mode<>"watch" && (key KeyboardKey.Space || control(R.IsMouseButtonPressed MouseButton.Left)) then
                duel.Hit(if duel.Mode="attack" then 0 else 1)
            if duel.Age>=Duel.length || (duel.Decided && duel.Age>=23.85f) || (canSkip() && key KeyboardKey.Escape) then endDuel()
        elif view.Fourth.Active then
            if key KeyboardKey.Escape then view.Fourth.Stop()
            else
                if view.Fourth.Tour>=0 && key KeyboardKey.Space then view.Fourth.NextCamera()
                if view.Fourth.Tour>=0 && key KeyboardKey.F4 then photo<-not photo;togglePhoto()
                view.Fourth.Tick dt
        elif view.Strike.Active then
            if key KeyboardKey.Escape then view.Strike.Stop() else view.Strike.Tick dt
        elif table.Active then table.Update dt
        elif screen=MapView then () else
        if key KeyboardKey.F3 then stats<-not stats
        if screen=World && key KeyboardKey.F4 then photo<-not photo;togglePhoto()
        if key KeyboardKey.Escape then
            if photo then photo<-false
            elif screen<>World then close()
            elif trip.Ready then trip.Cancel()
            else screen<-Info
        if screen=World then
            view.Input()
            if key KeyboardKey.Space then progress()
            if key KeyboardKey.B && not trip.Active then connected()
            if key KeyboardKey.F && not trip.Active then find()
            if key KeyboardKey.Home then view.Home()
            if key KeyboardKey.F5 then view.Follow()
            let before=trip.Events
            trip.Update(dt)
            if trip.Events<>before && trip.Reward<>"" then announce trip.Reward
    member _.Draw()=
        if cinema.Active then cinema.Draw(close,(fun ()->close();table.Open()),(fun ()->trip.Save();quit<-true))
        elif duel.Active then
            hud.Begin()
            let t=duel.Age
            let w,h=R.GetScreenWidth(),R.GetScreenHeight()
            let mid,foot=float32 w/2.f,float32 h
            let night=rgb 0x101425
            let ice=rgb 0x67e6ff
            let amber=rgb 0xffbb52
            let finished=t>=32.15f || duel.Decided
            let watch=duel.Mode="watch"
            let paired=duel.Mode="versus"
            let accent=if duel.Mode="attack" then amber else ice
            let label=if paired then "大仏  A    /    四号  L" elif duel.Mode="attack" then "飛天大仏　SPACE / クリック" else "筑嶺四号　SPACE / クリック"
            R.DrawRectangle(0,0,w,53,night)
            R.DrawRectangle(0,h-77,w,77,night)
            hud.Text("遭 遇 戦",24.f,13.f,25.f,amber)
            hud.Text(hud.Fit(duel.Name+" 上空",18.f,mid-360.f),146.f,16.f,18.f,white)
            hud.Center("飛天大仏",mid-142.f,26.f,21.f,amber)
            hud.Center("筑嶺四号",mid+142.f,26.f,21.f,ice)
            for j in 0..2 do
                let x=int mid+(j-1)*42
                let col=if t<Duel.beats[j]+Duel.window then rgb 0x465168 elif paired && duel.Score(j,0)=duel.Score(j,1) then cream elif duel.Defended j then ice else amber
                R.DrawCircle(x,26,11.f,col)
                R.DrawCircle(x,26,6.f,night)
            if canSkip() then hud.Button((if table.Active then "結果を確定" else "終了"),float32 w-121.f,7.f,102,37,ink,white,endDuel)
            let j=if t<15.f then 0 elif t<24.f then 1 else 2
            let d=t-Duel.beats[j]
            let title=
                if t<3.f then "奈良発　飛天大仏　上空に進入"
                elif t<6.f then "つくば発　筑嶺四号　迎撃位置に到達"
                elif t<9.f then "飛天大仏   対   筑嶺四号"
                elif t<15.f then "第一合　　分離式・連結鉄拳"
                elif t<24.f then "第二合　　回転掘削盾　対　金剛光線"
                elif t<34.5f then "第三合　　主機関、限界出力"
                elif t<36.f then (if duel.Saved then "筑嶺四号　排除軌道に移行" else "飛天大仏　地上照射開始")
                else (if duel.Saved then "迎撃成功　　全物件の営業を継続" else "迎撃失敗　　全物件の営業を停止")
            if t>=6.f && t<8.85f then
                let size=min 62.f (mid*0.084f)
                let y=foot*0.819f
                for x in [-3.f;0.f;3.f] do
                    for offset in [-3.f;0.f;3.f] do hud.Center(title,mid+x,y+offset,size,night)
                hud.Center(title,mid,y,size,cream)
            if not watch && d>= -2.55f && d<Duel.window then
                let x=int mid-278
                let threshold=duel.Threshold j
                let width=if paired then 24 else max 1 (int(278.f*abs(Duel.needle j (float32(100-threshold+(if duel.Mode="attack" then 0 else 1))/300.f))))
                R.DrawRectangle(x,h-41,556,12,rgb 0x404961)
                R.DrawRectangle(int mid-width,h-41,width*2,12,accent)
                R.DrawRectangle(int mid-1,h-47,2,24,white)
                let ready=abs d<=Duel.window
                R.DrawRectangle(int mid+int(Duel.needle j d*275.f)-3,h-49,6,28,(if ready then white else muted))
                if paired then
                    for side in 0..1 do
                        let v=duel.Score(j,side)
                        let tag=if side=0 then "大仏 A" else "四号 L"
                        hud.Center(tag+(if v<0 then "　待機" else "　入力済"),mid+(if side=0 then -158.f else 158.f),foot-60.f,18.f,(if v<0 then white elif side=0 then amber else ice))
                else
                    let locked=duel.Score(j,if duel.Mode="attack" then 0 else 1)>=0
                    let help=if locked then "入力済み" elif not ready then label+"　準備" else label+sprintf "　中央を狙う　相手 %d点" threshold
                    hud.Center(help,mid,foot-60.f,19.f,white)
            elif not watch && d>=Duel.window && d<2.85f then
                let a,b=duel.Score(j,0),duel.Score(j,1)
                let outcome=if duel.Decided then (if duel.Saved then "迎撃成功　2勝" else "突破　2勝") elif paired && a=b then "引き分け" elif duel.Defended j then "防衛" else "突破"
                hud.Center(sprintf "大仏  %d　 対　 %d  四号　　%s" a b outcome,mid,foot-45.f,24.f,(if duel.Defended j then ice else amber))
            else
                let text=
                    if t>=6.f && t<8.85f then (if watch then "特別運行　　両雄、上り線にて" else label+"　　中央で押す　／　3回中2本で勝利")
                    elif paired && t<6.f then label+"　　勝数が同じ場合は合計点で判定"
                    elif not watch && t<6.f then label+"　　中央で一度押す　／　同点は四号の勝ち"
                    else title
                hud.Center(text,mid,foot-46.f,24.f,(if finished && duel.Saved then ice else cream))
            hud.Text("国土地理院・国土数値情報・PLATEAU 加工",13.f,foot-21.f,12.f,rgb 0xabb7cf)
            let note=if watch then "試写　／　街への影響なし" elif not table.Active then "演習　／　街への影響なし" else "対戦　／　自動保存"
            hud.Text(note,float32 w-207.f,foot-23.f,14.f,white)
            R.DrawRectangle(0,h-4,int(float32 w*t/Duel.length),4,(if t<24.f then amber else ice))
            hud.Finish()
        elif view.Fourth.Active then
            hud.Begin()
            let f=view.Fourth
            let w,h=R.GetScreenWidth(),R.GetScreenHeight()
            let ww,hh=float32 w,float32 h
            let t=f.Age
            let band=rgb 0x071423
            let cyan=rgb 0x66ebff
            if f.Tour>=0 then
                if not photo then
                    hud.Panel(21.f,19.f,445,112,band,0.23f)
                    let notes=[|"地下278 m。発進時、主昇降機が床ごと上昇します。";"光学測量機から新線の中心線を計算しています。";"拘束の開放順は肩部、前腕部、脚部です。";"つくば公園通りの地下を地上まで貫いています。";"資材列車と職員用の通勤列車が共用します。";"地上の電力需要には研究棟の分も含まれます。";"地下鉄は発令後も職員の退避輸送を続けます。";"規定の三回転で発進時の動力を蓄えます。"|]
                    hud.Text(notes[f.Tour],38.f,90.f,15.f,cream)
                    hud.Text("第四学群　地下施設見学",38.f,28.f,19.f,cyan)
                    hud.Text([|"中央格納庫";"頭部制御系";"拘束装置";"昇降路";"地下鉄高架線";"地下研究棟・居住区";"地下鉄に並走";"主ゼンマイ巻上機"|][f.Tour],38.f,54.f,24.f,white)
                    hud.Button("地上へ",ww-142.f,22.f,119,43,ink,white,f.Stop)
                    hud.Button("次の視点",ww-191.f,hh-76.f,165,51,teal,white,f.NextCamera)
                    hud.Panel(21.f,hh-76.f,496,51,band,0.23f)
                    hud.Text("右ドラッグで回転　ホイールで拡大　F4で表示切替",36.f,hh-60.f,17.f,white)
            else
                let id,name,msg=
                    if t<3.f then "01","つくばセンター広場","つくばエクスプレス　全線運転見合わせ"
                    elif t<4.61f then "02","地下研究棟・居住区","第四学群、地上展開を開始します。"
                    elif t<6.f then "02","地下 278 m　中央格納庫","第四学群、地上展開を開始します。"
                    elif t<7.24f then "03","主ゼンマイ巻上機","主ゼンマイ　規定の三回転まで巻き上げます。"
                    elif t<9.f then "03","主電源投入","主ゼンマイ　規定の三回転まで巻き上げます。"
                    elif t<10.1f then "04","第一種安全装置","肩部、前腕部、脚部の順に拘束を解除"
                    elif t<12.f then "04","拘束解除","全研究機関は、所定の位置まで退避してください。"
                    elif t<13.9f then "05","つくば公園通り","全研究機関は、所定の位置まで退避してください。"
                    elif t<16.f then "05","つくば公園通り","地上隔壁　開放"
                    elif t<20.7f then "06","中央昇降機",sprintf "地表まで　%d m" (int(278.f*(1.f-Spectacle.ease 14.f 20.5f t)))
                    elif t<24.5f then "07","軌道建設用人型重機","筑嶺四号、発進！"
                    elif t<28.5f then "08","自律航行","目的地　"+f.Target+"駅"
                    elif t<33.f then "09","軌道敷設中",sprintf "工事進捗　%3d ％" (int((t-28.5f)/4.5f*100.f))
                    else "10","新線開通",f.Target+"駅への直通運転を開始します"
                R.DrawRectangle(0,0,w,53,band)
                R.DrawRectangle(0,h-64,w,64,band)
                R.DrawRectangle(18,14,5,24,cyan)
                hud.Text("第四学群   /   "+id,35.f,13.f,23.f,cyan)
                hud.Text(name,268.f,14.f,21.f,cream)
                hud.Button("スキップ",ww-148.f,7.f,128,39,ink,white,f.Stop)
                hud.Center(msg,ww*0.5f,hh-35.f,25.f,(if t>=20.7f then gold else white))
                if t>20.97f && t<23.55f then
                    let x=ww*0.78f+290.f*(1.f-Spectacle.ease 20.97f 21.2f t)
                    let y=hh*0.68f
                    let fs=min 63.f (ww*0.049f)
                    for i in [-2.f;0.f;2.f] do
                        for j in [-2.f;0.f;2.f] do hud.Center("軌 道 建 設 重 機",x+i,y-48.f+j,20.f,ink)
                    hud.Center("軌 道 建 設 重 機",x,y-48.f,20.f,cream)
                    for i in [-4.f;0.f;4.f] do
                        for j in [-4.f;0.f;4.f] do hud.Center("筑嶺四号",x+i,y+j,fs,band)
                    hud.Center("筑嶺四号",x,y+2.f,fs,orange)
                    hud.Center("筑嶺四号",x,y-2.f,fs,gold)
                R.DrawRectangle(0,h-4,int(ww*t/Fourth.duration),4,cyan)
            if f.Tour>=0 then notices();attribution() else hud.Text("国土地理院・国土数値情報・PLATEAU 加工",12.f,hh-19.f,12.f,cream)
            hud.Finish()
        elif view.Strike.Active then
            let strike=view.Strike
            let t=strike.Age
            let w,h=R.GetScreenWidth(),R.GetScreenHeight()
            let ww,hh=float32 w,float32 h
            let title,caption=
                if t<4.16667f then "奈良　東大寺大仏殿","飛天大仏　起動"
                elif t<10.f then "奈良  →  "+clip 19 strike.Name,sprintf "飛行中　約 %.0f km" (strike.Km*float(1.f-Spectacle.ease 4.16667f 10.f t))
                elif t<13.35f then "目標　"+clip 17 strike.Name,"法輪　出力上昇"
                elif t<15.9f then "飛天大仏","金剛光線　発射！"
                else clip 18 strike.Name,(if table.Active then "全物件が消滅" else "試写　街は元に戻ります")
            hud.Begin()
            let band=rgb 0x091829
            R.DrawRectangle(0,0,w,53,band)
            R.DrawRectangle(0,h-65,w,65,band)
            hud.Text((if t>=13.f && t<16.f then "必 殺" else "飛天大仏"),31.f,12.f,25.f,gold)
            hud.Text(title,195.f,14.f,22.f,white)
            hud.Center(caption,ww/2.f,hh-34.f,28.f,(if t>=13.f then gold else white))
            if t<3.16f then
                hud.Text("天翔ける金剛神",ww-212.f,hh-41.f,19.f,gold)
            if (t>=1.66f && t<3.996f) || (t>=13.32f && t<14.85f) then
                let fire=t>=13.f
                let k=if fire then t-13.32f else t-1.66f
                let s=if fire then "金 剛 光 線" else "飛 天 大 仏"
                let scale=Spectacle.ease 0.f 0.11f k
                let xx=ww*0.77f+270.f*(1.f-scale)
                let yy=hh*0.676f
                let size=min 59.f (ww*0.043f)*(1.f+0.07f*exp(-k*3.f))
                for ox in [-4.f;0.f;4.f] do
                    for oy in [-4.f;0.f;4.f] do hud.Center(s,xx+ox,yy+oy,size,band)
                hud.Center(s,xx,yy+2.f,size,rgb 0xb52812)
                hud.Center(s,xx,yy-2.f,size,gold)
            hud.Button("スキップ",ww-145.f,7.f,126,39,ink,white,strike.Stop)
            hud.Text("国土地理院・国土数値情報・PLATEAU 加工",16.f,hh-27.f,12.f,cream)
            R.DrawRectangle(0,h-4,int(ww*t/Spectacle.duration),4,gold)
            hud.Finish()
        elif table.Active then
            table.Draw()
            match table.PhotoRequest,table.EndingRequest with
            | Some i,_->table.PhotoRequest<-None;cinema.Photo i
            | _,Some name->table.EndingRequest<-None;cinema.End(name,table.EndingJourney)
            | _->()
        elif photo && screen=World then
            attribution()
            notices()
        elif screen=MapView then
            hud.Begin()
            atlas.Draw(close,select,find)
            hud.Finish()
        else
        hud.Begin()
        let w,h= float32(R.GetScreenWidth()),float32(R.GetScreenHeight())
        let here=trip.Here
        let town=net.City here
        let text=net.Places[here]
        let title=textLabel net here
        let action s x y ww color ink cb=hud.Button(s,x,y,ww,43,color,ink,cb)
        let normal s x y ww cb=action s x y ww cream ink cb
        hud.Accept (screen=World && not trip.Active && not(control(R.IsKeyDown KeyboardKey.LeftShift)))
        if view.Sight<0 then view.Labels(hud,select)
        hud.Accept ((screen=World))
        hud.Card(19.f,18.f,343,76)
        hud.Image("logo",25.f,23.f,103,63)
        hud.Text(hud.Fit(title,17.f,216.f),136.f,27.f,17.f,teal)
        hud.Text(hud.Fit(text.Name,25.f,216.f),135.f,50.f,25.f,ink)
        let right=w-19.f
        normal (if trip.Sound then "BGM "+audio.Title else "消音中") (right-286.f) 20.f 179 trip.ToggleSound
        normal "メニュー" (right-98.f) 20.f 98 (fun ()->screen<-Info)
        if not trip.Active then
            action "3Dすごろく" 19.f 106.f 161 gold ink table.Open
            action "シアター" 188.f 106.f 174 ink white (fun ()->screen<-Theater)
            if not trip.Ready && text.Name="松江駅" && town.Name="松江市" && (text.Kind=0 || text.Kind=1) then
                action "松江城へバス旅" 19.f 158.f 215 teal white matsue
            action "全国地図" (right-286.f) 74.f 135 ink white (fun ()->screen<-MapView)
            action "街なか" (right-142.f) 74.f 142 teal white nearby
        if view.Sight>=0 then
            let name,_,_,_,_=landmarks[view.Sight]
            hud.Panel(w/2.f-133.f,22.f,266,42,ink,0.64f)
            hud.Center(name,w/2.f,42.f,24.f,white)
        if trip.Active || view.Sight>=0 || view.Following || float32(R.GetMouseX())>w-112.f then
            action (if view.Following then "俯瞰" else "追尾") (right-75.f) (h*0.46f+110.f) 75 ink white view.Follow
            let cy=h*0.46f
            normal "＋" (right-50.f) (cy-55.f) 50 (fun ()->view.Scale 0.76f)
            normal "−" (right-50.f) cy 50 (fun ()->view.Scale 1.28f)
            normal "戻る" (right-60.f) (cy+55.f) 60 view.Home
        else
            hud.Panel(w-43.f,h*0.46f,43,78,Color(12,29,48,179),0.5f)
            for i,c in Array.indexed [|"視";"点";"‹"|] do hud.Center(c,w-20.f,h*0.46f+17.f+float32 i*21.f,17.f,white)
        let y=h-130.f
        let left=max 15.f ((w-1100.f)/2.f)
        let bottomW=int(w-2.f*left)
        hud.Card(left,y,bottomW,110)
        let r=left+float32 bottomW
        if not trip.Ready then
            let icon=[|"ride-bus";"ride-rail";"face0";"flag";"ride-ship";"ride-air"|][trip.Model]
            hud.Image(icon,left+9.f,y+8.f,92,92)
            hud.Text((if trip.Notice="" then "現在地    " else "到着！    ")+title,left+111.f,y+14.f,17.f,muted)
            hud.Text(hud.Fit(text.Name,29.f,r-left-562.f),left+109.f,y+39.f,29.f,ink)
            hud.Text(sprintf "%s   ・   訪問 %d 地点   /   %s" kinds[text.Kind] trip.Visited.Count (km trip.Meters),left+110.f,y+76.f,16.f,teal)
            hud.Button("サイコロ",r-437.f,y+25.f,119,56,gold,ink,trip.Dice)
            hud.Button("バス路線",r-308.f,y+25.f,130,56,teal,white,connected)
            hud.Button("行き先を探す",r-168.f,y+25.f,155,56,orange,white,find)
        else
            let i=trip.Index
            let leg=trip.Path[i]
            let e=leg.Track
            let op,line=net.Service e
            let icon=[|"ride-bus";"ride-rail";"face0";"ride-ship";"ride-air";"flag"|][e.Kind]
            hud.Image(icon,left+13.f,y+13.f,83,83)
            let label=sprintf "%s    %d / %d    %s" mode[e.Kind] (i+1) trip.Path.Length (if e.Kind=0 then op else town.Name)
            hud.Text(hud.Fit(label,17.f,r-left-509.f),left+105.f,y+12.f,17.f,theme[e.Kind])
            hud.Text(hud.Fit("次は  "+net.Places[leg.Dest].Name,28.f,r-left-509.f),left+104.f,y+35.f,28.f,ink)
            hud.Text(hud.Fit((if e.Kind=0 then line else sprintf "%s  ・  %s" mode[e.Kind] (km e.Meters)),16.f,r-left-509.f),left+105.f,y+72.f,16.f,muted)
            let last=trip.Path[trip.Path.Length-1].Dest
            let total=Array.sumBy(fun (l:Leg)->l.Track.Meters) trip.Path
            // What is still ahead, counting down on the way.
            let ahead=
                if not trip.Active then total
                else (Array.sumBy(fun (l:Leg)->l.Track.Meters) trip.Path[i+1..])+e.Meters*(1.-trip.Progress)
            let destination=sprintf "%s   %s %s" (clip 11 net.Places[last].Name) (if trip.Active then "あと" else "着   約") (km ahead)
            hud.Panel(left+10.f,y-45.f,340,36,ink,0.8f)
            hud.Center(destination,left+180.f,y-27.f,17.f,white)
            if trip.Active then
                action (sprintf "%d倍" trip.Speed) (r-387.f) (y+9.f) 72 gold ink trip.ChangeSpeed
                action (if trip.Stopping then "下車取消" else "次で降りる") (r-306.f) (y+9.f) 139 teal white trip.RequestStop
                action (if trip.Paused then "再開" else "一時停止") (r-157.f) (y+9.f) 140 ink white progress
                hud.Button("到着までスキップ",r-216.f,y+58.f,199,32,cream,ink,fun ()->trip.Skip();if trip.Reward<>"" then announce trip.Reward)
                hud.Panel(left+20.f,h-29.f,bottomW-40,5,rgb 0xe4d8c2,1.f)
                hud.Panel(left+20.f,h-29.f,max 3 (int((float i+trip.Progress)/float trip.Path.Length*float(bottomW-40))),5,orange,1.f)
            else
                if trip.CanWarp last then
                    normal "ここへ移動" (r-290.f) (y-47.f) 152 (fun ()->trip.Position last;view.Home();announce "移動しました　訪問印は乗車時のみ加算")
                normal "取消" (r-365.f) (y+32.f) 82 trip.Cancel
                action "行程" (r-269.f) (y+32.f) 99 teal white (fun ()->offset<-0;screen<-RouteList)
                hud.Button("出発！",r-157.f,y+23.f,135,61,orange,white,progress)
        attribution()
        notices()
        if limited() then
            hud.Panel(w-234.f,h-20.f,228,20,ink,0.7f)
            hud.Center("建物の追加取得を休止中",w-120.f,h-10.f,13.f,white)
        if stats then
            let t,b,r,a,c=view.Numbers
            hud.Panel(16.f,316.f,341,40,ink,0.5f)
            hud.Text(sprintf "%d FPS    %d tris    %d tiles" (R.GetFPS()) t c,27.f,326.f,18.f,white)
        if trip.SaveError then hud.Text("保存できませんでした",30.f,165.f,21.f,orange)
        if screen<>World then
            hud.Accept true
            R.DrawRectangle(0,0,int w,int h,Color(14,29,50,128))
            let x,y=(w-718.f)*0.5f,(h-556.f)*0.5f
            hud.Panel(x,y,718,556,cream,0.09f)
            let heading=
                match screen with
                | ListStops(name,items) ->clip 22 name+sprintf "   %d件" items.Length
                | Theater ->"シアター　 /　特別運行"
                | Info ->"旅の記録と操作"
                | Sights ->"名所めぐり"
                | _ ->"旅の行程"
            hud.Text(heading,x+28.f,y+20.f,23.f,ink)
            action "閉じる" (x+593.f) (y+12.f) 102 ink white close
            if screen=Theater then
                let focus,pt=if view.Sight<0 then text.Name,trip.XY else
                                let name,_,pos,_,_=landmarks[view.Sight]
                                name,pos
                hud.Text("試写地点　"+hud.Fit(focus,19.f,472.f),x+34.f,y+80.f,19.f,teal)
                let options=[|
                    "名所めぐり","全国の名所へ移動",fun ()->screen<-Sights
                    "地下都市見学","研究棟と格納庫を巡る",fun ()->view.Fourth.Explore(1.f)
                    "大仏の試写","奈良から試写地点へ",fun ()->view.Strike.Begin(focus,pt)
                    "第四学群の試写","つくば発進、京都へ新線建設",fun ()->view.Fourth.Begin(project 139.767 35.681,project 135.758 34.985,"京都",1.f)
                    "遭遇戦の試写","飛天大仏と筑嶺四号の会敵",fun ()->duel.Preview(focus,pt,false)
                    "四号で迎撃する","タイミングを合わせる演習",fun ()->duel.Preview(focus,pt,true)
                |]
                for i,(title,subtitle,go) in Array.indexed options do
                    let xx,yy=x+33.f+float32(i%2*334),y+136.f+float32(i/2*112)
                    hud.Button(title,xx,yy,313,54,(if i=5 then gold elif i<2 then teal else ink),(if i=5 then ink else white),fun ()->close();go())
                    hud.Center(subtitle,xx+156.f,yy+78.f,16.f,muted)
                hud.Center("試写や演習による物件・路線の変更はありません。",x+359.f,y+502.f,18.f,muted)
            elif screen=Sights then
                hud.Text("最寄りの駅かバス停に移動し、名所を正面から眺めます。",x+30.f,y+79.f,19.f,muted)
                for i,(name,_,_,_,_) in Array.indexed landmarks do
                    let city=[|"島根県　松江市";"大阪府　大阪市";"奈良県　奈良市";"東京都　港区";"京都府　京都市";"茨城県　つくば市";"茨城県　つくば市"|][i]
                    let yy=y+118.f+float32 i*53.f
                    hud.Text(city,x+45.f,yy+8.f,21.f,ink)
                    action name (x+358.f) yy 298 teal white (fun ()->
                        let _,_,pt,_,_=landmarks[i]
                        let stop=net.Near(pt,4200.) |> Array.find(fun k->net.Places[k].Kind<2)
                        if trip.CanWarp stop then close();view.Visit i else select stop)
                hud.Text("右ドラッグで回転、ホイールで拡大。F4で操作表示を隠す／戻す。",x+29.f,y+502.f,17.f,muted)
            elif screen=Info then
                let prefs=trip.Visited |> Seq.map(fun i->(net.City i).Pref) |> Seq.distinct |> Seq.length
                hud.Text(sprintf "%d / 47 都道府県     %d 地点     %s" prefs trip.Visited.Count (km trip.Meters),x+28.f,y+85.f,25.f,teal)
                let help=[|"左クリックで行き先を選択。ホイールで拡大・縮小。";"右ドラッグで回転、Shift＋左ドラッグか WASD で移動。Home で中心へ。";"F で全国検索、B でバス路線、スペースで出発・一時停止。";"F3 で描画の統計、F5 で追尾。到着時は自動保存。";"道路・川は地理院、建物はPLATEAUの高さか推定値を使用。";"バスは2022年度の系統とルートを照合したゲーム用の移動です。";"時刻・進行方向は非対応。徒歩・船・連絡は簡略線です。"|]
                for i=0 to help.Length-1 do hud.Text(help[i],x+30.f,y+148.f+float32 i*37.f,17.f,ink)
                action "設定" (x+25.f) (y+436.f) 146 teal white (fun ()->cinema.Settings())
                action "駅の写真帳" (x+183.f) (y+436.f) 155 ink white (fun ()->cinema.Photo 0)
                action "タイトルへ" (x+350.f) (y+436.f) 168 gold ink (fun ()->close();cinema.ShowTitle())
                action "終了" (x+530.f) (y+436.f) 160 orange white (fun ()->trip.Save();quit<-true)
                if not trip.Active then
                    action "松江のバス旅" (x+25.f) (y+493.f) 196 teal white matsue
                    let tokyo=net.Find("東京都","千代田区","東京駅",0)
                    action "東京駅へ" (x+233.f) (y+493.f) 195 gold ink (fun ()->
                        if trip.CanWarp tokyo then close();trip.Position tokyo;view.Home() else select tokyo)
                    action "全国の街" (x+440.f) (y+493.f) 250 ink white (fun ()->screen<-MapView)
            else
                let itinerary=screen=RouteList
                let items=match screen with ListStops(_,a)->a | _->trip.Path |> Array.map _.Dest
                let page=7
                let last=max 0 (items.Length-page)
                offset<-Math.Clamp(offset-int(R.GetMouseWheelMove())*3,0,last)
                if items.Length=0 then hud.Text("候補がありません。別の地名をお試しください。",x+36.f,y+105.f,20.f,muted)
                for j in offset..min (offset+page-1) (items.Length-1) do
                    let n=items[j]
                    let t=net.Places[n]
                    let yy=y+68.f+59.f*float32(j-offset)
                    let callback()=
                        if itinerary then
                            let path=trip.Path[..j]
                            close();trip.Plan path
                        else select n
                    let hot=hud.Hit(x+18.f,yy,680,55,callback)
                    hud.Panel(x+18.f,yy,680,54,(if hot then rgb 0xffdf94 else rgb 0xefece0),0.32f)
                    let tag=if itinerary then mode[trip.Path[j].Track.Kind] else kinds[t.Kind]
                    hud.Text(tag,x+29.f,yy+15.f,17.f,teal)
                    hud.Text(clip 17 t.Name,x+126.f,yy+11.f,20.f,ink)
                    hud.Text(clip 30 (textLabel net n),x+127.f,yy+33.f,13.f,muted)
                    let dist=if itinerary then trip.Path[j].Track.Meters else distance trip.XY t.XY
                    hud.Text((if n=here then "現在地" else km dist),x+554.f,yy+15.f,17.f,muted)
                normal "前へ" (x+25.f) (y+489.f) 109 (fun ()->offset<-max 0 (offset-page))
                action "次へ" (x+147.f) (y+489.f) 109 teal white (fun ()->offset<-min last (offset+page))
                hud.Text(sprintf "%d / %d" (min items.Length (offset+1)) items.Length,x+279.f,y+501.f,16.f,ink)
                if itinerary then action "出発！" (x+535.f) (y+489.f) 153 orange white (fun ()->close();trip.Go())
                else action "再検索" (x+535.f) (y+489.f) 153 ink white find
        hud.Finish()