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
let findText()=
    use form=new System.Windows.Forms.Form(Text="レール日和 3D　行き先を探す",Width=480,Height=164,StartPosition=System.Windows.Forms.FormStartPosition.CenterScreen,MaximizeBox=false,MinimizeBox=false,TopMost=true)
    use font=new System.Drawing.Font("Yu Gothic UI",14.f)
    let box=new System.Windows.Forms.TextBox(Left=14,Top=15,Width=432,Font=font,PlaceholderText="駅名・バス停・町名・市区町村")
    let ok=new System.Windows.Forms.Button(Text="検索",Left=315,Top=64,Width=130,Height=42,Font=font,DialogResult=System.Windows.Forms.DialogResult.OK)
    form.Controls.Add box
    form.Controls.Add ok
    form.AcceptButton<-ok
    if form.ShowDialog()=System.Windows.Forms.DialogResult.OK then box.Text.Trim() else ""

type Audio(enabled:bool)=
    let mutable prev= -1
    let mutable song=Music()
    do if enabled then R.InitAudioDevice()
    let ready=enabled && control(R.IsAudioDeviceReady())
    let cues=if ready then [|"press";"depart";"arrive";"roll";"coin"|] |> Array.map(fun name->R.LoadSound("maps/"+name+".wav")) else [||]
    let anthem=if ready then R.LoadSound("maps/guardian.wav") else Sound()
    let march=if ready then R.LoadSound("maps/fourth.wav") else Sound()
    let battle=if ready then R.LoadSound("maps/duel.wav") else Sound()
    let mutable playing=false
    let mutable songEffect=anthem
    let startAnthem (active,sound,fourth,duel)=
        if ready then
            if active && not playing then
                songEffect<-(if duel then battle elif fourth then march else anthem)
                R.SetSoundVolume(songEffect,if sound then 0.51f else 0.f)
                R.PlaySound songEffect
            elif not active && playing then R.StopSound songEffect
            playing<-active
    let mutable riding=false
    let mutable events=0
    let mutable phase=""
    let mutable purchases=0
    member _.Strike(active,sound,fourth,duel)=startAnthem(active,sound,fourth,duel)
    member _.Effects(trip:Trip,table:Rail3D.Board.Table)=
        let stage=if table.Active then table.Stage else ""
        let owned=table.Purchases
        if ready && not playing && trip.Sound && R.GetMasterVolume()>0.f then
            if trip.Events<>events || (stage<>phase && stage="landed") then R.PlaySound cues[2]
            elif stage<>phase && stage="choose" then R.PlaySound cues[3]
            elif stage="landed" && owned>purchases then R.PlaySound cues[4]
            elif trip.Active && not riding then R.PlaySound cues[1]
            elif control(R.IsMouseButtonReleased MouseButton.Left) then R.PlaySound cues[0]
        riding<-trip.Active
        events<-trip.Events
        phase<-stage
        purchases<-owned
    member _.Check()=
        if ready then
            for i in 0..8 do
                let m=R.LoadMusicStream(sprintf "assets/bgm%d.mp3" i)
                if R.GetMusicTimeLength(m)<=0.f then failwith "BGM decode failed"
                R.UnloadMusicStream m
            if Array.exists(fun (cue:Sound)->cue.FrameCount=0u) cues then failwith "SFX decode failed"
            let verifyCue name seconds (cue:Sound)=
                let rate=cue.Stream.SampleRate
                let actual=float cue.FrameCount / float rate
                printfn "TEST %s sound %d frames at %d Hz (%.3fs)" name cue.FrameCount rate actual
                if rate=0u || abs(actual-seconds)>0.01 then failwith ("Invalid duration "+name)
            verifyCue "Guardian" 20.5 anthem
            verifyCue "Fourth" 37. march
            verifyCue "Encounter" 42. battle
            printfn "TEST audio device ready, 9 songs, guardian, fourth & encounter anthems and 5 cues PASS"
        else printfn "TEST no audio device"
    member _.Update(zone,sound)=
        if ready then
            if zone<>prev then
                if prev>=0 then R.UnloadMusicStream song
                song<-R.LoadMusicStream(sprintf "assets/bgm%d.mp3" zone)
                R.SetMusicVolume(song,if sound then 0.63f else 0.f)
                R.PlayMusicStream song
                prev<-zone
            R.SetMusicVolume(song,if sound then 0.63f else 0.f)
            R.UpdateMusicStream song
    interface IDisposable with
        member _.Dispose()=
            if ready then
                if prev>=0 then R.UnloadMusicStream song
                for sound in cues do R.UnloadSound sound
                R.UnloadSound battle
                R.UnloadSound march
                R.UnloadSound anthem
                R.CloseAudioDevice()

type Screen=World|Sights|ListStops of string*int[]|Info|RouteList
type Game(net:Network,trip:Trip,view:View,hud:Hud,testing)=
    let table=Rail3D.Board.Table(net,trip,view,hud,testing)
    let mutable screen=World
    let mutable offset=0
    let mutable scroll=0.f
    let mutable stats=false
    let mutable photo=false
    let mutable quit=false
    let mutable search=""
    let mutable rollRoutes=Map.empty
    let select i=
        if not trip.Active then
            screen<-World
            if rollRoutes.ContainsKey i then trip.Plan(rollRoutes[i]) else trip.Select i
            rollRoutes<-Map.empty
            view.Home()
    let openList title points=
        offset<-0
        screen<-ListStops(title,points)
    let find()=
        let q=findText()
        if q<>"" then
            search<-q
            openList ("検索　"+q) (net.Search(trip.Here,q))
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
    let close()=screen<-World;rollRoutes<-Map.empty
    let progress()=
        if trip.Active then trip.Pause() elif trip.Ready then trip.Go() else nearby()
    let duel=view.Duel
    let endDuel()=
        if table.Active then table.ResolveDuel()
        duel.Stop()
    let canSkip()=not table.Active || duel.Age>=32.f
    member _.Quit=quit
    member _.Screen=screen
    member _.Nearby()=nearby()
    member _.Table=table
    member _.Photo()=photo<-not photo
    member _.Update(dt)=
        if duel.Active then
            duel.Tick dt
            if duel.Mode="versus" then
                if key KeyboardKey.A then duel.Hit 0
                if key KeyboardKey.L then duel.Hit 1
            elif duel.Mode<>"watch" && (key KeyboardKey.Space || control(R.IsMouseButtonPressed MouseButton.Left)) then
                duel.Hit(if duel.Mode="attack" then 0 else 1)
            if duel.Age>=Duel.length || (canSkip() && key KeyboardKey.Escape) then endDuel()
        elif view.Fourth.Active then
            if key KeyboardKey.Escape then view.Fourth.Stop()
            else
                if view.Fourth.Tour>=0 && key KeyboardKey.Space then view.Fourth.NextCamera()
                if view.Fourth.Tour>=0 && key KeyboardKey.F4 then photo<-not photo
                view.Fourth.Tick dt
        elif view.Strike.Active then
            if key KeyboardKey.Escape then view.Strike.Stop() else view.Strike.Tick dt
        elif table.Active then table.Update dt else
        if key KeyboardKey.F3 then stats<-not stats
        if screen=World && key KeyboardKey.F4 then photo<-not photo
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
            if key KeyboardKey.Right then view.Rotate(0.35f)
            if key KeyboardKey.Left then view.Rotate(-0.35f)
            trip.Update(dt)
    member _.Draw()=
        if duel.Active then
            hud.Begin()
            let t=duel.Age
            let w,h=R.GetScreenWidth(),R.GetScreenHeight()
            let mid,foot=float32 w/2.f,float32 h
            let night=rgb 0x101425
            let ice=rgb 0x67e6ff
            let amber=rgb 0xffbb52
            let finished=t>=32.f
            let watch=duel.Mode="watch"
            let paired=duel.Mode="versus"
            let accent=if duel.Mode="attack" then amber else ice
            let label=if paired then "大仏  A    /    四号  L" elif duel.Mode="attack" then "飛天大仏　SPACE / クリック" else "筑嶺四号　SPACE / クリック"
            R.DrawRectangle(0,0,w,53,night)
            R.DrawRectangle(0,h-77,w,77,night)
            hud.Text("遭 遇 戦",24.f,13.f,25.f,amber)
            hud.Text(clip 14 duel.Name+" 上空",155.f,16.f,19.f,white)
            hud.Center("飛天大仏",mid-142.f,26.f,21.f,amber)
            hud.Center("筑嶺四号",mid+142.f,26.f,21.f,ice)
            for j in 0..2 do
                let x=int mid+(j-1)*42
                let col=if t<Duel.beats[j]+0.32f then rgb 0x465168 elif duel.Defended j then ice else amber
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
            if not watch && d>= -2.55f && d<0.32f then
                let x=int mid-278
                R.DrawRectangle(x,h-41,556,12,rgb 0x404961)
                R.DrawRectangle(int mid-34,h-41,68,12,accent)
                R.DrawRectangle(int mid-1,h-47,2,24,white)
                R.DrawRectangle(int mid+int(max -1.6f d*170.f)-3,h-49,6,28,white)
                let locked=not paired && duel.Score(j,if duel.Mode="attack" then 0 else 1)>=0
                hud.Center((if locked then "入力済み" elif d< -1.6f then label+"　　準備" else label+"　　中央で一度だけ押す"),mid,foot-60.f,19.f,white)
            elif not watch && d>=0.32f && d<2.75f then
                let a,b=duel.Score(j,0),duel.Score(j,1)
                hud.Center(sprintf "大仏  %d　 対　 %d  四号　　%s" a b (if duel.Defended j then "防衛" else "突破"),mid,foot-45.f,25.f,(if duel.Defended j then ice else amber))
            else
                let text=
                    if t>=6.f && t<8.85f then (if watch then "特別運行　　両雄、上り線にて" else label+"　　中央で押す　／　3回中2本で勝利")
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
                    hud.Panel(21.f,19.f,342,78,band,0.23f)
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
                    hud.Center("軌 道 建 設 重 機",x,y-48.f,20.f,ink)
                    for i in [-4.f;0.f;4.f] do
                        for j in [-4.f;0.f;4.f] do hud.Center("筑嶺四号",x+i,y+j,fs,band)
                    hud.Center("筑嶺四号",x,y+2.f,fs,orange)
                    hud.Center("筑嶺四号",x,y-2.f,fs,gold)
                R.DrawRectangle(0,h-4,int(ww*t/Fourth.duration),4,cyan)
            hud.Text("国土地理院・国土数値情報・PLATEAU 加工",12.f,hh-19.f,12.f,cream)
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
        elif table.Active then table.Draw()
        elif photo && screen=World then
            hud.Text("国土地理院 最適化ベクトルタイル・国土交通省 国土数値情報・PLATEAU 加工",9.f,float32(R.GetScreenHeight())-17.f,12.f,ink)
        else
        hud.Begin()
        let w,h= float32(R.GetScreenWidth()),float32(R.GetScreenHeight())
        let here=trip.Here
        let town=net.City here
        let text=net.Places[here]
        let title=textLabel net here
        let action s x y ww color ink cb=hud.Button(s,x,y,ww,43,color,ink,cb)
        let normal s x y ww cb=action s x y ww cream ink cb
        hud.Accept (screen=World && not trip.Active)
        if view.Sight<0 then view.Labels(hud,select)
        hud.Accept ((screen=World))
        hud.Card(19.f,18.f,343,76)
        hud.Image("logo",25.f,23.f,103,63)
        hud.Text(title,136.f,27.f,17.f,teal)
        hud.Text(clip 10 text.Name,135.f,50.f,25.f,ink)
        let currentMusic=music[zone town]
        let right=w-19.f
        normal (if trip.Sound then "BGM "+currentMusic else "消音中") (right-291.f) 20.f 185 trip.ToggleSound
        normal "メニュー" (right-96.f) 20.f 96 (fun ()->screen<-Info)
        if not trip.Active then
            action "名所めぐり" 188.f 158.f 174 cream ink (fun ()->screen<-Sights)
            action "大仏の試写" 19.f 158.f 161 ink white (fun ()->
                if view.Sight<0 then view.Strike.Begin(text.Name,trip.XY)
                else
                    let name,_,pt,_,_=landmarks[view.Sight]
                    view.Strike.Begin(name,pt))
            action "3Dすごろく" 19.f 106.f 161 gold ink table.Open
            action "第四学群の試写" 19.f 210.f 161 ink white (fun ()->view.Fourth.Begin(project 139.767 35.681,project 135.758 34.985,"京都",1.f))
            action "遭遇戦の試写" 19.f 262.f 161 ink white (fun ()->duel.Preview(text.Name,trip.XY,false))
            action "四号で迎撃する" 188.f 262.f 174 teal white (fun ()->duel.Preview(text.Name,trip.XY,true))
            action "地下都市見学" 188.f 210.f 174 cream ink (fun ()->view.Fourth.Explore(1.f))
            if not trip.Ready && text.Name="松江駅" && town.Name="松江市" && text.Kind=1 then
                action "松江城へバス旅" 188.f 106.f 174 teal white (fun ()->select(net.Find("島根県","松江市","国宝松江城大手前",1)))
            action "全国検索" (right-291.f) 75.f 135 ink white find
            action "街なか" (right-145.f) 75.f 145 teal white nearby
        if view.Sight>=0 then
            let name,_,_,_,_=landmarks[view.Sight]
            hud.Panel(w/2.f-133.f,22.f,266,42,ink,0.64f)
            hud.Center(name,w/2.f,42.f,24.f,white)
        action (if view.Following then "俯瞰" else "追尾") (right-75.f) (h*0.46f+110.f) 75 ink white view.Follow
        let cy=h*0.46f
        normal "＋" (right-50.f) (cy-55.f) 50 (fun ()->view.Scale 0.76f)
        normal "−" (right-50.f) cy 50 (fun ()->view.Scale 1.28f)
        normal "戻る" (right-60.f) (cy+55.f) 60 view.Home
        let y=h-130.f
        let left=max 15.f ((w-1100.f)/2.f)
        let bottomW=int(w-2.f*left)
        hud.Card(left,y,bottomW,110)
        let r=left+float32 bottomW
        if not trip.Ready then
            let icon=[|"ride-bus";"ride-rail";"face0";"flag";"ride-ship";"ride-air"|][trip.Model]
            hud.Image(icon,left+9.f,y+8.f,92,92)
            hud.Text((if trip.Notice="" then "現在地    " else "到着！    ")+title,left+111.f,y+14.f,17.f,muted)
            hud.Text(clip 14 text.Name,left+109.f,y+39.f,29.f,ink)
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
            hud.Text(clip 30 label,left+105.f,y+12.f,17.f,theme[e.Kind])
            hud.Text("次は  "+clip 13 net.Places[leg.Dest].Name,left+104.f,y+35.f,28.f,ink)
            hud.Text(clip (if bottomW<980 then 26 else 34) (if e.Kind=0 then line else sprintf "%s  ・  %s" mode[e.Kind] (km e.Meters)),left+105.f,y+72.f,16.f,muted)
            let last=trip.Path[trip.Path.Length-1].Dest
            let total=Array.sumBy(fun (l:Leg)->l.Track.Meters) trip.Path
            let destination=sprintf "%s 着   約 %s" (clip 11 net.Places[last].Name) (km total)
            hud.Panel(left+10.f,y-45.f,340,36,ink,0.8f)
            hud.Center(destination,left+180.f,y-27.f,17.f,white)
            if trip.Active then
                action (sprintf "%d倍" trip.Speed) (r-387.f) (y+14.f) 72 gold ink trip.ChangeSpeed
                action (if trip.Stopping then "下車取消" else "次で降りる") (r-306.f) (y+14.f) 139 teal white trip.RequestStop
                action (if trip.Paused then "再開" else "一時停止") (r-157.f) (y+14.f) 140 ink white progress
                normal "到着までスキップ" (r-216.f) (y+61.f) 199 trip.Skip
                hud.Panel(left+20.f,h-29.f,bottomW-40,5,rgb 0xe4d8c2,1.f)
                hud.Panel(left+20.f,h-29.f,max 3 (int((float i+trip.Progress)/float trip.Path.Length*float(bottomW-40))),5,orange,1.f)
            else
                normal "取消" (r-365.f) (y+32.f) 82 trip.Cancel
                action "行程" (r-269.f) (y+32.f) 99 teal white (fun ()->offset<-0;screen<-RouteList)
                hud.Button("出発！",r-157.f,y+23.f,135,61,orange,white,progress)
        hud.Text("国土地理院 最適化ベクトルタイル・国土交通省 国土数値情報・PLATEAU 加工",9.f,h-17.f,12.f,ink)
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
                | Info ->"旅の記録と操作"
                | Sights ->"名所めぐり"
                | _ ->"旅の行程"
            hud.Text(heading,x+28.f,y+20.f,23.f,ink)
            action "閉じる" (x+593.f) (y+12.f) 102 ink white close
            if screen=Sights then
                hud.Text("最寄りの駅かバス停に移動し、名所を正面から眺めます。",x+30.f,y+79.f,19.f,muted)
                for i,(name,_,_,_,_) in Array.indexed landmarks do
                    let city=[|"島根県　松江市";"大阪府　大阪市";"奈良県　奈良市";"東京都　港区";"京都府　京都市";"茨城県　つくば市";"茨城県　つくば市"|][i]
                    let yy=y+118.f+float32 i*53.f
                    hud.Text(city,x+45.f,yy+8.f,21.f,ink)
                    action name (x+358.f) yy 298 teal white (fun ()->close();view.Visit i)
                hud.Text("右ドラッグで回転、ホイールで拡大。F4で操作表示を隠す／戻す。",x+29.f,y+502.f,17.f,muted)
            elif screen=Info then
                let prefs=trip.Visited |> Seq.map(fun i->(net.City i).Pref) |> Seq.distinct |> Seq.length
                hud.Text(sprintf "%d / 47 都道府県     %d 地点     %s" prefs trip.Visited.Count (km trip.Meters),x+28.f,y+85.f,25.f,teal)
                let help=[|"左クリックで行き先を選択。ホイールで拡大・縮小。";"右ドラッグで回転と傾き、中ドラッグで移動。Home で中心へ。";"F で全国検索、B でバス路線、スペースで出発・一時停止。";"F3 で描画の統計、F5 で追尾。到着時は自動保存。";"道路・川は地理院、建物はPLATEAUの高さか推定値を使用。";"バスは2022年度の系統とルートを照合したゲーム用の移動です。";"時刻・進行方向は非対応。徒歩・船・連絡は簡略線です。"|]
                for i=0 to help.Length-1 do hud.Text(help[i],x+30.f,y+148.f+float32 i*37.f,17.f,ink)
                action "松江のバス旅" (x+25.f) (y+467.f) 190 teal white (fun ()->
                    close()
                    trip.Position(net.Find("島根県","松江市","松江駅",1))
                    trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
                    view.Home())
                action "東京駅へ" (x+230.f) (y+467.f) 147 gold ink (fun ()->close();trip.Position(net.Find("東京都","千代田区","東京駅",0));view.Home())
                action "全国の街" (x+393.f) (y+467.f) 148 ink white (fun ()-> openList "市区町村" (Array.init net.Towns.Length net.Anchor))
                action "終了" (x+565.f) (y+467.f) 125 orange white (fun ()->trip.Save();quit<-true)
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
