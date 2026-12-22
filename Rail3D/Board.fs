module Rail3D.Board

open System
open System.IO
open System.Threading.Tasks
open Rail3D.Transit
open Rail3D.Journey
open Rail3D.Scene
open Rail3D.View
open Raylib_cs
open Rail3D.Rules

// Existing callers use Board.Match. Keep the entry point while Rules stays independent of the HUD.
type Match=Rail3D.Rules.Match
type Shop=Rail3D.Rules.Shop
type Stop=Rail3D.Rules.Stop
type State=Rail3D.Rules.State
type Player=Rail3D.Rules.Player
type Incident=Rail3D.Rules.Incident
type Works=Rail3D.Rules.Works
type Order=Rail3D.Rules.Order
type Battle=Rail3D.Rules.Battle
let boardPath=Rail3D.Rules.boardPath
let worksCost=Rail3D.Rules.worksCost
let money=Rail3D.Rules.money
let cards=Rail3D.Rules.cards

type Table(net:Network,trip:Trip,view:View,hud:Hud,testing)=
    let game=Match(net,testing)
    let mutable opened=false
    let mutable setup=false
    let mutable years=1
    let mutable humans=1
    let mutable submenu=""
    let mutable destination= -1
    let mutable offset=0
    let mutable hold=0.
    let mutable time=0.
    let mutable skill=1
    let mutable hidden=false
    let mutable drawFirst=not testing
    let mutable local=false
    let mutable regional=false
    let mutable town= -1
    let selectMode nearby all=
        offset<-0
        local<-nearby
        regional<-all
        town<- -1
    // A large roll near Tokyo can reach tens of thousands of real stops.
    // Only read the network off-thread while the choice screen owns the turn.
    let mutable preparing=Task.CompletedTask
    let mutable deferredLeave=false
    let allStops()=
        selectMode true true
        if game.State.Roll>=6 then
            preparing<-Task.Run(Action(fun ()->game.Branches() |> ignore))
    let mutable mark= -1
    let mutable sheet=0
    let mutable selected=""
    let mutable failed=false
    let mutable result= -1
    let mutable page=0
    let mutable replay=false
    let mutable previous=""
    let mutable photo:int option=None
    let mutable ending:string option=None
    let location (a:Player)=
        if a.Local="" then game.Board[a.At].Name+"駅" else
        net.Resolve a.Local |> Option.map(fun i->net.Places[i].Name) |> Option.defaultValue game.Board[a.At].Name
    let rank()=[|0;1;2|] |> Array.sortByDescending game.Total
    let sync()=
        trip.Position(game.Current)
        submenu<-"";destination<- -1;selectMode false false;page<-0
        view.Home()
        view.SetRuins game.Ruins
        hold<-0.55
    let next()=
        game.Next()
        sync()
        let s=game.State
        if s.Hidden && s.Humans>1 && s.Turn<s.Humans && s.Stage="ready" then submenu<-"handoff"
    let dispatch i=
        let s=game.State
        let station k=game.Board[k].Name+"駅",net.Places[game.Place k].XY
        submenu<-""
        if s.Stage="duel" then
            let b=Array.last s.Battles
            let name,xy=station b.Station
            let mode=if b.Attacker>=s.Humans then "defend" elif b.Defender<s.Humans then "versus" else "attack"
            view.Duel.Start(name,xy,mode,b.Points,game.Checkpoint)
            view.Duel.ShortIntro<-(s.Battles.Length>1)
        elif s.Stage="ready" && i>=0 && game.Ruined i then
            view.SetRuins game.Ruins
            let name,xy=station i
            view.Strike.Begin(name,xy)
            result<-i;submenu<-"result"
    let replayStrike i=
        view.Strike.Begin(game.Board[i].Name+"駅",net.Places[game.Place i].XY)
    let replayBattle (b:Battle)=
        replay<-true
        view.Duel.Start(game.Board[b.Station].Name+"駅",net.Places[game.Place b.Station].XY,"watch",Array.copy b.Points,ignore)
    let leaveNow()=
        net.Configure([||],false)
        view.SetRuins [||]
        trip.BoardMode false
        view.Home()
        opened<-false
    let leave()=
        if not preparing.IsCompleted then deferredLeave<-true
        elif setup then leaveNow() else
        game.RetrySave()
        if game.SaveError then submenu<-"unsaved" else leaveNow()
    let start()=
        game.Settings(years,humans,skill,hidden,drawFirst)
        setup<-false
        trip.BoardMode true
        sync()
    let back()=
        submenu<-
            match submenu with
            | "confirm"->"strike"
            | "railConfirm"->"rail"
            | "combat" | "orders"->"works"
            | "rail" | "strike" | "number" | "attack"->"cards"
            | "discard"->if game.State.Stage="landed" then "store" else "cards"
            | "leave"->previous
            | "" when setup->leave();""
            | "" when destination<0 && local && regional && town>=0->town<- -1;offset<-0;""
            | "" when destination<0 && local->selectMode false false;""
            | "" | "handoff"->previous<-submenu;"leave"
            | _->""
    let newRoll card n=
        game.Roll(card,n)
        if game.State.Stage="choose" then
            trip.Position(game.Current)
            submenu<-""
            time<-if card="空の旅" then 0. else 0.75
            selectMode false false
    let finish()=
        if regional then game.ArrivalBranch destination
        elif local then game.ArrivalStreet destination
        else game.Arrive destination
        sync()
    let travel i=
        destination<-i
        if regional then trip.Plan(game.BranchPath i |> Option.get)
        elif local then
            let _,legs=game.Local() |> Array.find(fun (id,_)->id=i)
            trip.Plan legs
        elif game.State.Ticket="空の旅" then trip.Plan [||]
        else
            // Use the very same board edges as toll accounting, including the express
            // connection back from a street stop. A shortcut must not bypass a paid leg.
            let legs=ResizeArray<Leg>()
            if game.Player.Local<>"" then legs.Add(net.ReturnLeg game.Current)
            for a,b in game.Route i |> Array.pairwise do
                let u,v=game.Place a,game.Place b
                if u<>v then
                    match net.Links(u) |> Seq.tryFind(fun e->express e && other e u=v) with
                    | Some e->legs.Add{Src=u;Dest=v;Track=e}
                    | None->legs.AddRange(net.Route(u,v))
            trip.Plan(legs.ToArray())
        if trip.Ready then trip.Go() else finish()
    member _.PhotoRequest with get()=photo and set v=photo<-v
    member _.EndingRequest with get()=ending and set v=ending<-v
    member _.EndingJourney=
        let s=game.State
        s.Players[(rank())[0]].Journey |> Array.map(fun k->
            match game.Board |> Array.tryFind(fun b->b.Id=k) with
            | Some b->b.Name
            | None->net.Resolve k |> Option.map(fun i->net.Places[i].Name) |> Option.defaultValue "街なか")
    member _.Card=game.State.Ticket
    member _.Record=game.State.Record
    member _.Levels=Array.sum game.State.Level
    member _.Spent=game.State.Shopped
    member _.CloseYearForTest()=
        if not testing then invalidOp "Cannot simulate a live year"
        while game.State.Stage<>"end" && game.State.Stage<>"accounts" do
            game.CPU()
            game.Next()
        sync()
    member _.ResolveDuel()=
        if replay then replay<-false
        else
            game.Resolve()
            sync()
            if game.State.Stage="ready" then
                result<-(Array.last game.State.Battles).Station
                submenu<-"result"
    member _.Works=game.State.Lines
    member _.IsRuined i=game.Ruined i
    member _.TargetCaption i=game.Board[i].Name+" "+game.Badge i
    member _.Stage=if setup then "setup" elif submenu="result" then "result" else game.State.Stage
    member _.Rolling=opened && game.State.Stage="choose" && time>0.27
    member _.Purchases=if opened then Array.sumBy(fun owner->if owner>=0 then 1 else 0) game.State.Owner else 0
    member _.Active=opened
    member _.Open()=
        opened<-true;setup<-true;submenu<-"";destination<- -1;time<-0.;failed<-false;replay<-false
    member _.Update(dt:float)=
        let s=game.State
        hold<-max 0. (hold-dt*float trip.Speed)
        time<-max 0. (time-dt)
        if preparing.IsFaulted then
            eprintfn "各駅・バスの検索中にエラー %s" (preparing.Exception.GetBaseException().Message)
            preparing<-Task.CompletedTask
            selectMode false false
            submenu<-"routeError"
        if deferredLeave && preparing.IsCompleted then
            deferredLeave<-false
            leave()
        if opened && not setup && submenu="" && preparing.IsCompleted then
            if s.Stage="ready" || destination>=0 then view.Input()
            if s.Stage="duel" then dispatch -1
            elif destination>=0 then
                trip.Update(dt)
                if not trip.Ready then finish()
                elif CBool.op_Implicit(R.IsKeyPressed KeyboardKey.Space) then trip.Skip();finish()
            elif s.Turn>=s.Humans && hold<=0. && (s.Stage="ready" || s.Stage="choose") then
                match game.Threat() with
                | Some i->dispatch i
                | None->game.CPU();sync();hold<-1.65
            elif s.Turn>=s.Humans && s.Stage="landed" && hold<=0. then next()
            elif CBool.op_Implicit(R.IsKeyPressed KeyboardKey.Space) then
                match s.Stage with
                | "ready" when s.Turn<s.Humans->newRoll "" 0
                | "landed" when s.Turn<s.Humans->next()
                | "choose"->time<-0.
                | "accounts"->next()
                | _->()
        if CBool.op_Implicit(R.IsKeyPressed KeyboardKey.Escape) then back()
    member _.Draw()=
        hud.Begin()
        let w,h=float32(R.GetScreenWidth()),float32(R.GetScreenHeight())
        let s=game.State
        let p=game.Player
        let x=(w-748.f)/2.f
        let y=(h-474.f)/2.f
        let stop=game.Board[p.At]
        let btn label a b width col text cb=hud.Button(label,a,b,width,43,col,text,cb)
        let button label a b width col cb=btn label a b width col white cb
        let popup title=
            R.DrawRectangle(0,0,int w,int h,Color(16,33,50,94))
            hud.Panel(x,y,748,474,cream,0.12f)
            hud.Text(title,x+27.f,y+20.f,26.f,ink)
        let bottom label f=button label (x+504.f) (y+405.f) 220 orange f
        let free()=btn "ひとり旅に戻る" (x+25.f) (y+405.f) 201 gold ink leave
        let hand()=submenu<-"cards"
        let close()=submenu<-""
        let pager count=
            page<-Math.Clamp(page-int(R.GetMouseWheelMove()),0,max 0 (count-1))
            if page>0 then button "前へ" (x+26.f) (y+405.f) 127 ink (fun ()->page<-page-1)
            hud.Text(sprintf "%d / %d" (page+1) count,x+170.f,y+416.f,18.f,teal)
            if page+1<count then button "次へ" (x+260.f) (y+405.f) 127 ink (fun ()->page<-page+1)
        let play b=button "再生" (x+612.f) b 100 teal
        let points (battle:Battle)=
            [for i=0 to 2 do
                let a,b=battle.Points[2*i],battle.Points[2*i+1]
                if a>=0 && b>=0 then yield sprintf "%d合 %d対%d" (i+1) a b] |> String.concat "　"
        if not setup then
            if s.Stage="end" then hud.Image("sunset",0.f,0.f,int w,int h)
            button (if trip.Sound then "消音" else "音を出す") (w-457.f) 20.f 105 teal trip.ToggleSound
            button (string trip.Speed+"倍") (w-342.f) 20.f 105 ink trip.ChangeSpeed
            button "対戦を保存して戻る" (w-221.f) 20.f 202 ink leave
        if not preparing.IsCompleted then
            popup "各駅・バス　乗り継ぎ照会"
            hud.Center(sprintf "%sから%dマスの停留所を検索中" (clip 14 (location p)) s.Roll,x+374.f,y+155.f,21.f,ink)
            for j=0 to 9 do
                let active=(int(R.GetTime()*9.)%10)=j
                hud.Panel(x+125.f+50.f*float32 j,y+235.f,44,12,(if active then orange else teal),0.8f)
            hud.Center((if deferredLeave then "検索が終わり次第、ひとり旅に戻ります。" else "市区町村ごとに、降車できる駅とバス停を表示します。"),x+374.f,y+334.f,17.f,muted)
        elif submenu="routeError" then
            popup "各駅・バス　乗り継ぎ照会"
            hud.Center("停留所を検索できませんでした。出目は保存されています。",x+374.f,y+189.f,20.f,ink)
            bottom "急行に戻る" close
        elif submenu="unsaved" then
            popup "対戦データを保存できません"
            hud.Text("保存先の空き容量と書き込み権限を確認してください。",x+30.f,y+132.f,21.f,ink)
            hud.Text("このままひとり旅へ戻ると、未保存分は失われます。",x+30.f,y+187.f,19.f,orange)
            button "保存せずに戻る" (x+25.f) (y+405.f) 210 ink leaveNow
            button "対戦に戻る" (x+260.f) (y+405.f) 202 teal close
            bottom "保存を再試行" leave
        elif submenu="leave" || submenu="overwrite" then
            let overwrite=submenu="overwrite"
            popup (if overwrite then "前の対戦を上書きしますか？" else "ひとり旅に戻りますか？")
            hud.Text((if overwrite then "前の３Ｄ対戦の記録は失われます。ひとり旅の記録は残ります。" else "対戦は自動保存されます。次回は「つづきから」で再開できます。"),x+32.f,y+156.f,19.f,ink)
            button "キャンセル" (x+25.f) (y+405.f) 220 teal back
            if overwrite then bottom "上書きして開始" start else bottom "保存して戻る" leave
        elif submenu="handoff" then
            popup "交代のご案内"
            hud.Image("face"+string s.Turn,x+298.f,y+110.f,150,150)
            hud.Center(p.Name+"に交代してください",x+374.f,y+305.f,26.f,ink)
            bottom "手番を始める" close
        elif setup then
            popup "にっぽん！レール日和　3Dすごろく"
            hud.Text("全国93駅で物件を買い、最後の決算で総資産トップを目指そう。",x+30.f,y+73.f,18.f,muted)
            hud.Text("遊ぶ年数",x+31.f,y+137.f,20.f,ink)
            for i,k in Array.indexed [|1;3;5;10|] do
                button (string k+"年") (x+174.f+float32 i*128.f) (y+126.f) 116 (if k=years then teal else muted) (fun ()->years<-k)
            hud.Text("プレイヤー",x+31.f,y+210.f,20.f,ink)
            for i=1 to 3 do
                button (sprintf "%d人＋CPU%d人" i (3-i)) (x+174.f+float32(i-1)*180.f) (y+200.f) 168 (if i=humans then teal else muted) (fun ()->humans<-i)
            hud.Text("CPUの強さ",x+31.f,y+277.f,19.f,ink)
            for i,k in Array.indexed difficulties do
                button k (x+174.f+float32 i*180.f) (y+264.f) 168 (if skill=i then teal else muted) (fun ()->skill<-i)
            button (if drawFirst then "先手を抽選" else "１Ｐが先手") (x+340.f) (y+330.f) 175 ink (fun ()->drawFirst<-not drawFirst)
            if humans>1 then
                button (if hidden then "交代時に隠す" else "交代表示なし") (x+526.f) (y+330.f) 176 ink (fun ()->hidden<-not hidden)
            hud.Text((if failed then "読込失敗。元の記録は残ります。" else "対戦はひとり旅と別に自動保存。"),x+32.f,y+346.f,16.f,(if failed then orange else muted))
            free()
            if File.Exists boardPath && not testing then
                button "つづきから" (x+257.f) (y+405.f) 218 teal (fun ()->
                    if game.Resume() then setup<-false;trip.BoardMode true;sync()
                    else failed<-true)
            bottom "新しく始める" (fun ()->if File.Exists boardPath && not testing then submenu<-"overwrite" else start())
        elif s.Stage="response" then
            let i=s.Alert
            let who=s.Players[game.Defender i |> Option.get]
            popup (who.Name+"　緊急出動の照会")
            hud.Text(p.Name+"の飛天大仏が"+game.Board[i].Name+"駅に接近中。",x+32.f,y+88.f,23.f,orange)
            hud.Text("筑嶺四号で迎撃すると第四学群起動カードと1,200万円を使います。",x+32.f,y+150.f,18.f,ink)
            hud.Text("新線は建設しません。見送ると全物件が２年間営業停止になります。",x+32.f,y+188.f,18.f,ink)
            hud.Text((if s.Turn<s.Humans then p.Name+" は A キー　　"+who.Name+" は L キー" else who.Name+" は SPACE またはクリックで迎撃"),x+32.f,y+265.f,22.f,teal)
            hud.Text("合図の中心に近い方が一本。２本先取で勝利、同数なら合計点勝負。",x+32.f,y+312.f,18.f,muted)
            button "出動を見送る" (x+25.f) (y+405.f) 220 ink (fun ()->game.Respond false;dispatch i)
            bottom "迎撃を発令" (fun ()->game.Respond true;dispatch i)
        elif s.Stage="duel" then ()
        elif submenu="result" then
            popup ("災害対策本部　"+game.Board[result].Name+"駅")
            hud.Text(s.Record,x+30.f,y+83.f,20.f,orange)
            let duel=s.Battles |> Array.tryFindBack(fun b->b.Station=result && b.Month=s.Month)
            match duel with
            | Some b->
                hud.Text(points b,x+30.f,y+131.f,18.f,ink)
                button "遭遇戦の記録" (x+25.f) (y+405.f) 214 teal (fun ()->replayBattle b)
            | None->()
            if game.Ruined result then
                let entry=Array.last s.Incidents
                for i in 0..2 do
                    let income=if isNull entry.Income then 0 else entry.Income[i]
                    hud.Text(sprintf "%s　資産損失 %s　減収 %s／年" s.Players[i].Name (money entry.Losses[i]) (money income),x+32.f,y+194.f+float32 i*49.f,19.f,ink)
                if duel.IsNone then button "発進を再生" (x+25.f) (y+405.f) 214 teal (fun ()->replayStrike result)
            else hud.Text("防災改修済みのため、以後この駅への発進は認められません。",x+32.f,y+227.f,18.f,teal)
            bottom "対戦に戻る" close
        elif submenu="assets" then
            let actor=s.Players[mark]
            let items=
                [|for i,city in Array.indexed game.Board do
                      for b in city.Shops do
                          if s.Owner[b.Index]=mark then yield i,b|]
                |> Array.sortByDescending(fun (i,b)->game.Owner i=mark,game.Profit b)
            popup (sprintf "%s　物件台帳　%d件" actor.Name items.Length)
            hud.Text(sprintf "現在地 %s　現金 %s　年収 %s" (clip 12 (location actor)) (money actor.Cash) (money(game.Annual mark)),x+30.f,y+76.f,17.f,teal)
            if items.Length=0 then hud.Text("現在、保有する物件はありません。",x+32.f,y+161.f,21.f,muted)
            for j=page*7 to min (items.Length-1) (page*7+6) do
                let i,b=items[j]
                let mono=game.Owner i=mark
                let yy=y+121.f+float32(j%7)*38.f
                let flags=if mono then "独占" else ""
                hud.Text(game.Board[i].Name+" "+flags,x+30.f,yy,17.f,(if mono then orange else ink))
                hud.Text(hud.Fit(b.Name,17.f,186.f),x+145.f,yy,17.f,ink)
                hud.Text(sprintf "Lv%d　%s" s.Level[b.Index] (money(game.Value b)),x+346.f,yy,17.f,muted)
                hud.Text("年 "+money(game.Profit b*(if mono then 2 else 1)),x+549.f,yy,17.f,teal)
            pager (max 1 ((items.Length+6)/7))
            bottom "閉じる" close
        elif submenu="history" then
            popup "車掌日誌　直近の120件"
            let rows=s.History |> Array.collect(wrap 40)
            if rows.Length=0 then hud.Text("まだ記録はありません。",x+30.f,y+105.f,20.f,muted)
            for j=page*10 to min (rows.Length-1) (page*10+9) do
                hud.Text(rows[j],x+30.f,y+77.f+float32(j%10)*31.f,16.f,ink)
            pager (max 1 ((rows.Length+9)/10))
            bottom "閉じる" close
        elif submenu="combat" then
            popup "第四学群　緊急出動記録"
            for j,b in Array.indexed s.Battles do
                let yy=y+66.f+float32 j*109.f
                let result=if b.Protected then "全物件保全" else "全物件営業停止"
                hud.Text(sprintf "%d年目 %d月　%s駅　%s" (b.Month/12+1) ((b.Month+3)%12+1) game.Board[b.Station].Name result,x+31.f,yy,22.f,ink)
                hud.Text(sprintf "飛天大仏　%s　　 迎撃　%s　　 出動費　%s" s.Players[b.Attacker].Name s.Players[b.Defender].Name (money worksCost),x+31.f,yy+31.f,18.f,teal)
                hud.Text(points b,x+32.f,yy+58.f,16.f,muted)
                play yy (fun ()->replayBattle b)
            bottom "工事台帳へ" (fun ()->submenu<-"works")
        elif submenu="works" then
            popup "第四学群　新線の工事台帳"
            hud.Text("つくばエクスプレス　"+(if net.TxStopped then "当月は全線運転見合わせ　翌月復旧" else "平常運転"),x+28.f,y+77.f,19.f,(if net.TxStopped then orange else teal))
            if s.Lines.Length=0 then hud.Text("開業した直通線はありません。",x+30.f,y+148.f,20.f,muted)
            for i,e in Array.indexed s.Lines do
                let yy=y+124.f+float32 i*79.f
                hud.Text(sprintf "%d年目 %d月　%s 〜 %s　開業" (e.Month/12+1) ((e.Month+3)%12+1) game.Board[e.Origin].Name game.Board[e.Terminal].Name,x+31.f,yy,21.f,ink)
                hud.Text(sprintf "発注　%s　　工費 %s　　%dマス → 1マス" s.Players[e.Builder].Name (money e.Cost) e.Before,x+33.f,yy+30.f,18.f,teal)
            if s.Battles.Length>0 then button "緊急出動記録" (x+258.f) (y+405.f) 207 ink (fun ()->submenu<-"combat")
            button "月別の調達記録" (x+26.f) (y+405.f) 216 teal (fun ()->sheet<-min (s.Years*12-1) s.Deliveries.Length;submenu<-"orders")
            bottom "閉じる" (fun ()->submenu<-"")
        elif submenu="orders" then
            let openMonth=sheet>=s.Deliveries.Length
            let e=if openMonth then game.Order else s.Deliveries[sheet]
            popup (sprintf "研究学園都市　%d年目 %d月　%s" (e.Month/12+1) ((e.Month+3)%12+1) (if openMonth then "見込" else "確定"))
            hud.Text(sprintf "稼働中の研究棟　%d棟　　 地下鉄　%d本／日" e.Labs e.Runs,x+32.f,y+88.f,21.f,ink)
            hud.Text(sprintf "最大電力　%s kW" (e.Power.ToString("N0")),x+32.f,y+139.f,21.f,ink)
            hud.Text("研究棟・運行班への納品　東京駅　人形焼店",x+32.f,y+198.f,20.f,teal)
            let who=if e.Payee= -2 then "営業停止" elif e.Payee<0 then "未購入" else s.Players[e.Payee].Name
            hud.Text(sprintf "発注額　%s　　 受取先　%s" (money e.Value) who,x+32.f,y+239.f,21.f,ink)
            hud.Text("月末時点の所有者に現金で支払います。",x+32.f,y+282.f,18.f,muted)
            button "地下施設見学" (x+28.f) (y+335.f) 204 teal (fun ()->view.Fourth.Explore(float32 e.Runs/36.f))
            if sheet>0 then button "前月" (x+26.f) (y+405.f) 117 ink (fun ()->sheet<-sheet-1)
            if sheet<min (s.Years*12-1) s.Deliveries.Length then button "翌月" (x+156.f) (y+405.f) 117 ink (fun ()->sheet<-sheet+1)
            bottom "工事台帳へ" (fun ()->submenu<-"works")
        elif submenu="report" then
            popup "損害報告書　大仏災害による特別損失"
            let entry=s.Incidents[page]
            let m=entry.Month
            hud.Text(sprintf "%d年目 %d月　%s駅　所有物件 %d件を除却" (m/12+1) (month m) game.Board[entry.Station].Name entry.Count,x+30.f,y+78.f,21.f,orange)
            hud.Text("現金支出なし　　"+(if s.Month-m>=24 then "営業再開済み" else sprintf "復旧まであと%dか月" (24-s.Month+m)),x+31.f,y+125.f,18.f,teal)
            for i in 0..2 do
                let income=if isNull entry.Income then "記録なし" else money entry.Income[i]
                hud.Text(sprintf "%s　　簿価 %s　　年間減収 %s" s.Players[i].Name (money entry.Losses[i]) income,x+30.f,y+178.f+float32 i*48.f,19.f,ink)
            button "発進を再生" (x+27.f) (y+340.f) 180 teal (fun ()->replayStrike entry.Station)
            pager s.Incidents.Length
            bottom "閉じる" close
        elif s.Stage="accounts" || s.Stage="end" then
            let last=s.Stage="end"
            if last then
                for i in 0..89 do
                    let k=float32 i
                    let xx=(k*179.f+sin(k+float32(R.GetTime())*1.7f)*26.f+w)%w
                    let yy=(k*73.f+float32(R.GetTime())*(50.f+k%40.f))%h
                    R.DrawRectanglePro(rect xx yy 7 13,Numerics.Vector2.Zero,k*120.f+float32(R.GetTime())*94.f,[|gold;teal;white;orange|][i%4])
            popup (if last then "最終決算　総資産ランキング" else sprintf "%d年目の決算　収益を受け取りました" (s.Month/12))
            let ranked=[|0;1;2|] |> Array.sortByDescending game.Total
            for j,i in Array.indexed ranked do
                let yy=y+69.f+float32 j*107.f
                hud.Image("face"+string i,x+46.f,yy,70,70)
                hud.Text(sprintf "%d位  %s    %s" (j+1) s.Players[i].Name (money(game.Total i)),x+145.f,yy+1.f,26.f,(if j=0 then orange else ink))
                hud.Text(sprintf "決算収益  %s　目的地到着  %d回" (money(game.Annual i)) s.Players[i].Wins,x+146.f,yy+40.f,17.f,muted)
                if s.Incidents.Length>0 then
                    let amount=game.Loss((s.Month-1)/12,i)
                    hud.Text("当期　大仏災害による特別損失　"+money amount,x+146.f,yy+65.f,16.f,(if amount>0 then orange else muted))
            if s.Incidents.Length>0 then button "損害報告書" (x+262.f) (y+405.f) 193 ink (fun ()->page<-0;submenu<-"report")
            if last then
                free()
                button "再戦" (x+422.f) (y+16.f) 102 ink (fun ()->setup<-true)
                bottom "エンディング" (fun ()->ending<-Some s.Players[rank() |> Array.head].Name)
            else bottom "次の年へ" next
            button "工事台帳" (x+541.f) (y+16.f) 174 teal (fun ()->submenu<-"works")
        elif submenu="discard" then
            popup "返却するカードを選択"
            hud.Text("選んだ１枚を手放します。購入代金は戻りません。",x+30.f,y+78.f,18.f,muted)
            for i,k in Array.indexed p.Cards do
                button (k+"を返却") (x+38.f+float32(i%2)*338.f) (y+143.f+float32(i/2)*68.f) 320 ink (fun ()->game.Discard i;back())
            bottom "戻る" back
        elif submenu="store" then
            popup ("カード売店　"+money p.Cash)
            let full=p.Cards.Length>=6
            hud.Text((if full then "手札が満杯です。左下から１枚返却すると購入できます。" else "１停車につき１枚。晴れ晴れは雷雲があるときのみ販売。"),x+30.f,y+76.f,18.f,(if full then orange else muted))
            for i,(key,cost) in Array.indexed shopPrices do
                let can=p.Cash>=cost && not full && (key<>"晴れ晴れ" || s.Cloud=s.Turn)
                let xx=x+30.f+float32(i%2)*349.f
                let yy=y+115.f+float32(i/2)*70.f
                button (key+"　"+money cost) xx yy 330 (if can then teal else muted) (fun ()->if game.Shop key then close())
                hud.Text(explain key,xx+20.f,yy+46.f,14.f,ink)
            if p.Cards.Length>0 then button "手札を返却" (x+25.f) (y+405.f) 200 ink (fun ()->submenu<-"discard")
            bottom "戻る" close
        else
            hud.Card(20.f,18.f,346,71)
            hud.Image("flag",30.f,24.f,52,52)
            hud.Text(sprintf "%d年目 %d月   目的地" (s.Month/12+1) ((s.Month+3)%12+1),94.f,25.f,17.f,teal)
            hud.Text(sprintf "%s  あと%dマス" game.Board[s.Goal].Name (game.Distance s.Turn),93.f,48.f,23.f,ink)
            if destination>=0 then
                let l=trip.Path[trip.Index]
                let e=l.Track
                let op,route=net.Service e
                hud.Card(x,h-122.f,748,101)
                hud.Text(sprintf "%sへ   %d / %d区間    %s" (if local then clip 12 net.Places[destination].Name else game.Board[destination].Name) (trip.Index+1) trip.Path.Length mode[e.Kind],x+26.f,h-107.f,20.f,ink)
                hud.Text(clip 24 (if e.Kind=0 then op+route elif express e then "新設直通線　"+net.Places[l.Dest].Name else net.Places[l.Dest].Name),x+26.f,h-72.f,17.f,teal)
                button (string trip.Speed+"倍") (x+458.f) (h-95.f) 97 teal trip.ChangeSpeed
                button "一気に到着" (x+566.f) (h-95.f) 160 orange (fun ()->trip.Skip();finish())
            elif s.Stage="ready" && submenu="" then
                let ranked=rank()
                let line=min 119.f ((h-248.f)/3.f)
                for i=0 to 2 do
                    let yy=106.f+float32 i*line
                    let a=s.Players[i]
                    let spec=(if a.Big then "仏" else "−")+(if game.Available i then "四" else "−")
                    hud.Panel(18.f,yy,314,int line-6,(if i=s.Turn then gold else cream),0.26f)
                    if s.Turn<s.Humans then
                        hud.Hit(18.f,yy,314,int line-6,(fun ()->mark<-i;page<-0;submenu<-"assets")) |> ignore
                    hud.Image("face"+string i,23.f,yy+4.f,57,57)
                    let order=Array.findIndex ((=)i) ranked+1
                    let mono=game.Board |> Array.indexed |> Array.sumBy(fun (j,_)->if game.Owner j=i then 1 else 0)
                    hud.Text(sprintf "%d位 %s　残%d　独%d%s" order a.Name (game.Distance i) mono (if s.Cloud=i then " 雷" elif a.Slow then " 赤" else ""),85.f,yy+7.f,16.f,ink)
                    hud.Text("資産 "+money(game.Total i),85.f,yy+30.f,20.f,ink)
                    hud.Text("現金 "+money a.Cash+"　年 "+money(game.Annual i),34.f,yy+59.f,15.f,(if i=s.Turn then ink else teal))
                    hud.Text(sprintf "印 %d/3　手札 %d/6　特別 %s%s" a.Stamp.Length a.Cards.Length spec (if a.Guard>0 && s.Turn=i then " 笛"+string a.Guard else ""),34.f,yy+84.f,15.f,ink)
                hud.Card(x,h-124.f,748,102)
                hud.Text(p.Name+"  /  "+clip 12 (location p),x+28.f,h-107.f,21.f,ink)
                hud.Text("目的地賞金 "+money game.Payout,x+28.f,h-70.f,18.f,teal)
                if s.Turn<s.Humans then
                    if s.Incidents.Length>0 then button "損害報告書" (w-221.f) 74.f 202 teal (fun ()->page<-0;submenu<-"report")
                    button "工事台帳・調達" (w-221.f) (if s.Incidents.Length>0 then 127.f else 74.f) 202 ink (fun ()->submenu<-"works")
                    button "車掌日誌" (w-221.f) (if s.Incidents.Length>0 then 180.f else 127.f) 202 teal (fun ()->page<-0;submenu<-"history")
                    button "自社の物件台帳" (w-221.f) (if s.Incidents.Length>0 then 233.f else 180.f) 202 ink (fun ()->mark<-s.Turn;page<-0;submenu<-"assets")
                    if net.TxStopped then
                        let notice=if game.Restricted then "ＴＸ運休中　この駅は出目上限 −１" else "ＴＸ運休中　関東３駅の出目上限 −１"
                        let center=max 535.f (w*0.5f)
                        hud.Panel(center-196.f,h-173.f,392,39,cream,0.5f)
                        hud.Center(notice,center,h-154.f,17.f,orange)
                    if not p.Slow then button "カード" (x+389.f) (h-97.f) 128 teal hand
                    button (if p.Slow then "赤信号 1〜2" else "サイコロ") (x+536.f) (h-97.f) 184 orange (fun ()->newRoll "" 0)
                else hud.Text("考え中…",x+515.f,h-87.f,23.f,ink)
            elif s.Stage="ready" then
                if submenu="rail" then
                    popup ("第四学群　"+stop.Name+"駅から直通線を建設")
                    hud.Text("目的地を除く物件駅へ。工費は距離に連動、上限は3,000万円。",x+29.f,y+68.f,17.f,muted)
                    for j,i in Array.indexed game.Candidates do
                        let c=game.Board[i]
                        let goal=(game.Cost i)>p.Cash
                        btn (c.Name+" "+string(game.Cost i)) (x+26.f+float32(j%6)*117.f) (y+100.f+float32(j/6)*49.f) 110 (if goal then gold else ink) (if goal then ink else white) (fun ()->mark<-i;submenu<-"railConfirm")
                    hud.Text("他社の通行料　１区間 500万円",x+28.f,y+417.f,17.f,ink)
                    bottom "手札へ" hand
                elif submenu="railConfirm" then
                    let station=game.Board[mark].Name
                    popup "第四学群起動カード　建設発令"
                    hud.Text(stop.Name+"駅　〜　"+station+"駅",x+30.f,y+89.f,29.f,ink)
                    hud.Text(sprintf "最短 %dマス → 1マス　　工費 %s" (game.Steps mark) (money(game.Cost mark)),x+32.f,y+146.f,21.f,teal)
                    hud.Text("両方向に１マス。利用した他社から500万円を受領します。",x+30.f,y+210.f,19.f,ink)
                    hud.Text("つくばエクスプレスは今月いっぱい全線運休します。",x+30.f,y+252.f,19.f,ink)
                    hud.Text("発令と同時に保存します。続けてサイコロを振れます。",x+30.f,y+321.f,18.f,orange)
                    button "選び直す" (x+25.f) (y+405.f) 192 ink (fun ()->submenu<-"rail")
                    if p.Cash>=game.Cost mark then
                        bottom "地上展開を発令" (fun ()->
                            if game.Build mark then
                                submenu<-""
                                view.Fourth.Begin(net.Places[game.Place p.At].XY,net.Places[game.Place mark].XY,station,float32 game.Order.Runs/36.f))
                    else hud.Text("工費が不足しています",x+493.f,y+411.f,18.f,orange)
                elif submenu="strike" then
                    popup "飛天大仏　目標選択　／　相手の損失順"
                    hud.Text("独＝独占　数字＝主な所有者　迎＝迎撃可　雷＝雷雲　リ＝現在地",x+29.f,y+65.f,17.f,muted)
                    for j,i in Array.indexed game.Targets do
                        let own=game.Board[i].Shops |> Array.exists(fun b->s.Owner[b.Index]>=0)
                        btn (game.Board[i].Name+" "+game.Badge i) (x+26.f+float32(j%6)*117.f) (y+100.f+float32(j/6)*49.f) 110 (if own then gold else ink) (if own then ink else white) (fun ()->mark<-i;submenu<-"confirm")
                    hud.Text("金色は所有物件あり。自社物件も消滅します。",x+29.f,y+417.f,16.f,muted)
                    bottom "手札へ" hand
                elif submenu="confirm" then
                    let city=game.Board[mark]
                    popup ("目標　"+city.Name+"駅")
                    hud.Text("２年間営業停止。復旧後は全物件が未購入に戻ります。",x+28.f,y+82.f,19.f,orange)
                    for j,b in Array.indexed city.Shops do
                        let owner=s.Owner[b.Index]
                        let who=if owner<0 then "未購入" else s.Players[owner].Name
                        let yy=y+140.f+float32 j*62.f
                        hud.Text(b.Name+sprintf "　年 %s" (money(game.Profit b)),x+40.f,yy,21.f,ink)
                        hud.Text(who,x+336.f,yy,20.f,teal)
                        hud.Text(money(game.Value b),x+500.f,yy,20.f,ink)
                    match game.Defender mark with
                    | Some who->hud.Text(s.Players[who].Name+"が迎撃可能。遭遇戦で2本取ると破壊成功。",x+32.f,y+343.f,18.f,orange)
                    | None->hud.Text("発動後はサイコロを振れます。取り消しはできません。",x+32.f,y+343.f,18.f,muted)
                    button "選び直す" (x+25.f) (y+405.f) 192 ink (fun ()->submenu<-"strike")
                    bottom "奈良から発進！" (fun ()->
                        game.Declare mark
                        dispatch mark)
                elif submenu="number" then
                    popup "指定席　出目を選ぶ"
                    for i=1 to 6 do button (string i) (x+48.f+float32(i-1)*110.f) (y+130.f) 88 teal (fun ()->newRoll "指定席" i)
                    bottom "手札へ" hand
                elif submenu="attack" then
                    popup (selected+"　相手を選択")
                    hud.Text(explain selected+"。まもり笛で防がれる場合もあります。",x+30.f,y+88.f,19.f,ink)
                    for j=1 to 2 do
                        let who=(s.Turn+j)%3
                        let a=s.Players[who]
                        let disabled=game.Issue(selected,who)
                        let yy=y+134.f+float32(j-1)*110.f
                        hud.Image("face"+string who,x+30.f,yy,80,80)
                        hud.Text(a.Name+"　"+clip 13 (location a),x+128.f,yy+8.f,20.f,ink)
                        hud.Text(sprintf "あと%dマス　手札%d枚　資産 %s" (game.Distance who) a.Cards.Length (money(game.Total who)),x+128.f,yy+45.f,16.f,teal)
                        if disabled="" then button "発動する" (x+527.f) (yy+11.f) 174 orange (fun ()->newRoll selected who)
                        else hud.Text(disabled,x+534.f,yy+17.f,18.f,muted)
                    bottom "手札へ" hand
                else
                    popup (sprintf "手札を選ぶ　%d / 6" p.Cards.Length)
                    if p.Big then btn "飛天大仏　１回限り" (x+382.f) (y+62.f) 319 gold ink (fun ()->submenu<-"strike")
                    else hud.Text("飛天大仏　発進済み",x+401.f,y+73.f,18.f,muted)
                    if game.Unused && p.Local="" then button "第四学群起動　１回限り" (x+42.f) (y+62.f) 318 ink (fun ()->submenu<-"rail")
                    else hud.Text((if game.Unused then "建設には急行駅に戻ります" else "第四学群　発令済み"),x+48.f,y+73.f,18.f,muted)
                    if p.Cards.Length=0 then hud.Text("通常カードなし",x+40.f,y+152.f,20.f,muted)
                    for i,k in Array.indexed p.Cards do
                        let disabled=if attack k then "" else game.Issue(k,0)
                        let caption=k+"　"+(if disabled="" then explain k else disabled)
                        button caption (x+42.f+float32(i%2)*340.f) (y+130.f+float32(i/2)*52.f) 318 (if disabled="" then teal else muted) (fun ()->
                            if attack k then selected<-k;submenu<-"attack"
                            elif k="指定席" then submenu<-"number"
                            elif disabled="" then newRoll k 0)
                    hud.Text("通常札は使用後に出発。まもり笛は３手番内に１回、妨害を防ぎます。",x+38.f,y+312.f,17.f,ink)
                    hud.Text("飛天大仏に対抗できるのは第四学群だけです。",x+38.f,y+349.f,17.f,muted)
                    if p.Cards.Length>0 then button "手札を返却" (x+26.f) (y+405.f) 202 ink (fun ()->submenu<-"discard")
                    bottom "戻る" close
            elif s.Stage="choose" && time>0. then
                hud.Card(w/2.f-125.f,h/2.f-84.f,250,168)
                hud.Image("dice",w/2.f-103.f,h/2.f-49.f,94,94)
                hud.Text(string(if time>0.27 then Random.Shared.Next(1,7) else s.Roll)+"マス",w/2.f,h/2.f-17.f,29.f,ink)
            elif s.Stage="choose" then
                let towns=if regional then game.Branches() else [||]
                let grouped=regional && town<0
                let street=if regional && town>=0 then snd towns[town] elif local && not regional then game.Local() else [||]
                let opts=if grouped then Array.map fst towns elif local then Array.map fst street else game.Options()
                let title=if s.Ticket="空の旅" then "空の旅" else sprintf "%dマス" s.Roll
                let label=if regional && town>=0 then net.Towns[fst towns[town]].Name else p.Name
                popup (hud.Fit(sprintf "%s　%s　%d候補" label title opts.Length,26.f,307.f))
                if s.Ticket<>"空の旅" then
                    button "急行" (x+349.f) (y+15.f) 92 (if local then muted else teal) (fun ()->selectMode false false)
                    button "街なか" (x+450.f) (y+15.f) 106 (if local && not regional then teal else muted) (fun ()->selectMode true false)
                    button (if regional && town>=0 then "市区町村へ" else "各駅・バス") (x+565.f) (y+15.f) 156 (if regional then teal else muted) allStops
                if opts.Length=0 then hud.Text("この出目では街なかの停留所に進めません。",x+29.f,y+149.f,18.f,ink)
                let last=max 0 (opts.Length-10)
                offset<-Math.Clamp(offset-int(R.GetMouseWheelMove())*2,0,last)
                for i=offset to min (opts.Length-1) (offset+9) do
                    let target=opts[i]
                    let label,color=
                        if grouped then
                            let t=net.Towns[target]
                            sprintf "%s %s　%d地点" t.Pref t.Name (snd towns[i]).Length,teal
                        elif local then
                            let _,legs=street[i]
                            let leg=Array.last legs
                            mode[leg.Track.Kind]+"　"+clip 15 net.Places[target].Name,teal
                        else
                            let a=game.Board[target]
                            let fee=if game.Owner target=s.Turn then 0 else game.Fee target
                            let fare=game.Tolls target
                            let color=match a.Type with "blue"->teal |"red"->orange |"yellow"->gold |_->if fee>0 then orange else ink
                            let caption=if target=s.Goal then "目的地！" else sprintf "残%d" (game.Remaining target)
                            let cost=if fee+fare>0 then sprintf " −%d" (fee+fare) else ""
                            a.Name+" "+game.Badge target+" "+caption+cost,color
                    btn label (x+33.f+float32((i-offset)%2)*345.f) (y+79.f+float32((i-offset)/2)*60.f) 331 color (if color=gold then ink else white) (fun ()->if grouped then town<-i;offset<-0 else travel target)
                hud.Text((if grouped then "市区町村を選んで各駅・バスの降車地点を指定。駅や停留所を１マスずつ進みます。" elif local then "次の手で１マス使い急行駅へ。街なかでは停留所ごとに１マスです。" else "独＝独占　被＝被災　済＝改修済　迎＝迎撃可　リ＝現在地　雷＝雷雲　−＝料金（万円）"),x+32.f,y+372.f,15.f,muted)
                if opts.Length>10 then
                    if offset>0 then button "前へ" (x+33.f) (y+409.f) 150 ink (fun ()->offset<-max 0 (offset-10))
                    if offset<last then bottom "次へ" (fun ()->offset<-min last (offset+10))
                hud.Center(clip 17 s.Record,x+365.f,y+427.f,16.f,teal)
            elif s.Stage="landed" then
                let street=p.Local<>""
                let human=s.Turn<s.Humans
                let badge=if street then "街なか" else game.Badge p.At
                popup (hud.Fit(p.Name+"　"+location p+"　"+badge+"　"+money p.Cash,26.f,690.f))
                let rows=wrap 37 s.Record
                let pages=max 1 ((rows.Length+1)/2)
                for j=2*page to min (rows.Length-1) (2*page+1) do
                    hud.Text(rows[j],x+28.f,y+64.f+float32(j%2)*23.f,17.f,orange)
                if pages>1 then
                    button (sprintf "%d/%d" (page+1) pages) (x+666.f) (y+61.f) 64 teal (fun ()->page<-(page+1)%pages)
                if not street && stop.Photo<>"" then
                    hud.ImageFit(stop.Photo,x+26.f,y+118.f,300,205)
                    hud.Hit(x+26.f,y+118.f,300,205,(fun ()->photo<-Some p.At)) |> ignore
                    hud.Text(hud.Fit(stop.Credit,13.f,296.f),x+28.f,y+330.f,13.f,muted)
                    hud.Text("写真を押すと拡大・出典表示",x+28.f,y+354.f,15.f,teal)
                else
                    hud.Image("face"+string s.Turn,x+78.f,y+149.f,163,163)
                    if street then
                        hud.Text("最寄り急行駅　"+stop.Name,x+305.f,y+177.f,22.f,ink)
                        hud.Text("復帰に１マス使います。",x+305.f,y+224.f,18.f,teal)
                    elif stop.Type="yellow" then
                        hud.Text("カード売店　１停車１枚",x+305.f,y+172.f,22.f,ink)
                        if s.Shopped then hud.Text("この駅では購入済みです",x+307.f,y+232.f,18.f,teal)
                        elif human then button "売店を開く" (x+306.f) (y+228.f) 243 teal (fun ()->submenu<-"store")
                    else
                        hud.Text(seasonName[season s.Month]+"の運行精算",x+307.f,y+175.f,24.f,teal)
                        hud.Text("総資産　"+money(game.Total s.Turn),x+307.f,y+228.f,20.f,ink)
                if not street then
                    for i,b in Array.indexed stop.Shops do
                        let yy=y+118.f+float32 i*88.f
                        let owner=s.Owner[b.Index]
                        let can=owner= -1 && b.Price<=p.Cash && human
                        let label=if owner=s.Turn then sprintf " Lv%d" s.Level[b.Index] else ""
                        let price=if owner=s.Turn && s.Level[b.Index]<2 then "改装 "+money(game.UpgradeCost b) else money(game.Value b)
                        let income=game.Profit b*(if game.Owner p.At>=0 then 2 else 1)
                        hud.Text(hud.Fit(b.Name+label,18.f,252.f),x+349.f,yy,18.f,ink)
                        hud.Text(price+" / 年 "+money income,x+349.f,yy+26.f,14.f,muted)
                        if b.Index=6 then hud.Text("※ 地下調達契約あり",x+349.f,yy+49.f,14.f,teal)
                        if can then button "買う" (x+619.f) yy 103 teal (fun ()->game.Buy b)
                        elif human && game.CanImprove b then button "改装" (x+619.f) yy 103 orange (fun ()->game.Improve b)
                        else hud.Text((if owner= -2 then "消滅" elif owner>=0 then s.Players[owner].Name else "未購入"),x+625.f,yy+5.f,17.f,muted)
                if human then
                    hud.Text("同駅を独占すると年収２倍。改装は再訪時に。",x+30.f,y+416.f,17.f,muted)
                    bottom "次の手番へ" next
        if game.SaveError && not setup then
            hud.Panel(15.f,2.f,264,26,orange,0.4f)
            hud.Text("保存失敗　空き容量をご確認ください",25.f,6.f,14.f,white)
        hud.Finish()