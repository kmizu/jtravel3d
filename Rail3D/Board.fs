module Rail3D.Board

open System
open System.IO
open System.Text.Json
open System.Collections.Generic
open Rail3D.Transit
open Rail3D.Journey
open Rail3D.Scene
open Rail3D.View
open Raylib_cs

type Shop={Index:int;Name:string;Price:int;Profit:int}
type Stop={Id:string;Name:string;Type:string;Links:string[];Photo:string;Credit:string;Shops:Shop[]}
type Player={Name:string;mutable Cash:int;mutable At:int;mutable Cards:string[];mutable Wins:int;mutable Stamp:int[];mutable Slow:bool;mutable Big:bool}
type Incident={Month:int;Station:int;Losses:int[];Count:int}
type Works={Month:int;Builder:int;Origin:int;Terminal:int;Cost:int;Before:int}
type Order={Month:int;Power:int;Runs:int;Labs:int;Payee:int;Value:int}
let worksCost=1200
let private activity m launches=
    let labs=4+((m*7+m/3+3)%9)
    let runs=18+labs*2+launches*9
    let power=530+labs*126+runs*29+launches*6810
    labs,runs,power
type Battle={Month:int;Station:int;Attacker:int;Defender:int;Points:int[];mutable Protected:bool}
type State={mutable Battles:Battle[];mutable Alert:int;mutable Lines:Works[];mutable Deliveries:Order[];Players:Player[];mutable Incidents:Incident[];Owner:int[];mutable Goal:int;mutable Turn:int;mutable Month:int;Years:int;Humans:int;mutable Stage:string;mutable Roll:int;mutable Record:string;mutable Cloud:int;mutable Left:int}
let boardPath=Path.Combine(Path.GetDirectoryName savePath,"board3d.json")
let money (m:int)=sprintf "%s万円" (m.ToString("N0"))
let cards=[|"指定席";"急行";"新幹線";"臨時収入";"晴れ晴れ";"赤信号"|]

type Match(net:Network,testing)=
    let board=JsonSerializer.Deserialize<Stop[]>(File.ReadAllText "maps/board.json")
    let place=board |> Array.map(fun s->
        let i=net.Towns |> Array.findIndex(fun t->t.Hub=s.Id)
        net.Anchor i)
    let index=board |> Array.mapi(fun i s->s.Id,i) |> Map.ofArray
    let original=board |> Array.map(fun s->s.Links |> Array.map(fun n->index[n]))
    let mutable adjacent=original
    let property=board |> Array.collect _.Shops |> Array.sortBy _.Index
    let stops=board |> Array.indexed |> Array.filter(fun (_,s)->s.Shops.Length>0) |> Array.map fst
    let rng=if testing then Random(913) else Random()
    let fresh years humans =
        {Players=Array.init 3 (fun i->
            {Name=(if i<humans then (if humans=1 then "あなた" else sprintf "%dP" (i+1)) else (if i=1 then "あかね" else "みどり"))
             Cash=10000;At=index["東京"];Cards=[|"急行";"指定席";"赤信号"|];Wins=0;Stamp=[||];Slow=false;Big=true})
         Battles=[||];Alert= -1;Lines=[||];Deliveries=[||];Incidents=[||];Owner=Array.create property.Length -1;Goal=index["京都"];Month=0;Turn=0;Stage="ready";Years=years;Humans=humans;Roll=0;Record="";Cloud= -1;Left=0}
    let saved()=
        try
            let game=JsonSerializer.Deserialize<State>(File.ReadAllText boardPath)
            if isNull game.Battles then game.Battles<-[||];game.Alert<- -1
            if isNull game.Lines then game.Lines<-[||]
            if isNull game.Deliveries then game.Deliveries<-[||]
            if isNull game.Incidents then game.Incidents<-[||]
            if game.Players.Length=3 && game.Owner.Length=property.Length then Some game else None
        with _ ->None
    let mutable s=fresh 1 1
    let save()=
        if not testing then
            Directory.CreateDirectory(Path.GetDirectoryName boardPath)|>ignore
            File.WriteAllText(boardPath+".tmp",JsonSerializer.Serialize s)
            File.Move(boardPath+".tmp",boardPath,true)
    let p()=s.Players[s.Turn]
    let dice()=rng.Next(1,7)
    let distances()=Array.init board.Length (fun first->
        let result=Array.create board.Length 999
        result[first]<-0
        let q=Queue<int>()
        q.Enqueue first
        while q.Count>0 do
            let a=q.Dequeue()
            for b in adjacent[a] do
                if result[b]=999 then result[b]<-result[a]+1;q.Enqueue b
        result)
    let mutable dist=distances()
    let launches()=
        Array.sumBy(fun (e:Works)->if e.Month=s.Month then 1 else 0) s.Lines +
        Array.sumBy(fun (e:Battle)->if e.Month=s.Month then 1 else 0) s.Battles
    let halted()=launches()>0
    let rebuild()=
        adjacent<-Array.copy original
        for e in s.Lines do
            let a,b=e.Origin,e.Terminal
            adjacent[a]<-Array.append adjacent[a] [|b|]
            adjacent[b]<-Array.append adjacent[b] [|a|]
        dist<-distances()
        net.Configure(s.Lines |> Array.map(fun e->place[e.Origin],place[e.Terminal]),halted())
    let available who=
        not(Array.exists(fun (e:Works)->e.Builder=who) s.Lines || Array.exists(fun b->b.Defender=who) s.Battles)
    let unused()=available s.Turn
    let defender i=
        [|1;2|] |> Array.map(fun d->(s.Turn+d)%3)
        |> Array.filter(fun who->available who && s.Players[who].Cash>=worksCost && not s.Players[who].Slow)
        |> Array.map(fun who->who,(board[i].Shops |> Array.sumBy(fun shop->if s.Owner[shop.Index]=who then shop.Price else 0)))
        |> Array.filter(fun (_,price)->price>0)
        |> Array.sortByDescending snd |> Array.tryHead |> Option.map fst
    let candidates()=stops |> Array.filter(fun i->dist[(p()).At][i]>1 && place[(p()).At]<>place[i])
    let build i=
        let player=p()
        if s.Stage<>"ready" || s.Turn>=s.Humans || player.Slow || player.Cash<worksCost || not(unused()) || not(Array.contains i (candidates())) then false else
        let e={Month=s.Month;Builder=s.Turn;Origin=player.At;Terminal=i;Cost=worksCost;Before=dist[player.At][i]}
        player.Cash<-player.Cash-worksCost
        s.Lines<-Array.append s.Lines [|e|]
        rebuild()
        s.Record<-board[e.Origin].Name+"〜"+board[i].Name+"　直通線開業"
        save()
        true
    let order()=
        let launches=launches()
        let labs,runs,power=activity s.Month launches
        let recipient=s.Owner[board[index["東京"]].Shops[0].Index]
        let amount=if recipient= -2 then 0 else 2*labs+runs+4*launches
        {Month=s.Month;Power=power;Runs=runs;Labs=labs;Payee=recipient;Value=amount}
    let options()=
        let mutable states=Set.singleton(-1,(p()).At)
        for _ in 1..s.Roll do
            states<-set [for prev,a in states do
                            for b in adjacent[a] do
                                if b<>prev || adjacent[a].Length=1 then yield a,b]
        states |> Seq.map snd |> Seq.distinct |> Seq.sortBy(fun i->dist[i][s.Goal]) |> Seq.toArray
    let total i=
        s.Players[i].Cash+(property |> Array.sumBy(fun b->if s.Owner[b.Index]=i then b.Price else 0))
    let annual i=
        board |> Array.sumBy(fun stop->
            let rate=if Array.forall(fun b->s.Owner[b.Index]=i) stop.Shops then 2 else 1
            stop.Shops |> Array.sumBy(fun b->if s.Owner[b.Index]=i then b.Profit*rate else 0))
    let win i=if i=0 then "優勝" else sprintf "%d位" (i+1)
    let card k=
        let player=p()
        if player.Cards.Length<6 then
            player.Cards<-Array.append player.Cards [|k|]
            k+"を入手！"
        else player.Cash<-player.Cash+1500;"カード満杯　＋1500万円"
    let ruined i=board[i].Shops.Length>0 && s.Owner[board[i].Shops[0].Index]= -2
    let wreck i=
        let losses=Array.zeroCreate<int> s.Players.Length
        let mutable count=0
        for b in board[i].Shops do
            let who=s.Owner[b.Index]
            if who>=0 then
                losses[who]<-losses[who]+b.Price
                count<-count+1
            s.Owner[b.Index]<- -2
        // The write-off has already reduced Total via Owner. Cash is untouched.
        let entry={Month=s.Month;Station=i;Losses=losses;Count=count}
        s.Incidents<-Array.append s.Incidents [|entry|]
        s.Record<-board[i].Name+"駅の全物件が消滅！"
    let canStrike i=s.Stage="ready" && (p()).Big && s.Turn<s.Humans && not (p()).Slow && Array.contains i stops && not(ruined i)
    let destroy i=
        if not(canStrike i) then false else
        (p()).Big<-false
        wreck i
        save()
        true
    let respond intercept=
        if s.Stage="response" then
            let i=s.Alert
            match defender i with
            | Some who when intercept->
                let cpu=who>=s.Humans
                let b={Month=s.Month;Station=i;Attacker=s.Turn;Defender=who;Protected=false
                       Points=(if cpu then [|-1;53;-1;62;-1;69|] else Array.create 6 -1)}
                s.Players[who].Cash<-s.Players[who].Cash-worksCost
                s.Battles<-Array.append s.Battles [|b|]
                s.Stage<-"duel"
                rebuild()
            | _->wreck i;s.Stage<-"ready"
            s.Alert<- -1
            save()
    let declare i=
        if canStrike i then
            match defender i with
            | None->destroy i |> ignore
            | Some who->
                (p()).Big<-false
                s.Alert<-i
                s.Stage<-"response"
                if who>=s.Humans then respond true else save()
    let resolve()=
        if s.Stage="duel" then
            let b=Array.last s.Battles
            if Array.forall ((<=)0) b.Points then
                let n=[0;2;4] |> List.sumBy(fun j->if b.Points[j+1]>=b.Points[j] then 1 else 0)
                b.Protected<-n>=2
                if b.Protected then s.Record<-board[b.Station].Name+"駅　迎撃成功　損害なし"
                else wreck b.Station
                s.Stage<-"ready"
                save()
    let roll key n=
        let player=p()
        if s.Stage="ready" && (key="" || (not player.Slow && Array.contains key player.Cards)) then
            if key<>"" then player.Cards<-Array.removeAt (Array.findIndex ((=)key) player.Cards) player.Cards
            if key="臨時収入" then player.Cash<-player.Cash+2000
            if key="晴れ晴れ" && s.Cloud=s.Turn then s.Cloud<- -1
            if key="赤信号" then s.Players[(s.Turn+1)%3].Slow<-true
            s.Roll<-(if player.Slow then rng.Next(1,3) elif key="指定席" then Math.Clamp(n,1,6) elif key="急行" then dice()+dice() elif key="新幹線" then dice()+dice()+dice() else dice())
            player.Slow<-false
            s.Stage<-"choose"
            save()
    let arrive i=
        if s.Stage<>"choose" || not(Array.contains i (options())) then invalidOp "Invalid board move"
        let player=p()
        player.At<-i
        let city=board[i]
        let year=s.Month/12+1
        let note=ResizeArray<string>()
        if i=s.Goal then
            let prize=9000+year*2000
            player.Wins<-player.Wins+1
            player.Cash<-player.Cash+prize
            s.Cloud<-[0..2] |> List.filter ((<>)s.Turn) |> List.maxBy(fun a->dist[s.Players[a].At][i])
            s.Left<-3
            let next=stops |> Array.filter(fun j->dist[i][j]>=5 && Array.forall(fun (a:Player)->a.At<>j) s.Players)
            s.Goal<-next[rng.Next(next.Length)]
            note.Add("一番乗り！ ＋"+money prize+"　次は"+board[s.Goal].Name)
        elif city.Type="blue" || city.Type="red" then
            let sign=if city.Type="blue" then 1 else -1
            let value=sign*(dice()+3)*year*200
            player.Cash<-player.Cash+value
            note.Add((if sign>0 then "臨時収入 ＋" else "出費 ")+money value)
        elif city.Type="yellow" then note.Add(card cards[rng.Next(cards.Length)])
        else
            let owner=s.Owner[city.Shops[0].Index]
            if owner>=0 && owner<>s.Turn && Array.forall(fun b->s.Owner[b.Index]=owner) city.Shops then
                let fee=city.Shops |> Array.sumBy _.Profit |> fun a->a*2/5
                player.Cash<-player.Cash-fee
                s.Players[owner].Cash<-s.Players[owner].Cash+fee
                note.Add("独占料 −"+money fee)
        if ruined i then note.Add("被災地　全物件は無効です")
        if city.Shops.Length>0 && not(ruined i) && not(Array.contains i player.Stamp) then
            player.Stamp<-Array.append player.Stamp [|i|]
            if player.Stamp.Length=3 then
                player.Stamp<-[||];player.Cash<-player.Cash+3000
                note.Add("3駅達成！ ＋3000万円 "+card "急行")
        if s.Cloud=s.Turn then
            player.Cash<-player.Cash-1200;s.Left<-s.Left-1;note.Add("雷雲 −1200万円")
            if s.Left=0 then s.Cloud<- -1
        s.Record<-String.concat "　" note
        s.Stage<-"landed"
        save()
    let buy (b:Shop)=
        if s.Stage="landed" && s.Owner[b.Index]= -1 && (p()).Cash>=b.Price && Array.contains b board[(p()).At].Shops then
            s.Owner[b.Index]<-s.Turn
            (p()).Cash<-(p()).Cash-b.Price
            save()
    let advance()=
        s.Turn<-(s.Turn+1)%3
        s.Stage<-"ready"
        if s.Turn=0 then
            let entry=order()
            if entry.Payee>=0 then s.Players[entry.Payee].Cash<-s.Players[entry.Payee].Cash+entry.Value
            s.Deliveries<-Array.append s.Deliveries [|entry|]
            let ended=halted()
            s.Month<-s.Month+1
            if ended then rebuild()
            if s.Month%12=0 then
                for i in 0..2 do s.Players[i].Cash<-s.Players[i].Cash+annual i
                s.Stage<-if s.Month=s.Years*12 then "end" else "accounts"
        save()
    member _.Unused=unused()
    member _.Order=order()
    member _.Candidates=candidates()
    member _.Build i=build i
    member _.Steps i=dist[(p()).At][i]
    member _.Board=board
    member _.Loss(year,i)=s.Incidents |> Array.sumBy(fun entry->if entry.Month/12=year then entry.Losses[i] else 0)
    member _.Ruined i=ruined i
    member _.Targets=stops |> Array.filter(ruined >> not)
    member private _.Destroy i=destroy i
    member _.Defender i=defender i
    member _.Declare i=declare i
    member _.Respond intercept=respond intercept
    member _.Resolve()=resolve()
    member _.Checkpoint()=if s.Stage="duel" then save()
    member _.Ruins=stops |> Array.filter ruined |> Array.map(fun i->net.Places[place[i]].XY)
    member _.Place i=place[i]
    member _.State=s
    member _.Options()=options()
    member _.Remaining i=dist[i][s.Goal]
    member _.Player=p()
    member _.Total i=total i
    member _.Annual i=annual i
    member _.Start(y,h)=s<-fresh y h;rebuild();save()
    member _.Resume()=match saved() with Some state->s<-state;rebuild();true | _->false
    member _.Roll(k,n)=roll k n
    member _.Arrive i=arrive i
    member _.Buy b=buy b
    member _.Next()=
        if s.Stage="accounts" then s.Stage<-"ready";save()
        elif s.Stage="landed" then advance()
    member _.CPU()=
        let player=p()
        if s.Stage="ready" then
            let d=dist[player.At][s.Goal]
            let key=
                if player.Slow then ""
                elif d>0 && d<=6 && Array.contains "指定席" player.Cards then "指定席"
                elif player.Cards.Length>0 then player.Cards[0] else ""
            roll key d
        if s.Stage="choose" then arrive (options()[0])
        if s.Stage="landed" then
            for b in board[player.At].Shops |> Array.sortBy _.Price do buy b
    member this.Audit()=
        this.Start(1,3)
        let city=index["大阪"]
        let stores=board[city].Shops
        for cpu,win in [true,true;true,false;false,true;false,false] do
            this.Start(1,if cpu then 1 else 3)
            s.Owner[stores[0].Index]<-1
            declare city
            if not cpu then
                if s.Stage<>"response" then failwith "Owner priority"
                s<-JsonSerializer.Deserialize<State>(JsonSerializer.Serialize s)
                respond true
            if s.Stage<>"duel" || not net.TxStopped || ruined city || (p()).Big || available 1 then failwith "Interception"
            let b=Array.last s.Battles
            b.Points[0]<-(if win then 0 else 98)
            resolve()
            if s.Stage<>"duel" then failwith "Unfinished duel"
            s<-JsonSerializer.Deserialize<State>(JsonSerializer.Serialize s)
            let b=Array.last s.Battles
            for j in [0;2;4] do
                if j>0 then b.Points[j]<-b.Points[0]
                if not cpu then b.Points[j+1]<-65
            resolve();resolve();respond true;declare city
            if s.Stage<>"ready" || b.Protected<>win || ruined city=win || s.Players[1].Cash<>8800 || s.Incidents.Length<>(if win then 0 else 1) || s.Battles.Length<>1 then failwith "Encounter settlement"
        this.Start(1,3)
        s.Owner[stores[0].Index]<-1
        declare city;respond false
        if not(ruined city) || not(available 1) || s.Players[1].Cash<>10000 then failwith "Stand down"
        printfn "PASS Encounter CPU and local, both victories, decline, interruption and idempotent settlement"
        this.Start(1,3)
        for j,b in Array.indexed stores do s.Owner[b.Index]<-j%2
        let t0,t1=total 0,total 1
        if not(this.Destroy city) || this.Destroy(index["東京"]) || this.Destroy city then failwith "Invalid card usage"
        let a,b=this.Loss(0,0),this.Loss(0,1)
        if t0-total 0<>a || t1-total 1<>b || s.Incidents[0].Count<>3 || this.Loss(1,0)<>0 || s.Players[0].Cash<>10000 then failwith "Loss mismatch"
        if s.Players[0].Big || not(ruined city) || annual 0<>0 || annual 1<>0 || total 0>=t0 || total 1>=t1 then failwith "Invalid damage"
        let restored=JsonSerializer.Deserialize<State>(JsonSerializer.Serialize(s))
        s<-restored
        if this.Loss(0,0)<>a || this.Loss(0,1)<>b then failwith "Lost ledger on reload"
        printfn "PASS owners' losses: %d + %d, no double deduction or duplicate charge next year" a b
        s.Stage<-"landed"
        (p()).At<-city
        for b in stores do buy b
        if stores |> Array.exists(fun b->s.Owner[b.Index]<> -2) then failwith "Purchase resurrected a burnt asset"
        this.Next()
        if this.Destroy city || not (this.Destroy(index["東京"])) || this.Ruins.Length<>2 then failwith "Second player"
        printfn "PASS strike targets: mixed ownership, asset loss, income, purchase lock, once per player, JSON roundtrip and two scars"
        this.Start(3,1)
        let target=index["京都"]
        let start=index["東京"]
        let first=place[start]
        let last=place[target]
        let originalDistance=this.Remaining start
        if originalDistance<=1 || this.Build start || not(this.Build target) || this.Build city then failwith "Card eligibility"
        if this.Remaining start<>1 || not net.TxStopped || net.TxLinks<19 || (p()).Cash<>8800 then failwith "Network activation"
        s<-JsonSerializer.Deserialize<State>(JsonSerializer.Serialize s)
        rebuild()
        let ride=Trip(net,true)
        for a,b in [first,last;last,first] do
            ride.Position(a)
            ride.Select b
            if ride.Path.Length<>1 || not(express ride.Path[0].Track) || not(express ((net.Route(a,b)).[0].Track)) then failwith "New route invisible"
            ride.Go()
            for _ in 0..610 do ride.Update(1./60.)
            if ride.Here<>b then failwith "Train not arriving"
        s.Owner[board[start].Shops[0].Index]<-0
        let before=(p()).Cash
        let value=this.Order.Value
        for _ in 1..3 do advance()
        if s.Deliveries.Length<>1 || net.TxStopped || (p()).Cash<>before+value || this.Unused || this.Remaining start<>1 then failwith "Month boundary"
        s.Turn<-1
        this.CPU()
        if (p()).At<>target || (p()).Wins<>1 then failwith "CPU did not use works"
        printfn "PASS Fourth: %d to 1 spaces, save/reload, CPU, both train directions, %d TX links, monthly delivery" originalDistance net.TxLinks
        this.Start(1,1)
        if this.Remaining start<>originalDistance || net.Works.Count<>0 then failwith "Leaked line"
        for years in [1;3;5;10] do
            this.Start(years,1)
            let mutable turns=0
            while s.Stage<>"end" do
                if s.Stage<>"accounts" then this.CPU();turns<-turns+1
                this.Next()
            if turns<>36*years then invalidOp "board turns"
            printfn "PASS %d-year match, %d turns, %d goals, %d assets" years turns (s.Players |> Array.sumBy _.Wins) (s.Owner |> Array.filter((<=)0) |> Array.length)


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
    let mutable phase=""
    let sync()=
        trip.Position(game.Place game.Player.At)
        submenu<-"";destination<- -1;offset<-0
        view.Home()
        view.SetRuins game.Ruins
        hold<-0.55
    let dispatch i=
        let s=game.State
        let station k=game.Board[k].Name+"駅",net.Places[game.Place k].XY
        submenu<-""
        if s.Stage="duel" then
            let b=Array.last s.Battles
            let name,xy=station b.Station
            let mode=if b.Defender<s.Humans then "versus" else "attack"
            view.Duel.Start(name,xy,mode,b.Points,game.Checkpoint)
        elif s.Stage="ready" && game.Ruined i then
            view.SetRuins game.Ruins
            let name,xy=station i
            view.Strike.Begin(name,xy)
    let leave()=
        net.Configure([||],false)
        view.SetRuins [||]
        trip.BoardMode false
        view.Home()
        opened<-false
    let newRoll card n=
        game.Roll(card,n)
        submenu<-""
        time<-0.75
        offset<-0
    let travel i=
        destination<-i
        trip.Select(game.Place i)
        if trip.Ready then trip.Go()
    let finish()=
        game.Arrive destination
        sync()
    let mutable mark= -1
    let mutable sheet=0
    member _.CloseYearForTest()=
        if not testing then invalidOp "Cannot simulate a live year"
        while game.State.Stage<>"end" && game.State.Stage<>"accounts" do
            game.CPU()
            game.Next()
        sync()
    member _.ResolveDuel()=game.Resolve();sync()
    member _.Works=game.State.Lines
    member _.IsRuined i=game.Ruined i
    member _.Stage=if setup then "setup" else game.State.Stage
    member _.Purchases=if opened then Array.sumBy(fun owner->if owner>=0 then 1 else 0) game.State.Owner else 0
    member _.Active=opened
    member _.Open()=opened<-true;setup<-true;submenu<-"";destination<- -1;time<-0.
    member _.Update(dt:float)=
        let s=game.State
        hold<-max 0. (hold-dt)
        time<-max 0. (time-dt)
        if not setup then
            view.Input()
            if s.Stage="duel" then dispatch -1
            elif destination>=0 then
                trip.Update(dt)
                if not trip.Ready then finish()
            elif s.Turn>=s.Humans && s.Stage="ready" && hold<=0. then
                game.CPU();sync();hold<-1.55
            elif s.Turn>=s.Humans && s.Stage="landed" && hold<=0. then
                game.Next();sync()
        if CBool.op_Implicit(R.IsKeyPressed KeyboardKey.Escape) then leave()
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
        if setup then
            popup "にっぽん！レール日和　3Dすごろく"
            hud.Text("全国93駅で物件を買い、最後の決算で総資産トップを目指そう。",x+30.f,y+73.f,18.f,muted)
            hud.Text("遊ぶ年数",x+31.f,y+137.f,20.f,ink)
            for i,k in Array.indexed [|1;3;5;10|] do
                button (string k+"年") (x+174.f+float32 i*128.f) (y+126.f) 116 (if k=years then teal else muted) (fun ()->years<-k)
            hud.Text("プレイヤー",x+31.f,y+210.f,20.f,ink)
            for i=1 to 3 do
                button (sprintf "%d人＋CPU%d人" i (3-i)) (x+174.f+float32(i-1)*180.f) (y+200.f) 168 (if i=humans then teal else muted) (fun ()->humans<-i)
            hud.Text("途中経過はひとり旅と別に自動保存します。",x+32.f,y+278.f,19.f,muted)
            hud.Text("新しく始めると、前の3D対戦の保存データを上書きします。",x+32.f,y+311.f,17.f,muted)
            free()
            if File.Exists boardPath then button "つづきから" (x+257.f) (y+405.f) 218 teal (fun ()->if game.Resume() then setup<-false;trip.BoardMode true;sync())
            bottom "新しく始める" (fun ()->game.Start(years,humans);setup<-false;trip.BoardMode true;sync())
        elif s.Stage="response" then
            let i=s.Alert
            let who=s.Players[game.Defender i |> Option.get]
            popup (who.Name+"　緊急出動の照会")
            hud.Text(p.Name+"の飛天大仏が"+game.Board[i].Name+"駅に接近中。",x+32.f,y+88.f,23.f,orange)
            hud.Text("筑嶺四号で迎撃すると第四学群起動カードと1,200万円を使います。",x+32.f,y+150.f,18.f,ink)
            hud.Text("新線は建設しません。見送ると駅の全物件が消滅します。",x+32.f,y+188.f,18.f,ink)
            hud.Text(p.Name+" は A キー　　"+who.Name+" は L キー",x+32.f,y+265.f,22.f,teal)
            hud.Text("合図の中心に近い方が一本。全3回、同点は四号の防衛成功。",x+32.f,y+312.f,18.f,muted)
            button "出動を見送る" (x+25.f) (y+405.f) 220 ink (fun ()->game.Respond false;dispatch i)
            bottom "迎撃を発令" (fun ()->game.Respond true;dispatch i)
        elif s.Stage="duel" then ()
        elif submenu="combat" then
            popup "第四学群　緊急出動記録"
            for j,b in Array.indexed s.Battles do
                let yy=y+89.f+float32 j*98.f
                let result=if b.Protected then "全物件保全" else "全物件営業停止"
                hud.Text(sprintf "%d年目 %d月　%s駅　%s" (b.Month/12+1) ((b.Month+3)%12+1) game.Board[b.Station].Name result,x+31.f,yy,22.f,ink)
                hud.Text(sprintf "飛天大仏　%s　　 迎撃　%s　　 出動費　%s" s.Players[b.Attacker].Name s.Players[b.Defender].Name (money worksCost),x+31.f,yy+34.f,18.f,teal)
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
            hud.Text("所有物件を帳簿価額で除却。現金の支出はありません。",x+29.f,y+70.f,17.f,muted)
            for j,event in Array.indexed s.Incidents do
                let yy=y+119.f+float32 j*87.f
                hud.Text(sprintf "%d年目 %d月　%s駅　全物件営業停止　所有物件 %d件" (event.Month/12+1) ((event.Month+3)%12+1) game.Board[event.Station].Name event.Count,x+31.f,yy,20.f,ink)
                for i in 0..2 do
                    hud.Text(s.Players[i].Name+"　"+money event.Losses[i],x+33.f+226.f*float32 i,yy+34.f,16.f,teal)
            bottom "閉じる" (fun ()->submenu<-"")
        elif s.Stage="accounts" || s.Stage="end" then
            let last=s.Stage="end"
            if last then
                hud.Image("sunset",0.f,0.f,int w,int h)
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
            button "工事台帳" (x+541.f) (y+16.f) 174 teal (fun ()->submenu<-"works")
            if s.Incidents.Length>0 then button "損害報告書" (x+262.f) (y+405.f) 193 ink (fun ()->submenu<-"report")
            if last then
                free()
                bottom "もう一度" (fun ()->setup<-true)
            else bottom "次の年へ" (fun ()->game.Next();sync())
        else
            hud.Card(20.f,18.f,346,71)
            hud.Image("flag",30.f,24.f,52,52)
            hud.Text(sprintf "%d年目 %d月   目的地" (s.Month/12+1) ((s.Month+3)%12+1),94.f,25.f,17.f,teal)
            hud.Text(sprintf "%s  あと%dマス" game.Board[s.Goal].Name (game.Remaining p.At),93.f,48.f,23.f,ink)
            button "対戦を保存して戻る" (w-221.f) 20.f 202 ink leave
            if destination>=0 then
                let l=trip.Path[trip.Index]
                let e=l.Track
                let op,route=net.Service e
                hud.Card(x,h-122.f,748,101)
                hud.Text(sprintf "%sへ   %d / %d区間    %s" game.Board[destination].Name (trip.Index+1) trip.Path.Length mode[e.Kind],x+26.f,h-107.f,20.f,ink)
                hud.Text(clip 24 (if e.Kind=0 then op+route elif express e then "新設直通線　"+net.Places[l.Dest].Name else net.Places[l.Dest].Name),x+26.f,h-72.f,17.f,teal)
                button (string trip.Speed+"倍") (x+458.f) (h-95.f) 97 teal trip.ChangeSpeed
                button "一気に到着" (x+566.f) (h-95.f) 160 orange (fun ()->trip.Skip();finish())
            elif s.Stage="ready" && submenu="" then
                for i=0 to 2 do
                    let yy=116.f+float32 i*79.f
                    hud.Panel(18.f,yy,273,68,(if i=s.Turn then gold else cream),0.42f)
                    hud.Image("face"+string i,24.f,yy+4.f,58,58)
                    hud.Text(s.Players[i].Name+(if s.Cloud=i then " 雷雲" else ""),93.f,yy+7.f,17.f,ink)
                    hud.Text(money s.Players[i].Cash,93.f,yy+32.f,21.f,ink)
                hud.Card(x,h-124.f,748,102)
                hud.Text(p.Name+"  /  "+stop.Name+"駅",x+28.f,h-107.f,23.f,ink)
                hud.Text("総資産 "+money(game.Total s.Turn),x+28.f,h-70.f,18.f,teal)
                if s.Turn<s.Humans then
                    if s.Incidents.Length>0 then button "損害報告書" (w-221.f) 74.f 202 teal (fun ()->submenu<-"report")
                    button "工事台帳・調達" (w-221.f) (if s.Incidents.Length>0 then 127.f else 74.f) 202 ink (fun ()->submenu<-"works")
                    if net.TxStopped then hud.Center("つくばエクスプレス　当月運休",w*0.5f,h-150.f,20.f,ink)
                    if not p.Slow then button "カード" (x+389.f) (h-97.f) 128 teal (fun ()->submenu<-"cards")
                    button (if p.Slow then "赤信号 1〜2" else "サイコロ") (x+536.f) (h-97.f) 184 orange (fun ()->newRoll "" 0)
                else hud.Text("考え中…",x+515.f,h-87.f,23.f,ink)
            elif s.Stage="ready" then
                if submenu="rail" then
                    popup ("第四学群　"+stop.Name+"駅から直通線を建設")
                    hud.Text("離れた物件駅を選択。開業後は全員が両方向に１マスで移動可能。",x+29.f,y+68.f,17.f,muted)
                    for j,i in Array.indexed game.Candidates do
                        let c=game.Board[i]
                        let goal=i=s.Goal
                        btn c.Name (x+26.f+float32(j%6)*117.f) (y+100.f+float32(j/6)*49.f) 110 (if goal then gold else ink) (if goal then ink else white) (fun ()->mark<-i;submenu<-"railConfirm")
                    hud.Text("工費　"+money worksCost+"　　 黄色は現在の目的地",x+28.f,y+417.f,17.f,ink)
                    bottom "手札へ" (fun ()->submenu<-"cards")
                elif submenu="railConfirm" then
                    let station=game.Board[mark].Name
                    popup "第四学群起動カード　建設発令"
                    hud.Text(stop.Name+"駅　〜　"+station+"駅",x+30.f,y+89.f,29.f,ink)
                    hud.Text(sprintf "最短 %dマス → 1マス　　工費 %s" (game.Steps mark) (money worksCost),x+32.f,y+146.f,21.f,teal)
                    hud.Text("この対戦中は、相手とCPUも直通線を利用します。",x+30.f,y+210.f,19.f,ink)
                    hud.Text("つくばエクスプレスは今月いっぱい全線運休します。",x+30.f,y+252.f,19.f,ink)
                    hud.Text("発令と同時に保存します。続けてサイコロを振れます。",x+30.f,y+321.f,18.f,orange)
                    button "選び直す" (x+25.f) (y+405.f) 192 ink (fun ()->submenu<-"rail")
                    if p.Cash>=worksCost then
                        bottom "地上展開を発令" (fun ()->
                            if game.Build mark then
                                submenu<-""
                                view.Fourth.Begin(net.Places[game.Place p.At].XY,net.Places[game.Place mark].XY,station,float32 game.Order.Runs/36.f))
                    else hud.Text("工費が不足しています",x+493.f,y+411.f,18.f,orange)
                elif submenu="strike" then
                    popup "飛天大仏　攻撃する物件駅を選択"
                    hud.Text("対戦中に1人1回。自分の物件も消滅します。選択後に確認があります。",x+29.f,y+64.f,17.f,muted)
                    for j,i in Array.indexed game.Targets do
                        let city=game.Board[i]
                        let own=city.Shops |> Array.sumBy(fun b->if s.Owner[b.Index]>=0 then 1 else 0)
                        btn (city.Name+"  "+string own) (x+26.f+float32(j%6)*117.f) (y+100.f+float32(j/6)*49.f) 110 (if own>0 then gold else ink) (if own>0 then ink else white) (fun ()->mark<-i;submenu<-"confirm")
                    hud.Text("駅名の横の数字は所有者のいる物件数",x+29.f,y+420.f,16.f,muted)
                    bottom "手札へ" (fun ()->submenu<-"cards")
                elif submenu="confirm" then
                    let city=game.Board[mark]
                    popup ("目標　"+city.Name+"駅")
                    hud.Text("この対戦が終わるまで、以下の物件は購入も収益も無効になります。",x+28.f,y+82.f,19.f,orange)
                    for j,b in Array.indexed city.Shops do
                        let owner=s.Owner[b.Index]
                        let who=if owner<0 then "未購入" else s.Players[owner].Name
                        let yy=y+140.f+float32 j*62.f
                        hud.Text(b.Name,x+40.f,yy,21.f,ink)
                        hud.Text(who,x+336.f,yy,20.f,teal)
                        hud.Text(money b.Price,x+500.f,yy,20.f,ink)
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
                else
                    popup "手札を選ぶ"
                    if p.Big then btn "飛天大仏　1回限り" (x+386.f) (y+20.f) 316 gold ink (fun ()->submenu<-"strike")
                    if game.Unused then button "第四学群起動　1回限り" (x+41.f) (y+275.f) 313 ink (fun ()->submenu<-"rail")
                    else hud.Text("第四学群　発令済み",x+45.f,y+286.f,18.f,muted)
                    if p.Cards.Length=0 then hud.Text("通常カードなし",x+40.f,y+122.f,20.f,muted)
                    for i,k in Array.indexed p.Cards do
                        button k (x+42.f+float32(i%2)*335.f) (y+98.f+float32(i/2)*74.f) 310 teal (fun ()->if k="指定席" then submenu<-"number" else newRoll k 0)
                    hud.Text("急行は2個、新幹線は3個。赤信号は次の人の出目を制限。",x+40.f,y+337.f,18.f,muted)
                if submenu="number" || submenu="cards" then bottom "戻る" (fun ()->submenu<-"")
            elif s.Stage="choose" && time>0. then
                hud.Card(w/2.f-125.f,h/2.f-84.f,250,168)
                hud.Image("dice",w/2.f-103.f,h/2.f-49.f,94,94)
                hud.Text(string(if time>0.27 then Random.Shared.Next(1,7) else s.Roll)+"マス",w/2.f,h/2.f-17.f,29.f,ink)
            elif s.Stage="choose" then
                let opts=game.Options()
                popup (sprintf "%s  %dマス進む    %d候補" p.Name s.Roll opts.Length)
                let last=max 0 (opts.Length-10)
                offset<-Math.Clamp(offset-int(R.GetMouseWheelMove())*2,0,last)
                for i=offset to min (opts.Length-1) (offset+9) do
                    let target=opts[i]
                    let a=game.Board[target]
                    let color=match a.Type with "blue"->teal |"red"->orange |"yellow"->gold |_->ink
                    let caption=if target=s.Goal then "目的地！" else sprintf "あと%d" (game.Remaining target)
                    btn (a.Name+"　"+caption) (x+33.f+float32((i-offset)%2)*345.f) (y+79.f+float32((i-offset)/2)*61.f) 331 color (if color=gold then ink else white) (fun ()->travel target)
                if opts.Length>10 then
                    button "前へ" (x+33.f) (y+409.f) 150 ink (fun ()->offset<-max 0 (offset-10))
                    bottom "次へ" (fun ()->offset<-min last (offset+10))
            elif s.Stage="landed" then
                popup (p.Name+"  "+stop.Name+"駅に到着！  "+money p.Cash)
                hud.Text(clip 38 s.Record,x+28.f,y+74.f,19.f,orange)
                if stop.Photo<>"" then
                    hud.Image(stop.Photo,x+26.f,y+118.f,300,205)
                    hud.Text(clip 33 stop.Credit,x+28.f,y+334.f,13.f,muted)
                else hud.Image("face"+string s.Turn,x+276.f,y+133.f,174,174)
                for i,b in Array.indexed stop.Shops do
                    let yy=y+118.f+float32 i*84.f
                    let owner=s.Owner[b.Index]
                    let can=owner= -1 && b.Price<=p.Cash && s.Turn<s.Humans
                    hud.Text(clip 12 b.Name,x+354.f,yy,18.f,ink)
                    hud.Text(money b.Price+" / 年 "+money b.Profit,x+354.f,yy+31.f,15.f,muted)
                    if can then button "買う" (x+619.f) yy 103 teal (fun ()->game.Buy b)
                    else hud.Text((if owner= -2 then "消滅" elif owner>=0 then s.Players[owner].Name else "未購入"),x+625.f,yy+5.f,17.f,muted)
                if s.Turn<s.Humans then bottom "次の手番へ" (fun ()->game.Next();sync())
        hud.Finish()
