module Rail3D.Rules

open System
open System.IO
open System.Text.Json
open System.Collections.Generic
open Rail3D.Transit
open Rail3D.Journey
type Shop={Index:int;Name:string;Price:int;Profit:int;Rate:int}
type PhotoInfo={Title:string;Author:string;Year:string;Source:string;License:string;Link:string}
type Stop={Id:string;Name:string;Type:string;Links:string[];Photo:string;Credit:string;Shops:Shop[]
           Lon:float;Lat:float;Code:string;Area:int;PhotoMeta:PhotoInfo}
type Segment={Key:string;Pts:float[][];Ferry:bool}
type Geography={Areas:string[];Districts:string[][];Segments:Segment[]}
type Player=
    {Name:string;mutable Cash:int;mutable At:int;mutable Local:string;mutable Cards:string[]
     mutable Wins:int;mutable Stamp:int[];mutable Slow:bool;mutable Recovering:bool
     mutable Guard:int;mutable Big:bool;mutable Journey:string[]}
type Incident={Month:int;Station:int;Losses:int[];Income:int[];Count:int}
type Works={Month:int;Builder:int;Origin:int;Terminal:int;Cost:int;Before:int}
type Order={Month:int;Power:int;Runs:int;Labs:int;Payee:int;Value:int}
let worksCost=1200
let private activity m launches=
    let labs=4+((m*7+m/3+3)%9)
    let runs=18+labs*2+launches*9
    let power=530+labs*126+runs*29+launches*6810
    labs,runs,power
type Battle={Month:int;Station:int;Attacker:int;Defender:int;Points:int[];mutable Protected:bool}
type State=
    {mutable Battles:Battle[];mutable Alert:int;mutable Lines:Works[];mutable Deliveries:Order[]
     Players:Player[];mutable Incidents:Incident[];Owner:int[];Level:int[];mutable Changed:int[]
     mutable Goal:int;mutable GoalDistance:int;mutable Turn:int;mutable Month:int;Years:int;Humans:int
     mutable Stage:string;mutable Roll:int;mutable Record:string;mutable Cloud:int;mutable Left:int
     mutable History:string[];mutable Difficulty:int;mutable Shopped:bool;mutable Ticket:string
     mutable Recent:int[];mutable Hidden:bool;mutable Blocked:int;mutable Lead:int}
let boardPath=Path.Combine(Path.GetDirectoryName savePath,"board3d.json")
let money (m:int)=sprintf "%s万円" (m.ToString("N0"))
let cards=[|"指定席";"急行";"新幹線";"臨時収入";"晴れ晴れ";"赤信号";"列車入れ替え";"手札いただき";"まもり笛";"空の旅";"安心きっぷ"|]
let attack key=key="赤信号" || key="列車入れ替え" || key="手札いただき"
let shopPrices=[|"急行",1800;"新幹線",3600;"指定席",5000;"赤信号",2400;"列車入れ替え",3800;"手札いただき",2200;"まもり笛",1600;"晴れ晴れ",1200|]
let explain key=
    match key with
    | "指定席"->"出目を１〜６から指定"
    | "急行"->"サイコロ２個"
    | "新幹線"->"サイコロ３個"
    | "臨時収入"->"現金支給"
    | "晴れ晴れ"->"自分の雷雲を消す"
    | "赤信号"->"次の手は札禁止・１〜２"
    | "列車入れ替え"->"相手と場所交換"
    | "手札いただき"->"１枚奪う"
    | "まもり笛"->"妨害を１回防ぐ"
    | "空の旅"->"目的地の近くに飛ぶ"
    | _->"赤マスを収入に"
let month m=(m+3)%12+1
let season m=month m%12/3
let seasonName=[|"冬";"春";"夏";"秋"|]
let events=[|"冬の温泉列車";"春の駅弁市";"夏の花火列車";"秋の紅葉狩り"|]
let losses=[|"冬の除雪費";"春の強風対策";"夏の冷房修理";"秋の台風被害"|]
let blueRate=[|120;215;350;180|]
let redRate=[|370;160;200;260|]
let difficulties=[|"やさしい";"ふつう";"つよい"|]
// Keep the complete announcement available even when the arrival panel needs a second page.
let wrap width (message:string)=
    message |> Seq.chunkBySize width |> Seq.map String |> Seq.toArray

// At each depth retain the first witness for each directed edge. The predecessor,
// not just the destination, determines whether a turn back is legal.
let routes (links:int[][]) first count=
    let mutable layer=[|-1,[first]|]
    for _ in 1..count do
        let seen=HashSet<struct(int*int)>()
        layer<-[|for prev,path in layer do
                     let a=List.head path
                     for b in links[a] do
                         if (b<>prev || links[a].Length=1) && seen.Add(struct(a,b)) then yield a,b::path|]
    layer |> Array.distinctBy (snd >> List.head)
          |> Array.map(fun (_,path)->List.head path,List.rev path |> List.toArray)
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
    let home=property |> Array.map(fun b->stops |> Array.find(fun i->Array.contains b board[i].Shops))
    let mutable rng=if testing then Random(913) else Random()
    let mutable skill=1
    let fresh years humans =
        {Players=Array.init 3 (fun i->
            {Name=(if i<humans then (if humans=1 then "あなた" else sprintf "%dP" (i+1)) else (if i=1 then "あかね" else "みどり"))
             Cash=10000;At=index["東京"];Local="";Cards=[|"急行";"指定席";"赤信号";"まもり笛"|]
             Wins=0;Stamp=[||];Slow=false;Recovering=false;Guard=0;Big=true;Journey=[|"東京"|]})
         Battles=[||];Alert= -1;Lines=[||];Deliveries=[||];Incidents=[||];Owner=Array.create property.Length -1
         Goal=index["京都"];GoalDistance=8;Month=0;Turn=0;Stage="ready";Years=years;Humans=humans;Roll=0
         Record="";Cloud= -1;Left=0;Level=Array.zeroCreate property.Length;Changed=[||];Blocked=0;Lead=0
         History=[||];Shopped=false;Ticket="";Difficulty=skill;Hidden=false;Recent=[|index["京都"]|]}
    let nonNull (xs:'a[])=if isNull xs then [||] else xs
    let restore json=
        let game=JsonSerializer.Deserialize<State>(json:string)
        let legacy=isNull game.Level
        let sized n (xs:int[])=Array.init property.Length (fun i->if i<xs.Length then xs[i] else n)
        let valid i=i>=0 && i<board.Length
        let seat i=i>=0 && i<3
        if game.Players.Length<>3 || not(List.contains game.Owner.Length [60;75;property.Length]) ||
           not(Array.contains game.Goal stops) || not(seat game.Turn && seat game.Lead) ||
           not(List.contains game.Years [1;3;5;10]) || game.Cloud< -1 || game.Cloud>2 ||
           (game.Stage="choose" && (game.Roll<0 || game.Roll>18 || (game.Roll=0 && game.Ticket<>"空の旅"))) ||
           game.Humans<1 || game.Humans>3 || game.Month<0 || game.Month>game.Years*12 ||
           not(List.contains game.Stage ["duel";"response";"accounts";"ready";"choose";"landed";"end"]) ||
           Array.exists(fun k->k< -2 || k>2) game.Owner then invalidOp "対戦データの形式が違います"
        for player in game.Players do
            if not(valid player.At) || player.Cards.Length>6 then invalidOp "不正な現在地・手札"
            if isNull player.Local then player.Local<-""
            if player.Local<>"" then
                match net.Resolve player.Local with
                | Some id when net.NearestHub id=place[player.At]->()
                | _->invalidOp "街なかの停留所が見つかりません"
            player.Journey<-nonNull player.Journey
            player.Stamp<-nonNull player.Stamp
        if Array.exists (valid >> not) (nonNull game.Recent) then invalidOp "目的地の記録が不正です"
        for e in nonNull game.Lines do
            if not(seat e.Builder && valid e.Origin && valid e.Terminal) || e.Origin=e.Terminal then invalidOp "工事記録が不正です"
        for e in nonNull game.Battles do
            if not(seat e.Attacker && seat e.Defender && valid e.Station) || e.Points.Length<>6 then invalidOp "出動記録が不正です"
        for e in nonNull game.Incidents do
            if not(valid e.Station) || e.Losses.Length<>3 || (not(isNull e.Income) && e.Income.Length<>3) then invalidOp "被災記録が不正です"
        if game.Stage="duel" && Array.isEmpty(nonNull game.Battles) then invalidOp "出動記録なし"
        if game.Stage="response" && not(Array.contains game.Alert stops) then invalidOp "迎撃地点が不明"
        let level=sized 0 (nonNull game.Level)
        if Array.exists(fun k->k<0 || k>2) level then invalidOp "不正な改装段階"
        {game with Owner=sized -1 game.Owner;Level=level;Battles=nonNull game.Battles
                   Alert=(if isNull game.Battles then -1 else game.Alert);Lines=nonNull game.Lines
                   Deliveries=nonNull game.Deliveries;Incidents=nonNull game.Incidents
                   GoalDistance=(if game.GoalDistance=0 then 8 else game.GoalDistance)
                   Changed=nonNull game.Changed;History=nonNull game.History;Recent=nonNull game.Recent
                   Difficulty=(if legacy then 1 else Math.Clamp(game.Difficulty,0,2))
                   Ticket=(if isNull game.Ticket then "" else game.Ticket)}
    let saved()=
        try Some(restore (File.ReadAllText boardPath))
        with _ ->None
    let mutable s=fresh 1 1
    let mutable saveError=false
    let save()=
        if not testing then
            try
                Directory.CreateDirectory(Path.GetDirectoryName boardPath)|>ignore
                File.WriteAllText(boardPath+".tmp",JsonSerializer.Serialize s)
                File.Move(boardPath+".tmp",boardPath,true)
                saveError<-false
            with
            | :? IOException | :? UnauthorizedAccessException->saveError<-true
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
    let order()=
        let launches=launches()
        let labs,runs,power=activity s.Month launches
        let recipient=s.Owner[board[index["東京"]].Shops[0].Index]
        let amount=if recipient= -2 then 0 else 2*labs+runs+4*launches
        {Month=s.Month;Power=power;Runs=runs;Labs=labs;Payee=recipient;Value=amount}
    let log msg=
        let dated=sprintf "%d年 %d月　%s" (s.Month/12+1) (month s.Month) msg
        s.History<-Array.append [|dated|] s.History |> Array.truncate 120
    let record msg=s.Record<-msg;log msg
    let factor()=1+s.Month/24
    let prize()=6000+(1+s.Month/12)*2000+Math.Clamp(s.GoalDistance-5,0,10)*200
    let value (b:Shop)=b.Price*(1+s.Level[b.Index])
    let profit (b:Shop)=b.Profit*[|10;15;19|][s.Level[b.Index]]/10
    let owner i=
        let shops=board[i].Shops
        if shops.Length>0 && Array.forall(fun b->s.Owner[b.Index]=s.Owner[shops[0].Index]) shops then s.Owner[shops[0].Index] else -1
    let ruined i=owner i= -2
    let protectedAt i=s.Battles |> Array.exists(fun e->e.Station=i && e.Protected)
    let price i who=board[i].Shops |> Array.sumBy(fun b->if s.Owner[b.Index]=who then value b else 0)
    let fee i=
        if owner i<0 then 0 else
        let rate=if List.contains board[i].Id ["東京";"大阪";"名古屋"] then 7 else 6
        (board[i].Shops |> Array.sumBy profit)*rate/10
    let total i=
        s.Players[i].Cash+(property |> Array.sumBy(fun b->if s.Owner[b.Index]=i then value b else 0))
    let annual i=
        property |> Array.sumBy(fun b->
            if s.Owner[b.Index]<>i then 0 elif owner home[b.Index]=i then 2*profit b else profit b)
    let defendable i who=
        let v=price i who
        (who<s.Humans || v>=3000 || owner i=who) && v>0 &&
        available who && s.Players[who].Cash>=worksCost && not s.Players[who].Slow
    let others()=[|(s.Turn+1)%3;(s.Turn+2)%3|]
    let defender i=
        others() |> Array.filter (defendable i) |> Array.sortByDescending (price i) |> Array.tryHead
    let candidates()=stops |> Array.filter(fun i->i<>s.Goal && dist[(p()).At][i]>1 && place[(p()).At]<>place[i])
    let cost i=min 3000 (worksCost+150*dist[(p()).At][i])
    let build i=
        let player=p()
        if s.Stage<>"ready" || player.Slow || player.Local<>"" || not(unused()) ||
           not(Array.contains i (candidates())) || player.Cash<cost i then false else
        let e={Month=s.Month;Builder=s.Turn;Origin=player.At;Terminal=i;Cost=cost i;Before=dist[player.At][i]}
        player.Cash<-player.Cash-e.Cost
        s.Lines<-Array.append s.Lines [|e|]
        rebuild()
        record (board[e.Origin].Name+"〜"+board[i].Name+"　直通線開業　工費"+money e.Cost)
        save()
        true
    let wreck i=
        let before=Array.init 3 annual
        let losses=Array.init 3 (price i)
        let count=board[i].Shops |> Array.sumBy(fun b->if s.Owner[b.Index]>=0 then 1 else 0)
        for b in board[i].Shops do
            s.Owner[b.Index]<- -2
            s.Level[b.Index]<-0
        let entry={Month=s.Month;Station=i;Losses=losses;Income=Array.init 3 (fun j->before[j]-annual j);Count=count}
        s.Incidents<-Array.append s.Incidents [|entry|]
        record (board[i].Name+"駅の全物件消滅　２年後に復旧予定")
    let target i=Array.contains i stops && not(ruined i || protectedAt i)
    let canStrike i=s.Stage="ready" && (p()).Big && not (p()).Slow && target i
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
                let points=Array.init 6 (fun j->
                    let actor=if j%2=0 then s.Turn else who
                    if actor<s.Humans then -1 else [|62;74;85|][j/2])
                let b={Month=s.Month;Station=i;Attacker=s.Turn;Defender=who;Protected=false;Points=points}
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
            match Rail3D.Duel.winner (b.Attacker<s.Humans && b.Defender<s.Humans) b.Points with
            | None->()
            | Some defended->
                b.Protected<-defended
                let margin=if b.Points[4]<0 || b.Points[5]<0 then 0 else b.Points[5]-b.Points[4]
                if defended then
                    let refund=if margin>=30 then worksCost/2 else 0
                    s.Players[b.Defender].Cash<-s.Players[b.Defender].Cash+refund
                    record (board[b.Station].Name+"駅　防災改修済み"+(if refund>0 then "　出動費還付 "+money refund else ""))
                else
                    wreck b.Station
                    if margin<= -30 then
                        s.Players[b.Defender].Slow<-true
                        record (s.Record+"　防衛側は次回赤信号")
                s.Stage<-"ready"
                save()
    let position (player:Player)=
        if player.Local="" then place[player.At] else net.Resolve player.Local |> Option.defaultValue place[player.At]
    let remaining (player:Player)=dist[player.At][s.Goal]+(if player.Local="" then 0 else 1)
    let jet()=
        stops |> Array.filter(fun i->i<>(p()).At && i<>s.Goal && not(ruined i))
              |> Array.sortBy(fun i->dist[i][s.Goal]) |> Array.truncate 3
    let issue key who=
        let player=p()
        if player.Slow then "赤信号中"
        elif key="晴れ晴れ" && s.Cloud<>s.Turn then "雷雲なし"
        elif key="まもり笛" && player.Guard>0 then "防御中"
        elif key="空の旅" && (jet()).Length=0 then "空港閉鎖"
        elif not(attack key) then ""
        elif who=s.Turn || who<0 || who>=3 then "対象外"
        else
            let a=s.Players[who]
            if key="赤信号" && (a.Slow || a.Recovering) then "連続不可"
            elif key="列車入れ替え" && position a=position player then "同じ駅"
            elif key="手札いただき" && a.Cards.Length=0 then "手札なし"
            else ""
    let restricted()=halted() && (p()).Local="" && List.contains board[(p()).At].Id ["c6";"c7";"c9"]
    let roll key n=
        let player=p()
        if s.Stage="ready" && (key="" || (issue key n="" && Array.contains key player.Cards)) then
            if key<>"" then player.Cards<-Array.removeAt (Array.findIndex ((=)key) player.Cards) player.Cards
            let mutable msg=if key="" then "" else key+"　"
            match key with
            | "臨時収入" ->
                let v=2000*factor()
                player.Cash<-player.Cash+v
                msg<-msg+"＋"+money v
            | "晴れ晴れ"->s.Cloud<- -1;s.Left<-0
            | "まもり笛"->player.Guard<-4
            | k when attack k->
                let a=s.Players[n]
                msg<-msg+a.Name
                if a.Guard>0 then
                    a.Guard<-0
                    s.Blocked<-s.Blocked+1
                    msg<-msg+"の笛が妨害を阻止"
                elif k="赤信号" then a.Slow<-true
                elif k="列車入れ替え" then
                    let at,local=player.At,player.Local
                    player.At<-a.At;player.Local<-a.Local
                    a.At<-at;a.Local<-local
                else
                    let j=rng.Next a.Cards.Length
                    player.Cards<-Array.append player.Cards [|a.Cards[j]|]
                    msg<-msg+"から"+a.Cards[j]+"獲得"
                    a.Cards<-Array.removeAt j a.Cards
            | _->()
            let count=if key="急行" then 2 elif key="新幹線" then 3 else 1
            let cap=(if player.Slow then 2 else count*6)-(if restricted() then 1 else 0)
            let raw=if player.Slow then rng.Next(1,3) elif key="指定席" then Math.Clamp(n,1,6)
                    else Array.init count (fun _->dice()) |> Array.sum
            s.Roll<-if key="空の旅" then 0 else min cap raw
            s.Ticket<-key
            player.Recovering<-player.Slow
            player.Slow<-false
            player.Guard<-max 0 (player.Guard-1)
            s.Stage<-"choose"
            s.Record<-msg
            if msg<>"" then log(player.Name+"　"+msg)
            save()
    let mutable cacheKey= -1,-1,-1,-1
    let mutable paths:(int*int[])[]=[||]
    let options()=
        let player=p()
        let steps=s.Roll-(if player.Local="" then 0 else 1)
        let key=player.At,steps,s.Goal,s.Lines.Length
        if s.Ticket="空の旅" then jet() else
        if cacheKey<>key then
            paths<-routes adjacent player.At steps |> Array.sortBy(fun (i,_)->dist[i][s.Goal])
            cacheKey<-key
        Array.map fst paths
    let route i=
        if s.Ticket="空の旅" then [||]
        else paths |> Array.find(fun (j,_)->i=j) |> snd
    let tolls i=
        if s.Lines.Length=0 then [||] else
        route i |> Array.pairwise |> Array.choose(fun (a,b)->
            s.Lines |> Array.tryFind(fun e->e.Builder<>s.Turn &&
                                            ((a=e.Origin && b=e.Terminal) || (a=e.Terminal && b=e.Origin))))
    let mutable localKey= -1,-1
    let mutable localPaths:(int*Leg[])[]=[||]
    let localOptions()=
        if s.Ticket="空の旅" then [||] else
        let key=position(p()),s.Roll
        if key<>localKey then
            localPaths<-net.LocalOptions key
            localKey<-key
        localPaths
    // Unlike the neighbourhood graph, this layer can cross municipality lines.
    // Keep only a cheapest witness per stop at each depth. A reversed edge incurs
    // a cost so transfers are preferred, but a terminus is never a dead end.
    let mutable branchKey= -1,-1,false
    let mutable branches:(int*(int*Leg[])[])[]=[||]
    let branchesByTown()=
        let start=position(p())
        let key=start,s.Roll,net.TxStopped
        if s.Ticket="空の旅" then [||] else
        if branchKey<>key then
            let mutable current=Dictionary<int,struct(float*Leg list)>()
            current[start]<-struct(0.,[])
            for _ in 1..s.Roll do
                let next=Dictionary<int,struct(float*Leg list)>()
                for KeyValue(src,struct(cost,legs)) in current do
                    for edge in net.Links src do
                        if net.TrackOpen edge && edge.Kind<>4 && not(express edge) then
                            let dst=other edge src
                            let reverse=match legs with l::_ when l.Src=dst->500000. | _->0.
                            let v=cost+seconds edge+reverse
                            match next.TryGetValue dst with
                            | true,struct(old,_) when old<=v->()
                            | _->next[dst]<-struct(v,{Src=src;Dest=dst;Track=edge}::legs)
                current<-next
            branches<-
                current |> Seq.filter(fun pair->pair.Key<>start && pair.Key<>net.NearestHub pair.Key)
                        |> Seq.groupBy(fun pair->net.Places[pair.Key].Town)
                        |> Seq.map(fun (town,entries)->
                            let ends=entries |> Seq.sortBy(fun pair->let struct(v,_)=pair.Value in v)
                                             |> Seq.map(fun pair->let struct(_,legs)=pair.Value in pair.Key,Array.ofList(List.rev legs))
                                             |> Seq.toArray
                            town,ends)
                        |> Seq.sortBy(fun (town,_)->net.Towns[town].Code)
                        |> Seq.toArray
            branchKey<-key
        branches
    let branchPath id=
        if id<0 || id>=net.Places.Length then None else
        branchesByTown() |> Array.tryFind(fun (t,_)->t=net.Places[id].Town)
                         |> Option.bind(fun (_,ends)->ends |> Array.tryFind(fun (k,_)->k=id))
                         |> Option.map snd
    let card key=
        let player=p()
        if player.Cards.Length<6 then
            player.Cards<-Array.append player.Cards [|key|]
            key+"を入手！"
        else
            let gift=1500*factor()
            player.Cash<-player.Cash+gift
            "手札満杯　＋"+money gift
    let discard i=
        let player=p()
        if (s.Stage="ready" || s.Stage="landed") && i>=0 && i<player.Cards.Length then
            log(player.Name+"　"+player.Cards[i]+"を返却")
            player.Cards<-Array.removeAt i player.Cards
            save()
    let shopCard key=
        let player=p()
        match Array.tryFind (fst >> (=)key) shopPrices with
        | Some (_,cost) when s.Stage="landed" && not s.Shopped && player.Local="" && board[player.At].Type="yellow" &&
                             player.Cash>=cost && player.Cards.Length<6 && (key<>"晴れ晴れ" || s.Cloud=s.Turn)->
            player.Cash<-player.Cash-cost
            s.Shopped<-true
            log(player.Name+"　売店で"+card key)
            save()
            true
        | _->false
    let settleDebt()=
        let player=p()
        let mutable count=0
        while player.Cash<0 && Array.contains s.Turn s.Owner do
            let b=property |> Array.filter(fun b->s.Owner[b.Index]=s.Turn)
                           |> Array.minBy(fun b->owner home[b.Index]=s.Turn,float(profit b)/float(value b))
            let amount=value b*4/5
            player.Cash<-player.Cash+amount
            s.Owner[b.Index]<- -1
            s.Level[b.Index]<-0
            log(player.Name+"　"+b.Name+" 自動売却 "+money amount)
            count<-count+1
        count
    let cloud()=
        let player=p()
        if s.Cloud<0 then "" else
        let pass=
            if s.Cloud=s.Turn then others() |> Array.tryFind(fun j->position s.Players[j]=position player)
            elif position player=position s.Players[s.Cloud] then Some s.Turn
            else None
        match pass with
        | Some who->
            s.Cloud<-who
            s.Players[who].Name+"に雷雲が移動"
        | None when s.Cloud=s.Turn->
            let cost=(dice()+3)*240*factor()
            player.Cash<-player.Cash-cost
            s.Left<-s.Left-1
            if s.Left=0 then s.Cloud<- -1
            "雷雲修理 −"+money cost+(if s.Left=0 then "　消滅" else sprintf "（残%d）" s.Left)
        | _->""
    let stamp i=
        let player=p()
        if ruined i || board[i].Shops.Length=0 || Array.contains i player.Stamp then "" else
        player.Stamp<-Array.append player.Stamp [|i|]
        if player.Stamp.Length<3 then sprintf "スタンプ %d/3" player.Stamp.Length else
        let gift=if others() |> Array.forall(fun j->total s.Turn<=total j) then "指定席" else "急行"
        player.Stamp<-[||]
        let amount=3000*factor()
        player.Cash<-player.Cash+amount
        "３駅達成 ＋"+money amount+" "+card gift
    let goal i=
        let player=p()
        let amount=prize()
        player.Wins<-player.Wins+1
        player.Cash<-player.Cash+amount
        s.Cloud<-others() |> Array.maxBy(fun j->remaining s.Players[j])
        s.Left<-3
        let next=stops |> Array.filter(fun j->dist[i][j]>=5 && not(ruined j) &&
                                                Array.forall(fun (a:Player)->a.At<>j) s.Players)
        let recentAreas=s.Recent |> Array.map(fun j->board[j].Area)
        let pool=next |> Array.filter(fun j->not(Array.contains board[j].Area recentAreas))
        let choose=if pool.Length>0 then pool elif next.Length>0 then next else stops |> Array.filter(fun j->j<>i && not(ruined j))
        s.Goal<-choose |> Array.minBy(fun j-> -Math.Log (1.-rng.NextDouble()) * float(max 10 dist[i].[j]))
        s.GoalDistance<-dist[i][s.Goal]
        s.Recent<-Array.append [|s.Goal|] s.Recent |> Array.truncate 2
        "一番乗り！ ＋"+money amount+"　次は"+board[s.Goal].Name
    let arrive i local regional=
        let player=p()
        let street=local>=0
        if s.Stage<>"choose" ||
           (if regional then (branchPath local).IsNone
            elif street then not(localOptions() |> Array.exists(fun (id,_)->id=local && local<>place[player.At]))
            else not(Array.contains i (options()))) then invalidOp "Invalid board move"
        let note=ResizeArray<string>()
        let add msg=if msg<>"" then note.Add msg
        add s.Record
        if street then
            player.At<-place |> Array.findIndex ((=)(net.NearestHub local))
            player.Local<-net.StableId local
            add ((if regional then (net.City local).Name+"　" else "街なか　")+net.Places[local].Name+"　急行駅まで１マス")
        else
            let fees=tolls i
            for e in fees do
                player.Cash<-player.Cash-500
                s.Players[e.Builder].Cash<-s.Players[e.Builder].Cash+500
            if fees.Length>0 then add ("通行料 −"+money(fees.Length*500))
            player.At<-i
            player.Local<-""
        let city=board[player.At]
        let won=not street && i=s.Goal
        let q=season s.Month
        if won then add(goal i)
        elif street then ()
        elif city.Type="blue" || city.Type="red" then
            let positive=city.Type="blue" || s.Ticket="安心きっぷ"
            let scale=if city.Type="blue" then blueRate[q] else redRate[q]
            let amount=(dice()+3)*factor()*scale*(if positive then 1 else -1)
            player.Cash<-player.Cash+amount
            add ((if positive then events[q]+" ＋" else losses[q]+" ")+money amount)
        elif city.Type="yellow" then add(card cards[rng.Next cards.Length])
        elif owner i>=0 && owner i<>s.Turn then
            let amount=fee i
            player.Cash<-player.Cash-amount
            s.Players[owner i].Cash<-s.Players[owner i].Cash+amount
            add (s.Players[owner i].Name+"へ独占料 −"+money amount)
        if not street then
            if ruined i then add "被災地　全物件営業停止"
            add (stamp i)
        if not won then
            add (cloud())
            if rng.NextDouble()<0.14 then
                if rng.NextDouble()<0.45 && player.Cards.Length<6 then add ("車掌の贈り物　"+card cards[rng.Next cards.Length])
                else
                    let amount=1200*factor()
                    player.Cash<-player.Cash+amount
                    add (events[q]+" ＋"+money amount)
        let sold=settleDebt()
        if sold>0 then add (sprintf "資金不足　%d件自動売却" sold)
        s.Record<-String.concat "　" note
        player.Journey<-Array.append player.Journey [|if street then player.Local else city.Id|]
        log(player.Name+" "+city.Name+"　"+s.Record)
        s.Stage<-"landed"
        save()
    let validShop (b:Shop)=s.Stage="landed" && (p()).Local="" && Array.contains b board[(p()).At].Shops
    let upgradeCost (b:Shop)=b.Price*(2+s.Level[b.Index])/2
    let canImprove (b:Shop)=validShop b && s.Owner[b.Index]=s.Turn && s.Level[b.Index]<2 &&
                             not(Array.contains b.Index s.Changed) && (p()).Cash>=upgradeCost b
    let invest (b:Shop) cost level=
        s.Owner[b.Index]<-s.Turn
        s.Level[b.Index]<-level
        s.Changed<-Array.append s.Changed [|b.Index|]
        (p()).Cash<-(p()).Cash-cost
        log((p()).Name+"　"+b.Name+(if level=0 then "を購入　" else "を改装　")+money cost)
        save()
    let buy (b:Shop)=
        if validShop b && s.Owner[b.Index]= -1 && (p()).Cash>=b.Price then invest b b.Price 0
    let improve b=if canImprove b then invest b (upgradeCost b) (s.Level[b.Index]+1)
    let advance()=
        s.Turn<-(s.Turn+1)%3
        s.Stage<-"ready"
        s.Changed<-[||]
        s.Shopped<-false
        s.Ticket<-""
        if s.Turn=s.Lead then
            let entry=order()
            if entry.Payee>=0 then s.Players[entry.Payee].Cash<-s.Players[entry.Payee].Cash+entry.Value
            s.Deliveries<-Array.append s.Deliveries [|entry|]
            let ended=halted()
            s.Month<-s.Month+1
            if ended then rebuild();localKey<- -1,-1
            for e in s.Incidents do
                if s.Month-e.Month=24 && ruined e.Station then
                    for b in board[e.Station].Shops do s.Owner[b.Index]<- -1
                    record (board[e.Station].Name+"駅　大仏災害復旧引当金を取り崩し、営業再開")
            if s.Month%12=0 then
                for i in 0..2 do
                    let a=s.Players[i]
                    let interest=if a.Cash<0 then (9-a.Cash)/10 else 0
                    a.Cash<-a.Cash+annual i-interest
                    if interest>0 then log(a.Name+"　借入利息 −"+money interest)
                s.Stage<-if s.Month=s.Years*12 then "end" else "accounts"
        save()
    let cpuCard()=
        let player=p()
        let d=remaining player
        let has key=Array.contains key player.Cards && issue key 0=""
        if player.Slow then "",0
        elif has "晴れ晴れ" then "晴れ晴れ",0
        elif has "指定席" && d>0 && d<=(if restricted() then 5 else 6) then "指定席",d
        elif s.Difficulty=0 && rng.Next(4)=0 then "",0
        elif has "まもり笛" && (d<6 || rng.Next(3)=0) then "まもり笛",0
        else
            let attacks=[|for key in player.Cards do
                             if attack key then
                                 for j in others() do
                                     if issue key j="" then
                                         let enemy=s.Players[j]
                                         let gap=remaining enemy
                                         let rating=
                                             match key with
                                             | "列車入れ替え"->(d-gap)*10
                                             | "赤信号"->55-5*gap
                                             | _->enemy.Cards.Length*9
                                         let lead=if total j>total s.Turn then 10 else 0
                                         yield rating+lead+rng.Next(25),key,j|] |> Array.sortByDescending(fun (v,_,_)->v)
            match Array.tryHead attacks with
            | Some(v,k,j) when v>=46 || rng.Next(5)=0->k,j
            | _ when has "空の旅" && d>7->"空の旅",0
            | _ when has "新幹線" && d>8->"新幹線",0
            | _ when has "急行" && d>5->"急行",0
            | _ when has "臨時収入"->"臨時収入",0
            | _ when has "安心きっぷ"->"安心きっぷ",0
            | _ when has "まもり笛"->"まもり笛",0
            | _ when has "急行"->"急行",0
            | _ when has "新幹線"->"新幹線",0
            | _->"",0
    let cpuDestination()=
        let player=p()
        let opts=options()
        let q=season s.Month
        let evaluate i=
            let city=board[i]
            let own=owner i
            let toll=500*(tolls i).Length
            let stake=if own>=0 && own<>s.Turn then -fee i else 0
            let reward=
                match city.Type with
                | "yellow"->if player.Cards.Length<3 then 1400 else 750
                | "blue"->blueRate[q]*6
                | "red"->redRate[q]*(if s.Ticket="安心きっぷ" then 6 else -6)
                | _ when ruined i-> -900
                | _->
                    let vacant=city.Shops |> Array.filter(fun b->s.Owner[b.Index]= -1)
                    let finish=vacant.Length>0 && (vacant |> Array.sumBy _.Price)<=player.Cash &&
                               (city.Shops |> Array.forall(fun b->s.Owner[b.Index]<0 || s.Owner[b.Index]=s.Turn))
                    let stamp=if Array.contains i player.Stamp then 0 else 300+player.Stamp.Length*420
                    let invest=if Array.exists(fun b->player.Cash>=b.Price) vacant then 1250 else 0
                    stamp+invest+(if finish then 2700 else 0)
            let transfer=if s.Cloud=s.Turn && others() |> Array.exists(fun j->s.Players[j].At=i) then 2500 else 0
            let variation=rng.Next([|5300;1600;400|][s.Difficulty])
            let risk=if s.Difficulty=0 then 3 elif s.Difficulty=1 then 6 else 9
            if i=s.Goal then 1000000 else -dist[i][s.Goal]*1150+(reward+stake+transfer-toll)*risk/10+variation
        if s.Difficulty=0 && rng.Next(8)=0 then opts[rng.Next opts.Length] else Array.maxBy evaluate opts
    let cpuBuy()=
        let player=p()
        let city=board[player.At]
        let reserve=if s.Month>=s.Years*12-1 then 0 else 1500
        let roi b=
            if s.Owner[b.Index]= -1 then float b.Profit/float b.Price
            else float(profit b)/float(upgradeCost b)*0.26
        if player.Local="" then
            for b in Array.sortByDescending roi city.Shops do
                if player.Cash>=b.Price+reserve then buy b
                if player.Cash>=upgradeCost b+reserve && (s.Level[b.Index]=0 || s.Years*12-s.Month>12) then improve b
            if city.Type="yellow" then
                let wanted=
                    if s.Cloud=s.Turn then "晴れ晴れ"
                    elif not(Array.contains "指定席" player.Cards) && player.Cash>=6500 then "指定席"
                    elif player.Guard=0 && not(Array.contains "まもり笛" player.Cards) then "まもり笛"
                    else [|"急行";"赤信号";"手札いただき";"新幹線"|][rng.Next 4]
                let price=shopPrices |> Array.find(fun (k,_)->k=wanted) |> snd
                if player.Cash-price>=1500 then
                    if player.Cards.Length=6 then
                        player.Cards |> Array.tryFindIndex(fun k->k="晴れ晴れ" || k="安心きっぷ") |> Option.iter discard
                    shopCard wanted |> ignore
    let cpuThreat()=
        if s.Stage<>"ready" || s.Turn<s.Humans || s.Month<12 || not (p()).Big || (p()).Slow then None else
        let marks=stops |> Array.filter(fun i->owner i>=0 && owner i<s.Humans && target i)
        if marks.Length=0 || rng.Next(100)>=[|6;13;22|][s.Difficulty] then None else
        let i=Array.maxBy fee marks
        declare i
        Some i
    let restart state=
        s<-state
        cacheKey<- -1,-1,-1,-1
        localKey<- -1,-1
        rebuild()
    member _.Unused=unused()
    member _.Order=order()
    member _.Candidates=candidates()
    member _.Build i=build i
    member _.Steps i=dist[(p()).At][i]
    member _.Board=board
    member _.Loss(year,i)=s.Incidents |> Array.sumBy(fun entry->if entry.Month/12=year then entry.Losses[i] else 0)
    member _.Ruined i=ruined i
    member _.Targets=stops |> Array.filter target |> Array.sortByDescending(fun i->others() |> Array.sumBy(price i))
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
    member _.Start(y,h)=restart(fresh y h);save()
    member _.Settings(y,h,level,hidden,draw)=
        skill<-level
        let lead=if draw then rng.Next(3) else 0
        restart{fresh y h with Hidden=hidden;Lead=lead;Turn=lead}
        save()
    member _.SaveError=saveError
    member _.RetrySave()=if saveError then save()
    member _.Resume()=
        match saved() with
        | Some state->
            let old=s
            restart state
            if s.Stage="response" && (defender s.Alert).IsNone then restart old;false else
            saveError<-false
            true
        | None->false
    member _.Roll(k,n)=roll k n
    member _.Arrive i=arrive i -1 false
    member _.Buy b=buy b
    member _.Next()=
        if s.Stage="accounts" then s.Stage<-"ready";save()
        elif s.Stage="landed" then advance()
    member _.CPU()=
        if s.Stage="ready" then
            let key,n=cpuCard()
            roll key n
        if s.Stage="choose" then arrive (cpuDestination()) -1 false
        if s.Stage="landed" then cpuBuy()
    member _.Threat()=cpuThreat()
    member _.Current=position(p())
    member _.ArrivalStreet id=if id<0 then invalidOp "不正な停留所" else arrive (p()).At id false
    member _.ArrivalBranch id=arrive (p()).At id true
    member _.Branches()=branchesByTown()
    member _.BranchPath id=branchPath id
    member _.Local()=localOptions() |> Array.filter(fun (id,_)->id<>place[(p()).At])
    member _.Route i=route i
    member _.Tolls i=(tolls i).Length*500
    member _.Cost i=cost i
    member _.Restricted=restricted()
    member _.Owner i=owner i
    member _.Fee i=fee i
    member _.Distance i=remaining s.Players[i]
    member _.Available i=available i
    member _.Price(i,j)=price i j
    member _.Payout=prize()
    member _.Value b=value b
    member _.Profit b=profit b
    member _.CanImprove b=canImprove b
    member _.UpgradeCost b=upgradeCost b
    member _.Improve b=improve b
    member _.Shop k=shopCard k
    member _.Discard i=discard i
    member _.Issue(k,i)=issue k i
    member _.Badge i=
        let o=owner i
        let counts=Array.init 3 (fun who->price i who)
        let major=counts |> Array.indexed |> Array.maxBy snd |> fst
        [if ruined i then "被"
         elif protectedAt i then "済"
         elif (defender i).IsSome then "迎"
         if o>=0 then sprintf "独%d" (o+1)
         elif counts[major]>0 then sprintf "%dP" (major+1)
         if s.Cloud>=0 && s.Players[s.Cloud].At=i then "雷"
         if (p()).At=i then "リ"] |> String.concat ""
    member this.Audit()=
        if not testing then invalidOp "対戦検証はテスト環境専用です"
        let check label ok=if not ok then failwith ("対戦回帰: "+label)
        let tokyo,kyoto,osaka=index["東京"],index["京都"],index["大阪"]
        let roundtrip()=restart (restore (JsonSerializer.Serialize(s)))
        this.Start(1,3)
        let geo=JsonSerializer.Deserialize<Geography>(File.ReadAllText "maps/board-geo.json")
        check "board totals" (board.Length=93 && stops.Length=32 && property.Length=96 &&
                                Array.mapi(fun i b->i=b.Index) property |> Array.forall id)
        check "districts" (geo.Districts.Length=9 && Array.sort (Array.concat geo.Districts)=Array.sort(Array.map _.Id board))
        check "codes" ((board |> Array.distinctBy _.Code).Length=93)
        check "terminal stations" (board |> Array.filter(fun b->b.Links.Length=1) |> Array.map _.Id |> set = set ["長崎";"伊勢市"])
        let project lon lat=
            (lon+180.)*65536./360., (1.-Math.Log(Math.Tan(Math.PI/4.+lat*Math.PI/360.))/Math.PI)*32768.
        for id,lon,lat in ["東京",139.768,35.681;"京都",135.759,34.986;"大阪",135.495,34.702;"博多",130.421,33.590
                           "鹿児島",130.564,31.602;"松山",132.751,33.840;"青森",140.735,40.830;"札幌",141.350,43.068
                           "旭川",142.358,43.763;"n11",144.382,42.991] do
            let b=board[index[id]]
            let x,y=project lon lat
            let a,c=project b.Lon b.Lat
            check id ((x-a)**2.+(y-c)**2.<0.16)
        let tracks=Dictionary<string,(float*float)[]>()
        for seg in geo.Segments do
            let pair=seg.Key.Split ':'
            let a,b=board[index[pair[0]]],board[index[pair[1]]]
            let path=[|yield a.Lon,a.Lat
                       for pt in seg.Pts do yield pt[0],pt[1]
                       yield b.Lon,b.Lat|]
            tracks.Add(seg.Key,path)
            tracks.Add(b.Id+":"+a.Id,Array.rev path)
            check seg.Key (path |> Array.pairwise |> Array.sumBy(fun ((x,y),(u,v))->sqrt((x-u)**2.+(y-v)**2.)) |> ((<)0.))
        check "ferry" (geo.Segments |> Array.filter _.Ferry |> Array.map _.Key = [|"松山:広島"|])
        check "109 edges" (tracks.Count=218 && (board |> Array.sumBy(fun b->b.Links.Length))=218)
        for b in board do
            check b.Id (b.Lon>129. && b.Lon<145. && b.Lat>31. && b.Lat<44. && b.Name<>"" &&
                        Array.contains b.Id geo.Districts[b.Area] && Array.distinct b.Links=b.Links)
            for other in b.Links do
                check (b.Id+other) (Array.contains b.Id board[index[other]].Links &&
                                    tracks[b.Id+":"+other]=Array.rev tracks[other+":"+b.Id])
            if b.Shops.Length>0 then
                let m=b.PhotoMeta
                check b.Id (b.Shops.Length=3 && File.Exists("maps/"+b.Photo+".png") &&
                            [m.Author;m.Title;m.License;m.Year;m.Source;m.Link] |> List.forall(String.IsNullOrWhiteSpace >> not))
        for chain in ["京都 福知山 豊岡 鳥取 倉吉 米子 松江 出雲市 大田市 浜田 益田 東萩 長門市 w3"
                      "益田 津和野 w4";"岡山 新見 米子";"w7 佐用 智頭 鳥取";"大阪 和歌山 御坊 白浜 串本 新宮 尾鷲 松阪 津 四日市 名古屋"
                      "松阪 伊勢市";"大阪 奈良 伊賀上野 四日市";"和歌山 橋本 奈良"] do
            for a,b in chain.Split(' ') |> Array.pairwise do check chain (Array.contains b board[index[a]].Links)
        check "Japan Sea" (tracks["長門市:w3"] |> Array.exists(fun (x,y)->x<131. && y>34.2))
        for a,b,path in ["東京","名古屋","東京 小田原 静岡 浜松 豊橋 名古屋";"岡山","出雲市","岡山 新見 米子 松江 出雲市"
                         "w1","w1","w1 長崎 w1";"松阪","松阪","松阪 伊勢市 松阪"] do
            let choices=routes original index[a] (path.Split(' ').Length-1) |> Map.ofArray
            let actual=choices[index[b]] |> Array.map(fun j->if board[j].Id="w1" then "w1" else board[j].Name)
            check path (String.concat " " actual=path)
        for i=0 to board.Length-1 do
            check "connected" (Array.max dist[i]<999)
            for n=1 to 18 do
                let dests=routes original i n
                check "nonempty" (dests.Length>0)
                for j,path in dests do
                    check "route length" (path.Length=n+1 && path[0]=i && path[n]=j)
                    for k=1 to n do
                        let a=path[k-1]
                        check "adjacent" (Array.contains path[k] original[a])
                        check "no U-turn" (k<2 || path[k]<>path[k-2] || original[a].Length=1)
                let visited=dests |> Array.map fst
                for j=0 to board.Length-1 do
                    if dist[i][j]=n then check "shortest" (Array.contains j visited)
        printfn "PASS 93 stations, 109 edges, 9 districts, 32 photos, Mercator, 93 x 18 route witnesses"
        let a,b,c=board[kyoto].Shops[0],board[kyoto].Shops[1],board[kyoto].Shops[2]
        let player=p()
        check "Kyoto payout" (prize()=8600 && dist[tokyo][kyoto]=8)
        s.Stage<-"landed"
        player.Cash<-80000
        player.At<-index["c1"]
        buy a
        check "non-property" (s.Owner[a.Index]= -1)
        player.At<-kyoto
        buy a;buy a;improve a
        check "cannot renew on purchase" (player.Cash=80000-a.Price && value a=a.Price)
        buy b;buy c
        let baseIncome=a.Profit+b.Profit+c.Profit
        check "monopoly" (annual 0=2*baseIncome && fee kyoto=baseIncome*6/10)
        roundtrip()
        check "reload lock" (not(canImprove a))
        s.Changed<-[||]
        improve a
        check "upgrade" (value a=a.Price*2 && profit a=a.Profit*3/2)
        s.Changed<-[||]
        let old=(p()).Cash
        improve a
        check "upgrade 2" (value a=a.Price*3 && profit a=a.Profit*19/10 && (p()).Cash=old-a.Price*3/2)
        let tok=board[tokyo].Shops
        for shop in tok do s.Owner[shop.Index]<-0
        check "Tokyo premium" (fee tokyo=(Array.sumBy profit tok)*7/10)
        s.Owner[tok[1].Index]<- -1
        (p()).Cash<- -50
        check "low yield first" (settleDebt()=1 && owner kyoto=0 && s.Owner[tok[0].Index]=0 && s.Owner[tok[2].Index]= -1)
        this.Start(3,3)
        s.Stage<-"landed"
        (p()).At<-board |> Array.findIndex(fun c->c.Type="yellow")
        check "single purchase" (shopCard "急行" && not(shopCard "急行"))
        stamp kyoto |> ignore;stamp kyoto |> ignore;stamp tokyo |> ignore
        check "distinct stamps" ((p()).Stamp.Length=2)
        let before=(p()).Cash
        stamp osaka |> ignore
        check "stamp award" ((p()).Cash=before+3000 && (p()).Cards.Length=6 && (p()).Stamp.Length=0 && Array.last (p()).Cards="指定席")
        discard 0
        check "discard" ((p()).Cards.Length=5)
        (p()).At<-kyoto
        goal kyoto |> ignore
        check "next goal" (s.Cloud>=0 && s.Left=3 && s.Goal<>kyoto)
        (p()).At<-tokyo
        cloud() |> ignore
        check "transfer" (s.Cloud=0 && s.Left=3)
        (p()).At<-kyoto
        cloud() |> ignore
        check "cloud repair" (s.Left=2)
        s.Stage<-"ready"
        (p()).Cards<-[|"晴れ晴れ"|]
        roll "晴れ晴れ" 0
        check "sunny" (s.Cloud= -1 && s.Left=0)
        let burned=(jet())[0]
        wreck burned
        check "jet" (jet() |> Array.forall(fun i->i<>burned && i<>s.Goal))
        for length in [60;75] do
            let old={s with Owner=Array.create length 1;Level=Array.create length 2}
            let loaded=restore(JsonSerializer.Serialize old)
            check "extend" (loaded.Owner.Length=96 && loaded.Level.Length=96 && loaded.Owner[length-1]=1 &&
                            loaded.Level[length-1]=2 && loaded.Owner[length]= -1 && loaded.Level[length]=0)
        let legacy=restore(JsonSerializer.Serialize {s with Battles=null;Level=null;History=null;Lines=null;Changed=null})
        check "legacy" (legacy.Level.Length=96 && legacy.Difficulty=1 && legacy.Changed.Length=0)
        let corrupt=try restore(JsonSerializer.Serialize {s with Lead=3}) |> ignore;false with :? InvalidOperationException->true
        check "invalid lead" corrupt
        for key in Array.filter attack cards do
            for guarded in [false;true] do
                this.Start(1,3)
                let foe=s.Players[1]
                foe.At<-osaka
                foe.Guard<-if guarded then 3 else 0
                (p()).Cards<-[|key|]
                let snap=JsonSerializer.Serialize s
                for target in [-1;0;3] do roll key target
                check "invalid target" (JsonSerializer.Serialize s=snap)
                roll key 1
                if guarded then
                    check "deflected" (s.Blocked=1 && not foe.Slow && foe.At=osaka && foe.Guard=0 &&
                                       foe.Cards.Length=4 && (p()).Cards.Length=0)
                elif key="赤信号" then
                    advance()
                    roll "急行" 0
                    check "signal card lock" (s.Stage="ready" && foe.Slow)
                    roll "" 0
                    check "slow" (s.Roll>=1 && s.Roll<=2 && foe.Recovering)
                    advance()
                    check "recovery" (issue key 1<>"")
                elif key="列車入れ替え" then check "swap" (foe.At=tokyo && (p()).At=osaka)
                else check "steal" (foe.Cards.Length=3 && (p()).Cards.Length=1)
        printfn "PASS investment, debt, season, stamps, cloud, guard, 60/75 to 96-slot save migration"
        for cpu,win in [true,true;true,false;false,true;false,false] do
            this.Start(3,if cpu then 1 else 3)
            s.Owner[a.Index]<-1
            if cpu then check "protect threshold" ((defender kyoto).IsNone)
            s.Owner[b.Index]<-1
            declare kyoto
            if not cpu then
                check "owner priority" (s.Stage="response")
                roundtrip()
                respond true
            check "interception" (s.Stage="duel" && net.TxStopped && not(ruined kyoto || (p()).Big || available 1))
            (Array.last s.Battles).Points[0]<-(if win then 5 else 98)
            resolve()
            check "unfinished" (s.Stage="duel")
            roundtrip()
            let battle=Array.last s.Battles
            battle.Points[2]<-battle.Points[0]
            if not cpu then battle.Points[1]<-65;battle.Points[3]<-65
            resolve();resolve();respond true
            check "early result" (s.Stage="ready" && battle.Protected=win && ruined kyoto<>win &&
                                  s.Players[1].Cash=8800 && s.Incidents.Length=(if win then 0 else 1))
            s.Turn<-2
            declare kyoto
            check "prevent second strike" ((p()).Big && s.Battles.Length=1)
        this.Start(3,1)
        for shop in board[kyoto].Shops do s.Owner[shop.Index]<-0
        s.Turn<-1
        check "no early CPU launch" ((cpuThreat()).IsNone)
        s.Month<-12
        for _ in 1..200 do cpuThreat() |> ignore
        check "solo warning" (s.Stage="response" && s.Alert=kyoto)
        respond true
        let points=s.Battles[0].Points
        points[1]<-90;points[3]<-62;points[5]<-100
        resolve()
        check "solo defended" (s.Stage="ready" && protectedAt kyoto)
        this.Start(3,3)
        s.Owner[a.Index]<-1
        s.Level[a.Index]<-1
        s.Owner[b.Index]<-2
        s.Players[1].Guard<-3
        for i in [-1;index["c1"];999] do declare i
        check "invalid strike" ((p()).Big)
        let t1,t2=total 1,total 2
        declare kyoto;respond false
        check "guard bypass" (ruined kyoto && available 1 && s.Players[1].Guard=3 && t1-total 1=2*a.Price &&
                              this.Loss(0,1)=2*a.Price && this.Loss(0,2)=t2-total 2 && this.Loss(1,1)=0 && s.Incidents[0].Count=2)
        roundtrip()
        s.Stage<-"landed"
        (p()).At<-kyoto
        buy a;improve a
        check "wreck lock" (ruined kyoto && not (this.Destroy kyoto))
        s.Month<-23;s.Turn<-2
        advance()
        check "restore" (not(ruined kyoto) && s.Level[a.Index]=0 && this.Loss(0,1)=2*a.Price)
        this.Start(3,1)
        let terminal=index["金沢"]
        check "opening" (not(ruined kyoto || build kyoto || build tokyo))
        let charge=cost terminal
        check "works" (build terminal && not(build osaka) && dist[tokyo][terminal]=1 && net.TxStopped && net.TxLinks>=19 && (p()).Cash=10000-charge)
        roundtrip()
        let ride=Trip(net,true)
        for src,dst in [place[tokyo],place[terminal];place[terminal],place[tokyo]] do
            ride.Position src;ride.Select dst
            check "train" (ride.Path.Length=1 && express ride.Path[0].Track && express ((net.Route(src,dst)).[0].Track))
            ride.Go()
            for _ in 1..610 do ride.Update(1./60.)
            check "arrival" (ride.Here=dst)
        s.Turn<-1
        s.Goal<-terminal
        this.CPU()
        check "CPU toll" ((p()).At=terminal && (p()).Wins=1 && s.Players[0].Cash=10500-charge)
        advance()
        (p()).At<-index["c6"]
        roll "指定席" 6
        check "TX cap" (s.Roll=5)
        s.Owner[tok[0].Index]<-0
        let expected=s.Players[0].Cash+(order()).Value
        advance()
        check "restored TX" (s.Deliveries.Length=1 && not net.TxStopped && (p()).Cash=expected)
        this.Start(1,1)
        check "clean restart" (net.Works.Count=0)
        printfn "PASS solo defense, CPU thresholds, duel checkpoint, write-off, recovery, construction, toll and TX"
        for town in ["東京";"松江";"鳥取";"京都";"奈良";"札幌"] do
            for n in [1;3;6;18] do
                (p()).At<-index[town];(p()).Local<-""
                s.Stage<-"choose";s.Roll<-n
                let start=position(p())
                let choices=this.Local()
                check ("street "+town) (choices.Length>0)
                let id,path=choices[0]
                check "local path" (path.Length=n && path[0].Src=start && path[n-1].Dest=id && net.NearestHub id=start)
                for bad in [-1;Int32.MaxValue] do
                    let refused=try this.ArrivalStreet bad;false with :? InvalidOperationException->true
                    check "invalid street" (refused && position(p())=start)
                this.ArrivalStreet id
                roundtrip()
                check "street reload" (position(p())=id && (p()).Local<>"")
                s.Stage<-"choose";s.Roll<-1
                check "gateway" (options()=[|index[town]|] && (net.ReturnLeg id).Dest=start)
                this.Arrive index[town]
                check "return" (position(p())=start && (p()).Local="")
        (p()).At<-tokyo
        s.Stage<-"choose";s.Roll<-3
        let origin=position(p())
        let town,ends=this.Branches() |> Array.find(fun (t,_)->t<>net.Places[origin].Town)
        let id,legs=ends[0]
        check "local transfer" (legs.Length=3 && legs[0].Src=origin && legs[2].Dest=id && net.Places[id].Town=town &&
                                Array.forall(fun l->l.Track.Kind<>4 && not(express l.Track)) legs)
        this.ArrivalBranch id
        roundtrip()
        check "local transfer restore" (position(p())=id && place[(p()).At]=net.NearestHub id)
        printfn "PASS street rolls 1,3,6,18 at six hubs, intercity local stops, stable IDs and one-step gateway return"
        for m=0 to 11 do
            let q=season m
            let expected=[|"春";"春";"夏";"夏";"夏";"秋";"秋";"秋";"冬";"冬";"冬";"春"|][m]
            check "season" (events[q].StartsWith(expected) && losses[q].StartsWith(expected))
        let long=String.replicate 15 "車掌の贈り物＋1200万円"
        check "wrap" ((wrap 36 long |> String.concat "")=long)
        let moves=HashSet<string>()
        let visited=HashSet<int>()
        let mutable blocked,turns,comebacks=0,0,0
        for years in [1;3;5;10] do
            let wins=Array.zeroCreate<int> 3
            for run=0 to 29 do
                let lead=run%3
                skill<-(run/3)%3
                rng<-Random(913+100*years+run)
                restart {fresh years 1 with Lead=lead;Turn=lead}
                let mutable count=0
                let mutable first= -1
                while s.Stage<>"end" do
                    if s.Stage="accounts" then this.Next()
                    let who=s.Turn
                    let prev=(p()).Wins
                    this.CPU()
                    if first<0 && (p()).Wins>prev then first<-who
                    check "landed" (s.Stage="landed" && (p()).Cards.Length<=6 && (p()).Stamp.Length<3)
                    check "valuation" (total who=(p()).Cash+(stops |> Array.sumBy(fun i->price i who)))
                    visited.Add (p()).At |> ignore
                    if s.Ticket<>"" then moves.Add s.Ticket |> ignore
                    let due=if s.Month%12=11 && (who+1)%3=lead then
                                let e=order()
                                Array.init 3 (fun j->
                                    let bal=s.Players[j].Cash+(if e.Payee=j then e.Value else 0)
                                    bal+annual j-(if bal<0 then (9-bal)/10 else 0))
                            else [||]
                    this.Next()
                    if due.Length>0 then check "settlement" (Array.map _.Cash s.Players=due)
                    count<-count+1
                let winner=[|0;1;2|] |> Array.maxBy total
                wins[winner]<-wins[winner]+1
                if first>=0 && first<>winner && years=1 then comebacks<-comebacks+1
                check "turns" (count=36*years && s.History.Length<=120)
                blocked<-blocked+s.Blocked
                turns<-turns+count
            printfn "PASS %d-year matches x30, wins %A" years wins
        printfn "120 games: %d turns, %d guard blocks, %d stations, %d cards, %d one-year comebacks" turns blocked visited.Count moves.Count comebacks
        check "coverage" (turns=20520 && visited.Count=93 && moves.Count=11 && blocked>=60 && comebacks>0)
        // Test randomized first turns with all three companies on normal difficulty. The
        // 30 games per length above alone cannot resolve a four-point deviation.
        for years in [3;5] do
            let wins=Array.zeroCreate<int> 3
            let clock=System.Diagnostics.Stopwatch.StartNew()
            skill<-1
            rng<-Random(100000*years)
            for _ in 1..1500 do
                this.Settings(years,1,skill,false,true)
                while s.Stage<>"end" do
                    if s.Stage="accounts" then this.Next()
                    this.CPU()
                    this.Next()
                let winner=[|0;1;2|] |> Array.maxBy total
                wins[winner]<-wins[winner]+1
            printfn "Seat check %dY normal x1500: wins %A in %.2fs" years wins clock.Elapsed.TotalSeconds
            check "seat distribution" (Array.forall(fun n->abs(n-500)<=60) wins)
        this.Start(1,1)
