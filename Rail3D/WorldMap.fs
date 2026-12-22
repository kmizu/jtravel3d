module Rail3D.WorldMap

open System
open System.Collections.Generic
open Raylib_cs
open Rail3D.Scene
open Rail3D.Transit
open Rail3D.Journey
open Rail3D.View

// Label positions in the normalized national atlas. The leader ends are town
// coordinates projected onto the same z8 tile mosaic as the relief image.
let private labels=[|0.56f,0.10f;0.83f,0.31f;0.83f,0.51f;0.47f,0.32f;0.62f,0.66f;0.28f,0.39f;0.42f,0.73f;0.14f,0.56f;0.29f,0.90f|]
let private projection (x,y)=float32((x-215.*256.)/4864.),float32((y-91.*256.)/5120.)

type AtlasPanel(net:Network,trip:Trip,hud:Hud,?importAudio:(int*int*int->bool))=
    let book=trip.Book
    let towns=net.Towns
    let groups=Array.init 9 (fun r->
        towns |> Array.indexed |> Array.filter(fun (_,town)->zone town=r) |> Array.map fst)
    let prefs=groups |> Array.map(fun ids->ids |> Array.distinctBy(fun i->towns[i].Pref))
    let pins=groups |> Array.map(fun ids->
        ids |> Array.map(fun i->towns[i].XY) |> fun pts->projection(Array.averageBy fst pts,Array.averageBy snd pts))
    let mutable region=zone(net.City trip.Here)
    let mutable pref= -1
    let mutable filter=0
    let mutable page=0
    let mutable tab=0
    let mutable cached=None
    let mutable filtered=[||]
    let chooseZone r=
        region<-r
        page<-0
        pref<- -1
    let import()=
        use dialog=new Windows.Forms.OpenFileDialog(Title="旧版のひとり旅・設定を読み込む",Filter="JSON ファイル|*.json",RestoreDirectory=true)
        let title="レール日和 3D　旧版から引き継ぐ"
        if dialog.ShowDialog()=Windows.Forms.DialogResult.OK then
            try
                if IO.FileInfo(dialog.FileName).Length>32L*1024L*1024L then failwith "32 MB を超えるファイルは読み込めません"
                let data=TourBook.readExport net (IO.File.ReadAllText dialog.FileName)
                let details=
                    [match data.Tour with
                     | Some t->
                         yield sprintf "現在地を %s に移します。%d 市区町村の訪問を統合し、距離と乗車回数は多い方を残します。" (net.City t.Location).Name t.Codes.Length
                     | None->()
                     if data.Settings.IsSome then yield "音量・曲・速度を旧版の設定に切り替えます。"
                     yield "現在のデータをバックアップしてから取り込みますか？"] |> String.concat "\n\n"
                if Windows.Forms.MessageBox.Show(details,title,Windows.Forms.MessageBoxButtons.YesNo,Windows.Forms.MessageBoxIcon.Question)=Windows.Forms.DialogResult.Yes then
                    let backup=trip.Import(data,defaultArg importAudio (fun _->false))
                    cached<-None
                    chooseZone (zone(net.City trip.Here))
                    filter<-0
                    tab<-1
                    Windows.Forms.MessageBox.Show("取り込みました。以前のデータの保存先\n"+backup,title) |> ignore
            with ex->Windows.Forms.MessageBox.Show("読み込めませんでした。\n"+ex.Message,title) |> ignore
    let visited=HashSet<int>()
    let refresh()=
        let key=region,pref,filter,trip.Visited.Count
        if Some key<>cached then
            cached<-Some key
            visited.Clear()
            for i in trip.Visited do visited.Add(net.Places[i].Town) |> ignore
            filtered<-groups[region] |> Array.filter(fun i->
                (pref<0 || towns[i].Pref=towns[pref].Pref)
                && match filter with
                   | 1->visited.Contains i
                   | 2->not(visited.Contains i)
                   | 3->net.HasPhoto(net.Anchor i)
                   | _->true)
    let mint=rgb 0xd9eee8
    let dark=rgb 0x14344c
    let button name x y w h active f=hud.Button(name,x,y,w,h,(if active then teal else mint),(if active then white else dark),f)
    member _.Draw(onClose:unit->unit,onSelect:int->unit,onSearch:unit->unit)=
        hud.Accept true
        let pressed k:bool=CBool.op_Implicit(R.IsKeyPressed k)
        if pressed KeyboardKey.Escape then onClose()
        let ww,hh=R.GetScreenWidth(),R.GetScreenHeight()
        let w,h=min 1250 (ww-24),min 740 (hh-20)
        let x,y=float32(ww-w)*0.5f,float32(hh-h)*0.5f
        let bottom=y+float32 h
        let size=min (h-148) (int(float w*0.46))
        let mapX,mapY=x+18.f,y+72.f
        let rx=mapX+float32 size+18.f
        let rw=w-size-54
        let right=rx+float32 rw
        let select n=onSelect n
        refresh()
        R.DrawRectangle(0,0,ww,hh,Color(10,26,44,172))
        hud.Panel(x,y,w,h,cream,0.07f)
        hud.Image("map",x+14.f,y+7.f,48,48)
        hud.Text("全国の街",x+68.f,y+16.f,27.f,ink)
        hud.Text(sprintf "%d / 1,892 市区町村" visited.Count,x+205.f,y+24.f,16.f,muted)
        for i,name in Array.indexed [|"地図";"旅の手帳";"お題"|] do
            button name (right-520.f+float32(i*107)) (y+13.f) 99 37 (tab=i) (fun ()->tab<-i)
        hud.Button("全国検索",right-197.f,y+13.f,104,37,gold,ink,onSearch)
        hud.Button("戻る",right-85.f,y+13.f,85,37,ink,white,onClose)
        let mapSize=float32 size
        let mapWidth=int(mapSize*0.95f)
        let mapLeft=mapX+float32(size-mapWidth)*0.5f
        let point (u,v)=Numerics.Vector2(mapLeft+u*float32 mapWidth,mapY+v*mapSize)
        if tab<>1 then
            hud.Image("atlas",mapLeft,mapY,mapWidth,size)
            for i in visited do R.DrawCircleV(point(projection towns[i].XY),3.f,gold)
            for r=0 to regions.Length-1 do
                let a,b=point pins[r],point labels[r]
                R.DrawLineEx(a,b,2.f,white)
                R.DrawCircleV(a,5.f,white)
                R.DrawCircleV(a,3.f,(if region=r then orange else dark))
                hud.Hit(a.X-12.f,a.Y-12.f,24,24,fun ()->tab<-0;chooseZone r) |> ignore
                hud.Button(regions[r],b.X-38.f,b.Y-16.f,76,32,(if region=r then gold else dark),(if region=r then ink else white),
                           fun ()->tab<-0;chooseZone r)
            let now=point(projection trip.XY)
            R.DrawCircleV(now,8.f,white)
            R.DrawCircleV(now,5.f,orange)
            hud.Panel(mapX+10.f,mapY+10.f,142,35,dark,0.6f)
            R.DrawCircleV(Numerics.Vector2(mapX+23.f,mapY+27.f),5.f,orange)
            R.DrawCircleV(Numerics.Vector2(mapX+94.f,mapY+27.f),4.f,gold)
            hud.Text("現在地",mapX+34.f,mapY+19.f,15.f,white)
            hud.Text("訪問",mapX+104.f,mapY+19.f,15.f,white)
            hud.Button("地図の出典",mapLeft+float32 mapWidth-126.f,mapY+mapSize-49.f,115,35,dark,white,fun ()->tab<-3)
        else
            hud.Panel(mapX,mapY,size,size,dark,0.06f)
            if book.HasCard region then hud.Image("post"+string region,mapX+6.f,mapY+6.f,size-12,size-12)
            else
                hud.Image("flag",mapX+mapSize/2.f-50.f,mapY+mapSize/2.f-105.f,100,100)
                hud.Center(regions[region]+"の絵はがき",mapX+mapSize/2.f,mapY+mapSize/2.f+32.f,24.f,white)
                hud.Center("この地方の駅や街で降りると届きます",mapX+mapSize/2.f,mapY+mapSize/2.f+73.f,17.f,mint)
            hud.Button("前の地方",mapX+13.f,mapY+mapSize-54.f,102,38,ink,white,fun ()->chooseZone ((region+8)%9))
            hud.Button("次の地方",mapX+mapSize-115.f,mapY+mapSize-54.f,102,38,ink,white,fun ()->chooseZone ((region+1)%9))
        let row name sub badge pos height callback=
            let hot=hud.Hit(rx,pos,rw,height-3,callback)
            hud.Panel(rx,pos,rw,height-3,(if hot then gold else white),0.36f)
            let sy=pos+float32 height/2.f-11.f
            hud.Text(hud.Fit(name,18.f,float32 rw*0.48f),rx+12.f,sy,18.f,ink)
            hud.Text(hud.Fit(sub,15.f,float32 rw*0.30f),rx+float32 rw*0.52f,sy+1.f,15.f,muted)
            if badge<>"" then hud.Center(badge,right-43.f,sy+10.f,15.f,teal)
        if tab=0 then
            let width=rw/5
            for i,town in Array.indexed (Array.append [|-1|] prefs[region]) do
                let name=if town<0 then regions[region]+"全域" else towns[town].Pref
                button name (rx+float32((i%5)*width)) (mapY+float32(i/5*39)) (width-5) 32 (pref=town)
                    (fun ()->pref<-town;page<-0)
            let top=mapY+(if prefs[region].Length>=5 then 82.f else 43.f)
            for i,s in Array.indexed [|"すべて";"訪問済";"未訪問";"写真あり"|] do
                button s (rx+float32(i*(rw/4))) top (rw/4-5) 32 (filter=i) (fun ()->filter<-i;page<-0)
            let body=top+43.f
            let per=max 1 (int(mapY+mapSize-body-47.f)/39)
            let pages=max 1 ((filtered.Length+per-1)/per)
            let wheel=R.GetMouseWheelMove()
            let scroll step=page<-Math.Clamp(page+step,0,pages-1)
            scroll (if wheel<0.f || pressed KeyboardKey.PageDown then 1 elif wheel>0.f || pressed KeyboardKey.PageUp then -1 else 0)
            for j=0 to min (per-1) (filtered.Length-page*per-1) do
                let t=filtered[page*per+j]
                let n=net.Anchor t
                let sub=towns[t].Pref+(if net.HasPhoto n then " ・写真" else "")
                row towns[t].Name sub (if visited.Contains t then "訪問済" else "") (body+float32(j*39)) 39 (fun ()->select n)
            if filtered.Length=0 then
                hud.Center("条件に合う街はありません",rx+float32 rw/2.f,body+65.f,19.f,muted)
            let nav=mapY+mapSize-37.f
            hud.Text(sprintf "%d件    %d / %d ページ" filtered.Length (page+1) pages,rx+5.f,nav+7.f,17.f,ink)
            hud.Button("前へ",right-194.f,nav,88,34,ink,white,fun ()->scroll -1)
            hud.Button("次へ",right-97.f,nav,88,34,ink,white,fun ()->scroll 1)
        elif tab=1 then
            hud.Text(regions[region]+"の旅",rx,mapY,24.f,ink)
            hud.Text(sprintf "おみやげ %d / 47　絵はがき %d / 9" book.Gifts book.Cards,rx,mapY+36.f,18.f,teal)
            hud.Button("旧版を取込",right-115.f,mapY,115,32,ink,white,import)
            let stats=trip.Counts |> Array.mapi(fun i n->mode[i]+string n) |> String.concat "  "
            hud.Text(hud.Fit(stats,15.f,float32 rw),rx,mapY+64.f,15.f,muted)
            let height=min 54 ((size-90)/prefs[region].Length)
            for j,t in Array.indexed prefs[region] do
                let n=TourBook.prefIndex towns[t]
                row towns[t].Pref net.Souvenirs[n] (if book.HasGift n then "入手済" else "未入手") (mapY+90.f+float32(height*j)) height
                    (fun ()->tab<-0;pref<-t;filter<-0;page<-0)
        elif tab=2 then
            hud.Text(sprintf "九景めぐり　%d / 9" book.Completed,rx,mapY,24.f,ink)
            hud.Text("目的地で降りよう。九景踏破で称号を獲得！",rx,mapY+35.f,17.f,muted)
            let height=(size-68)/9
            for j,n in Array.indexed book.Targets do
                row (net.City n).Name (net.City n).Pref (if book.Visited net.Places[n].Town then "達成" else "")
                    (mapY+67.f+float32(height*j)) height (fun ()->select n)
        else
            hud.Text("地図の出典と加工",rx,mapY,24.f,ink)
            let credit=
                [|"市区町村・鉄道・バス　国土交通省 国土数値情報"
                  "N03-25 / N02-24 / P11-22 / N07-22  (CC BY 4.0)"
                  "町丁目　Geolonia 住所データ (CC BY 4.0)"
                  "自治体　Code for Fukui  localgovjp"
                  "海岸線・湖　Natural Earth / 国土数値情報 W09-05"
                  "地形　Mapzen Terrain Tiles / Terrarium"
                  "GMTED2010 and SRTM terrain data courtesy of the"
                  "U.S. Geological Survey. Global ETOPO1 terrain data"
                  "U.S. National Oceanic and Atmospheric Administration."
                  "地形と路線をゲーム用に加工した略図です。"
                  "船・飛行機・街なかの連絡には架空の区間を含みます。"
                  "陸海優先では空路のみの地域へは飛行機を使います。"|]
            let step=min 37 ((size-50)/credit.Length)
            for i,text in Array.indexed credit do
                let font=min 16.f (16.f*float32 rw/max 1.f (hud.Measure(text,16.f)))
                hud.Text(text,rx,mapY+46.f+float32(step*i),font,(if i<9 then ink else teal))
        let foot=bottom-53.f
        hud.Text(book.Title,mapX,foot+7.f,20.f,ink)
        let ticket=if trip.Challenge then "訪問済だけワープ" else "フリー切符"
        hud.Button(ticket,rx-196.f,foot,179,37,gold,ink,trip.ToggleChallenge)
        let width=rw/3
        for j,(p,name) in Array.indexed policies do
            button name (rx+float32(j*width)) foot (width-6) 37 (trip.Policy=p) (fun ()->trip.SetPolicy p)

let private check ok message=if not ok then failwith ("Travel audit: "+message)
let private checkPath (net:Network) local src dest (path:Leg[])=
    let mutable at=src
    for leg in path do
        let edges=if local then net.LocalLinks at else net.Links at
        check (leg.Src=at && other leg.Track at=leg.Dest && edges |> Seq.exists(fun e->obj.ReferenceEquals(leg.Track,e))) "broken itinerary"
        at<-leg.Dest
    check (at=dest) "wrong final stop"

let private localAudit (net:Network)=
    let seen=HashSet<int>()
    let q=Queue<int>()
    let counts=Array.zeroCreate<int> mode.Length
    for t,city in Array.indexed net.Towns do
        let stops=net.Stops t
        let home=net.Anchor t
        check (stops.Count>=2 && net.Places[home].Town=t) city.Name
        let sw=Diagnostics.Stopwatch.StartNew()
        let before=seen.Count
        seen.Add home |> ignore
        q.Enqueue home
        while q.Count>0 do
            let n=q.Dequeue()
            let p=net.Places[n]
            let x,y=p.XY
            check (p.Town=t && Double.IsFinite x && Double.IsFinite y && not(String.IsNullOrWhiteSpace p.Name)) city.Name
            for e in net.LocalLinks n do
                check (e.Meters>0. && Double.IsFinite e.Meters) "invalid street"
                let b=other e n
                if seen.Add b then q.Enqueue b
            for e in net.Links n do
                check (e.Meters>0. && Double.IsFinite e.Meters && (n=e.A || n=e.B)) "invalid national connection"
                let next=other e n
                check (net.Links next |> Seq.exists(fun b->obj.ReferenceEquals(b,e))) "asymmetric connection"
                if n=e.A then counts[e.Kind]<-counts[e.Kind]+1
        check (seen.Count-before=stops.Count) city.Name
        if stops.Count>=4000 then
            let options=net.LocalOptions(home,18)
            check (options.Length>0) "empty large-city itinerary"
            for dst,legs in options do
                check (legs.Length=18) "large city roll"
                checkPath net true home dst legs
            printfn "TEST %s %d stops, %d options (18 steps) + graph audit in %dms" city.Name stops.Count options.Length sw.ElapsedMilliseconds
            check (sw.ElapsedMilliseconds<5000L) "city exploration regression"
    check (seen.Count=532436 && seen.Count=net.Places.Length) "stop count"
    check (counts=[|391143;9462;799857;71;16;8113|]) "N07 edge census"
    printfn "PASS 10,13 Local connectivity and national bidirectional edges %A" counts

let private networkAudit (net:Network) tokyo policy=
    let clock=Diagnostics.Stopwatch.StartNew()
    let tree=net.RouteTree(tokyo,policy)
    for i,t in Array.indexed net.Towns do
        let dst=net.Anchor i
        let path=tree dst
        checkPath net false tokyo dst path
        let has k=path |> Array.exists(fun leg->leg.Track.Kind=k)
        match policy,t.Name with
        | Ground,"白川村"->check (has 0) "Shirakawa by bus"
        | Ground,"福岡市博多区"->check (not(has 4)) "Hakata without flights"
        | Fast,"与那国町"->check (has 4) "Yonaguni by air"
        | Fast,"海士町"->check (has 3) "Ama by ship"
        | _->()
    printfn "PASS 14,17 %A all towns from Tokyo and transport modes in %dms" policy clock.ElapsedMilliseconds

let audit (net:Network)=
    let towns=net.Towns
    let tokyo=net.Find("東京都","千代田区","東京駅",0)
    check (towns.Length=1892 && (Array.distinctBy (fun (town:Town)->town.Code) towns).Length=1892) "town codes"
    check ((Array.distinctBy _.Pref towns).Length=47 && net.Souvenirs.Length=47) "prefectures"
    check ((towns |> Array.filter(fun t->t.Hub<>"")).Length=93) "express stations"
    localAudit net
    for policy in [Fast;Ground] do networkAudit net tokyo policy
    let trip=Trip(net,true)
    check (trip.Visited.Count=0 && trip.Book.Count=0) "spawn stamp"
    trip.BoardMode true
    trip.Position tokyo
    trip.Plan ((net.LocalOptions(tokyo,1)).[0] |> snd)
    trip.Skip()
    trip.BoardMode false
    check (trip.Visited.Count=0 && trip.Book.Count=0 && trip.Meters=0. && Array.sum trip.Counts=0) "board contamination"
    check (trip.CanWarp tokyo && not trip.Challenge) "default free ticket"
    trip.ToggleChallenge()
    check (not(trip.CanWarp tokyo) && trip.CanWarp trip.Here) "visited only ticket"
    trip.ToggleChallenge()
    for i,t in Array.indexed towns do
        let src=net.Anchor i
        let hub=net.NearestHub src
        let back=net.ReturnLeg src
        check (back.Dest=hub && back.Src=src && (net.City hub).Hub<>"" && (t.Hub="" || hub=src)) "express transfer"
        let choices=net.LocalOptions(src,1)
        let distinct=net.LocalLinks src |> Seq.map(fun e->other e src) |> Set.ofSeq
        check (choices.Length>0 && (choices |> Array.map fst |> Set.ofArray)=distinct) "one-step options"
        let dst,path=choices[0]
        checkPath net true src dst path
        trip.Position src
        trip.Plan path
        let count=trip.Events
        trip.Skip()
        trip.Skip()
        check (trip.Here=dst && trip.Events=count+1 && trip.Book.Visited i) "duplicate arrival"
        let state={Position=dst;Visited=[|src;dst|];Speed=5;Sound=false;Meters=trip.Meters}
        let encoded=encode net state [|t.Code|] true Ground trip.Counts
        let loaded,codes,challenge,policy,legacy,counts=decode net encoded
        check (loaded=state && codes=[|t.Code|] && challenge && policy=Ground && not legacy && counts=trip.Counts) "stable save round trip"
    check (trip.Book.Gifts=47 && trip.Book.Cards=9 && trip.Book.Completed=9 && trip.Book.Count=1892) "stamp rewards"
    let old={Position=tokyo;Visited=[|tokyo|];Speed=3;Sound=false;Meters=100.}
    let restored,codes,restricted,policy,migrated,_=decode net (Text.Json.JsonSerializer.Serialize old)
    check (migrated && not restricted && policy=Fast && restored={old with Speed=2} && codes=[|(net.City tokyo).Code|]) "legacy save"
    for count in [2;6;12;18] do
        let options=net.LocalOptions(tokyo,count)
        check (options.Length>0) "empty dice result"
        for dst,path in options do
            check (path.Length=count) "roll mismatch"
            checkPath net true tokyo dst path
    check (normalize "ガ丘二十一丁目"=normalize "が丘２１丁目") "chome normalization"
    let oldTrip=Trip(net,true)
    let data=TourBook.readExport net """{"rail-biyori-town-1":{"pos":"13101","visits":["13101","32201"],"counts":{"bus":42},"km":12.5,"stamps":["s13101_1"]},"rail-biyori-v1-prefs":{"sound":false,"music":true,"track":"rail","speed":2,"sfx":60,"bgm":70}}"""
    let apply (m,e,t)=(m,e,t)=(70,60,11)
    for _ in 1..2 do oldTrip.Import(data,apply) |> ignore
    check (oldTrip.Book.Gifts=2 && oldTrip.Meters=12500. && oldTrip.Counts[0]=42 && oldTrip.Speed=2 && not oldTrip.Sound) "2D import"
    let invalid=
        try TourBook.readExport net """{"pos":"13101","visits":["bogus"],"km":4}""" |> ignore;false
        with _->true
    check invalid "unknown code must be rejected"
    printfn "PASS 15,16 All origins, express transfers, idempotence, saves, stamps and 2/6/12/18-step itineraries"
