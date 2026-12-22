module Rail3D.Journey

open System
open System.IO
open System.Text.Json
open System.Collections.Generic
open System.Numerics
open Rail3D.Atlas
open Rail3D.Transit

type Progress={Position:int;Visited:int[];Meters:float;Speed:int;Sound:bool}
type SavedTrip={SchemaVersion:int;Here:string;Seen:string[];TownStamps:string[];Counts:int[];Meters:float;Speed:int;Sound:bool;Challenge:bool;Policy:int}
let encode (net:Network) (s:Progress) stamps challenge policy counts=
    JsonSerializer.Serialize {
        SchemaVersion=2;Here=net.StableId s.Position;Seen=Array.map net.StableId s.Visited
        TownStamps=stamps;Meters=s.Meters;Speed=s.Speed;Sound=s.Sound;Challenge=challenge;Counts=counts
        Policy=policies |> Array.findIndex(fun (p,_)->p=policy)}

let decode (net:Network) (json:string)=
    use doc=JsonDocument.Parse json
    let valid i=i>=0 && i<net.Places.Length
    let state,stamps,challenge,policy,migrated,counts=
        match doc.RootElement.TryGetProperty("SchemaVersion") with
        | true,v when v.GetInt32()=2->
            let s=JsonSerializer.Deserialize<SavedTrip>(json)
            let here=net.Resolve s.Here |> Option.defaultWith(fun ()->failwith "保存した現在地が見つかりません")
            let policy=policies |> Array.tryItem s.Policy |> Option.map fst |> Option.defaultValue Fast
            let counts=if isNull s.Counts || s.Counts.Length<>mode.Length then Array.zeroCreate mode.Length else s.Counts
            {Position=here;Visited=Array.choose net.Resolve s.Seen;Meters=s.Meters;Speed=s.Speed;Sound=s.Sound},s.TownStamps,s.Challenge,policy,false,counts
        | true,_->failwith "このバージョンでは旅行記を開けません"
        | _->
            let s=JsonSerializer.Deserialize<Progress>(json)
            if not(valid s.Position) then failwith "保存した現在地が不正です"
            let points=s.Visited |> Array.filter valid
            let codes=points |> Array.map(fun i->(net.City i).Code) |> Array.distinct
            {s with Visited=points},codes,false,Fast,true,Array.zeroCreate mode.Length
    if not(Double.IsFinite state.Meters) || state.Meters<0. then failwith "移動距離が不正です"
    let speed=match state.Speed with 2|3->2 | 5|8->5 | _->1
    {state with Speed=speed},stamps,challenge,policy,migrated,counts
let savePath=Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),"RailBiyori","trip3d.json")
let lerp (a:float,b:float) (c:float,d:float) k=a+(c-a)*k,b+(d-b)*k
let private calculate (leg:Leg)=
    let pts=coordinates leg
    let lengths=Array.zeroCreate<float> pts.Length
    for k in 1..pts.Length-1 do lengths[k]<-lengths[k-1]+distance pts[k-1] pts[k]
    pts,lengths

type Trip(net:Network,testing:bool)=
    let start=net.Find("島根県","松江市","松江駅",1)
    let fallback={Position=start;Visited=[||];Meters=0.;Speed=1;Sound=true}
    let defaults=fallback,[||],false,Fast,false,Array.zeroCreate mode.Length
    let mutable readOnly=false
    let saved,stamps,restricted,modeChoice,migrated,counts=
        if testing || not(File.Exists savePath) then defaults else
        try decode net (File.ReadAllText(savePath))
        with _ ->
            readOnly<-true
            defaults
    let book=TourBook.Book(net,stamps)
    let mutable challenge=restricted
    let mutable policy=modeChoice
    let mutable reward=""
    let visited=HashSet<int>(saved.Visited)
    let mutable before:Progress option=None
    let mutable current=saved.Position
    let mutable legs:Leg[]=[||]
    let mutable traces:((float*float)[]*float[])[]=[||]
    let mutable step=0
    let mutable active=false
    let mutable pause=false
    let mutable fraction=0.
    let mutable pos=net.Places[current].XY
    let mutable heading=35.f
    let align (leg:Leg)=
        let points=coordinates leg
        let x,y=points[0]
        match points |> Array.tryFind(fun p->distance p (x,y)>1.) with
        | Some (u,v)->
            heading<-float32(Math.Atan2(y-v,u-x)*180./Math.PI)
            pos<-x,y
        | None->()
    let atPlatform()=
        if net.Places[current].Kind=1 then
            net.Links current |> Seq.filter(fun e->e.Kind=0) |> Seq.sortBy(fun e->
                let pt=e.Curve[if e.A=current then 0 else e.Curve.Length-1]
                distance pt net.Places[current].XY)
            |> Seq.tryHead |> Option.iter(fun e->align {Track=e;Src=current;Dest=other e current})
    do atPlatform()
    let mutable meters=saved.Meters
    let mutable speed=saved.Speed
    let mutable sound=saved.Sound
    let model k=match k with 3->4 | 4->5 | 5->2 | _->k
    let mutable last=match net.Places[current].Kind with 0->1 | 1->0 | _->2
    let mutable alert=""
    let mutable boarded=false
    let mutable picked=0
    let mutable failed=readOnly
    let snapshot()={Position=current;Visited=Seq.toArray visited;Meters=meters;Speed=speed;Sound=sound}
    let save()=
        if not testing && not readOnly && before.IsNone then
            try
                Directory.CreateDirectory(Path.GetDirectoryName savePath) |> ignore
                File.WriteAllText(savePath+".tmp",encode net (snapshot()) book.Codes challenge policy counts)
                File.Move(savePath+".tmp",savePath,true)
                failed<-false
            with _->failed<-true
    do
        if migrated then save()
    member _.Counts=counts
    member _.Book=book
    member _.Challenge=challenge
    member _.CanWarp i=not challenge || i=current || visited.Contains i
    member _.ToggleChallenge()=challenge<-not challenge;save()
    member _.Policy=policy
    member _.Reward=reward
    member _.XY=pos
    member _.Here=current
    member _.Last=last
    member _.SaveError=failed
    member _.Heading=heading
    member _.Visited=visited
    member _.Meters=meters
    member _.Index=step
    member _.Path=legs
    /// Points of a leg in the direction of travel, and the distance to each.
    member _.Trace i=traces[i]
    member _.Ready=legs.Length>0
    member _.Active=active
    member _.Paused=pause
    member _.Progress=fraction
    member _.Speed=speed
    member _.Sound=sound
    member _.Notice=alert
    member _.Events=picked
    member _.Model=if legs.Length=0 then last else model legs[step].Track.Kind
    member _.Save()=save()
    member this.BoardMode b=
        match before,b with
        | None,true ->
            before<-Some(snapshot())
            this.Plan [||]
        | Some value,false ->
            current<-value.Position;meters<-value.Meters;speed<-value.Speed
            visited.Clear()
            visited.UnionWith(value.Visited)
            before<-None
            this.Position(current)
        | _->()
    member this.ToggleSound()=sound<-not sound;this.Save()
    member this.ChangeSpeed()=
        speed<-(match speed with 1->2 | 2->5 | _ ->1)
        this.Save()
    member _.Pause()=pause<-not pause
    member _.Plan(route:Leg[])=
        legs<-route
        traces<-Array.map calculate legs
        active<-false
        pause<-false
        fraction<-0.
        step<-0
        pos<-net.Places[current].XY
        if route.Length>0 && route[0].Track.Kind=0 then align route[0]
        elif route.Length=0 && last=0 then atPlatform()
        alert<-""
        reward<-""
        boarded<-false
    member this.Position(i)=
        current<-i
        last<-(match net.Places[i].Kind with 0->1 | 1->0 | _->2)
        this.Plan [||]
        this.Save()
    member this.Import(data:TourBook.Import,applyAudio:(int*int*int->bool))=
        if before.IsSome || active || readOnly then failwith "旅行中、対戦中、または読み取り専用です"
        let snapshot=snapshot()
        let merged=
            match data.Tour with
            | Some old->
                {snapshot with Position=old.Location;Visited=Array.append snapshot.Visited old.Places |> Array.distinct
                               Meters=max snapshot.Meters old.Distance}
            | None->snapshot
        let merged=
            match data.Settings with
            | Some p->{merged with Sound=p.Sound;Speed=p.Speed}
            | None->merged
        let codes=match data.Tour with None->book.Codes | Some old->Array.append book.Codes old.Codes |> Array.distinct
        let rides=match data.Tour with None->counts | Some old->Array.map2 max counts old.Rides
        let next=encode net merged codes challenge policy rides
        let dir=Path.GetDirectoryName savePath
        let backup=Path.Combine(dir,"backup-"+DateTime.Now.ToString("yyyyMMdd-HHmmss-fffffff"))
        if not testing then
            Directory.CreateDirectory backup |> ignore
            let previous=Path.Combine(backup,"trip3d.json")
            if File.Exists savePath then File.Copy(savePath,previous)
            else File.WriteAllText(previous,encode net snapshot book.Codes challenge policy counts)
            let settings=Path.Combine(dir,"settings.json")
            if data.Settings.IsSome && File.Exists settings then File.Copy(settings,Path.Combine(backup,"settings.json"))
            File.WriteAllText(savePath+".tmp",next)
            File.Move(savePath+".tmp",savePath,true)
        try
            match data.Settings with
            | Some p when not(applyAudio(p.Music,p.Effects,p.Track))->failwith "設定を書き込めませんでした"
            | _->()
        with ex->
            if not testing then
                File.Copy(Path.Combine(backup,"trip3d.json"),savePath+".tmp",true)
                File.Move(savePath+".tmp",savePath,true)
            raise ex
        speed<-merged.Speed
        sound<-merged.Sound
        visited.UnionWith merged.Visited
        book.Merge codes
        Array.blit rides 0 counts 0 counts.Length
        current<-merged.Position
        meters<-merged.Meters
        this.Plan [||]
        last<-(match net.Places[current].Kind with 0->1 | 1->0 | _->2)
        failed<-false
        backup
    member this.Select(i)=
        if i=current then this.Plan [||] else
        match net.Works |> Seq.tryFind(fun e->(e.A=current && e.B=i) || (e.B=current && e.A=i)) with
        | Some e->this.Plan [|{Src=current;Dest=i;Track=e}|]
        | None->this.Plan(net.Route(current,i,policy=(if before.IsSome then Fast else policy)))
    member this.SetPolicy value=
        if before.IsNone && not active then
            policy<-value
            if this.Ready then this.Select(Array.last legs |> _.Dest)
            save()
    member _.Go()=if legs.Length>0 then active<-true;pause<-false
    member _.RequestStop()=boarded<-not boarded
    member _.Stopping=boarded
    member this.Cancel()=this.Plan [||]
    member private this.Land(skip)=
        let leg=legs[step]
        current<-leg.Dest
        meters<-meters+leg.Track.Meters
        if before.IsNone then
            visited.Add current |> ignore
            let k=leg.Track.Kind
            counts[k]<-counts[k]+1
        last<-model leg.Track.Kind
        step<-step+1
        pos<-net.Places[current].XY
        fraction<-0.
        if step=legs.Length || (boarded && not skip) then
            this.Plan [||]
            picked<-picked+1
            if before.IsNone then reward<-book.Stamp current
            alert<-net.Places[current].Name+" に到着！"
            this.Save()
        elif not skip then this.Save()
    member this.Skip()=while legs.Length>0 do this.Land(true)
    member this.Update(dt:float)=
        if active && not pause then
            let e=legs[step].Track
            let duration=if express e then 9.5 else Math.Clamp(e.Meters/(if e.Kind=0 then 58. elif e.Kind=2 then 45. else 240.),1.35,16.)
            fraction<-min 1. (fraction+dt*float speed/duration)
            let pts,d=traces[step]
            let value=d[d.Length-1]*fraction
            let mutable i=1
            while i<pts.Length-1 && d[i]<value do i<-i+1
            let f=(value-d[i-1])/max 0.000001 (d[i]-d[i-1])
            pos<-lerp pts[i-1] pts[i] f
            let x1,y1=pts[i-1]
            let x2,y2=pts[i]
            let angle=float32(Math.Atan2(y1-y2,x2-x1)*180./Math.PI)
            let delta=(angle-heading+540.f)%360.f-180.f
            heading<-(heading+delta*min 1.f (float32 dt*14.f)+360.f)%360.f
            if fraction>=1. then this.Land(false)
    member this.Dice()=
        let n=Random.Shared.Next(1,7)
        let mutable at=current
        let seen=HashSet<int>([|current|])
        let route=ResizeArray<Leg>()
        for _ in 1..n do
            let available=net.Links at |> Seq.filter net.TrackOpen |> Seq.toArray
            let unseen=available |> Array.filter(fun e->not(seen.Contains(other e at)))
            let paths=(if unseen.Length=0 then available else unseen) |> Array.sortBy(fun e->e.Kind,Random.Shared.Next())
            if paths.Length>0 then
                let e=paths[Random.Shared.Next(min 3 paths.Length)]
                let dest=other e at
                route.Add{Src=at;Dest=dest;Track=e}
                seen.Add dest |> ignore
                at<-dest
        this.Plan(route.ToArray())