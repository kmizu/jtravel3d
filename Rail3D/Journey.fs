module Rail3D.Journey

open System
open System.IO
open System.Text.Json
open System.Collections.Generic
open System.Numerics
open Rail3D.Atlas
open Rail3D.Transit

type Progress={Position:int;Visited:int[];Meters:float;Speed:int;Sound:bool}
let savePath=Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),"RailBiyori","trip3d.json")
let lerp (a:float,b:float) (c:float,d:float) k=a+(c-a)*k,b+(d-b)*k
let private calculate (leg:Leg)=
    let pts=coordinates leg
    let lengths=Array.zeroCreate<float> pts.Length
    for k in 1..pts.Length-1 do lengths[k]<-lengths[k-1]+distance pts[k-1] pts[k]
    pts,lengths

type Trip(net:Network,testing:bool)=
    let start=net.Find("島根県","松江市","松江駅",1)
    let fallback={Position=start;Visited=[|start|];Meters=0.;Speed=1;Sound=true}
    let saved=
        if testing || not(File.Exists savePath) then fallback else
        try
            let s=JsonSerializer.Deserialize<Progress>(File.ReadAllText(savePath))
            if s.Position<0 || s.Position>=net.Places.Length || isNull s.Visited then fallback else s
        with _ -> fallback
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
    let mutable meters=saved.Meters
    let mutable speed=saved.Speed
    let mutable sound=saved.Sound
    let model k=match k with 3->4 | 4->5 | 5->2 | _->k
    let mutable last=match net.Places[current].Kind with 0->1 | 1->0 | _->2
    let mutable alert=""
    let mutable boarded=false
    let mutable picked=0
    let mutable failed=false
    member _.XY=pos
    member _.Here=current
    member _.Last=last
    member _.SaveError=failed
    member _.Heading=heading
    member _.Visited=visited
    member _.Meters=meters
    member _.Index=step
    member _.Path=legs
    member _.Ready=legs.Length>0
    member _.Active=active
    member _.Paused=pause
    member _.Progress=fraction
    member _.Speed=speed
    member _.Sound=sound
    member _.Notice=alert
    member _.Events=picked
    member _.Model=if legs.Length=0 then last else model legs[step].Track.Kind
    member _.Save()=
        if not testing && before.IsNone then
            try
                Directory.CreateDirectory(Path.GetDirectoryName savePath) |> ignore
                let value={Position=current;Visited=Seq.toArray visited;Meters=meters;Speed=speed;Sound=sound}
                File.WriteAllText(savePath+".tmp",JsonSerializer.Serialize value)
                File.Move(savePath+".tmp",savePath,true)
                failed<-false
            with _->failed<-true
    member this.BoardMode b=
        match before,b with
        | None,true ->
            before<-Some {Position=current;Visited=Seq.toArray visited;Meters=meters;Speed=speed;Sound=sound}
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
        speed<-(match speed with 1->3 | 3->8 | _ ->1)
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
        alert<-""
        boarded<-false
    member this.Position(i)=
        current<-i
        visited.Add i |> ignore
        this.Plan [||]
        last<-(match net.Places[i].Kind with 0->1 | 1->0 | _->2)
        this.Save()
    member this.Select(i)=
        if i=current then this.Plan [||] else
        let direct=net.Links(current) |> Seq.filter(fun e->other e current=i && net.TrackOpen e) |> Seq.sortBy(fun e->if express e then -1 else e.Kind) |> Seq.tryHead
        match direct with
        | Some e->this.Plan [|{Src=current;Dest=i;Track=e}|]
        | None->this.Plan(net.Route(current,i))
    member _.Go()=if legs.Length>0 then active<-true;pause<-false
    member _.RequestStop()=boarded<-not boarded
    member _.Stopping=boarded
    member this.Cancel()=this.Plan [||]
    member private this.Land(skip)=
        let leg=legs[step]
        current<-leg.Dest
        meters<-meters+leg.Track.Meters
        visited.Add current |> ignore
        last<-model leg.Track.Kind
        step<-step+1
        pos<-net.Places[current].XY
        fraction<-0.
        if step=legs.Length || (boarded && not skip) then
            this.Plan [||]
            picked<-picked+1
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
            let paths=net.Links at |> Seq.filter(fun e->not(seen.Contains(other e at))) |> Seq.sortBy(fun e->e.Kind,Random.Shared.Next()) |> Seq.toArray
            if paths.Length>0 then
                let e=paths[Random.Shared.Next(min 3 paths.Length)]
                let dest=other e at
                route.Add{Src=at;Dest=dest;Track=e}
                seen.Add dest |> ignore
                at<-dest
        this.Plan(route.ToArray())
