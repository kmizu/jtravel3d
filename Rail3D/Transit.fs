module Rail3D.Transit

open System
open System.IO
open System.Text
open System.Collections.Generic
open Rail3D.Atlas

type Town={Code:string;Pref:string;Name:string;Hub:string;XY:float*float}
type Place={Town:int;Kind:int;Name:string;XY:float*float}
type Track={A:int;B:int;Kind:int;Service:int;Curve:(float*float)[];Meters:float}
type Leg={Src:int;Dest:int;Track:Track}
let mode=[|"バス";"鉄道";"徒歩";"船";"飛行機";"連絡"|]
let kinds=[|"鉄道駅";"バス停";"町・丁目";"中心地"|]
let zone (city:Town)=
    let pref=int(city.Code.Substring(0,2))
    [|1;7;14;23;30;35;39;46;47|] |> Array.findIndex(fun v->pref<=v)
let km (m:float)=if m<1000. then sprintf "%.0f m" m else sprintf "%.1f km" (m/1000.)
let distance (a:float,b:float) (c:float,d:float)=
    let latScale=1./cosh(Math.PI*(1.-(b+d)/65536.))
    sqrt((a-c)**2.+(b-d)**2.)*611.496*latScale
let other (e:Track) a=if e.A=a then e.B else e.A
let coordinates (l:Leg)=if l.Src=l.Track.A then l.Track.Curve else Array.rev l.Track.Curve
let express (e:Track)=e.Kind=1 && e.Service= -4
let seconds (e:Track) =
    if express e then 8.+e.Meters/105. else
    match e.Kind with
    | 0 -> 9.+e.Meters/8.
    | 1 -> 18.+e.Meters/19.
    | 2 -> 15.+e.Meters/1.2
    | 3 -> 600.+e.Meters/12.
    | 4 -> 3300.+e.Meters/170.
    | _ -> 2400.+e.Meters/3.
let readString (r:BinaryReader)=Encoding.UTF8.GetString(r.ReadBytes(int(r.ReadUInt16())))
let readXY (r:BinaryReader)=project (float(r.ReadInt32())/1e6) (float(r.ReadInt32())/1e6)
type Network(dir:string)=
    let reader name=new BinaryReader(new BufferedStream(File.OpenRead(Path.Combine(dir,name)),262144))
    let towns,places=
        use r=reader "places.bin"
        let cities=Array.init (r.ReadInt32()) (fun _ ->{ Code=readString r;Pref=readString r;Name=readString r;Hub=readString r;XY=readXY r })
        let stops=Array.init (r.ReadInt32()) (fun _ ->
            let town,kind=int(r.ReadUInt16()),int(r.ReadByte())
            let pos=readXY r
            let name=readString r
            {Town=town;Kind=kind;Name=(if kind=0 then name+"駅" else name);XY=pos})
        cities,stops
    let listByTown=Array.init towns.Length (fun _ -> ResizeArray<int>())
    let grid=Dictionary<struct(int*int),ResizeArray<int>>()
    let links=Array.init places.Length (fun _ ->ResizeArray<Track>())
    let anchors=Array.zeroCreate<int> towns.Length
    let lines=
        use r=reader "lines.bin"
        [|while r.BaseStream.Position<r.BaseStream.Length do yield readString r,readString r|]
    let link (r:BinaryReader) bus =
        let a,b=r.ReadInt32(),r.ReadInt32()
        let kind=if bus then 0 else int(r.ReadByte())
        let service=if bus then r.ReadInt32() else -1
        let n=int(r.ReadUInt16())
        let path=if n=0 then [|places[a].XY;places[b].XY|] else Array.init n (fun _ ->readXY r)
        let mutable length=0.
        for i=1 to path.Length-1 do length<-length+distance path[i-1] path[i]
        let e={A=a;B=b;Kind=kind;Service=service;Curve=path;Meters=max length 1.}
        links[a].Add e
        links[b].Add e
    do
        places |> Array.iteri(fun i p->
            listByTown[p.Town].Add(i)
            let x,y=p.XY
            let key=struct(int(x/4.),int(y/4.))
            match grid.TryGetValue key with
            | true,bucket->bucket.Add(i)
            | _->grid.Add(key,ResizeArray<int>([|i|])))
        use b=reader "routes.bin"
        while b.BaseStream.Position<b.BaseStream.Length do link b true
        use l=reader "links.bin"
        for i in 0..towns.Length-1 do anchors[i]<-l.ReadInt32()
        while l.BaseStream.Position<l.BaseStream.Length do link l false
    // N02 export has geometry but no line IDs. Match TX by consecutive
    // rail stations. Only board routing sees closures or new edges.
    let txStations="つくば 研究学園 万博記念公園 みどりの みらい平 守谷 柏たなか 柏の葉キャンパス 流山おおたかの森 流山セントラルパーク 南流山 三郷中央 八潮 六町 青井 北千住 南千住 浅草 新御徒町 秋葉原".Split(' ')
    let txPairs=txStations |> Array.map(fun n->n+"駅") |> Array.pairwise |> Set.ofArray
    let tx=HashSet<Track>(HashIdentity.Reference)
    let extra=ResizeArray<Track>()
    let mutable halt=false
    do
        for edges in links do
            for e in edges do
                if e.Kind=1 then
                    let a,b=places[e.A].Name,places[e.B].Name
                    if txPairs.Contains(a,b) || txPairs.Contains(b,a) then tx.Add e |> ignore
    let openTrack e=not halt || not(tx.Contains e)
    member _.TxLinks=tx.Count
    member _.TxStopped=halt
    member _.TrackOpen e=openTrack e
    member _.Works=extra
    member _.Configure(pairs:(int*int)[],suspended)=
        halt<-suspended
        for e in extra do
            links[e.A].Remove(e) |> ignore
            links[e.B].Remove(e) |> ignore
        extra.Clear()
        for a,b in pairs do
            let start,finish=places[a].XY,places[b].XY
            let e={A=a;B=b;Kind=1;Service= -4;Curve=[|start;finish|];Meters=distance start finish}
            extra.Add e
            links[a].Add e
            links[b].Add e
    member _.Places=places
    member _.Towns=towns
    member _.City(i)=towns[places[i].Town]
    member _.Stops(i)=listByTown[i]
    member _.Anchor(i)=anchors[i]
    member _.Links(i)=links[i]
    member _.Service(e:Track)=if express e then "第四学群","新設直通線" elif e.Service<0 then "",mode[e.Kind] else lines[e.Service]
    member _.Find(pref:string,town:string,name:string,kind)=
        let i=towns |> Array.findIndex(fun c->c.Pref=pref && c.Name=town)
        listByTown[i] |> Seq.find(fun n ->places[n].Name=name && places[n].Kind=kind)
    member _.Search(origin,query:string)=
        let q=query.Trim().Normalize(NormalizationForm.FormKC).Replace(" ","").Replace("　","")
        if q="" then [||] else
        let has (s:string)=s.Contains(q,StringComparison.OrdinalIgnoreCase)
        // Keep only the best 500. Broad searches such as 駅 must remain cheap while typing.
        let matches=PriorityQueue<int,struct(int*float*int)>()
        let add n rank=
            let meters=distance places[origin].XY places[n].XY
            matches.Enqueue(n,struct(-rank,-meters,-n))
            if matches.Count>500 then matches.Dequeue() |> ignore
        for i in 0..towns.Length-1 do
            let city=towns[i]
            let full=city.Pref+city.Name
            let cityMatch=has full
            let exactCity=full=q || q=city.Name
            let localPrefix=city.Name.StartsWith(q,StringComparison.OrdinalIgnoreCase)
            let qualified=q.StartsWith(city.Name,StringComparison.Ordinal) || q.StartsWith(city.Pref,StringComparison.Ordinal)
            for n in listByTown[i] do
                let p=places[n]
                let name=p.Name
                if n=anchors[i] && exactCity then add n 0
                elif name.Equals(q,StringComparison.OrdinalIgnoreCase) || (qualified && (city.Name+name=q || full+name=q)) then add n (if p.Kind=0 then 0 else 1)
                elif p.Kind=0 && name.Length=q.Length+1 && name.StartsWith(q,StringComparison.OrdinalIgnoreCase) then add n 2
                elif name.StartsWith(q,StringComparison.OrdinalIgnoreCase) then add n (if localPrefix then 3 else 4)
                elif (n=anchors[i] && cityMatch) || has name || (qualified && has(full+name)) then add n 5
        let items=Array.zeroCreate matches.Count
        for i=items.Length-1 downto 0 do items[i]<-matches.Dequeue()
        items
    member _.Near(pt:float*float,radius:float)=
        let x,y=pt
        let range=radius/390.
        [|for u in int((x-range)/4.)..int((x+range)/4.) do
            for v in int((y-range)/4.)..int((y+range)/4.) do
                match grid.TryGetValue(struct(u,v)) with
                | true,bucket->
                    for i in bucket do
                        if distance pt places[i].XY<radius then yield i
                | _->()|]
        |> Array.sortBy(fun i->distance pt places[i].XY)
    member _.Route(src,dst)=
        let cost=Array.create places.Length infinity
        let prev=Array.zeroCreate<Track> places.Length
        let queue=PriorityQueue<int,float>()
        queue.Enqueue(src,0.)
        cost[src]<-0.
        let mutable donePath=false
        let mutable a=0
        let mutable v=0.
        while not donePath && queue.TryDequeue(&a,&v) do
            if a=dst then donePath<-true
            elif cost[a]=v then
                for e in links[a] do
                    let b=other e a
                    let transfer=if a<>src && e.Kind=0 && prev[a].Kind=0 && e.Service<>prev[a].Service then 40. else 0.
                    let d=v+seconds e+transfer
                    if openTrack e && d<cost[b] then
                        prev[b]<-e
                        cost[b]<-d
                        queue.Enqueue(b,d)
        let mutable at=dst
        let mutable path=[]
        if donePath then
            while at<>src do
                let e=prev[at]
                let b=other e at
                path<-{Src=b;Dest=at;Track=e}::path
                at<-b
        List.toArray path
    member _.Roll(src,count)=
        let mutable layer=Map.ofList [src,[]]
        for _ in 1..count do
            let mutable next=Map.empty
            for KeyValue(a,legs) in layer do
                for e in links[a] do
                    let b=other e a
                    if not (Map.containsKey b next) && not (legs |> List.exists(fun l->l.Src=b)) then
                        next<-Map.add b ({Src=a;Dest=b;Track=e}::legs) next
            if not next.IsEmpty then layer<-next
        layer |> Map.toArray |> Array.map(fun (n,l)->n,Array.ofList(List.rev l))
