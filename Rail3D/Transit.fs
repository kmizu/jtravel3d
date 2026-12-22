module Rail3D.Transit

open System
open System.IO
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open System.Collections.Generic
open Rail3D.Atlas

type Town={Code:string;Pref:string;Name:string;Hub:string;XY:float*float}
type Place={Town:int;Kind:int;Name:string;XY:float*float}
// Store the millions of shape vertices inline. Materialize F# pairs only
// for the handful of segments actually used by a journey or by the camera.
[<Struct>]
type Polyline=
    private | Points of struct(float*float)[]
    member this.Length=let (Points a)=this in a.Length
    member this.Item with get i=let (Points a)=this in let struct(x,y)=a[i] in x,y
    static member Between((x,y),(u,v))=Points [|struct(x,y);struct(u,v)|]
type Track={A:int;B:int;Kind:int;Service:int;Curve:Polyline;Meters:float}
type Leg={Src:int;Dest:int;Track:Track}
type private Arrival={Total:float;Path:Leg list}
type Policy=Fast|Bus|Ground
let policies=[|Fast,"速い順";Bus,"バス優先";Ground,"陸海優先"|]
let regions=[|"北海道";"東北";"関東";"中部";"近畿";"中国";"四国";"九州";"沖縄"|]
type TownReading={Code:string;Kana:string;Station:string}
type PhotoIndex={Id:string;Photo:string}
let private chome=Regex("([一二三四五六七八九]?)(十?)([一二三四五六七八九]?)丁目",RegexOptions.Compiled)
let normalize (s:string)=
    let v=s.Normalize(NormalizationForm.FormKC).Replace(" ","").Replace("　","")
    let v=if v |> Seq.exists(fun c->c>='ァ' && c<='ヶ') then String.map(fun c->if c>='ァ' && c<='ヶ' then char(int c-96) else c) v else v
    if not(v.Contains("丁目")) then v else
    chome.Replace(v,MatchEvaluator(fun m->
        let digit (i:int)=" 一二三四五六七八九".IndexOf(m.Groups[i].Value,StringComparison.Ordinal)
        let n=if m.Groups[2].Length=0 then max (digit 1) (digit 3) else 10*max 1 (digit 1)+digit 3
        if n=0 then m.Value else string n+"丁目"))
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
let coordinates (l:Leg)=
    let line=l.Track.Curve
    Array.init line.Length (fun i->line[if l.Src=l.Track.A then i else line.Length-1-i])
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
let weight policy (e:Track)=
    match policy,e.Kind with
    | Ground,4->seconds e+1e7 // keep air-only destinations reachable
    | Bus,0->seconds e*0.31
    | _->seconds e
let transferSeconds (a:Track) (b:Track)=
    if a.Kind=b.Kind && a.Service=b.Service then 0.
    elif a.Kind=4 || b.Kind=4 then 900.
    elif a.Kind=3 || b.Kind=3 then 300.
    elif a.Kind=2 || b.Kind=2 then 60.
    elif a.Kind=b.Kind then 40.
    else 120.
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
        let path=
            if n=0 then Polyline.Between(places[a].XY,places[b].XY) else
            Points(Array.init n (fun _ ->let x,y=readXY r in struct(x,y)))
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
        let busLength=b.BaseStream.Length
        while b.BaseStream.Position<busLength do link b true
        use l=reader "links.bin"
        for i in 0..towns.Length-1 do anchors[i]<-l.ReadInt32()
        let linkLength=l.BaseStream.Length
        while l.BaseStream.Position<linkLength do link l false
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
    let readings=
        JsonSerializer.Deserialize<TownReading[]>(File.ReadAllText(Path.Combine(dir,"towns-meta.json")))
        |> Array.map(fun t->t.Code,t) |> dict
    let photos=
        JsonSerializer.Deserialize<PhotoIndex[]>(File.ReadAllText(Path.Combine(dir,"board.json")))
        |> Array.choose(fun t->if String.IsNullOrEmpty t.Photo then None else Some t.Id)
        |> Set.ofArray
    let souvenirs=JsonSerializer.Deserialize<string[]>(File.ReadAllText(Path.Combine(dir,"souvenirs.json")))
    let townIds=towns |> Array.mapi(fun i t->t.Code,i) |> dict
    let hubs=towns |> Array.indexed |> Array.choose(fun (i,t)->if t.Hub="" then None else Some i)
    let nearest=towns |> Array.mapi(fun i t->
        if t.Hub<>"" then anchors[i]
        else hubs |> Array.minBy(fun h->distance t.XY towns[h].XY) |> fun h->anchors[h])
    // Binary indices change when the data is regenerated. Use the source municipality,
    // category, station name and geographic position to distinguish namesakes.
    let stableId i=
        let p=places[i]
        let x,y=p.XY
        String.Concat(towns[p.Town].Code,":",string p.Kind,":",p.Name,":",string(int64(Math.Round(x*1e5))),":",string(int64(Math.Round(y*1e5))))
    let savedIds=Array.init towns.Length (fun t->lazy (listByTown[t] |> Seq.map(fun i->stableId i,i) |> dict))
    let names=lazy (places |> Array.map(fun p->normalize p.Name))
    let localTrack a b=
        let line=Polyline.Between(places[a].XY,places[b].XY)
        {A=a;B=b;Kind=5;Service= -1;Curve=line;Meters=max 1. (distance line[0] line[1])}
    // N07 connections can leave and re-enter a municipality. For town-only play,
    // bridge isolated components to the nearest stop, without changing the national graph.
    let localEdges=Array.init towns.Length (fun town->lazy (
        let stops=listByTown[town]
        let graph=Dictionary<int,ResizeArray<Track>>(stops.Count)
        let parent=Dictionary<int,int>(stops.Count)
        let rec root n=
            let p=parent[n]
            if p=n then n else
            let r=root p
            parent[n]<-r
            r
        for n in stops do
            graph[n]<-ResizeArray()
            parent[n]<-n
        for n in stops do
            for e in links[n] do
                let b=other e n
                if places[b].Town=town && not(express e) then
                    graph[n].Add e
                    parent[root n]<-root b
        let groups=stops |> Seq.groupBy root |> Seq.map(fun (_,g)->Seq.toArray g) |> Seq.sortByDescending Array.length |> Seq.toArray
        if groups.Length>1 then
            let reached=ResizeArray(groups[0])
            for group in groups[1..] do
                let mutable a,b,best=0,0,infinity
                for src in group do
                    let x,y=places[src].XY
                    for dst in reached do
                        let u,v=places[dst].XY
                        let d=(x-u)*(x-u)+(y-v)*(y-v)
                        if d<best then
                            a<-src
                            b<-dst
                            best<-d
                let e=localTrack a b
                graph[a].Add e
                graph[b].Add e
                reached.AddRange group
        graph))
    member _.StableId i=stableId i
    member _.Resolve(id:string)=
        if String.IsNullOrEmpty id || id.Length<8 then None else
        match townIds.TryGetValue(id.Substring(0,5)) with
        | true,t->
            match savedIds[t].Value.TryGetValue id with
            | true,n->Some n
            | _->None
        | _->None
    member _.NearestHub i=nearest[places[i].Town]
    member this.ReturnLeg i={Src=i;Dest=this.NearestHub i;Track=localTrack i (this.NearestHub i)}
    member _.HasPhoto i=photos.Contains towns[places[i].Town].Hub && anchors[places[i].Town]=i
    member _.Souvenirs=souvenirs
    member _.LegacyStops town=
        // In the browser data, the town entry was inserted at index zero,
        // replacing nearby rail stops with the same name.
        let city=towns[town]
        let station=readings[city.Code].Station+"駅"
        let latitude y=atan(sinh(Math.PI*(1.-y/32768.)))*180./Math.PI
        let x,y=city.XY
        [|yield anchors[town]
          for n in listByTown[town] do
            let p=places[n]
            let a,b=p.XY
            let same=p.Kind=0 && p.Name=station && ((x-a)*360./65536.)**2.+(latitude b-latitude y)**2.<0.008**2.
            if p.Kind<>3 && not same then yield n|]
    member _.LocalLinks i=localEdges[places[i].Town].Value[i]
    member this.LocalOptions(start,count)=
        if start<0 || start>=places.Length || count<1 || count>18 then [||] else
        let mutable layer=Dictionary<int,float*Leg list>()
        layer[start]<-0.,[]
        for _ in 1..count do
            let next=Dictionary<int,float*Leg list>()
            for KeyValue(a,(cost,legs)) in layer do
                for e in this.LocalLinks a do
                    let b=other e a
                    let d=cost+seconds e
                    match next.TryGetValue b with
                    | true,(old,_) when old<=d->()
                    | _ when openTrack e->next[b]<-d,{Src=a;Dest=b;Track=e}::legs
                    | _->()
            layer<-next
        layer |> Seq.map(fun (KeyValue(i,(_,legs)))->i,List.rev legs |> List.toArray) |> Seq.toArray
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
            let e={A=a;B=b;Kind=1;Service= -4;Curve=Polyline.Between(start,finish);Meters=distance start finish}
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
    member _.Search(origin,query:string,?pref:string,?kind:int,?visited:HashSet<int>,?unvisited:bool,?photosOnly:bool)=
        let q=normalize(query.Trim())
        let category=defaultArg kind -1
        let prefecture=defaultArg pref ""
        let photosOnly=defaultArg photosOnly false
        let unvisited=defaultArg unvisited false
        let names=names.Value
        let has (s:string)=s.Contains(q,StringComparison.OrdinalIgnoreCase)
        let starts (s:string)=s.StartsWith(q,StringComparison.OrdinalIgnoreCase)
        let matches=PriorityQueue<int,struct(int*float*int)>()
        let add n rank=
            let meters=distance places[origin].XY places[n].XY
            matches.Enqueue(n,struct(-rank,-meters,-n))
            if matches.Count>500 then matches.Dequeue() |> ignore
        for i in 0..towns.Length-1 do
            let city=towns[i]
            if (prefecture="" || city.Pref=prefecture) && (not photosOnly || photos.Contains city.Hub) then
                let full=city.Pref+city.Name
                let kana=readings[city.Code].Kana
                let cityMatch=has full || has kana
                let exactCity=full=q || q=city.Name || q=kana
                let localPrefix=starts city.Name || starts kana
                let qualified=q.StartsWith(city.Name,StringComparison.Ordinal) || q.StartsWith(city.Pref,StringComparison.Ordinal)
                for n in listByTown[i] do
                    let p=places[n]
                    if (category<0 || category=p.Kind) && (not photosOnly || n=anchors[i]) && (visited.IsNone || visited.Value.Contains n<>unvisited) then
                        let name=names[n]
                        if n=anchors[i] && exactCity then add n 0
                        elif name.Equals(q,StringComparison.OrdinalIgnoreCase) || (qualified && (city.Name+name=q || full+name=q)) then add n (if p.Kind=0 then 0 else 1)
                        elif p.Kind=0 && name.Length=q.Length+1 && starts name then add n 2
                        elif starts name then add n (if localPrefix then 3 else 4)
                        elif (n=anchors[i] && cityMatch) || has name || (qualified && has(full+name)) then add n 5
                        elif cityMatch && category>=0 then add n 6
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
    member _.RouteTree(src,policy,?stop:int)=
        // Arrival on a through service can beat an earlier arrival requiring a transfer.
        // Retain separate non-dominated labels, sharing the prefix of each journey.
        let labels:Arrival list[]=Array.create places.Length []
        let queue=PriorityQueue<struct(int*Arrival),float>()
        let start={Total=0.;Path=[]}
        labels[src]<-[start]
        queue.Enqueue(struct(src,start),0.)
        let mutable donePath=false
        while not donePath && queue.Count>0 do
            let struct(a,arrival)=queue.Dequeue()
            if Some a=stop then donePath<-true
            elif labels[a] |> List.exists(fun label->obj.ReferenceEquals(label,arrival)) then
                for e in links[a] do
                    let b=other e a
                    if b<>src && openTrack e then
                        let transfer=match arrival.Path with []->0. | l::_->transferSeconds l.Track e
                        let d=arrival.Total+weight policy e+transfer
                        let mutable dominated=false
                        for old in labels[b] do
                            if old.Total+transferSeconds old.Path.Head.Track e<=d then dominated<-true
                        if not dominated then
                            let label={Total=d;Path={Src=a;Dest=b;Track=e}::arrival.Path}
                            labels[b]<-label::(labels[b] |> List.filter(fun old->d+transferSeconds e old.Path.Head.Track>old.Total))
                            queue.Enqueue(struct(b,label),d)
        fun dst->
            match labels[dst] with
            | []->[||]
            | paths->(List.minBy _.Total paths).Path |> List.rev |> List.toArray
    member this.Route(src,dst,?policy:Policy)=this.RouteTree(src,defaultArg policy Fast,stop=dst) dst
    member _.Roll(src,count)=
        let mutable layer=Map.ofList [src,[]]
        for _ in 1..count do
            let mutable next=Map.empty
            for KeyValue(a,legs) in layer do
                for e in links[a] do
                    let b=other e a
                    if openTrack e && not (Map.containsKey b next) && not (legs |> List.exists(fun l->l.Src=b)) then
                        next<-Map.add b ({Src=a;Dest=b;Track=e}::legs) next
            if not next.IsEmpty then layer<-next
        layer |> Map.toArray |> Array.map(fun (n,l)->n,Array.ofList(List.rev l))