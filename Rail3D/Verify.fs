module Rail3D.Verify
open System
open System.IO
open System.Diagnostics
open System.Collections.Generic
open Rail3D.Transit
open Rail3D.Scene
open Rail3D.Journey
open Rail3D.Atlas

let audit (net:Network) (archive:Archive) folder =
    let library=Rail3D.Survey.Library(archive,fallback)
    let require cond msg=if not cond then failwith msg
    let pref=HashSet<string>()
    let connected=Queue<int>()
    let seen=HashSet<int>()
    let mutable bus,actual=0,0
    let operators=HashSet<string>()
    let service=HashSet<int>()
    let mutable maxErr=0.
    let mutable busStops=0
    let table=ResizeArray<string>()
    Directory.CreateDirectory(folder)|>ignore
    table.Add("都道府県,代表地点,建物,道路,水面,三角形,読込ms,生成ms")
    for i in 0..net.Places.Length-1 do
        let p=net.Places[i]
        if p.Kind=1 && net.Links i |> Seq.exists(fun e->e.Kind=0) then busStops<-busStops+1
        for e in net.Links i do
            if e.Kind=0 && e.A=i then
                bus<-bus+1
                if e.Curve.Length>2 then actual<-actual+1
                require (e.Curve.Length>=2 && e.Meters>0. && net.Places[e.B].Kind=1 && p.Kind=1) "invalid bus geometry"
                let op,name=net.Service e
                require (op<>"" && name<>"") "missing bus service"
                operators.Add op |> ignore
                service.Add e.Service |> ignore
                let err=max (distance p.XY e.Curve[0]) (distance net.Places[e.B].XY e.Curve[e.Curve.Length-1])
                maxErr<-max maxErr err
                pref.Add(net.City(i).Pref) |> ignore
    require (pref.Count=47) "bus coverage"
    connected.Enqueue(0);seen.Add 0 |> ignore
    while connected.Count>0 do
        let a=connected.Dequeue()
        for e in net.Links a do
            let b=other e a
            if seen.Add b then connected.Enqueue b
    require (seen.Count=net.Places.Length) "graph disconnected"
    printfn "PASS nationwide network: %d reachable, bus stops %d, bus paths %d, curved %d, operators %d, service labels %d, largest stop-to-line offset %.2fm" seen.Count busStops bus actual operators.Count service.Count maxErr
    for _,cities in net.Towns |> Array.indexed |> Array.groupBy(fun (_,c)->c.Pref) do
        let i,city=cities |> Array.maxBy(fun (i,c)->net.Stops(i).Count)
        let x,y=net.Places[net.Anchor i].XY
        let g=build library (int x) (int y)
        library.Trim(int x,int y,2)
        let b,r,w,io,cpu=g.Buildings,g.Roads,g.Waters,g.IO,g.CPU
        if b=0 || r=0 then
            printfn "COVERAGE %s %.4f %.4f roads=%d buildings=%d, surrounding tiles %A" city.Name x y r b [for dx in -1..1 do for dz in -1..1 do yield (build library (int x+dx) (int y+dz)).Buildings]
        require (g.Count>0 && r>0 && b>0) ("Missing ground or roads in "+city.Name)
        table.Add(sprintf "%s,%s,%d,%d,%d,%d,%.3f,%.3f" city.Pref city.Name b r w (g.Count/3) io cpu)
    File.WriteAllLines(Path.Combine(folder,"prefectures.csv"),table)
    printfn "PASS 47 prefectures: generated ground, buildings and roads in each sampled tile"
    if archive.HasUrban then
        for pref,district,station in [("東京都","千代田区","東京駅");("大阪府","大阪市北区","大阪駅");("京都府","京都市下京区","京都駅")] do
            let x,y=net.Places[net.Find(pref,district,station,0)].XY
            let g=build library (int x) (int y)
            let b=g.Buildings
            require (g.Surveyed>0) ("missing PLATEAU "+station)
            printfn "PASS PLATEAU %s %d/%d height attributes" station g.Surveyed b
        let mutable count,heights=0,0
        for x,z in [58274,25716;58273,25709;58269,25716;58269,25711;58278,25719;58272,25714;58274,25712] do
            parse (archive.UrbanTile(x,z)) (fun f->
                if f.Layer="PLATEAU_2023_LOD0" && f.Kind=3 then
                    count<-count+1
                    if f.Height>0.f then heights<-heights+1)
        require (count=1527 && heights=count) "Tsukuba sample"
        printfn "PASS Tsukuba 7 tiles %d/%d height attributes before landmark substitution" heights count
    else printfn "PASS GSI-only map (optional PLATEAU not loaded)"
    let terminal=net.Find("茨城県","つくば市","つくばセンター",1)
    let campus=net.Find("茨城県","つくば市","筑波大学中央",1)
    let shuttle=net.Route(terminal,campus)
    require (shuttle.Length>0 && shuttle[shuttle.Length-1].Dest=campus) "Tsukuba route"
    printfn "PASS つくばセンター to 筑波大学中央 %d steps (%d bus)" shuttle.Length (shuttle |> Array.filter(fun leg->leg.Track.Kind=0) |> Array.length)
    let matsue=net.Find("島根県","松江市","松江駅",1)
    let castle=net.Find("島根県","松江市","国宝松江城大手前",1)
    let trip=Trip(net,true)
    trip.Position matsue
    trip.Select castle
    require (trip.Path.Length>1 && trip.Path |> Array.forall(fun l->l.Track.Kind=0)) "bus-only route"
    for leg in trip.Path do
        printfn "%s => %s  %A %.0fm %dpts" net.Places[leg.Src].Name net.Places[leg.Dest].Name (net.Service leg.Track) leg.Track.Meters leg.Track.Curve.Length
    trip.Go()
    for _ in 1..3000 do trip.Update(1./60.)
    require (trip.Here=castle && not trip.Ready) "failed to arrive"
    require (Array.contains matsue (net.Search(castle,"松江市松江駅"))) "search"
    let initial=net.Find("東京都","千代田区","東京駅",0)
    let t=Stopwatch.StartNew()
    let path=net.Route(initial,matsue)
    require (path.Length>0 && path[path.Length-1].Dest=matsue) "long distance"
    printfn "PASS Matsue end-to-end, Tokyo-Matsue %d legs calculated in %.1fms" path.Length t.Elapsed.TotalMilliseconds
    let town=net.Places[matsue].XY
    let origin=int(fst town),int(snd town)
    let off=local origin town
    File.WriteAllText(Path.Combine(folder,"Matsue.origin"),FormattableString.Invariant($"{off.X} {off.Z}"))
    use file=new BinaryWriter(File.Create(Path.Combine(folder,"Matsue.mesh")))
    for x in -1..1 do
        for z in -1..1 do
            let g=build library (fst origin+x) (snd origin+z)
            g.Write(file,V(float32 x*unit,0.f,float32 z*unit)-off)
    printfn "PASS Blender mesh export"
