module Rail3D.Scene

open System
open System.IO
open System.Numerics
open System.Diagnostics
open System.Collections.Generic
open System.Threading.Tasks
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open LibTessDotNet
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Survey
open Rail3D.Flora
open Rail3D.Town

type R = Raylib
type V = Vector3
let rgb (col:int) = Color(byte(col >>> 16),byte(col >>> 8),byte col,255uy)
let white=rgb 0xffffff
let shade (c:Color) (s:float32)=Color(byte(float32 c.R*s),byte(float32 c.G*s),byte(float32 c.B*s),255uy)
// These meshes never change. Equal corners are stored once, and because raylib counts them in
// sixteen bits, a large model becomes several meshes. The copy in main memory goes, except
// for the numbers: raylib looks at that pointer to see how a mesh is drawn.
let uploadStatic (points:V[]) (normals:V[]) (colors:uint32[])=
    let meshes=ResizeArray<Mesh>()
    let known=Dictionary<struct(V*V*uint32),uint16>()
    let kept=ResizeArray<int>()
    let order=ResizeArray<uint16>()
    let copy (from:'a[]) size (list:ResizeArray<int>)=
        let p=R.MemAlloc(uint32(size*list.Count))
        let s=Span<'a>(p,list.Count)
        for i in 0..list.Count-1 do s[i]<-from[list[i]]
        p
    let flush()=
        if order.Count>0 then
            let mutable m=Mesh()
            m.VertexCount<-kept.Count
            m.TriangleCount<-order.Count/3
            m.Vertices<-NativePtr.ofVoidPtr<float32>(copy points 12 kept)
            m.Normals<-NativePtr.ofVoidPtr<float32>(copy normals 12 kept)
            m.Colors<-NativePtr.ofVoidPtr<byte>(copy colors 4 kept)
            m.TexCoords<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(8*kept.Count)))
            m.Indices<-NativePtr.ofVoidPtr<uint16>(R.MemAlloc(uint32(2*order.Count)))
            let s=Span<uint16>(NativePtr.toVoidPtr m.Indices,order.Count)
            for i in 0..order.Count-1 do s[i]<-order[i]
            R.UploadMesh(&m,false)
            R.MemFree(NativePtr.toVoidPtr m.Vertices)
            R.MemFree(NativePtr.toVoidPtr m.Normals)
            R.MemFree(NativePtr.toVoidPtr m.Colors)
            R.MemFree(NativePtr.toVoidPtr m.TexCoords)
            m.Vertices<-NativePtr.nullPtr
            m.TexCoords<-NativePtr.nullPtr
            m.Colors<-NativePtr.nullPtr
            m.Normals<-NativePtr.nullPtr
            meshes.Add m
        known.Clear();kept.Clear();order.Clear()
    for i in 0..points.Length-1 do
        if i%3=0 && kept.Count>65532 then flush()
        let key=struct(points[i],normals[i],colors[i])
        match known.TryGetValue key with
        | true,k->order.Add k
        | _->
            let k=uint16 kept.Count
            known[key]<-k
            kept.Add i
            order.Add k
    flush()
    let mutable model=R.LoadModelFromMesh meshes[0]
    if meshes.Count>1 then
        R.MemFree(NativePtr.toVoidPtr model.Meshes)
        R.MemFree(NativePtr.toVoidPtr model.MeshMaterial)
        model.Meshes<-NativePtr.ofVoidPtr<Mesh>(R.MemAlloc(uint32(sizeof<Mesh>*meshes.Count)))
        model.MeshMaterial<-NativePtr.ofVoidPtr<int>(R.MemAlloc(uint32(4*meshes.Count)))
        for i in 0..meshes.Count-1 do
            NativePtr.set model.Meshes i meshes[i]
            NativePtr.set model.MeshMaterial i 0
        model.MeshCount<-meshes.Count
    model
let draw (model:Model) pos angle scale =
    R.DrawModelEx(model,pos,V.UnitY,angle,V(scale,scale,scale),white)

/// The authored pieces carry baked light in their vertex colours. Divide it out,
/// smooth the normals below a crease angle and give glass and enamel their own finish.
/// Returns the meshes and, for the plazas, where trees stand in them.
let fleet path (complete:int->Draft->unit)=
    use r=new BinaryReader(File.OpenRead(path))
    let key=V(0.44f,0.71f,0.55f)
    let glazing=[|0x375565;0x53879A;0x192F3A;0x1D4258;0x335260;0x305364;0x588499;0x4BB2C3|]
    let enamel=[|0xD95127;0x118876;0xFFF3CE;0xDAE2E0;0xE34A30;0xFFF6D5|]
    let lamps=[|0xFFEEA5;0xE34A30|]
    // Weathered tile, timber and copper instead of toy primaries.
    let repaint=Map [
        6,[0x344858,0x44484a;0x506874,0x5b5f60;0x607078,0x666a6a;0x304048,0x35383a;0xB6552E,0x4a4038;0xFFB728,0x6a5a42;0xF8ECDC,0xe6dfd0]
        7,[0x246B5D,0x55776b;0x506874,0x62847a;0x607078,0x6c8d82;0x304048,0x3f5a51;0xFFF4DC,0xece6d8]
        8,[0x344858,0x505352;0x506874,0x626564;0x607078,0x6e716f;0x304048,0x3d403f;0x643020,0xd5cdbb;0x643024,0xd5cdbb;0xA84020,0x54392a;0xA84322,0x54392a;0x883824,0x4a3226;0x8A3724,0x4a3226]
        9,[0xF44020,0xdb4a24;0xF4431E,0xdb4a24]]
    let near (list:int[]) (c:Color)=
        list |> Array.exists(fun h->
            let q=rgb h
            abs(int q.R-int c.R)<5 && abs(int q.G-int c.G)<5 && abs(int q.B-int c.B)<5)
    Array.init 13 (fun index->
        let n=r.ReadInt32()
        let points=Array.zeroCreate<V> n
        let colors=Array.zeroCreate<Color> n
        for i in 0..n-1 do
            points[i]<-V(r.ReadSingle(),r.ReadSingle(),r.ReadSingle())
            colors[i]<-Color(r.ReadByte(),r.ReadByte(),r.ReadByte(),r.ReadByte())
        let gone=Array.zeroCreate<bool>(n/3)
        if index=1 then
            // The train had the wheels of a bus on its sides and a body down to the rails. The wheels
            // go, the floor comes up, and proper bogies are put underneath.
            for t in 0..n/3-1 do
                gone[t]<-[|-2.025f;-1.635f;1.615f;2.005f|] |> Array.exists(fun x->
                    [|0..2|] |> Array.forall(fun v->
                        let p=points[3*t+v]
                        abs p.Z>0.39f && abs p.Z<0.62f && (p.X-x)*(p.X-x)+(p.Y-0.219f)*(p.Y-0.219f)<0.165f*0.165f))
            for i in 0..n-1 do
                let p=points[i]
                if p.Y<0.55f then points[i]<-V(p.X,0.31f+(p.Y-0.158f)*0.6123f,p.Z)
        let faces=Array.init (n/3) (fun i->
            let c=V.Cross(points[3*i+1]-points[3*i],points[3*i+2]-points[3*i])
            if c.LengthSquared()>1e-16f then V.Normalize c else V.UnitY)
        let table=Dictionary<struct(int*int*int),ResizeArray<int>>()
        let cell (p:V)=struct(int(MathF.Round(p.X*2000.f)),int(MathF.Round(p.Y*2000.f)),int(MathF.Round(p.Z*2000.f)))
        for i in 0..n-1 do
            let k=cell points[i]
            match table.TryGetValue k with
            | true,l->l.Add(i/3)
            | _->table[k]<-ResizeArray [i/3]
        // Green balls on sticks mark trees. Take each one out and remember its place.
        let grove=ResizeArray<struct(V*float32)>()
        if index>=11 then
            let leafy t=let c=colors[3*t] in int c.G>int c.R+18 && int c.G>int c.B+30
            let seen=Array.zeroCreate<bool>(n/3)
            for t in 0..n/3-1 do
                if not seen[t] && leafy t then
                    let part=ResizeArray [t]
                    seen[t]<-true
                    let mutable k=0
                    while k<part.Count do
                        for v in 0..2 do
                            for u in table[cell points[3*part[k]+v]] do
                                if not seen[u] && leafy u then seen[u]<-true;part.Add u
                        k<-k+1
                    if part.Count>=40 && part.Count<=400 then
                        let mutable lo,hi=V(1e9f),V(-1e9f)
                        for t in part do
                            gone[t]<-true
                            for v in 0..2 do lo<-V.Min(lo,points[3*t+v]);hi<-V.Max(hi,points[3*t+v])
                        grove.Add(struct((lo+hi)*0.5f,(hi.X-lo.X+hi.Z-lo.Z)*0.25f))
        let d=Draft()
        for i in 0..n-1 do
          if not gone[i/3] then
            let f=faces[i/3]
            let mutable sum=V.Zero
            for j in table[cell points[i]] do if V.Dot(faces[j],f)>0.64f then sum<-sum+faces[j]
            let light=0.7f+0.3f*max 0.f (V.Dot(f,key))
            let c=colors[i]
            let undo v=byte(min 255.f (float32 v/light+0.5f))
            let c=Color(undo c.R,undo c.G,undo c.B,128uy)
            let c=
                match repaint.TryFind index with
                | Some list->
                    match list |> List.tryFind(fun (a,_)->let q=rgb a in abs(int q.R-int c.R)<9 && abs(int q.G-int c.G)<9 && abs(int q.B-int c.B)<9) with
                    | Some(_,b)->let q=rgb b in Color(q.R,q.G,q.B,128uy)
                    // Ridge mortar was pale cyan on the painted pieces.
                    | None when index<=8 && int c.B>int c.R+16 && int c.G>150->Color(188uy,186uy,178uy,128uy)
                    | None->c
                | None->c
            let code=
                if index<2 && near lamps c then 11
                elif near glazing c && (index<6 || index>8) then 9
                elif index<6 && near enamel c then 10
                elif near [|0x99B5BB|] c then 16
                else 2
            d.Put(points[i],V.Normalize(if sum=V.Zero then f else sum),code,c,Vector2.Zero)
        complete index d
        struct(upload d.Data,grove.ToArray()))

// The position is the centre of the model in the same z16 coordinate system
// as the national vector tiles. 6..12 follow the export order in fleet.py.
let tsukuba x z=58274.+x/(64.*7.72),25716.+z/(64.*7.72)
let landmarks = [|
    "松江城",6,project 133.050694 35.475139,1.f,0.f
    "大阪城",7,project 135.525833 34.687222,1.f,5.f
    "東大寺",8,(let x,y=project 135.839833 34.688972 in x+0.5/64.,y-0.3/64.),1.f,0.f
    "東京タワー",9,project 139.745433 35.658581,1.f,-34.1f
    "京都タワー",10,project 135.759361 34.987528,1.f,0.f
    "エキスポセンター",11,tsukuba 160. -202.,1.f/7.72f,0.f
    "つくばセンター広場",12,tsukuba 325. 324.,1.f/7.72f,0.f
|]
/// Buildings that everybody knows by their front, as boxes on the map with a least height.
let suits=
    [|135.7546,34.9849,135.7634,34.9869,3.f,4,0x46545c        // Kyoto station: dark glass and steel
      139.7014,35.6577,139.7029,35.6589,8.f,4,0x7e99a8        // the towers around Shibuya
      139.7001,35.6596,139.70082,35.6603,1.5f,4,0x6d8a96
      139.6984,35.6593,139.6992,35.6600,1.5f,7,0xc3c7c9|]
    |> Array.map(fun (w,s,e,n,tall,kind,colour)->let (x0,y1),(x1,y0)=project w s,project e n in struct(x0,y0,x1,y1,tall,struct(kind,colour)))
/// Waterfronts where the houses stay low, so that the ship or the view behind them is seen.
let lows=
    [|140.7190,41.7722,140.7232,41.7750,1.15f|]          // the ferry Mashu Maru in Hakodate
    |> Array.map(fun (w,s,e,n,tall)->let (x0,y1),(x1,y0)=project w s,project e n in struct(x0,y0,x1,y1,tall))
/// Crossings whose walls carry screens.
let stages=[|project 139.70055 35.65950;project 139.70085 35.69205;project 139.77130 35.69860;project 135.50130 34.66870|]
/// The crossing in front of Shibuya station, where everybody walks at once: its centre and
/// corners. The lights give the people twenty-four seconds out of forty-four.
let scramble=stages[0]
let corners=[|Vector2(-0.90f,-1.26f);Vector2(1.74f,-0.90f);Vector2(1.50f,1.68f);Vector2(-1.50f,1.26f)|]
let walkTime,wholeTime=24.f,44.f
/// Which tracks have wires over them. The names of the lines are not in the map, so the view supplies this.
let mutable electric:(int*int)->Vector2->bool=fun _ _->true
/// Monorails that sit astride a beam; the other guided lines run on a deck.
let beamed tx tz=
    let lon=float tx/65536.*360.-180.
    let lat=Math.Atan(Math.Sinh(Math.PI*(1.-2.*float tz/65536.)))*180./Math.PI
    let within a b c d=lon>a-0.003 && lon<b && lat>c-0.003 && lat<d
    (within 139.73 139.757 35.62 35.66 || within 139.73 139.80 35.54 35.62)        // Haneda
    || within 139.36 139.46 35.60 35.76 || within 135.43 135.58 34.66 34.84         // Tama, Osaka
    || within 130.85 130.90 33.82 33.90 || within 139.865 139.895 35.62 35.645      // Kokura, Maihama
    || within 140.08 140.18 35.58 35.66 || within 139.48 139.55 35.30 35.36         // Chiba, Shonan
/// Where a railway crosses a street on a bridge, however short the survey makes it, it passes well
/// above the traffic, and the line climbs to that height on both sides. Gives heights and distances.
let overpass (sheets:Sheet[]) (rail:Feature->bool) (up:Feature->bool) (street:Feature->bool)=
    let offset i=Vector2(float32(i%3-1)*unit,float32(i/3-1)*unit)
    let grid=Dictionary<struct(int*int),ResizeArray<struct(Vector2*Vector2*float32)>>()
    let cells (a:Vector2) (b:Vector2)=
        let c v=int(floor(v/8.f))
        [|for x in c(min a.X b.X)..c(max a.X b.X) do for z in c(min a.Y b.Y)..c(max a.Y b.Y) do yield struct(x,z)|]
    for i in 0..8 do
        for f in sheets[i].Base do
            if street f then
                let w=roadWidth f
                for part in f.Parts do
                    for line in clipLine part do
                        for k in 1..line.Length-1 do
                            let a,b=line[k-1]+offset i,line[k]+offset i
                            for c in cells a b do
                                match grid.TryGetValue c with
                                | true,l->l.Add(struct(a,b,w))
                                | _->grid[c]<-ResizeArray [struct(a,b,w)]
    /// Places along a line that lie above a street, with half the width to be spanned.
    let cuts isUp (line:Vector2[]) (l:float32[])=
        [|for i in 1..line.Length-1 do
            let p,q=line[i-1],line[i]
            let r=q-p
            for c in cells p q do
                match grid.TryGetValue c with
                | true,list->
                    for struct(a,b,w) in list do
                        if w>=(if isUp then 0.40f else 1.80f) then
                            let e=b-a
                            let k=r.X*e.Y-r.Y*e.X
                            let sine=abs k/max 1e-6f (r.Length()*e.Length())
                            if sine>0.30f then
                                let d=a-p
                                let t=(d.X*e.Y-d.Y*e.X)/k
                                let u=(d.X*r.Y-d.Y*r.X)/k
                                if t>=0.f && t<=1.f && u>=0.f && u<=1.f then yield struct(l[i-1]+t*r.Length(),w*0.5f/sine)
                | _->()|]
    let pace isUp=if isUp then 0.4f else 1.f
    let own isUp line (l:float32[])=
        let c=cuts isUp line l
        l |> Array.map(fun s->
            let mutable t=1e6f
            for struct(at,half) in c do t<-min t (max 0.f (abs(s-at)-half))
            t*pace isUp)
    let joints=Joints()
    let edges=ResizeArray<struct(int*int*float32)>()
    let seeds=ResizeArray<struct(int*float32)>()
    let ends=ResizeArray<Vector2>()
    for i in 0..8 do
        for f in sheets[i].Base do
            if rail f then
                for part in f.Parts do
                    for line in clipLine part do
                        let line=line |> Array.map(fun p->p+offset i)
                        let l=lengths line
                        let total=l[l.Length-1]
                        let c=cuts (up f) line l
                        let a,b=joints.Add line[0],joints.Add line[line.Length-1]
                        edges.Add(struct(a,b,total*pace(up f)))
                        for struct(at,half) in c do
                            seeds.Add(struct(a,max 0.f (at-half)*pace(up f)))
                            seeds.Add(struct(b,max 0.f (total-at-half)*pace(up f)))
            elif f.Layer="RailTrCL" && f.Code%10=4 then
                for part in f.Parts do
                    for line in clipLine part do
                        ends.Add(line[0]+offset i)
                        ends.Add(line[line.Length-1]+offset i)
    if seeds.Count=0 then fun _ _->[||] else
    let links=Array.init joints.Count (fun _->ResizeArray<struct(int*float32)>())
    for struct(a,b,l) in edges do links[a].Add(struct(b,l));links[b].Add(struct(a,l))
    let dist=Array.create joints.Count 1e6f
    let queue=PriorityQueue<int,float32>()
    for struct(j,d) in seeds do
        if d<dist[j] then dist[j]<-d;queue.Enqueue(j,d)
    while queue.Count>0 do
        let j=queue.Dequeue()
        for struct(k,l) in links[j] do
            if dist[j]+l<dist[k] then dist[k]<-dist[j]+l;queue.Enqueue(k,dist[k])
    // At a portal the line has to be back on the ground.
    let mouths=ends.ToArray() |> Array.filter(fun p->joints.Find p>=0) |> Array.distinct
    fun (line:Vector2[]) isUp->
        let l=lengths line
        let total=l[l.Length-1]
        let find p=let j=joints.Find p in if j>=0 then dist[j] else 1e6f
        let da,db=find line[0],find line[line.Length-1]
        let t=own isUp line l
        Array.init line.Length (fun i->
            let t=min t[i] (min (da+l[i]*pace isUp) (db+(total-l[i])*pace isUp))
            let mutable m=99.f
            for p in mouths do m<-min m (Vector2.Distance(p,line[i]))
            struct(0.72f*(1.f-smooth 2.f 25.f t)*smooth 0.f 9.f m,t))
/// South of this row of tiles lies Okinawa.
let southernmost=27330
/// Osaka castle, whose moats lie far below the ground, and their water level.
let castle=project 135.525833 34.687222
let moat= -1.75f
/// The brick front of Tokyo station, by the middle of its surveyed footprint.
let marunouchi=let x,y=project 139.7661 35.6812 in x-1.2/64.,y-0.1/64.
// Replace just the traced PLATEAU polygons. Avoid clearing an arbitrary
// radius of unrelated structures around either district.
let private replaced tx tz =
    match tx,tz with
    | 58274,25715 -> [|147.,-205.;132.,-230.;164.,-199.|]
    | 58274,25716 -> [|328.,239.;313.,206.;344.,203.;304.,254.;280.,311.;373.,320.|]
    | _ -> [||]
    |> Array.map(fun (x,z)->local (tx,tz) (tsukuba x z))
let private http=new Net.Http.HttpClient(new Net.Http.HttpClientHandler(AutomaticDecompression=Net.DecompressionMethods.All),Timeout=TimeSpan.FromSeconds(3.))
let private downloads = new Threading.SemaphoreSlim(2)
let private failures=ref 0
let private pending=Collections.Concurrent.ConcurrentDictionary<int*int,byte>()
let private refreshed=Collections.Concurrent.ConcurrentQueue<int*int>()
let offline=Environment.GetEnvironmentVariable("RAIL_OFFLINE")="1"
let limited()=offline || Threading.Volatile.Read(&failures.contents)>=3
let fallback tx tz =
    let name=sprintf "%d-%d.pbf" tx tz
    let local=Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.LocalApplicationData),"RailBiyori","detail")
    let shipped=Path.Combine("maps","detail",name)
    let path=Path.Combine(local,name)
    if File.Exists shipped then File.ReadAllBytes shipped
    elif File.Exists path then File.ReadAllBytes path
    else
        // Never queue behind a web request on a tile worker. The GSI tile is
        // playable immediately; re-mesh it only if extra detail arrives in view.
        let key=tx,tz
        if not(limited()) && pending.TryAdd(key,0uy) then
            if downloads.Wait(0) then
                task {
                    try
                        try
                            let url=sprintf "https://cyberjapandata.gsi.go.jp/xyz/experimental_bvmap/16/%d/%d.pbf" tx tz
                            let! data=http.GetByteArrayAsync(url)
                            parse data ignore
                            Directory.CreateDirectory(local)|>ignore
                            do! File.WriteAllBytesAsync(path+".tmp",data)
                            File.Move(path+".tmp",path,true)
                            Threading.Interlocked.Exchange(&failures.contents,0) |> ignore
                            refreshed.Enqueue key
                        with _->Threading.Interlocked.Increment(&failures.contents) |> ignore
                    finally
                        downloads.Release() |> ignore
                        pending.TryRemove key |> ignore
                } |> ignore
            else pending.TryRemove key |> ignore
        [||]
/// A way for people on foot: how far from the middle they keep, how many there are per unit of length.
type Walk={Mid:Vector2;Size:float32;Path:Vector2[];Reach:float32[];Off:float32;Edge:float32;Folk:float32;From:float32;Till:float32;Floor:float32}
/// What a building takes up, to find the ones in the line of sight.
[<Struct>]
type Block={Centre:Vector2;Radius:float32;Top:float32;Ring:Vector2[];Roof:bool}
type Plot={
    Ground:Draft
    Water:Draft
    Solid:Draft
    Relief:byte[];Cover:byte[];Lots:byte[]
    Axis:Vector2
    Trees:Spot[][]
    Props:Spot[][]
    Streets:Track[]
    Walks:Walk[]
    Blocks:Block[]
    Sea:float32
    Metre:float32
    Buildings:int;Roads:int;Waters:int;Surveyed:int
    Mean:Vector4              // shares of town, fields, woods and dry land
    Shore:byte[]              // water along the north, south, west and east sides
    IO:float;CPU:float }
    with
    member p.Count=p.Ground.Count+p.Water.Count+p.Solid.Count
    /// Positions and flat colours for the Blender exporter.
    member p.Write(writer:BinaryWriter,offset:V)=
        writer.Write p.Count
        for d in [p.Ground;p.Water;p.Solid] do
            for v in d.Data do
                let q=v.P+offset
                writer.Write(q.X);writer.Write(-q.Z);writer.Write(q.Y)
                writer.Write(v.C.R);writer.Write(v.C.G);writer.Write(v.C.B);writer.Write 255uy

/// A town tile grows to ten megabytes of corners. The lists it grows in are used over and over,
/// or every tile would leave several times its size behind as garbage.
module Lists=
    let private spare=Collections.Concurrent.ConcurrentBag<ResizeArray<Vertex>>()
    let rent()=
        match spare.TryTake() with
        | true,l->l
        | _->ResizeArray<Vertex>(65536)
    let back (l:ResizeArray<Vertex>)=
        l.Clear()
        if spare.Count<6 && l.Capacity<700000 then spare.Add l

/// Every other broadleaf, cedar and canopy takes the second shape of its kind.
let varied (trees:ResizeArray<Spot>[])=
    let other (s:Spot)=let t=s.Turn*7.31f+s.Scale*3.7f in t-floor t>0.5f
    Array.init 13 (fun i->
        match i with
        // Ginkgo, zelkova and palm come as they are.
        | _ when i>9->if i-3<trees.Length then trees[i-3].ToArray() else [||]
        | 0 | 2 | 5->trees[i].FindAll(fun s->not(other s)).ToArray()
        | 7 | 8 | 9->trees[(match i with 7->0 | 8->2 | _->5)].FindAll(fun s->other s).ToArray()
        | _->trees[i].ToArray())
type private Lane={Points:Vector2[];Wide:float32;Rank:int;Main:bool;Express:bool;Up:bool;Foot:bool;Lift:float32[]}
let private asphalt=Color(128uy,0uy,0uy,255uy)
let build (library:Library) tx tz=
    let timer=Stopwatch.StartNew()
    let sheets=Array.init 9 (fun i->library.Get(tx+i%3-1,tz+i/3-1))
    let io=timer.Elapsed.TotalMilliseconds
    let own=sheets[4]
    let metre=own.Metre
    let ground,water,solid=Draft(),Draft(),Draft(Lists.rent())
    let style0=region tx tz
    let sacred=[|for _,id,pt,_,_ in landmarks do
                    let p=local (tx,tz) pt
                    if id<=8 && p.X> -90.f && p.Z> -90.f && p.X<154.f && p.Z<154.f then yield struct(Vector2(p.X,p.Z+4.f),Mark.Precinct)|]
    let houses=whole library tx tz
    let area=land library tx tz houses sacred
    let global' (p:Vector2)=int((float32(tx&&&4095)*64.f+p.X)*16.f),int((float32(tz&&&4095)*64.f+p.Y)*16.f)
    let seedAt p salt=let x,z=global' p in chance (x*7+salt*131) (z*3+salt*17)
    let trees=Array.init 10 (fun _->ResizeArray<Spot>())
    let props=Array.init 9 (fun _->ResizeArray<Spot>())
    let tau=2.f*MathF.PI
    // Water is cut out of the ground and lies below a quay.
    let schools=[|for i in 0..8 do
                    let o=Vector2(float32(i%3-1)*64.f,float32(i/3-1)*64.f)
                    for struct(p,m) in sheets[i].Marks do if m=Mark.School then p+o|]
    /// A small rectangle of water by a school is its swimming pool, not a pond.
    let swim (f:Feature)=
        if f.Parts.Length<>1 || f.Parts[0].Length<4 || f.Parts[0].Length>7 then ValueNone else
        let struct(c,u,h)=frame f.Parts[0]
        let whole=4.f*h.X*h.Y
        let r=f.Parts[0]
        let covered=abs(r |> Array.mapi(fun i p->let q=r[(i+1)%r.Length] in p.X*q.Y-q.X*p.Y) |> Array.sum)*0.5f
        if h.X*metre>9.f && h.X*metre<30.f && h.Y*metre>3.5f && h.Y*metre<14.f && covered>0.88f*whole
           && schools |> Array.exists(fun p->Vector2.Distance(p,c)<24.f) then ValueSome(struct(c,u,h)) else ValueNone
    let baths=
        [|for f in own.Base do
            if f.Layer="WA" then
                match swim f with
                | ValueSome b->yield b
                | _->()|]
    let pools=[|for f in own.Base do
                    if f.Layer="WA" && (swim f).IsNone then
                        let rings=f.Parts |> Array.map clipRing |> Array.filter(fun c->c.Length>2)
                        if rings.Length>0 then
                            let all=Array.concat rings
                            yield struct(rings,all |> Array.reduce(fun a b->Vector2.Min(a,b)),all |> Array.reduce(fun a b->Vector2.Max(a,b)))|]
    let lakes=[|for struct(rings,_,_) in pools do yield! rings|]
    let afloat (p:Vector2)=
        pools |> Array.exists(fun struct(rings,low,high)->
            p.X>=low.X && p.Y>=low.Y && p.X<=high.X && p.Y<=high.Y &&
            (let mutable inside=false
             for ring in rings do
                let mutable a=ring[ring.Length-1]
                for b in ring do
                    if (a.Y>p.Y)<>(b.Y>p.Y) && p.X<(b.X-a.X)*(p.Y-a.Y)/(b.Y-a.Y)+a.X then inside<-not inside
                    a<-b
             inside))
    let square=[|Vector2.Zero;Vector2(unit,0.f);Vector2(unit,unit);Vector2(0.f,unit)|]
    let forum=local (tx,tz) (tsukuba 325. 324.)
    polygon ground (Seq.append [square] lakes) 0.f 0 (rgb 0x6b6f5c)
    let sea=own.Base |> Seq.exists(fun f->f.Layer="WA" && f.Code=5100)
    let level= -0.23f
    // The moats of Osaka castle lie deep between their ramparts.
    let keep=let p=local (tx,tz) castle in Vector2(p.X,p.Z)
    // The river to the north and the garden pond keep the common level.
    let deep=
        [|for struct(_,low,high) in pools do
            let low,high=low-keep,high-keep
            let pond=low.X> -13.f && high.X< -6.f && low.Y>14.f && high.Y<23.f
            yield low.X> -65.f && high.X<61.f && low.Y> -55.5f && high.Y<70.f && not pond|]
    let level' i=if deep[i] then moat else level
    pools |> Array.iteri(fun i (struct(rings,_,_))->polygon water rings (level' i) 1 (rgb 0x33504a))
    let border (a:Vector2) (b:Vector2)=
        (abs a.X<0.004f && abs b.X<0.004f) || (abs a.Y<0.004f && abs b.Y<0.004f) || (abs(a.X-unit)<0.004f && abs(b.X-unit)<0.004f) || (abs(a.Y-unit)<0.004f && abs(b.Y-unit)<0.004f)
    for struct(ring,sunk) in pools |> Seq.mapi(fun i (struct(rings,_,_))->i,rings) |> Seq.collect(fun (i,rings)->rings |> Seq.map(fun r->struct(r,deep[i]))) do
        if sunk then
            // Walls of great stones, leaning back from the water.
            let count=ring.Length
            let out=outward ring
            let normal i=
                let a,b=ring[(i+count)%count],ring[(i+1)%count]
                if Vector2.DistanceSquared(a,b)<1e-8f || border a b then ValueNone else ValueSome(side(norm(b-a))* -out)
            let lean i=
                match normal(i-1),normal i with
                | ValueSome p,ValueSome q->let m=norm(p+q) in m/max 0.5f (Vector2.Dot(m,q))
                | ValueSome p,_ | _,ValueSome p->p
                | _->Vector2.Zero
            let mutable along=0.f
            for i in 0..count-1 do
                let a,b=ring[i],ring[(i+1)%count]
                let len=Vector2.Distance(a,b)
                match normal i with
                | ValueSome n when len>0.004f->
                    // High walls lean back further, as the masons built them.
                    let batter=Math.Clamp(0.36f*(0.58f-moat),0.55f,1.1f)
                    let foot (p:Vector2) i=at (p+lean i*batter) (moat-0.55f)
                    let f0,f1=foot a i,foot b ((i+1)%count)
                    let tall=0.03f-moat+0.55f
                    let n3=Vector3.Normalize(at (n*tall) batter)
                    for struct(p,u,y) in [|struct(f0,0.f,0.f);struct(f1,len,0.f);struct(at b 0.03f,len,tall);struct(f0,0.f,0.f);struct(at b 0.03f,len,tall);struct(at a 0.03f,0.f,tall)|] do
                        solid.Put(p,n3,23,withSeed (rgb 0x6f6b62) 0.3f,Vector2(along+u,y))
                    let lip= -n*0.10f
                    solid.Quad(at a 0.03f,at b 0.03f,at (b+lip) 0.03f,at (a+lip) 0.03f,2,rgb 0x8d877a)
                    solid.Quad(at (a+lip) 0.f,at (b+lip) 0.f,at (b+lip) 0.03f,at (a+lip) 0.03f,2,rgb 0x7d786c)
                | _->()
                along<-along+len
        else
        for i in 0..ring.Length-1 do
            let a,b=ring[i],ring[(i+1)%ring.Length]
            let len=Vector2.Distance(a,b)
            let n=side(norm(b-a))
            let mid=(a+b)*0.5f
            // The survey cuts rivers and seas into sheets of water: there is no quay between two of them.
            if len>0.004f && not(border a b) && not(afloat(mid+n*0.03f) && afloat(mid-n*0.03f)) then
                let town=area.Paved mid
                let wet=area.Surface(mid+n*0.4f)
                let n=if wet>0 then n else -n
                let stone=rgb (if town>0.35f then 0x8f8a80 else 0x7b7768)
                let n3=at n 0.f
                let v (p:Vector2) u y=struct(at p y,Vector2(u,y))
                for struct(p,u) in [|v a 0.f -0.75f;v b len -0.75f;v b len 0.035f;v a 0.f -0.75f;v b len 0.035f;v a 0.f 0.035f|] do
                    solid.Put(p,n3,8,withSeed stone 0.4f,u)
                // A coping stone tops the wall.
                let lip= -n*0.075f
                solid.Quad(at a 0.035f,at b 0.035f,at (b+lip) 0.035f,at (a+lip) 0.035f,2,rgb 0xa39e92)
                solid.Quad(at (a+lip) 0.f,at (b+lip) 0.f,at (b+lip) 0.035f,at (a+lip) 0.035f,2,rgb 0x8d887d)
    // Roads -------------------------------------------------------------------
    let isRoad (f:Feature)=f.Layer="RdCL" && f.Code<>2704 && f.Level>=0
    let isExpress (f:Feature)=f.Group.Contains "高速"
    let upRoad (f:Feature)=isRoad f && f.Code=2703
    // 2801-2804 are railways on the ground, on bridges, elevated and in tunnels; 2811 and on
    // monorails and guided buses; 2831 and on trams in the street.
    let isRail (f:Feature)=f.Layer="RailTrCL" && f.Code%10<>4
    let upRail (f:Feature)=isRail f && (f.Code%10=3 || f.Code%10=2)
    let isTram (f:Feature)=f.Code>=2830 && f.Code<2840
    let isGuided (f:Feature)=f.Code>=2810 && f.Code<2820
    let roadDeck=decks sheets upRoad (fun f->isRoad f && f.Code<>2703)
    let railDeck=decks sheets upRail (fun f->isRail f && not(upRail f))
    // Great bridges lift the roads and railways that lead to them.
    let spans=Spans.near tx tz
    let roadClimb,railClimb=
        if spans.Length=0 then (fun _ _->Array.empty),(fun _ _->Array.empty) else
        let wide=Array.init 25 (fun i->library.Get(tx+i%5-2,tz+i/5-2))
        Spans.climb wide spans upRoad (decks wide upRoad (fun f->isRoad f && f.Code<>2703)),
        Spans.climb wide spans upRail (decks wide upRail (fun f->isRail f && not(upRail f)))
    let lifted (climb:Vector2[]->int->struct(float32*float32)[]) line level (high:float32[])=
        if spans.Length=0 then high else
        Array.map2(fun h (struct(q,y))->h*(1.f-q)+q*y) high (climb line level)
    let raise deck (line:Vector2[]) (tall:float32) slope=
        let dist:float32[]=deck line
        if dist.Length=0 then Array.zeroCreate line.Length else
        dist |> Array.map(fun d->tall*smooth 0.f slope d)
    let hop=overpass sheets (fun f->isRail f && not(isTram f) && not(isGuided f)) upRail (fun f->isRoad f && f.Code<>2703 && not(f.Code>=2711 && f.Code<2730))
    // Where a railway runs lengthwise below a raised road, as at both ends of the Seto bridges
    // and on the way to Kansai airport, the road takes the upper deck.
    let lower=
        [|if spans.Length>0 || (own.Base |> Array.exists upRoad) then
            for i in 0..8 do
                let o=Vector2(float32(i%3-1)*unit,float32(i/3-1)*unit)
                for f in sheets[i].Base do
                    if isRail f && upRail f && not(isGuided f) then
                        for part in f.Parts do
                            for l in clipLine part do
                                let l=refine (l |> Array.map(fun p->p+o)) 1.4f
                                let h=raise railDeck l 1.0f 26.f |> lifted railClimb l 2
                                for k in 1..l.Length-1 do
                                    if l[k]<>l[k-1] then yield struct(l[k-1],l[k],h[k-1],h[k])|]
    /// The railway below a point of a raised road: how squarely it lies underneath, and its height.
    let beneath (p:Vector2) (u:Vector2) (half:float32)=
        let mutable share,height=0.f,0.f
        for struct(a,b,ha,hb) in lower do
            if abs(p.X-a.X)<9.f && abs(p.Y-a.Y)<9.f then
                let e=b-a
                let w=Math.Clamp(Vector2.Dot(p-a,e)/e.LengthSquared(),0.f,1.f)
                let q=Vector2.Distance(p,a+e*w)
                if q<half+1.1f && abs(Vector2.Dot(u,norm e))>0.92f then
                    let s=1.f-smooth (half+0.1f) (half+1.1f) q
                    let h=ha+(hb-ha)*w
                    if s*(h+1.f)>share*(height+1.f) then share<-s;height<-h
        struct(share,height)
    /// And the other way round: raised roads that run above a railway.
    let upper=
        [|if lower.Length>0 then
            for i in 0..8 do
                let o=Vector2(float32(i%3-1)*unit,float32(i/3-1)*unit)
                for f in sheets[i].Base do
                    if upRoad f then
                        for l in f.Parts do
                            for k in 1..l.Length-1 do
                                if l[k]<>l[k-1] then yield struct(l[k-1]+o,l[k]+o,roadWidth f*0.5f)|]
    let covered (p:Vector2) (u:Vector2)=
        upper |> Array.exists(fun (struct(a,b,half))->
            let e=b-a
            let w=Math.Clamp(Vector2.Dot(p-a,e)/e.LengthSquared(),0.f,1.f)
            Vector2.Distance(p,a+e*w)<half+0.25f && abs(Vector2.Dot(u,norm e))>0.92f)
    let stacked half (line:Vector2[]) (high:float32[])=
        if lower.Length=0 then high else
        high |> Array.mapi(fun i h->
            let p=line[i]
            let u=norm(line[min (line.Length-1) (i+1)]-line[max 0 (i-1)])
            let struct(share,r)=beneath p u half
            h+max 0.f (r+0.95f-h)*share*smooth 0.5f 1.2f h)
    let wetShare (line:Vector2[])=
        let pts=refine line 0.4f
        float32(pts |> Array.filter(fun p->area.Surface p>0) |> Array.length)/float32 pts.Length
    let mutable roads=0
    let raw=ResizeArray<Lane>()
    for f in own.Base do
        if isRoad f then
            roads<-roads+1
            for part in f.Parts do
                for line in clipLine part do
                    let up=upRoad f
                    let line=if up then refine line 1.1f else line
                    let express=isExpress f
                    let over=if up then wetShare line else 0.f
                    let lift=
                        if not up then Array.zeroCreate line.Length
                        elif over>0.25f && not express then raise roadDeck line 0.17f 4.f
                        else raise roadDeck line ((if express then 1.35f else 0.95f)+0.42f*float32(max 0 (f.Level-1))) 10.f
                    let lift=if up then lifted roadClimb line (if express then 0 else 1) lift |> stacked (roadWidth f*0.5f) line else lift
                    let w=roadWidth f
                    raw.Add {Points=line;Wide=w;Rank=(if w>=1.8f then 2 elif w>=1.2f then 1 else 0);Main=f.Group.Contains "国道" || f.Group.Contains "都道府県";Express=express;Up=up;Foot=(f.Code>=2711 && f.Code<2730);Lift=lift}
    // The survey leaves out the last metres of some lanes: one that stops just short of a street runs into it.
    let blind=ResizeArray<struct(Vector2*Vector2*float32)>()
    do
        let key (p:Vector2)=struct(int(MathF.Round(p.X*8.f)),int(MathF.Round(p.Y*8.f)))
        let count=Dictionary<struct(int*int),int>()
        for l in raw do
            for p in [l.Points[0];l.Points[l.Points.Length-1]] do
                let k=key p
                count[k]<-(match count.TryGetValue k with | true,n->n+1 | _->1)
        for i in 0..raw.Count-1 do
            let l=raw[i]
            if not l.Up && not l.Foot && l.Points.Length>1 then
                for back in [false;true] do
                    let line=if back then Array.rev raw[i].Points else raw[i].Points
                    let e=line[line.Length-1]
                    if count[key e]=1 && e.X>0.4f && e.Y>0.4f && e.X<unit-0.4f && e.Y<unit-0.4f then
                        let u=norm(e-line[line.Length-2])
                        let mutable best=2.2f
                        let mutable shut=false
                        for j in 0..raw.Count-1 do
                            let o=raw[j]
                            if j<>i && not o.Up && not o.Foot then
                                for k in 1..o.Points.Length-1 do
                                    let a,d=o.Points[k-1],o.Points[k]-o.Points[k-1]
                                    let cross=u.X*d.Y-u.Y*d.X
                                    if abs cross>1e-5f then
                                        let q=a-e
                                        let t,s=(q.X*d.Y-q.Y*d.X)/cross,(q.X*u.Y-q.Y*u.X)/cross
                                        if s>=0.f && s<=1.f && t> -0.3f then
                                            if t<=0.02f then shut<-true elif t<best then best<-t
                        if best<2.2f && not shut then
                            let q=e+u*best
                            if q.X>0.f && q.Y>0.f && q.X<unit && q.Y<unit && area.Surface(e+u*(best*0.5f))=0 then
                                let line=Array.append line [|q|]
                                raw[i]<-{raw[i] with Points=(if back then Array.rev line else line);Lift=Array.zeroCreate line.Length}
                        elif not shut then blind.Add(struct(e,u,l.Wide*0.5f))
    // Join pieces of the same road so that markings and corners run through.
    let joints=Joints()
    let ends=raw |> Seq.map(fun l->joints.Add l.Points[0],joints.Add l.Points[l.Points.Length-1]) |> Seq.toArray
    let meet=Array.init joints.Count (fun _->ResizeArray<int>())
    for i in 0..raw.Count-1 do
        let a,b=ends[i]
        meet[a].Add i
        meet[b].Add i
    let used=Array.zeroCreate<bool> raw.Count
    let same (a:Lane) (b:Lane)=a.Wide=b.Wide && a.Up=b.Up && a.Express=b.Express && a.Foot=b.Foot && a.Main=b.Main
    let carriage (l:Lane)=
        if l.Foot then min 0.13f (l.Wide*0.5f)
        elif l.Express then max 0.42f (l.Wide*0.5f)
        elif l.Up && l.Main && l.Wide>=1.8f then l.Wide*0.5f-0.015f
        elif l.Wide>=1.8f then l.Wide*0.5f-0.27f
        elif l.Wide>=1.2f then l.Wide*0.5f-0.17f
        else l.Wide*0.5f
    let streets=ResizeArray<Track>()
    let walks=ResizeArray<Walk>()
    /// A main road runs on through a crossing where nothing but lanes and paths joins it.
    let passes=Array.init joints.Count (fun node->
        let m=meet[node]
        if m.Count<3 then false else
        let top=m |> Seq.filter(fun j->not raw[j].Foot) |> Seq.sortByDescending(fun j->carriage raw[j]) |> Seq.toArray
        top.Length>=2 && same raw[top[0]] raw[top[1]] && top |> Array.skip 2 |> Array.forall(fun j->carriage raw[j]<0.62f*carriage raw[top[0]]))
    let widest node=let mutable w=0.f in (for j in meet[node] do if not raw[j].Foot then w<-max w (carriage raw[j])); w
    let chains=ResizeArray<struct(Lane*int*int)>()
    for i in 0..raw.Count-1 do
        if not used[i] then
            used[i]<-true
            let pts,high=LinkedList raw[i].Points,LinkedList raw[i].Lift
            let rec grow node front=
                let m=meet[node]
                if m.Count=2 || (passes[node] && not raw[i].Foot && carriage raw[i]>=widest node) then
                    let mutable j= -1
                    for q in m do if j<0 && not used[q] && same raw[q] raw[i] then j<-q
                    if j>=0 then
                        used[j]<-true
                        let a,b=ends[j]
                        let p,h=raw[j].Points,raw[j].Lift
                        let p,h,next=if a=node then p,h,b else Array.rev p,Array.rev h,a
                        for k in 1..p.Length-1 do
                            if front then pts.AddFirst p[k] |> ignore;high.AddFirst h[k] |> ignore
                            else pts.AddLast p[k] |> ignore;high.AddLast h[k] |> ignore
                        grow next front
                    else node
                else node
            let a,b=ends[i]
            let b=grow b false
            let a=grow a true
            let pts,high=Seq.toArray pts,Seq.toArray high
            // The survey draws elevated roads with sharp little kinks; a real deck is a smooth curve.
            let pts,high=
                if not raw[i].Up || pts.Length<3 then pts,high else
                let l=lengths pts
                let total=l[l.Length-1]
                let n=max 2 (int(ceil(total/0.8f)))
                let mutable k=1
                let even=Array.init (n+1) (fun q->
                    let s=total*float32 q/float32 n
                    while k<l.Length-1 && l[k]<s do k<-k+1
                    let t=Math.Clamp((s-l[k-1])/max 1e-5f (l[k]-l[k-1]),0.f,1.f)
                    V(Vector2.Lerp(pts[k-1],pts[k],t).X,high[k-1]+(high[k]-high[k-1])*t,Vector2.Lerp(pts[k-1],pts[k],t).Y))
                for _ in 1..8 do
                    let old=Array.copy even
                    for q in 1..n-1 do even[q]<-(old[q-1]+old[q]*2.f+old[q+1])*0.25f
                even |> Array.map(fun v->Vector2(v.X,v.Z)),even |> Array.map(fun v->v.Y)
            chains.Add(struct({raw[i] with Points=pts;Lift=high},a,b))
    // Carriageways as a mask, so that nothing is planted in the way of the cars of another street.
    let paved=
        let mask=Array.zeroCreate<bool>(512*512)
        for struct(l,_,_) in chains do
            if not l.Up && not l.Foot then
                let radius=max 0.05f (carriage l-0.03f)
                for i in 1..l.Points.Length-1 do
                    let a,b=l.Points[i-1],l.Points[i]
                    let d=b-a
                    let len2=max 1e-6f (d.LengthSquared())
                    for iz in max 0 (int((min a.Y b.Y-radius)*8.f))..min 511 (int((max a.Y b.Y+radius)*8.f)) do
                        for ix in max 0 (int((min a.X b.X-radius)*8.f))..min 511 (int((max a.X b.X+radius)*8.f)) do
                            let q=Vector2((float32 ix+0.5f)*0.125f,(float32 iz+0.5f)*0.125f)
                            let t=Math.Clamp(Vector2.Dot(q-a,d)/len2,0.f,1.f)
                            if Vector2.DistanceSquared(q,a+d*t)<radius*radius then mask[iz*512+ix]<-true
        fun (p:Vector2)->
            let x,z=int(p.X*8.f),int(p.Y*8.f)
            x>=0 && z>=0 && x<512 && z<512 && mask[z*512+x]
    let concrete=rgb 0xb3b0a7
    let kerb=0.014f
    let mutable index=0
    let viaduct (line:Vector2[]) (high:float32[]) (half:float32) express rail over=
        let half=abs half
        let slab=if rail then 0.17f else 0.13f
        let hue=if over && not rail && (seedAt line[0] 9)>0.55f then rgb 0x7f9aa0 elif rail then rgb 0xa9a59b else concrete
        ribbon solid line high -half half -slab 2 (dim hue 0.7f) Vector4.Zero
        for s in (if rail then [] else [-1.f;1.f]) do
            fence solid line high (half*s) -slab 0.085f 2 hue
            fence solid line high ((half-0.035f)*s) 0.f 0.085f 2 (dim hue -1.f |> fun _->dim hue 0.92f)
            // The top edge of the parapet.
            ribbon solid line high (half*s-0.0175f*s-0.0175f) (half*s-0.0175f*s+0.0175f) 0.085f 2 (dim hue 1.12f) Vector4.Zero
        let l=lengths line
        let total=l[l.Length-1]
        let tallest=Array.max high
        let gap=(if over then 5.2f else 3.7f)*(1.f+0.75f*smooth 1.8f 4.5f tallest)
        let n=int(total/gap)
        let spot s=
            let i=max 1 (min (l.Length-1) (Array.FindIndex(l,fun v->v>=s)))
            let t=(s-l[i-1])/max 1e-4f (l[i]-l[i-1])
            struct(Vector2.Lerp(line[i-1],line[i],t),high[i-1]+(high[i]-high[i-1])*t,norm(line[i]-line[i-1]))
        for k in 0..n-1 do
            let s0=(float32 k+0.5f)*total/float32 n
            // Columns keep out of the carriageways below where they can.
            let blocked s=
                let struct(p,h,u)=spot s
                paved p || paved(p+u*0.2f) || paved(p-u*0.2f) || (
                    // Pairs of columns stand under the edges of a high deck.
                    h>2.2f && (let e=side u*(half*0.95f) in paved(p+e) || paved(p-e) || paved(p+e*1.15f) || paved(p-e*1.15f)))
            let s=[|0.f;0.4f;-0.4f;0.8f;-0.8f;1.2f;-1.2f;1.6f;-1.6f|] |> Array.tryPick(fun d->let s=s0+d in if s>0.f && s<total && (over || not(blocked s)) then Some s else None)
            let struct(p,h,u)=spot(defaultArg s s0)
            let struct(share,track)=if rail then struct(0.f,0.f) else beneath p u half
            if (h>0.34f || (over && h> -0.1f)) && (s.IsSome || not rail && not(h>2.2f && k%2=1)) && not(Spans.carried spans p) && not(rail && covered p u) then
                let foot=if over then -0.6f else 0.f
                let top=h-slab
                if share>0.5f && h>track+0.5f then
                    // One frame carries both decks: the trains run between its columns.
                    let t=0.24f+0.03f*h
                    let e=half*0.95f
                    for s in [-e;e] do solid.Box(at (p+side u*s) foot,u,t,top-foot-0.2f,t,2,concrete,-1)
                    solid.Box(at p (top-0.24f),u,t*1.1f,0.24f,half*2.f,2,concrete,-1)
                    solid.Box(at p (track-0.17f-0.24f),u,t*1.05f,0.24f,half*2.f,2,concrete,-1)
                elif half>0.62f && not over then
                    solid.Box(at p foot,u,0.26f+0.05f*max 0.f (h-1.6f),top-foot-0.16f,min 0.5f half,2,concrete,-1)
                    solid.Box(at p (top-0.17f),u,0.28f,0.17f,half*1.7f,2,concrete,-1)
                elif h>2.2f then
                    // High approaches stand on pairs of columns with a beam across.
                    let t=0.20f+0.035f*h
                    let e=max 0.f (half*0.95f-t*0.5f)
                    for s in (if e>t*0.8f then [-e;e] else [0.f]) do solid.Box(at (p+side u*s) foot,u,t,top-foot-0.2f,t,2,concrete,-1)
                    solid.Box(at p (top-0.24f),u,t*1.1f,0.24f,max t (half*1.9f),2,concrete,-1)
                else solid.Box(at p foot,u,0.24f,top-foot,half*(if over then 1.7f else 1.1f),2,concrete,-1)
    for struct(l,a,b) in chains do
        index<-index+1
        let line,high=l.Points,l.Lift
        let half=carriage l
        let len=(lengths line)[line.Length-1]
        if len>0.02f then
            let bump=float32(index%7)*0.0009f
            let other node=
                let mutable w=0.f
                let mutable n=0
                for j in meet[node] do
                    n<-n+1
                    if not(raw[j].Foot) && not(same raw[j] l && n<0) then ()
                // The widest road that is not a continuation of this one.
                let list=[|for j in meet[node] do if not raw[j].Foot then yield carriage raw[j]|] |> Array.sortDescending
                if list.Length>=3 then
                    let mineFirst=list |> Array.tryFindIndex(fun v->v=half) |> Option.defaultValue 0
                    w<-(list |> Array.indexed |> Array.filter(fun (i,_)->i<>mineFirst) |> Array.map snd |> Array.max)
                    if list.Length=3 && list[0]=half && list[1]=half && list[2]<half then w<-list[2]
                w
            let over=wetShare line>0.25f
            if l.Foot then
                let y=(if over then 0.05f else 0.012f)+bump
                ribbon solid line high -half half y 12 (withSeed (Color(100uy,100uy,(if index%2=0 then 220uy else 40uy),255uy)) 0.5f) (Vector4(len,half,0.f,0.f))
                if over then viaduct line (high |> Array.map(fun h->h+y-0.006f)) (half+0.04f) false false true
                elif not l.Up && len>2.5f then
                    let m=line[line.Length/2]
                    walks.Add {Mid=line[line.Length/2];Size=lengths line |> Array.last;Path=line;Reach=lengths line;Off=half*0.5f;Edge= -1.f;Folk=0.03f+0.12f*area.Park m+0.35f*area.Dense m;From=0.f;Till=len;Floor=y}
            else
                let c0,c1=other a,other b
                let clear c=if c>0.f then c+0.08f else 0.f
                let k0,k1=clear c0,clear c1
                let zebra node c=c>=0.30f && half>0.45f && len>(if c0>0.f && c1>0.f && min k0 k1>0.55f*max k0 k1 then k0+k1+2.2f else max k0 k1+1.5f) && not l.Up && (c>0.62f || seedAt (joints.At node) 3<0.86f)
                let flags=(if zebra a c0 then 1 else 0)+(if zebra b c1 then 2 else 0)
                let yellow=l.Main && half>0.6f && not l.Express && not(l.Up && half>0.95f)
                let col=Color((if yellow then 220uy else 40uy),byte(flags*32),byte(20+index*37%200),255uy)
                let y=(match l.Rank with 0->0.019f | 1->0.029f | _->0.038f)+bump
                let full=l.Wide*0.5f
                if l.Up then viaduct line high (half+0.05f) l.Express false over
                elif over then
                    // A low bridge without its own code still needs a deck and rails.
                    viaduct line (high |> Array.map(fun h->h+y-0.004f)) (full+0.05f) false false true
                if full-half>0.02f && not l.Express then
                    let walk=withSeed (Color(100uy,100uy,(if index%5=0 then 220uy else 40uy),255uy)) 0.5f
                    ribbon solid line high -full full (kerb+bump*0.3f) 12 walk (Vector4(len,full,0.f,0.f))
                ribbon solid line high -half half y 6 col (Vector4(len,half,k0,k1))
                if l.Up && half>0.95f && l.Main then
                    // Fast roads on viaducts are divided by a barrier.
                    for s in [-1.f;1.f] do fence solid line high (0.035f*s) (y-0.004f) (y+0.11f) 2 (dim concrete 0.92f)
                    ribbon solid line high -0.035f 0.035f (y+0.11f) 2 (dim concrete 1.1f) Vector4.Zero
                if not l.Up && half>0.28f && area.Pier line[line.Length/2]<0.5f then
                    streets.Add {Line=line;High=(high |> Array.map(fun h->h+y));Length=lengths line;Half=half;Rail=false;Lanes=(if half>1.12f then 2 else 1)}
                elif l.Up then streets.Add {Line=line;High=(high |> Array.map(fun h->h+y));Length=lengths line;Half=half;Rail=false;Lanes=(if half>1.12f then 2 else 1)}
                // Trees and lights line the avenues.
                let l0=lengths line
                if not l.Up && len>2.5f && area.Pier line[line.Length/2]<0.4f then
                    let m=line[line.Length/2]
                    let dense=area.Dense m
                    let folk=min 4.5f (0.03f+11.f*dense*dense+22.f*smooth 1.6f 5.f (area.Tall m))*(if full-half>0.1f then 1.f else 0.45f)
                    walks.Add {Mid=line[line.Length/2];Size=lengths line |> Array.last;Path=line;Reach=l0;Off=(if full-half>0.1f then half+(full-half)*0.70f else max 0.06f (half-0.07f));Edge=half-0.07f;Folk=folk;From=k0;Till=len-k1;Floor=(if full-half>0.1f then kerb+0.008f else y)}
                let place s off=
                    let i=max 1 (min (l0.Length-1) (Array.FindIndex(l0,fun v->v>=s)))
                    let t=(s-l0[i-1])/max 1e-4f (l0[i]-l0[i-1])
                    let u=norm(line[i]-line[i-1])
                    struct(Vector2.Lerp(line[i-1],line[i],t)+side u*off,u)
                let safe=0.75f
                if not l.Up && not over && full>=0.95f && area.Pier line[line.Length/2]<0.4f then
                    let planted=seedAt line[0] 21<0.72f && area.Dense line[line.Length/2]>0.04f
                    let choice=seedAt line[0] 22
                    // Zelkova and ginkgo along most avenues, palms in Okinawa.
                    let kind=
                        if tz>southernmost then (if choice<0.62f then 9 else 0)
                        elif choice<0.36f then 8 elif choice<0.70f then 7 elif choice<0.90f then 1 else 0
                    let tint=if kind=7 then [|0x4c5629;0x566030;0x465228|][int(seedAt line[0] 23*2.99f)] else [|0x39452a;0x434c2b;0x33402b;0x4a5030|][int(seedAt line[0] 23*3.99f)]
                    let step=1.35f+0.5f*seedAt line[0] 24
                    for s in [-1.f;1.f] do
                        let off=s*(half+(full-half)*0.42f)
                        let mutable d=k0+safe
                        let mutable n=0
                        while d<len-k1-safe do
                            let struct(p,u)=place d off
                            if p.X>0.f && p.Y>0.f && p.X<unit && p.Y<unit && area.Surface p=0 && not(paved p) then
                                if n%4=2 then
                                    let turn=if s>0.f then MathF.Atan2(-side(u).X,-side(u).Y) else MathF.Atan2(side(u).X,side(u).Y)
                                    props[int Prop.Lamp].Add(Spot(at p 0.02f,1.f,turn,0.f,white))
                                elif planted then
                                    let k=seedAt p 5
                                    trees[kind].Add(Spot(at p 0.f,(if kind=9 then 0.62f+0.24f*k elif kind=8 then 0.58f+0.24f*k else 0.52f+0.26f*k),k*6.28f,k,dim (rgb tint) (0.86f+0.3f*seedAt p 6)))
                            d<-d+step
                            n<-n+1
                    // Signals stand at the far corners of large junctions.
                    for node,c,k,back in [a,c0,k0,false;b,c1,k1,true] do
                        if c>0.45f && len>k0+k1+2.f then
                            let struct(p,u)=place (if back then len-k-0.1f else k+0.1f) (if back then full-0.08f else -(full-0.08f))
                            let u=if back then u else -u
                            let dir=side u*(if back then -1.f else -1.f)
                            if p.X>0.f && p.Y>0.f && p.X<unit && p.Y<unit && not(paved p) then
                                props[int Prop.Signal].Add(Spot(at p 0.02f,1.f,MathF.Atan2(dir.X,dir.Y),0.f,white))
                        ignore node
                elif not l.Up && not over && l.Rank=0 && half>0.15f && len>2.f then
                    // Utility poles keep to one side of the lane.
                    let s=if seedAt line[0] 31<0.5f then -1.f else 1.f
                    let step=4.1f
                    let mutable last=ValueNone
                    for j in 0..int((len-0.8f)/step) do
                        let struct(p,u)=place (0.6f+float32 j*step) (s*(half+0.045f))
                        if p.X>0.f && p.Y>0.f && p.X<unit && p.Y<unit && area.Surface p=0 && area.Dense p>0.03f && area.Tall p<3.4f then
                            if not(paved p) && not(sacred |> Array.exists(fun (struct(q,_))->Vector2.DistanceSquared(p,q)<13.f*13.f)) then
                                let scale=0.92f+0.16f*seedAt p 8
                                props[int Prop.Pole].Add(Spot(at p 0.f,scale,MathF.Atan2(u.X,u.Y),0.f,white))
                                match last with
                                | ValueSome(struct(q,s,(v:Vector2),k)) when k=j-1->
                                    // Three wires on the arms and a bundle of cables below them.
                                    let hang (x:float32) y sag thick=
                                        solid.Span(at (q+Vector2(v.Y,-v.X)*(x*s)) (y*s),at (p+Vector2(u.Y,-u.X)*(x*scale)) (y*scale),sag,3,thick,rgb 0x2b2b2a)
                                    for x in [-0.75f;0.f;0.75f] do hang (x/metre) (10.55f/metre) 0.05f 0.0032f
                                    hang (0.12f/metre) (6.9f/metre) 0.075f 0.0060f
                                | _->()
                                last<-ValueSome(struct(p,scale,u,j))
    // A lane that really ends has a low kerb with two posts across it.
    for struct(e,u,half) in blind do
        if area.Dense e<0.5f then
            solid.Box(at (e+u*0.03f) 0.f,side u,half*1.9f,0.045f,0.035f,2,rgb 0xb5b0a4,-1)
            for s in [-0.55f;0.55f] do
                solid.Box(at (e+u*0.03f+side u*(s*half)) 0.045f,u,0.018f,0.075f,0.018f,2,rgb 0xd8d4c6,-1)
                solid.Box(at (e+u*0.03f+side u*(s*half)) 0.095f,u,0.020f,0.014f,0.020f,2,rgb 0xb5402f,-1)
    for node in 0..joints.Count-1 do
        let m=meet[node]
        if m.Count>=2 then
            let list=[|for j in m do if not raw[j].Foot && not raw[j].Up then yield carriage raw[j]|] |> Array.sortDescending
            if passes[node] then
                // Lanes cross the footway of the main road on their own strip of asphalt.
                let main=m |> Seq.filter(fun j->not raw[j].Foot) |> Seq.maxBy(fun j->carriage raw[j])
                let wide=raw[main]
                for j in m do
                    let l=raw[j]
                    if not l.Foot && not l.Up && not wide.Up && carriage l<0.62f*carriage wide then
                        let line=if fst ends[j]=node then l.Points else Array.rev l.Points
                        let u=norm(line[1]-line[0])
                        let along=norm(let p=wide.Points in if fst ends[main]=node then p[1]-p[0] else p[p.Length-1]-p[p.Length-2])
                        let slant=max 0.5f (abs(Vector2.Dot(u,side along)))
                        let a,b=(carriage wide-0.05f)/slant,(wide.Wide*0.5f+0.08f)/slant
                        let q=side u*carriage l
                        if b>a then patch solid (hull [|line[0]+u*a+q;line[0]+u*a-q;line[0]+u*b-q;line[0]+u*b+q|]) 0.0445f 6 asphalt (Vector4(0.f,0.35f,1.f,1.f))
            elif list.Length>=2 then
                let r=list[1]
                let y=(if list[0]>0.62f then 0.0445f elif list[0]>0.4f then 0.0355f else 0.0255f)
                let tone=Vector4(0.f,0.35f,1.f,1.f)
                if list.Length<3 then
                    // Two roads end to end: only a bend leaves a gap, filled from below.
                    let away=[|for j in m do
                                if not raw[j].Foot && not raw[j].Up then
                                    let line=if fst ends[j]=node then raw[j].Points else Array.rev raw[j].Points
                                    norm(line[1]-line[0])|]
                    if Vector2.Dot(away[0],away[1])> -0.985f then disc solid (joints.At node) (r*0.98f) (y-0.0085f) 6 asphalt tone
                else
                    // The crossing fills the space between the mouths of its roads.
                    let mouths=
                        [|for j in m do
                            let l=raw[j]
                            if not l.Foot && not l.Up then
                                let line=if fst ends[j]=node then l.Points else Array.rev l.Points
                                let half=carriage l
                                let first=list |> Array.findIndex((=) half)
                                let reach=min ((list |> Array.indexed |> Array.filter(fun (i,_)->i<>first) |> Array.map snd |> Array.max)+0.08f) ((lengths line)[line.Length-1]*0.6f)
                                let mutable i,left=0,reach
                                while i<line.Length-2 && Vector2.Distance(line[i],line[i+1])<left do
                                    left<-left-Vector2.Distance(line[i],line[i+1])
                                    i<-i+1
                                let u=norm(line[i+1]-line[i])
                                let p=line[i]+u*left
                                yield p+side u*half
                                yield p-side u*half|]
                    let ring=hull mouths
                    if ring.Length>=3 then patch solid ring y 6 asphalt tone
    // The famous crossing is striped from corner to corner as well.
    do
        let q=local (tx,tz) scramble
        if q.X>=0.f && q.Z>=0.f && q.X<unit && q.Z<unit then
            for i in 0..1 do
                let a,b=Vector2(q.X,q.Z)+corners[i],Vector2(q.X,q.Z)+corners[i+2]
                let u=norm(b-a)
                let w=side u*0.27f
                let len=Vector2.Distance(a,b)
                for k in 0..int((len-0.56f)/0.118f) do
                    let p=a+u*(0.28f+0.118f*float32 k)
                    let e=u*0.030f
                    // Where the two bands cross, one of them is enough.
                    if i=0 || (let struct(c,v)=struct(Vector2(q.X,q.Z)+corners[0],norm(corners[2]-corners[0])) in abs(Vector2.Dot(p-c,side v))>0.36f) then
                        solid.Quad(at (p-e+w) 0.0505f,at (p+e+w) 0.0505f,at (p+e-w) 0.0505f,at (p-e-w) 0.0505f,2,rgb 0xc4c4be)
    // Railways ----------------------------------------------------------------
    let tracks=[|for f in own.Base do if isRail f then for p in f.Parts do for l in clipLine p do yield f,l|]
    let tracks=
        if tracks.Length>0 then tracks
        else [|for f in own.Base do if f.Layer="RailCL" && not(f.Group.Contains "地下") then for p in f.Parts do for l in clipLine p do yield f,l|]
    let tracks=tracks |> chainUp(fun f g->f.Layer=g.Layer && f.Code=g.Code && isTram f=isTram g) |> Array.map(fun (f,l)->f,(if isTram f then l else ease l))
    // In Okinawa the only railway is a monorail: two beams on T-shaped piers.
    let monorail (f:Feature)=tz>southernmost || (isGuided f && beamed tx tz)
    let mutable railNo=0
    let rails=ResizeArray<struct(Vector2*Vector2*float32)>()
    for f,line in tracks do
        railNo<-railNo+1
        let mono=monorail f
        let up=upRail f
        let bridged=if mono || isTram f || isGuided f then [||] else hop (refine line 1.4f) up
        let ramp=bridged |> Array.exists(fun (struct(h,_))->h>0.02f)
        let line=refine line (if up || ramp then 1.4f else 4.f)
        let over=wetShare line>0.3f
        let high=if up then raise railDeck line (if over then 0.30f else 1.0f) (if over then 10.f else 26.f) |> lifted railClimb line 2 else Array.zeroCreate line.Length
        let high=if ramp then Array.map2(fun a (struct(b,_))->max a b) high bridged else high
        let len=(lengths line)[line.Length-1]
        let y=0.047f+0.0011f*float32(railNo%5)
        for i in 1..line.Length-1 do rails.Add(struct(line[i-1],line[i],high[i]))
        // Parallel tracks share one deck; only its outer edges carry a parapet.
        let beside i sg=
            let m=(line[i-1]+line[i])*0.5f+side(norm(line[i]-line[i-1]))*(0.52f*sg)
            tracks |> Array.exists(fun (g,o)->
                not(obj.ReferenceEquals(g,f)) && upRail g=up && (
                    let mutable hit=false
                    for k in 1..o.Length-1 do
                        let e=o[k]-o[k-1]
                        let w=Math.Clamp(Vector2.Dot(m-o[k-1],e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                        if Vector2.DistanceSquared(m,o[k-1]+e*w)<0.13f then hit<-true
                    hit))
        if mono then
            let hue=rgb 0x8d8a82
            for sg in [-1.f;1.f] do fence solid line high (0.065f*sg) (y-0.19f) y 2 hue
            ribbon solid line high -0.065f 0.065f y 2 (dim hue 1.08f) Vector4.Zero
            ribbon solid line high -0.065f 0.065f (y-0.19f) 2 (dim hue 0.6f) Vector4.Zero
            let l=lengths line
            let n=max 1 (int(len/2.7f))
            for k in 0..n-1 do
                let s=(float32 k+0.5f)*len/float32 n
                let i=max 1 (min (l.Length-1) (Array.FindIndex(l,fun v->v>=s)))
                let t=(s-l[i-1])/max 1e-4f (l[i]-l[i-1])
                let p=Vector2.Lerp(line[i-1],line[i],t)
                let h=high[i-1]+(high[i]-high[i-1])*t+y-0.19f
                let u=norm(line[i]-line[i-1])
                // Both directions stand on the same pier, which belongs to the first of them.
                let mutable near=0.81f
                let mutable mate=ValueNone
                tracks |> Array.iteri(fun j (_,o)->
                    if j<>railNo-1 then
                        for k in 1..o.Length-1 do
                            let e=o[k]-o[k-1]
                            let w=Math.Clamp(Vector2.Dot(p-o[k-1],e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                            let q=o[k-1]+e*w
                            let d=Vector2.DistanceSquared(p,q)
                            // The next piece of the same track is not a second track.
                            if d<near && d>0.04f && abs(Vector2.Dot(norm(q-p),u))<0.5f then near<-d;mate<-ValueSome struct(j,q))
                if h>0.3f then
                    let post (c:Vector2) wide=
                        solid.Box(at c 0.f,u,0.17f,h-0.15f,0.20f,2,hue,-1)
                        solid.Box(at c (h-0.17f),u,0.19f,0.17f,wide,2,dim hue 0.97f,-1)
                    match mate with
                    | ValueSome struct(j,q) when j>railNo-1->post ((p+q)*0.5f) (Vector2.Distance(p,q)+0.20f)
                    | ValueSome _->()
                    | ValueNone->post p 0.26f
        elif up || over || ramp then
            if ramp && not up then
                // Between the bridges the line lies on a bank held by walls.
                for sg in [-1.f;1.f] do
                    let m=miters line
                    for i in 1..line.Length-1 do
                        let struct(_,s),struct(_,t)=bridged[i-1],bridged[i]
                        if s>0.12f && t>0.12f && (high[i-1]>0.03f || high[i]>0.03f) then
                            let p,q=line[i-1]+m[i-1]*(0.40f*sg),line[i]+m[i]*(0.40f*sg)
                            solid.Quad(at p 0.f,at q 0.f,at q (high[i]+0.01f),at p (high[i-1]+0.01f),2,rgb 0x9c988d)
            // Rubber-tyred trains run on concrete, between low walls that guide them.
            let guided=isGuided f
            viaduct line high (if beside 1 1.f || beside 1 -1.f then -0.40f else 0.30f) false true over
            if guided then
                ribbon solid line high -0.31f 0.31f (y-0.020f) 2 (rgb 0x85827b) Vector4.Zero
                for sg in [-1.f;1.f] do
                    ribbon solid line high (0.115f*sg-0.045f) (0.115f*sg+0.045f) (y-0.012f) 2 (rgb 0xa5a198) Vector4.Zero
                    fence solid line high (0.215f*sg) 0.f 0.075f 16 (rgb 0x6d7476)
            for sg in [-1.f;1.f] do
                let mutable first= -1
                for i in 1..line.Length do
                    let free=i<line.Length && not(beside i sg)
                    if free && first<0 then first<-i-1
                    elif not free && first>=0 then
                        let part,h=line[first..i-1],high[first..i-1]
                        fence solid part h (0.31f*sg) -0.17f 0.10f 2 (rgb 0xa9a59b)
                        fence solid part h (0.28f*sg) 0.f 0.10f 2 (rgb 0x98948a)
                        ribbon solid part h (0.295f*sg-0.018f) (0.295f*sg+0.018f) 0.10f 2 (rgb 0xbbb7ad) Vector4.Zero
                        first<- -1
        elif not(isTram f) then ribbon solid line high -0.52f 0.52f (0.0085f+0.0004f*float32(railNo%5)) 7 (withSeed white 0.5f) (Vector4(len,0.52f,0.f,0.f))
        if isTram f then ribbon solid line high -0.185f 0.185f y 7 (withSeed white 0.5f) (Vector4(len,0.185f,1.f,0.f))
        elif not mono && not(isGuided f) then ribbon solid line high -0.27f 0.27f y 7 (withSeed white 0.5f) (Vector4(len,0.27f,0.f,0.f))
        // Contact wire and messenger over electrified track.
        let live=not mono && not(isGuided f) && f.Layer="RailTrCL" && electric (tx,tz) line[line.Length/2]
        if live then
            let tall=if isTram f then 0.68f else 0.71f
            for i in 1..line.Length-1 do
             // The deck of a great bridge begins at once; no wire climbs up to it from the water.
             if abs(high[i]-high[i-1])<0.3f*Vector2.Distance(line[i-1],line[i])+0.05f then
                let a,b=at line[i-1] (high[i-1]+y+tall),at line[i] (high[i]+y+tall)
                solid.Wire(a,b,0.0035f,rgb 0x3a3532)
                if not(isTram f) then
                    let up=Vector3.UnitY*0.11f
                    solid.Wire(a+up,b+up,0.0035f,rgb 0x3a3532)
        streets.Add {Line=line;High=high |> Array.map((+) y);Length=lengths line;Half=0.27f;Rail=true;Lanes=0}
        if live && not(isTram f) then
            let l0=lengths line
            for j in 0..int(len/5.6f) do
                let s=(float32 j+0.5f)*5.6f
                if s<len then
                    let i=max 1 (min (l0.Length-1) (Array.FindIndex(l0,fun v->v>=s)))
                    let t=(s-l0[i-1])/max 1e-4f (l0[i]-l0[i-1])
                    let u=norm(line[i]-line[i-1])
                    for sg in [1.f;-1.f] do
                        let p=Vector2.Lerp(line[i-1],line[i],t)+side u*(0.31f*sg)
                        // Only the outermost track carries a mast.
                        let clear=tracks |> Array.forall(fun (_,o)->
                            obj.ReferenceEquals(o,line) || (
                                let mutable ok=true
                                for k in 1..o.Length-1 do
                                    let e=o[k]-o[k-1]
                                    let w=Math.Clamp(Vector2.Dot(p-o[k-1],e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                                    let q=o[k-1]+e*w
                                    if Vector2.DistanceSquared(p,q)<0.09f then ok<-false
                                ok))
                        // Masts keep clear of station roofs and of buildings.
                        let free=sg>0.f && clear && not(upper.Length>0 && covered p u) && houses |> Array.forall(fun f->
                            let ring=f.Parts[0]
                            abs(ring[0].X-p.X)>50.f || abs(ring[0].Y-p.Y)>50.f || (
                                not(inside ring p) && (
                                    let mutable ok=true
                                    for k in 0..ring.Length-1 do
                                        let a,b=ring[k],ring[(k+1)%ring.Length]
                                        let e=b-a
                                        let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                                        if Vector2.DistanceSquared(p,a+e*w)<0.0064f then ok<-false
                                    ok)))
                        if free && p.X>0.f && p.Y>0.f && p.X<unit && p.Y<unit then
                            let dir= -side u*sg
                            props[int Prop.Mast].Add(Spot(at p high[i],1.f,MathF.Atan2(dir.X,dir.Y),0.f,white))
    // A track that ends in a yard ends at a buffer stop.
    do
        let ends=[|for f,l in tracks do if not(isTram f || isGuided f || monorail f || upRail f) && l.Length>1 then yield struct(l[0],l[1]);yield struct(l[l.Length-1],l[l.Length-2])|]
        for struct(p,q) in ends do
            if p.X>0.6f && p.Y>0.6f && p.X<unit-0.6f && p.Y<unit-0.6f then
                let joined=
                    tracks |> Array.sumBy(fun (_,l)->
                        let mutable near=false
                        for i in 1..l.Length-1 do
                            let e=l[i]-l[i-1]
                            let w=Math.Clamp(Vector2.Dot(p-l[i-1],e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                            if Vector2.DistanceSquared(p,l[i-1]+e*w)<0.04f then near<-true
                        if near then 1 else 0)
                if joined<2 then
                    let u=norm(p-q)
                    let o=p-u*0.10f
                    for s in [-0.08f;0.08f] do
                        solid.Beam(at (o-u*0.14f+side u*s) 0.05f,at (o+side u*s) 0.17f,0.022f,0.022f,16,rgb 0x55504a)
                        solid.Box(at (o+side u*s) 0.04f,u,0.024f,0.14f,0.024f,16,rgb 0x55504a,-1)
                    solid.Box(at o 0.135f,u,0.035f,0.055f,0.30f,2,rgb 0xc9402c,-1)
                    solid.Box(at (o-u*0.02f) 0.150f,u,0.012f,0.024f,0.12f,2,rgb 0xe9e4d8,-1)
    // No street tree, lamp or pole stands on the tracks.
    if tracks.Length>0 then
        let segments=[|for f,l in tracks do if not(isTram f) then for i in 1..l.Length-1 do if l[i]<>l[i-1] then yield struct(l[i-1],l[i])|]
        let near reach (s:Spot)=
            let p=Vector2(s.P.X,s.P.Z)
            segments |> Array.exists(fun (struct(a,b))->
                p.X>min a.X b.X-reach && p.X<max a.X b.X+reach && p.Y>min a.Y b.Y-reach && p.Y<max a.Y b.Y+reach && (
                    let e=b-a
                    let w=Math.Clamp(Vector2.Dot(p-a,e)/e.LengthSquared(),0.f,1.f)
                    Vector2.DistanceSquared(p,a+e*w)<reach*reach))
        for t in trees do t.RemoveAll(fun s->near 0.55f s) |> ignore
        for k in [Prop.Lamp;Prop.Pole;Prop.Signal] do props[int k].RemoveAll(fun s->near 0.42f s) |> ignore
    // Nothing grows or stands between the beams and next to them.
    if tracks |> Array.exists(fun (f,_)->monorail f || isGuided f) then
        let near (s:Spot)=
            let p=Vector2(s.P.X,s.P.Z)
            rails.Exists(fun (struct(a,b,_))->
                let e=b-a
                let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                Vector2.DistanceSquared(p,a+e*w)<0.40f)
        for t in trees do t.RemoveAll(fun s->near s) |> ignore
        for t in props do t.RemoveAll(fun s->near s) |> ignore
    // Buildings ---------------------------------------------------------------
    let clearings=landmarks |> Array.filter(fun (_,id,_,_,_)->id<11) |> Array.map(fun (_,id,pt,s,_)->local (tx,tz) pt,(if id=9 then 1.25f else s)) |> Array.filter(fun (p,_)->p.X> -8.f && p.Z> -8.f && p.X<72.f && p.Z<72.f)
    // The cloister of the Todaiji, which the model of its hall includes, encloses gravel and lawn.
    let courts=[|for _,id,pt,_,_ in landmarks do if id=8 then let p=local (tx,tz) pt in yield Vector2(p.X,p.Z+9.5f)|]
    let traced=replaced tx tz
    // Plots of land, except on the grounds of a castle, a temple or a landmark.
    let plots,lotMap=
        Parcel.plan sheets area tx tz (fun p->
            clearings |> Array.exists(fun (q,s)->Vector2.Distance(Vector2(q.X,q.Z),p)<4.2f*s)
            || courts |> Array.exists(fun q->abs(p.X-q.X)<11.5f && abs(p.Y-q.Y)<9.f)
            || sacred |> Array.exists(fun (struct(q,_))->Vector2.DistanceSquared(q,p)<20.f*20.f))
    // The square in front of Tokyo station: pale granite between lawns, on the axis of the
    // entrance, with two double rows of zelkovas. The survey only knows that nothing is built there.
    let square=
        let p=local (tx,tz) marunouchi
        let turn=256.35f*MathF.PI/180.f
        Vector2(p.X,p.Z),Vector2(cos turn,-sin turn),Vector2(sin turn,cos turn)
    let squareSpot along out:Vector2=let c,u,w=square in c+u*(along/metre)+w*(out/metre)
    let onSquare margin (p:Vector2)=
        let c,u,w=square
        let q=p-c
        if q.LengthSquared()>400.f then false else
        let a,o=Vector2.Dot(q,u)*metre,Vector2.Dot(q,w)*metre
        a> -34.f-margin && a<6.f+margin && o>25.f-margin && o<111.f+margin
    if Vector2.DistanceSquared(squareSpot -14.f 68.f,Vector2 32.f)<4900.f then
        for iz in 0..Parcel.side-1 do
            for ix in 0..Parcel.side-1 do
                if onSquare 0.f (Vector2((float32 ix-0.5f)/8.f,(float32 iz-0.5f)/8.f)) then
                    lotMap[2*(iz*Parcel.side+ix)]<-byte(int Parcel.Use.Concrete*28+27)
                    lotMap[2*(iz*Parcel.side+ix)+1]<-255uy
    let mutable count,surveyed=0,0
    let blocks=ResizeArray<Block>()
    let overhead=
        [|for struct(a,b,h) in rails do if h>0.55f then yield struct((a+b)*0.5f,h)
          for struct(l,_,_) in chains do
            if l.Up then for i in 0..l.Points.Length-1 do if l.Lift[i]>0.6f then yield struct(l.Points[i],l.Lift[i])|]
    // Where towers stand close by, open ground is a paved square and not a plot with a cottage.
    let giants=
        [|for f in houses do
            let size=abs(Survey.area f.Parts[0])
            if size>8.f && (bulk f size (seedOf f.Parts[0]) metre).Tall>5.f then yield f.Parts[0]|]
    let core (p:Vector2)=giants |> Array.exists(fun ring->ring |> Array.exists(fun q->Vector2.DistanceSquared(p,q)<200.f))
    let low=[|for f in houses do if abs(Survey.area f.Parts[0])<4.f then yield centroid f.Parts[0]|]
    let alone (p:Vector2)=(low |> Array.sumBy(fun q->if Vector2.DistanceSquared(p,q)<36.f then 1 else 0))<9
    let core p=core p && alone p
    /// Does a wall look onto a street, with nothing built in between?
    let front (p:Vector2) (n:Vector2)=
        [|0.45f;0.8f;1.2f;1.7f|] |> Array.exists(fun d->area.Way(p+n*d))
    for f in houses do
        let size=abs(Survey.area f.Parts[0])
        let c=centroid f.Parts[0]
        let c3=at c 0.f
        if size>0.005f && not(Array.exists(fun (p,s)->V.Distance(c3,p)<3.54f*s) clearings) && not(courts |> Array.exists(fun q->abs(c.X-q.X)<10.6f && abs(c.Y-q.Y)<7.8f)) && not(Array.exists(fun p->V.Distance(c3,p)<0.23f) traced) && not(size>100.f && V.Distance(c3,local (tx,tz) marunouchi)<4.f) then
            let parts=f.Parts |> Array.map simplify |> Array.filter(fun p->p.Length>2)
            if parts.Length>0 && parts[0].Length>2 then
                let seed=seedOf f.Parts[0]
                let b=bulk f size seed metre
                if b.Known then surveyed<-surveyed+1
                // Around a temple or a castle everything unknown is a low hall under tiles.
                let hall=not b.Known && sacred |> Array.exists(fun (struct(q,_))->Vector2.DistanceSquared(q,c)<(if size<2.5f then 1600.f else 529.f))
                // Whatever carries an elevated line stays below its deck.
                let b=
                    if b.Open || b.Tall>7.f then b else
                    let ring=parts[0]
                    let reach=ring |> Array.fold(fun m v->max m (Vector2.Distance(v,c))) 0.f
                    let mutable low=infinityf
                    for struct(p,h) in overhead do
                        if Vector2.DistanceSquared(p,c)<reach*reach && inside ring p then low<-min low (h-0.26f)
                    if low<b.Tall then {b with Tall=max 0.35f low;High=false} else b
                let b=if hall then {b with High=false;Open=false;Tall=min b.Tall ((4.3f+float32(seed%4)*0.5f)/metre)} else b
                let style0=if hall then {Redtile=0.f;Old=1.f;Flat=0.f;Metal=0.f;Signs=false} else style0
                let platform=
                    if not b.Open then ValueNone else
                    let mutable near=1.7f
                    let mutable h=ValueNone
                    for p in parts[0] do
                        for struct(a,b,y) in rails do
                            let e=b-a
                            let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                            let d=Vector2.Distance(p,a+e*w)
                            if d<near then near<-d;h<-ValueSome y
                    h
                // A building across the tracks stands on stilts above the trains.
                let ring=parts[0]
                let span=
                    if b.Open || size<1.f then 0.f else
                    let reach=ring |> Array.fold(fun m v->max m (Vector2.Distance(v,c))) 0.f
                    let mutable s=0.f
                    for struct(p,q,h) in rails do
                        let m=(p+q)*0.5f
                        if h<0.4f && Vector2.DistanceSquared(m,c)<(reach+2.f)*(reach+2.f) then
                            let n=max 1 (int(Vector2.Distance(p,q)/0.5f))
                            for i in 0..n-1 do
                                if inside ring (Vector2.Lerp(p,q,(float32 i+0.5f)/float32 n)) then s<-s+Vector2.Distance(p,q)/float32 n
                    s
                let lift=if span>0.9f then 0.86f else 0.f
                let b=
                    if lift<=0.f then b
                    elif b.Known then {b with Tall=max b.Tall (lift+0.55f)}
                    else {b with Tall=lift+(if size>12.f then 0.95f else 0.55f)}
                if lift>0.f then
                    let struct(mid,u,h2)=frame ring
                    let heart=centroid ring
                    solid.Body(heart,b.Tall,ring |> Array.fold(fun m v->max m (Vector2.Distance(v,heart))) 0.f)
                    let nx,ny=int(h2.X*2.f/1.5f),int(h2.Y*2.f/1.5f)
                    for i in 0..nx do
                        for j in 0..ny do
                            let q=mid+u*((float32 i/float32(max 1 nx)*2.f-1.f)*(h2.X-0.18f))+side u*((float32 j/float32(max 1 ny)*2.f-1.f)*(h2.Y-0.18f))
                            if inside ring q then
                                let clear=
                                    rails |> Seq.forall(fun (struct(p,r,_))->
                                        let e=r-p
                                        let w=Math.Clamp(Vector2.Dot(q-p,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                                        Vector2.DistanceSquared(q,p+e*w)>0.15f)
                                if clear then solid.Box(at q 0.f,u,0.15f,lift-0.05f,0.15f,2,rgb 0x9a968c,-1)
                    solid.Loose()
                let central=not b.High && b.Tall<1.7f && size<9.f && not hall && core c && sacred |> Array.forall(fun (struct(q,_))->Vector2.DistanceSquared(q,c)>45.f*45.f)
                let b=if central && not b.Known then {b with Tall=min b.Tall 0.62f} else b
                let struct(_,_,extent)=frame parts[0]
                let square=size/max 1e-3f (4.f*extent.X*extent.Y)
                // Slivers of an outline are screens and annexes, not towers.
                let b=
                    let deep=size/max 1e-3f (2.f*max extent.X extent.Y)*metre
                    if not b.Open && lift<=0.f && b.Tall*metre>11.f && (deep<3.f || deep<5.5f && not b.Known) then {b with Tall=9.f/metre} else b
                let wet=not b.Open && lift<=0.f && lakes.Length>0 && afloat c && float32(parts[0] |> Array.filter afloat |> Array.length)>0.7f*float32 parts[0].Length
                let learned=not b.Open && lift<=0.f && size>3.f && schools |> Array.exists(fun p->Vector2.DistanceSquared(p,c)<9.f*9.f)
                let round=
                    size*metre*metre>4500.f && parts[0].Length>=10 && not b.Open && lift<=0.f &&
                    // A round block between office towers is one of them; halls and arenas have grounds.
                    (area.Tall c<3.6f || (let r=sqrt size*0.6f+2.f in [|0..11|] |> Array.exists(fun i->let a=float32 i*MathF.PI/6.f in area.Park(c+Vector2(cos a,sin a)*r)>0.4f))) &&
                    (let l=lengths (Array.append parts[0] [|parts[0].[0]|])
                     4.f*MathF.PI*size/(l[l.Length-1]*l[l.Length-1])>0.80f)
                let b=if learned && not b.Known then {b with Tall=(3.5f*(3.f+float32(seed%2))+1.f)/metre;High=true} else b
                let b=
                    let x,y=float tx+float c.X/64.,float tz+float c.Y/64.
                    match lows |> Array.tryFind(fun (struct(x0,y0,x1,y1,_))->x>x0 && x<x1 && y>y0 && y<y1) with
                    | Some(struct(_,_,_,_,tall))->{b with Tall=min b.Tall tall}
                    | None->b
                if wet && extent.X*metre>18.f && extent.X>3.f*extent.Y then vessel solid parts[0] seed metre
                elif round then arena solid parts[0] (Math.Clamp(b.Tall,1.5f,3.4f)) seed metre
                elif learned && square>0.86f && extent.X<2.1f*extent.Y && size*metre*metre<1500.f && size*metre*metre>380.f then gym solid parts[0] seed metre
                else
                    if wet then jetty solid parts[0]
                    let suit=
                        let x,y=float tx+float c.X/64.,float tz+float c.Y/64.
                        match suits |> Array.tryFind(fun (struct(x0,y0,x1,y1,tall,_))->x>x0 && x<x1 && y>y0 && y<y1 && b.Tall>tall) with
                        | Some(struct(_,_,_,_,_,s))->ValueSome s
                        | None->ValueNone
                    let mutable stage=ValueNone
                    for p in stages do
                        let q=local (tx,tz) p
                        if Vector2.Distance(Vector2(q.X,q.Z),c)<14.f then stage<-ValueSome(Vector2(q.X,q.Z))
                    erect solid f parts size seed b {Region=style0;Metre=metre;Dense=area.Dense c;Core=central;School=learned;Suit=suit;Stage=stage;Front=(if learned then (fun _ _->false) else front)} platform lift
                let c=centroid parts[0]
                blocks.Add {Centre=c;Radius=parts[0] |> Array.fold(fun m v->max m (Vector2.Distance(v,c))) 0.f
                            Top=(if b.Open then 1.2f else b.Tall+0.25f);Ring=parts[0];Roof=b.Open}
                count<-count+1
    // Walls, hedges and fences between the plots --------------------------------
    let F=512
    let grain=unit/float32 F
    let taken=Array.zeroCreate<byte>(F*F)      // 1 building or water, 2 road or rail, 3 wall
    let cover (value:byte) (parts:Vector2[][])=
        let mutable lo,hi=infinityf,-infinityf
        for p in parts do for v in p do lo<-min lo v.Y;hi<-max hi v.Y
        let xs=ResizeArray<float32>()
        for iz in max 0 (int(lo/grain-0.5f))..min (F-1) (int(hi/grain+0.5f)) do
            let z=(float32 iz+0.5f)*grain
            xs.Clear()
            for p in parts do
                let mutable a=p[p.Length-1]
                for b in p do
                    if (a.Y>z)<>(b.Y>z) then xs.Add(a.X+(b.X-a.X)*(z-a.Y)/(b.Y-a.Y))
                    a<-b
            xs.Sort()
            for k in 0..xs.Count/2-1 do
                for ix in max 0 (int(ceil(xs[2*k]/grain-0.5f)))..min (F-1) (int(floor(xs[2*k+1]/grain-0.5f))) do taken[iz*F+ix]<-value
    let sweep (value:byte) (line:Vector2[]) (radius:float32)=
        for i in 1..line.Length-1 do
            let a,b=line[i-1],line[i]
            let d=b-a
            let len2=max 1e-6f (d.LengthSquared())
            for iz in max 0 (int((min a.Y b.Y-radius)/grain))..min (F-1) (int((max a.Y b.Y+radius)/grain)) do
                for ix in max 0 (int((min a.X b.X-radius)/grain))..min (F-1) (int((max a.X b.X+radius)/grain)) do
                    let q=Vector2((float32 ix+0.5f)*grain,(float32 iz+0.5f)*grain)
                    let t=Math.Clamp(Vector2.Dot(q-a,d)/len2,0.f,1.f)
                    if Vector2.DistanceSquared(q,a+d*t)<radius*radius then taken[iz*F+ix]<-value
    for f in houses do if f.Parts[0].Length>2 then cover 1uy f.Parts
    if lakes.Length>0 then cover 1uy lakes
    for struct(l,_,_) in chains do if not l.Up then sweep 2uy l.Points ((if l.Foot then carriage l else l.Wide*0.5f)+0.04f)
    for struct(a,b,h) in rails do if h<0.4f then sweep 2uy [|a;b|] 0.5f
    let state (p:Vector2)=
        let x,z=int(floor(p.X/grain)),int(floor(p.Y/grain))
        if x<0 || z<0 || x>=F || z>=F then 1uy else taken[z*F+x]
    if houses.Length>0 then
        for lot in plots do
            let c=lot.Centre
            let roll=chance lot.Seed
            if lot.Homes>0 && lot.Size>0.28f && lot.Size<4.2f && not lot.High && lot.Use<>Parcel.Use.Natural
               && c.X>=0.f && c.Y>=0.f && c.X<unit && c.Y<unit && roll 61<0.86f && area.Pier c<0.3f && not(core c) then
                let u,w,h=lot.Axis,side lot.Axis,lot.Half-Vector2 0.03f
                let style=roll 62
                let sides=[|struct(u,w,h.X,h.Y);struct(-u,w,h.X,h.Y);struct(w,u,h.Y,h.X);struct(-w,u,h.Y,h.X)|]
                // One side in four stays open towards the street: that is where the car stands.
                let onStreet=sides |> Array.map(fun (struct(n,_,d,_))->state(c+n*(d+0.16f))=2uy || state(c+n*(d+0.34f))=2uy)
                let first=
                    let start=int(roll 63*3.99f)
                    [|0..3|] |> Array.map(fun i->(i+start)%4) |> Array.tryFind(fun i->onStreet[i]) |> Option.defaultValue start
                for i in 0..3 do
                    let struct(n,t,d,half)=sides[i]
                    if i<>first || style<0.25f then
                        let line s=c+n*d+t*s
                        let k=max 2 (int(half*2.f/0.11f))
                        let step=2.f*half/float32 k
                        let gate=half*(roll (64+i)-0.5f)
                        let mutable start=nanf
                        let close (e:float32)=
                            if not(Single.IsNaN start) && e-start>0.16f then
                                let a,b=line start,line e
                                let m=(a+b)*0.5f
                                let len=e-start
                                if style<0.46f then
                                    let grey=[|0xa7a49b;0x96938b;0xb5b0a4;0x8c8479;0xb4ae9f|][lot.Seed%5]
                                    solid.Box(at m 0.f,t,len,0.13f+0.07f*roll 68,0.024f,8,withSeed (rgb grey) 0.55f,2)
                                elif style<0.80f then solid.Box(at (m-n*0.03f) 0.f,t,len,0.13f+0.09f*roll 68,0.075f,20,rgb 0x3c4a26,-1)
                                else
                                    solid.Box(at m 0.f,t,len,0.055f,0.024f,2,rgb 0xa39f95,-1)
                                    solid.Box(at m 0.125f,t,len,0.012f,0.012f,16,rgb 0x5d6467,-1)
                                    solid.Box(at m 0.085f,t,len,0.008f,0.010f,16,rgb 0x5d6467,-1)
                                sweep 3uy [|a;b|] 0.10f
                            start<-nanf
                        for q in 0..k do
                            let s= -half+step*float32 q
                            let good=q<k && state(line(s+step*0.5f))=0uy && not(onStreet[i] && abs(s-gate)<0.24f)
                            if good && Single.IsNaN start then start<-s
                            elif not good then close s
                    elif lot.Use<>Parcel.Use.Garden && roll 69<0.72f then
                        // The family car, parked along the open side.
                        let free q=state q=0uy
                        let q=c+n*(d-0.15f)+t*((roll 70-0.5f)*(half-0.4f))
                        if half>0.45f && Seq.forall free [q;q+t*0.27f;q-t*0.27f;q-n*0.13f;q-n*0.13f+t*0.27f;q-n*0.13f-t*0.27f] then
                            props[int(if roll 71<0.45f then Prop.Van else Prop.Sedan)].Add(Spot(at q 0.f,1.f,MathF.Atan2(t.X,t.Y)+(if roll 72<0.5f then 0.f else MathF.PI),0.f,paints[int(roll 73*float32(paints.Length-1)+0.5f)]))
                            sweep 3uy [|q-t*0.2f;q+t*0.2f|] 0.14f
    // Farmhouses on the plain of Izumo shelter behind clipped pines to the west and north,
    // those of Tonami stand in groves of cedar.
    let lon=float tx/65536.*360.-180.
    let lat=Math.Atan(Math.Sinh(Math.PI*(1.-2.*float tz/65536.)))*180./Math.PI
    let izumo=lon>132.64 && lon<132.96 && lat>35.31 && lat<35.46
    let tonami=lon>136.84 && lon<137.03 && lat>36.54 && lat<36.73
    if (izumo || tonami) && houses.Length>0 then
        for lot in plots do
            let c=lot.Centre
            if lot.Homes>0 && not lot.High && lot.Size>0.55f && lot.Size<7.f && c.X>=0.f && c.Y>=0.f && c.X<unit && c.Y<unit && area.Dense c<0.15f && chance lot.Seed 81<0.88f then
                let sides=[|struct(lot.Axis,lot.Half.X,lot.Half.Y);struct(-lot.Axis,lot.Half.X,lot.Half.Y);struct(side lot.Axis,lot.Half.Y,lot.Half.X);struct(-(side lot.Axis),lot.Half.Y,lot.Half.X)|]
                for struct(n,d,half) in sides do
                    if n.X< -0.6f || n.Y< -0.6f || (tonami && n.Y>0.6f) then
                        let t=side n
                        let mutable start=nanf
                        let k=max 2 (int(half*2.f/0.2f))
                        let step=2.f*half/float32 k
                        for q in 0..k do
                            let s= -half+step*float32 q
                            let p=c+n*(d-0.12f)+t*(s+step*0.5f)
                            let good=q<k && state p=0uy && state(p+n*0.15f)=0uy && state(p-n*0.15f)=0uy
                            if tonami then
                                if good && q%2=0 then
                                    let k=seedAt p 82
                                    trees[2].Add(Spot(at p -0.05f,0.72f+0.4f*k,k*6.28f,k,dim (rgb 0x2c3a24) (0.9f+0.2f*k)))
                            elif good && Single.IsNaN start then start<-s
                            elif not good then
                                if not(Single.IsNaN start) && s-start>0.5f then
                                    let m=c+n*(d-0.12f)+t*((start+s)*0.5f)
                                    let tall=0.86f+0.34f*chance lot.Seed 83
                                    solid.Box(at m 0.16f,t,s-start,tall,0.24f,20,rgb 0x2f3d22,-1)
                                    // Trunks show below the clipped foliage.
                                    for j in 0..int((s-start)/0.45f) do
                                        solid.Box(at (c+n*(d-0.12f)+t*(start+0.12f+0.45f*float32 j)) 0.f,t,0.035f,0.18f,0.035f,2,rgb 0x5c4a3a,-1)
                                    sweep 3uy [|c+n*(d-0.12f)+t*start;c+n*(d-0.12f)+t*s|] 0.14f
                                start<-nanf
    // Planting ----------------------------------------------------------------
    let keep=landmarks |> Array.map(fun (_,id,pt,s,_)->let p=local (tx,tz) pt in Vector2(p.X,p.Z),(if id>=11 then 4.9f elif id=8 then 5.6f elif id=9 then 6.4f elif id=6 then 6.3f else 4.2f*s))
    let offRail (p:Vector2) gap=
        let mutable ok=true
        for struct(a,b,_) in rails do
            if ok && abs(p.X-a.X)<gap+5.f && abs(p.Y-a.Y)<gap+5.f then
                let e=b-a
                let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                if Vector2.DistanceSquared(p,a+e*w)<gap*gap then ok<-false
        ok
    let spare (p:Vector2)=
        keep |> Array.forall(fun (q,r)->Vector2.DistanceSquared(p,q)>r*r)
        && courts |> Array.forall(fun q->
            let x,z=abs(p.X-q.X),abs(p.Y-q.Y)
            x>10.9f || z>8.2f || (x>4.6f && x<7.4f && z<5.2f && seedAt p 49<0.10f))
        && offRail p 1.05f
        && not(onSquare 1.5f p)
    let green=[|0x3b4528;0x343f25;0x444b2d;0x303c27;0x4b5030;0x39462f|]
    let tintOf (p:Vector2) (mark:Mark)=
        let k=seedAt p 41
        let c=
            match mark with
            | Mark.Conifer->[|0x2a3a22;0x263520;0x314024|][int(k*2.99f)]
            | Mark.Bamboo->[|0x3f4a2b;0x394427;0x465130|][int(k*2.99f)]
            | _->green[int(k*5.99f)]
        dim (rgb c) (0.86f+0.28f*seedAt p 42)
    let scatter step salt (rule:Vector2->float32->unit)=
        let n=int(unit/step)
        for i in 0..n-1 do
            for j in 0..n-1 do
                let q=Vector2((float32 i+0.5f)*step,(float32 j+0.5f)*step)
                let p=q+Vector2(seedAt q salt-0.5f,seedAt q (salt+1)-0.5f)*step*0.9f
                rule p (seedAt q (salt+2))
    // A school has its yard: the largest free rectangle on its grounds, sanded and marked out.
    let yards=ResizeArray<struct(Vector2*Vector2*Vector2)>()
    for mark in schools do
        if mark.X>=0.f && mark.Y>=0.f && mark.X<unit && mark.Y<unit then
            let mutable best=0.f
            let mutable found=struct(Vector2.Zero,Vector2.UnitX,Vector2.Zero)
            // It lies square to the school house, or else to the streets.
            let mutable main,size=area.Axis,3.f
            for f in houses do
                let struct(c,u,h)=frame f.Parts[0]
                let s=4.f*h.X*h.Y
                if s>size && Vector2.Distance(c,mark)<11.f then main<-u;size<-s
            for u in [|main;side main;area.Axis;side area.Axis|] do
                let w=side u
                for ix in -15..15 do
                    for iz in -15..15 do
                        let c=mark+Vector2(float32 ix,float32 iz)*0.9f
                        let room=area.Room c
                        if room>2.2f && area.Soil c>0.45f && c.X> -14.f && c.Y> -14.f && c.X<78.f && c.Y<78.f then
                            for a,b in [|8.2f,5.4f;7.4f,4.8f;6.4f,4.4f;5.6f,3.8f;4.8f,3.3f;4.0f,2.8f;3.2f,2.3f|] do
                                if a*b>best && room>b then
                                    let mutable free=true
                                    let nx,nz=int(ceil(a/0.45f)),int(ceil(b/0.45f))
                                    let mutable i=0
                                    while free && i<=nx do
                                        let x=a*(2.f*float32 i/float32 nx-1.f)
                                        for j in 0..nz do
                                            let q=c+u*x+w*(b*(2.f*float32 j/float32 nz-1.f))
                                            if free && (area.Room q<0.42f || area.Soil q<0.12f || q.X< -15.f || q.Y< -15.f || q.X>79.f || q.Y>79.f) then free<-false
                                        i<-i+1
                                    if free then best<-a*b;found<-struct(c,u,Vector2(a,b))
            if best>0.f && yards |> Seq.forall(fun (struct(c,_,h))->let struct(q,_,k)=found in Vector2.Distance(c,q)>h.X+k.X) then
                yards.Add found
                let struct(c,u,h)=found
                let w=side u
                let m x z=Vector2(x*metre,z*metre)
                let a,b=h.X,h.Y
                let p x z=at (c+u*x+w*z) 0.008f
                solid.Quad(p -a -b,p -a b,p a b,p a -b,25,withSeed (rgb 0x95876d) (seedAt c 77),m -a -b,m -a b,m a b,m a -b,Vector4(a*metre,b*metre,0.f,0.f))
                // Goals at both ends of the field.
                for s in [-1.f;1.f] do
                    let g x z=c+u*(s*(a-x))+w*z
                    let white=rgb 0xd9d8d2
                    let bar (q0:Vector2) (q1:Vector2) y0 y1=fence solid [|q0;q1|] [|0.f;0.f|] 0.f y0 y1 2 white
                    let near,back,wide,tall=1.05f,0.86f,0.32f,0.27f
                    bar (g near -wide) (g near wide) (tall-0.018f) tall
                    bar (g back -wide) (g back wide) 0.008f 0.026f
                    for z in [-wide;wide] do
                        bar (g near (z-0.009f)) (g near (z+0.009f)) 0.f tall
                        bar (g (near-0.09f) z) (g near z) (tall-0.018f) tall
                        bar (g back z) (g near z) 0.008f 0.026f
                        bar (g (back-0.01f) z) (g (back+0.01f) z) 0.f 0.03f
    let spare p=
        spare p && baths |> Array.forall(fun (struct(c,u,h))->
            let q:Vector2=p-c
            abs(Vector2.Dot(q,u))>h.X+0.75f || abs(Vector2.Dot(q,side u))>h.Y+0.70f)
        && yards |> Seq.forall(fun (struct(c,u,h))->
            let q:Vector2=p-c
            abs(Vector2.Dot(q,u))>h.X+0.25f || abs(Vector2.Dot(q,side u))>h.Y+0.25f)
    for row in [-31.f;-23.f;-5.f;3.f] do
        for i in 0..8 do
            let p=squareSpot row (31.f+9.4f*float32 i)
            if p.X>0.f && p.Y>0.f && p.X<unit && p.Y<unit && area.Surface p=0 then
                let k=seedAt p 45
                trees[8].Add(Spot(at p 0.f,0.62f+0.16f*k,k*6.28f,k,tintOf p Mark.Broadleaf))
    scatter 1.22f 51 (fun p dice->
        let w=area.Wood p
        if dice<w*1.15f-0.12f && area.Room p>0.42f && spare p then
            let kind=area.Kind p
            let k=seedAt p 44
            let species=match kind with Mark.Conifer->(if k<0.72f then 2 else 5) | Mark.Bamboo->6 | _->5
            let size=if species=2 then 1.15f+0.5f*k elif species=6 then 1.2f+0.3f*k else 0.80f+0.42f*k
            trees[species].Add(Spot(at p -0.08f,size,k*6.28f,k,tintOf p kind))
            if species=2 then
                let q=p+Vector2(cos(k*20.f),sin(k*20.f))*0.62f
                if area.Room q>0.35f then trees[2].Add(Spot(at q -0.08f,size*(0.8f+0.3f*dice),k*3.f,dice,tintOf q kind)))
    scatter 0.92f 61 (fun p dice->
        let g=area.Park p
        // The court in front of a great hall stays open.
        if g>0.2f && sacred |> Array.forall(fun (struct(q,_))->Vector2.DistanceSquared(p,q)>81.f) && area.Wood p<0.4f && dice<g*0.40f && area.Room p>0.22f && area.Soil p<0.75f && spare p then
            let k=seedAt p 45
            let pine=seedAt p 46<0.14f
            trees[if pine then 3 elif k<0.22f then 4 else 0].Add(Spot(at p 0.f,(if k<0.22f then 0.42f+0.3f*dice else 0.66f+0.42f*k),k*6.28f,k,tintOf p Mark.Broadleaf)))
    scatter 0.74f 71 (fun p dice->
        // Gardens, hedgerows and odd corners.
        let room=area.Room p
        let town=area.Dense p
        if area.Park p<0.2f && area.Wood p<0.35f && room>0.10f && area.Soil p<0.3f && spare p then
            let bank=area.ToWater p
            let chance=
                if area.Pier p>0.35f || area.Crop p>0.15f then 0.f
                elif bank>0.18f && bank<0.60f then 0.20f
                elif town>0.02f then 0.11f*(1.f-town)+0.02f
                // In open country trees keep company; a few stand alone.
                elif seedAt (Vector2(floor(p.X/5.f)*5.f+1.f,floor(p.Y/5.f)*5.f+1.f)) 49<0.10f then 0.24f
                else 0.0025f
            // In a plot the planting follows its use and keeps to its edges.
            let chance=
                let code x z=lotMap[2*(Math.Clamp(int((p.Y+z)*8.f)+1,0,Parcel.side-1)*Parcel.side+Math.Clamp(int((p.X+x)*8.f)+1,0,Parcel.side-1))]
                let own=code 0.f 0.f
                if own<28uy || chance=0.f then chance else
                let edge=code 0.32f 0.f<>own || code -0.32f 0.f<>own || code 0.f 0.32f<>own || code 0.f -0.32f<>own || room<0.45f
                match enum<Parcel.Use>(int own/28) with
                | Parcel.Use.Garden->if edge then 0.50f else 0.10f
                | Parcel.Use.Vacant->if edge then 0.12f else 0.015f
                | Parcel.Use.Plaza->if edge then 0.f else 0.13f
                | Parcel.Use.Concrete | Parcel.Use.Gravel->if edge then 0.09f else 0.f
                | _->0.f
            let chance=if chance>0.f && bank>0.18f && bank<0.60f && town<0.02f then (if seedAt (Vector2(floor(p.X/6.f)*6.f+1.f,floor(p.Y/6.f)*6.f+1.f)) 52<0.45f then 0.34f else 0.03f) else chance
            if dice<chance then
                let k=seedAt p 47
                let small=room<0.34f || k<0.35f
                let kind=if small then 4 elif seedAt p 48<0.12f then 3 else 0
                let size=if small then 0.22f+0.24f*k else min (room*1.35f) (0.42f+0.42f*k)
                trees[kind].Add(Spot(at p 0.f,size,k*6.28f,k,tintOf p Mark.Broadleaf)))
    // Swimming pools: a raised deck, a basin of blue tiles, starting blocks, a mesh fence.
    for struct(c,u,h) in baths do
        let w=side u
        let deck,wet=0.105f,0.085f
        let p x z y=at (c+u*x+w*z) y
        let slab x0 x1 z0 z1 y code col=solid.Quad(p x0 z0 y,p x0 z1 y,p x1 z1 y,p x1 z0 y,code,col)
        let a,b=h.X,h.Y
        let A,B=a+0.40f,b+0.32f
        let concrete,wall=rgb 0xb9b4a6,rgb 0xa49f92
        for x0,x1,z0,z1 in [-A,-a,-B,B;a,A,-B,B;-a,a,-B,-b;-a,a,b,B] do slab x0 x1 z0 z1 deck 2 concrete
        for (x0,z0),(x1,z1) in [(-A,B),(A,B);(A,B),(A,-B);(A,-B),(-A,-B);(-A,-B),(-A,B)] do solid.Quad(p x0 z0 0.f,p x1 z1 0.f,p x1 z1 deck,p x0 z0 deck,2,wall)
        for (x0,z0),(x1,z1) in [(a,b),(-a,b);(a,-b),(a,b);(-a,-b),(a,-b);(-a,b),(-a,-b)] do solid.Quad(p x0 z0 (wet-0.02f),p x1 z1 (wet-0.02f),p x1 z1 deck,p x0 z0 deck,2,rgb 0xc9d2d2)
        let m x z=Vector2(x*metre,z*metre)
        solid.Quad(p -a -b wet,p -a b wet,p a b wet,p a -b wet,24,rgb 0x3a7f92,m -a -b,m -a b,m a b,m a -b,Vector4(a*metre,b*metre,0.f,0.f))
        let lanes=max 3 (int(2.f*b*metre/2.1f))
        for i in 0..lanes-1 do
            let z=b*(2.f*(float32 i+0.5f)/float32 lanes-1.f)
            for s in [-1.f;1.f] do
                let x=s*(a+0.055f)
                let x0,x1,z0,z1=x-0.03f,x+0.03f,z-0.032f,z+0.032f
                let top=deck+0.055f
                slab x0 x1 z0 z1 top 2 (rgb 0xd6d6d0)
                for (x0,z0),(x1,z1) in [(x0,z1),(x1,z1);(x1,z1),(x1,z0);(x1,z0),(x0,z0);(x0,z0),(x0,z1)] do solid.Quad(p x0 z0 deck,p x1 z1 deck,p x1 z1 top,p x0 z0 top,2,rgb 0xc4c4be)
        let ring=[|c-u*A-w*B;c+u*A-w*B;c+u*A+w*B;c-u*A+w*B;c-u*A-w*B|]
        let flat=Array.zeroCreate<float32> 5
        for y in [0.19f;0.27f] do fence solid ring flat 0.f (deck+y-0.008f) (deck+y) 2 (rgb 0x8d9a94)
        for i in 0..3 do
            let q0,q1=ring[i],ring[i+1]
            let n=max 2 (int(Vector2.Distance(q0,q1)/0.26f))
            for k in 0..n-1 do
                let q=Vector2.Lerp(q0,q1,float32 k/float32 n)
                let e=norm(q1-q0)*0.006f
                fence solid [|q-e;q+e|] [|0.f;0.f|] 0.f deck (deck+0.27f) 2 (rgb 0x8d9a94)
    // Gravel between the houses is let by the month, or somebody keeps his materials on it.
    for lot in plots do
        let c0=lot.Centre
        if lot.Homes=0 && (lot.Use=Parcel.Use.Gravel || lot.Use=Parcel.Use.Vacant) && c0.X>=0.f && c0.Y>=0.f && c0.X<unit && c0.Y<unit && lot.Half.X>0.62f && lot.Half.Y>0.62f && spare c0 then
            let u,h=if lot.Half.X>=lot.Half.Y then lot.Axis,lot.Half else side lot.Axis,Vector2(lot.Half.Y,lot.Half.X)
            let w=side u
            let roll=chance lot.Seed
            let p x z=c0+u*x+w*z
            let clear (q:Vector2) r=
                state q=0uy && state(q+u*r)=0uy && state(q-u*r)=0uy && state(q+w*r)=0uy && state(q-w*r)=0uy
            let gravel=lot.Use=Parcel.Use.Gravel
            if gravel && roll 101<0.52f then
                // Bays marked by a rope pegged to the ground.
                // They back onto whatever ends the gravel.
                let ends (s:float32)=
                    [-0.6f;0.f;0.6f] |> List.sumBy(fun x->
                        let q=p (x*h.X) (s*(h.Y+0.30f))
                        if state q=1uy || state q=3uy || (state q=0uy && Parcel.useAt lotMap q<>lot.Use) then 1 else 0)
                let back=(if ends 1.f>=ends -1.f then 1.f else -1.f)
                let held=ends back>=2
                let n=if held then int((h.X-0.12f)*2.f/0.36f) else -1
                let full=0.30f+0.45f*roll 103
                for i in 0..n do
                    let x=(float32 i-float32 n*0.5f)*0.36f
                    let a,b=p x (back*(h.Y-0.08f)),p x (back*(h.Y-0.68f))
                    if state a=0uy && state b=0uy then
                        solid.Box(at ((a+b)*0.5f) 0.004f,w,0.60f,0.006f,0.012f,2,rgb 0xc7b46a,-1)
                    if i<n then
                        let q=p (x+0.18f) (back*(h.Y-0.36f))
                        let dice=seedAt q 104
                        if dice<full && clear q 0.16f then
                            props[int(if dice<full*0.5f then Prop.Van else Prop.Sedan)].Add(Spot(at q 0.f,1.f,MathF.Atan2(w.X,w.Y)+(if seedAt q 105<0.6f then 0.f else MathF.PI)+(dice-0.3f)*0.08f,0.f,paints[int(seedAt q 106*float32(paints.Length-1)+0.5f)]))
            elif roll 101<(if gravel then 0.80f else 0.42f) then
                // A builder's yard: a hut, stacked pipes and timber, a heap of sand and a small truck.
                let hut=p (-(h.X-0.50f)) (h.Y-0.30f)
                if h.X>0.9f && clear hut 0.36f then
                    let tone=[|0xd9d6cb;0xc3cdd0;0xb9c4ad|][int(roll 107*2.99f)]
                    solid.Box(at hut 0.02f,u,0.70f,0.32f,0.30f,3,withSeed (rgb tone) 0.35f,-1)
                    solid.Box(at hut 0.34f,u,0.74f,0.018f,0.34f,2,rgb 0x9aa3a4,-1)
                let rows=min 5 (int(h.X/0.55f))
                for i in 0..rows do
                    let q=p (h.X-0.42f-0.62f*float32 i) (-(h.Y-0.26f))
                    let dice=seedAt q 108
                    if clear q 0.22f then
                        if dice<0.34f then
                            for j in 0..2 do
                                for k in 0..2-j do solid.Box(at (q+w*(0.052f*(float32 k-float32(2-j)*0.5f))) (0.012f+0.046f*float32 j),u,0.50f,0.040f,0.040f,16,rgb 0x8d9698,-1)
                        elif dice<0.62f then
                            solid.Box(at q 0.018f,u,0.46f,0.075f+0.06f*seedAt q 109,0.16f,2,rgb 0xa98a5c,-1)
                            for s in [-0.15f;0.15f] do solid.Box(at (q+u*s) 0.f,w,0.18f,0.018f,0.02f,2,rgb 0x6d5a40,-1)
                        elif dice<0.80f then
                            solid.Box(at q 0.f,u,0.30f,0.13f,0.24f,2,rgb 0x3f6fa0,-1)
                            solid.Box(at q 0.13f,u,0.28f,0.012f,0.22f,2,rgb 0x35608c,-1)
                let q=p (0.10f*h.X) (0.15f*h.Y)
                if roll 110<0.7f && clear q 0.34f then props[int Prop.Truck].Add(Spot(at q 0.f,0.9f,MathF.Atan2(u.X,u.Y)+0.12f*(roll 111-0.5f),0.f,paints[int(roll 112*float32(paints.Length-1)+0.5f)]))
            elif not gravel then
                // To let: low stakes with a rope round the lot, and shrubs that have come up by themselves.
                for s in [-1.f;1.f] do
                    let n=max 1 (int(2.f*h.X/0.42f))
                    for i in 0..n do
                        let q=p (h.X*(2.f*float32 i/float32 n-1.f)) (s*(h.Y-0.03f))
                        if state q=0uy then
                            solid.Box(at q 0.f,u,0.014f,0.10f,0.014f,2,rgb 0xb9a37c,-1)
                            let r=p (h.X*(2.f*(float32 i+1.f)/float32 n-1.f)) (s*(h.Y-0.03f))
                            if i<n && state r=0uy then solid.Span(at q 0.088f,at r 0.088f,0.012f,2,0.004f,rgb 0xc9b98a)
                for i in 0..3 do
                    let q=p ((roll(113+i)*1.7f-0.85f)*h.X) ((roll(117+i)*1.7f-0.85f)*h.Y)
                    if clear q 0.12f then trees[0].Add(Spot(at q -0.03f,0.16f+0.12f*roll(121+i),roll(125+i)*6.28f,roll(113+i),dim (rgb 0x4a5228) (0.9f+0.3f*roll(117+i))))
    // Car parks, with cars in some of the bays.
    for lot in plots do
        let c0=lot.Centre
        if lot.Use=Parcel.Use.Parking && c0.X>=0.f && c0.Y>=0.f && c0.X<unit && c0.Y<unit && lot.Half.X>0.5f && lot.Half.Y>0.5f && spare c0 then
            // The bays stand in rows across the longer side.
            let u,w,h=if lot.Half.X>=lot.Half.Y then lot.Axis,side lot.Axis,lot.Half else side lot.Axis,-lot.Axis,Vector2(lot.Half.Y,lot.Half.X)
            let a,b=h.X-0.10f,h.Y-0.06f
            let roll=chance lot.Seed
            let turn=MathF.Atan2(w.X,w.Y)
            let span,wide=2.f*b*metre,2.f*a*metre
            let full=0.25f+0.6f*roll 83
            // One row where there is room for no more; two along the edges; further pairs in the middle.
            let rows=
                if span<10.5f then [(if roll 84<0.5f then 0.f else span-5.f)]
                elif span<27.f then [0.f;span-5.f]
                else
                    let n=int((span-16.f)/16.f)
                    let gap=(span-10.f-10.f*float32 n)/float32(n+1)
                    0.f::(span-5.f)::[for i in 0..n-1 do yield! (let z=5.f+gap+(10.f+gap)*float32 i in [z;z+5.f])]
            for z0 in rows do
                let n=int(wide/2.5f)
                let start=(wide-2.5f*float32 n)*0.5f
                for i in 0..n-1 do
                    let x=start+2.5f*(float32 i+0.5f)
                    let p mx mz=c0+u*(mx/metre-a)+w*(mz/metre-b)
                    let q=p x (z0+2.5f)
                    if state (p (x-1.f) (z0+0.4f))=0uy && state (p (x+1.f) (z0+0.4f))=0uy && state (p (x-1.f) (z0+4.6f))=0uy && state (p (x+1.f) (z0+4.6f))=0uy then
                        // Painted lines between the bays.
                        for s in [-1.25f;1.25f] do
                            let l0,l1=x+s-0.07f,x+s+0.07f
                            solid.Quad(at (p l0 (z0+0.2f)) 0.0085f,at (p l0 (z0+4.8f)) 0.0085f,at (p l1 (z0+4.8f)) 0.0085f,at (p l1 (z0+0.2f)) 0.0085f,2,withSeed (rgb 0xc9c9c4) 0.5f)
                        let dice=seedAt q 84
                        if dice<full then
                            let kind=if dice<full*0.42f then Prop.Van else Prop.Sedan
                            props[int kind].Add(Spot(at q 0.f,1.f,turn+(if seedAt q 85<0.5f then 0.f else MathF.PI)+(dice-0.3f)*0.05f,0.f,paints[int(seedAt q 86*float32(paints.Length-1)+0.5f)]))
    // Boats moor along town quays.
    if lakes.Length>0 then
        scatter 1.7f 91 (fun p dice->
            if area.Surface p>0 && area.ToWater p<0.f+0.75f && area.ToWater p>0.22f && dice<0.09f && area.Dense p>0.03f then
                props[int Prop.Boat].Add(Spot(at p (level+0.01f),0.8f+0.4f*seedAt p 92,seedAt p 93*6.28f,0.f,white)))
    ignore forum;ignore tau
    let total=timer.Elapsed.TotalMilliseconds
    let mean=
        let sum (a:byte[]) k=
            let mutable n=0.f
            for i in k..16..a.Length-1 do n<-n+float32 a[i]
            n/(255.f*float32 a.Length/16.f)
        let farm,wood=sum area.Cover 0+sum area.Cover 1,sum area.Cover 2
        let dry=min 1.f (sum area.Relief 0+sum area.Relief 1+sum area.Relief 2+farm+wood)
        Vector4(min 1.f (float32 count/(230.f*max 0.15f dry)),farm/max 0.15f dry,wood/max 0.15f dry,dry)
    let shore=
        // Eight samples a side. The distance to the shore is zero on dry land in the mask of the sheet.
        [|for side in 0..3 do
            for i in 0..7 do
                let a=float32 i*8.f+4.f
                let p=match side with 0->Vector2(a,0.4f) | 1->Vector2(a,63.6f) | 2->Vector2(0.4f,a) | _->Vector2(63.6f,a)
                yield if afloat p then 255uy else 0uy|]
    // Nor through a deck, and no post pierces one from below.
    do
        let decks=
            [|for struct(l,_,_) in chains do
                if l.Up then
                    let half=(if l.Foot then carriage l else l.Wide*0.5f)+0.05f
                    for i in 1..l.Points.Length-1 do yield struct(l.Points[i-1],l.Points[i],min l.Lift[i-1] l.Lift[i],half)
              for struct(a,b,h) in rails do if h>0.35f then yield struct(a,b,h,0.34f)|]
        if decks.Length>0 then
            let strikes high wide (s:Spot)=
                let p=Vector2(s.P.X,s.P.Z)
                decks |> Array.exists(fun (struct(a,b,h,half))->
                    h-0.20f<s.P.Y+high*s.Scale && (
                        let reach=half+wide*s.Scale
                        p.X>min a.X b.X-reach && p.X<max a.X b.X+reach && p.Y>min a.Y b.Y-reach && p.Y<max a.Y b.Y+reach && (
                            let e=b-a
                            let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                            Vector2.DistanceSquared(p,a+e*w)<reach*reach)))
            for i in 0..trees.Length-1 do
                // Shrubs stay low; a group is wider than a single crown.
                let high,wide=match i with 4->0.7f,0.4f | 5->1.25f,1.05f | 2->1.6f,0.34f | 9->1.7f,0.5f | _->1.45f,0.48f
                trees[i].RemoveAll(fun s->strikes high wide s) |> ignore
            props[int Prop.Pole].RemoveAll(fun s->strikes 1.35f 0.06f s) |> ignore
            props[int Prop.Lamp].RemoveAll(fun s->strikes 1.1f 0.06f s) |> ignore
            props[int Prop.Mast].RemoveAll(fun s->s.P.Y<0.3f && strikes 1.1f 0.02f s) |> ignore
    // No crown grows through the roof of a platform or a covered way.
    for i in 0..8 do
        for f in sheets[i].Houses do
            let o=Vector2(float32(i%3-1)*unit,float32(i/3-1)*unit)
            let ring=f.Parts[0]
            let size=abs(Survey.area ring)
            if size>0.3f && (bulk f size (seedOf ring) metre).Open then
                let ring=ring |> Array.map((+) o)
                let mutable lo,hi=Vector2 1e9f,Vector2 -1e9f
                for p in ring do lo<-Vector2.Min(lo,p);hi<-Vector2.Max(hi,p)
                if hi.X> -1.f && hi.Y> -1.f && lo.X<unit+1.f && lo.Y<unit+1.f then
                    for t in trees do
                        t.RemoveAll(fun s->
                            let p,reach=Vector2(s.P.X,s.P.Z),0.40f*s.Scale
                            p.X>lo.X-reach && p.Y>lo.Y-reach && p.X<hi.X+reach && p.Y<hi.Y+reach
                            && (inside ring p
                                || (let mutable near=false
                                    for j in 0..ring.Length-1 do
                                        let a,b=ring[j],ring[(j+1)%ring.Length]
                                        let e=b-a
                                        let w=Math.Clamp(Vector2.Dot(p-a,e)/max 1e-5f (e.LengthSquared()),0.f,1.f)
                                        if Vector2.DistanceSquared(p,a+e*w)<reach*reach then near<-true
                                    near))) |> ignore
    {Ground=ground;Water=water;Solid=solid;Relief=area.Relief;Cover=area.Cover;Lots=lotMap;Axis=area.Axis
     Trees=varied trees;Props=props |> Array.map(fun t->t.ToArray());Streets=streets.ToArray();Walks=walks.ToArray();Blocks=blocks.ToArray()
     Sea=(if sea then 1.f else 0.f);Metre=metre;Mean=mean;Shore=shore;Buildings=count;Roads=roads;Waters=lakes.Length;Surveyed=surveyed;IO=io;CPU=total-io}

type Tile={
    Plot:Plot
    Land:Batch;Sheet:Batch;Mass:Batch
    Relief:uint32;Cover:uint32;Lots:uint32
    Near:Crowd[];Middle:Crowd[];Far:Crowd[];Things:Crowd[]
    /// What stands on each sixteenth of the tile: walls and roofs, then every kind of tree.
    Built:Part[];Grown:Part[][]
    Triangles:int
    GPU:float }
/// Meshes shared by every tile.
type Stock()=
    let woods=forest()
    let things=props()
    let people=folk()
    let leaves=leafTexture()
    let signs=signTexture()
    member _.Woods=woods
    member _.Things=things
    member _.People=people
    member _.Leaves=leaves
    member _.Signs=signs
    interface IDisposable with
        member _.Dispose()=
            for s in woods do free s.Near;free s.Middle;free s.Far
            for b in things do free b
            for b in people do free b
            Rlgl.UnloadTexture leaves
            Rlgl.UnloadTexture signs
/// A finished tile on its way from the worker.
type Load={Town:Plot;Meshes:Welded[];Walls:Part[];Woods:Part[][]}
type Cache(archive:Archive,stock:Stock)=
    let library=Library(archive,fallback)
    let live=Dictionary<int*int,Tile>()
    let building=Dictionary<int*int,Task<Load>>()
    let times=ResizeArray<float*float*float>()
    let release key=
        let t=live[key]
        for b in [t.Land;t.Sheet;t.Mass] do free b
        for id in [t.Relief;t.Cover;t.Lots] do Rlgl.UnloadTexture id
        for c in Array.concat [t.Middle;t.Far;t.Near;t.Things] do disperse c
        live.Remove key |> ignore
    let stale=HashSet<int*int>()
    let mutable uploadStats=0,0.
    /// The tile on its way to the graphics card.
    let mutable pouring:struct((int*int)*Load*Pouring[]) voption=ValueNone
    let send (load:Load) (parts:Pouring[])=
        let p=load.Town
        let clock=Stopwatch.StartNew()
        for part in parts do part.Finish()
        let land,sheet,mass=parts[0].Batch,parts[1].Batch,parts[2].Batch
        let near=Array.map2 (fun (s:Species) spots->crowd s.Near spots) stock.Woods p.Trees
        let middle=Array.map2 (fun (s:Species) c->double s.Middle c) stock.Woods near
        let far=Array.map2 (fun (s:Species) c->double s.Far c) stock.Woods near
        let things=Array.map2 crowd stock.Things p.Props
        let count=land.Count+sheet.Count+mass.Count
        let relief,cover,lots=dataTexture 4 130 p.Relief,dataTexture 4 130 p.Cover,dataTexture 2 Parcel.side p.Lots
        {Plot=p;Land=land;Sheet=sheet;Mass=mass;Relief=relief;Cover=cover;Lots=lots;Near=near;Middle=middle;Far=far;Things=things;Built=load.Walls;Grown=load.Woods
         Triangles=count/3;GPU=clock.Elapsed.TotalMilliseconds}
    /// The streets of a tile alone, for finding a way over longer distances.
    member _.Roads(x,z)=
        let list=ResizeArray<Feature>()
        parse (archive.Tile(16,x,z)) (fun f->if f.Layer="RdCL" then list.Add f)
        list.ToArray()
    member _.Uploads=uploadStats
    member _.ResetStats()=uploadStats<-0,0.
    member _.Timings=times
    member _.Tiles=live
    /// Tiles that a vehicle under way is about to reach, nearest first. They are fetched before
    /// the surroundings, or a fast train would run out of track.
    member val Route:(int*int)[]=[||] with get,set
    member this.Pump((x,z),radius,blocking)=
        let square=[|for dx in -radius..radius do for dz in -radius..radius -> x+dx,z+dz|] |> Array.sortBy(fun (i,j)->(i-x)*(i-x)+(j-z)*(j-z))
        let route=this.Route |> Array.filter(fun (i,j)->abs(i-x)<=radius+5 && abs(j-z)<=radius+5)
        let wanted=if route.Length=0 then square else Array.concat [Array.truncate 1 square;route;square] |> Array.distinct
        for key in live.Keys |> Seq.toArray do
            if (abs(fst key-x)>radius+1 || abs(snd key-z)>radius+1) && not(Array.contains key route) then release key
        library.Trim(x,z,radius+(if route.Length>0 then 7 else 4))
        let mutable completed=Unchecked.defaultof<int*int>
        while refreshed.TryDequeue(&completed) do
            library.Forget completed
            if building.ContainsKey completed || live.ContainsKey completed then stale.Add completed |> ignore
        for key in stale |> Seq.toArray do
            if not(building.ContainsKey key) then
                if live.ContainsKey key then release key
                stale.Remove key |> ignore
        for key in wanted do
            if not(live.ContainsKey key || building.ContainsKey key) && (blocking || building.Count<5) then
                building.Add(key,Task.Run(fun ()->
                    let p=build library (fst key) (snd key)
                    let drafts=[|p.Ground;p.Water;p.Solid|]
                    let meshes=drafts |> Array.map(fun d->weld d.Data)
                    let struct(mass,walls)=sortMesh meshes[2]
                    meshes[2]<-mass
                    let woods=p.Trees |> Array.map sortSpots
                    // The welded copy is all that goes on to the graphics card.
                    for d in p.Ground::[p.Water] do
                        d.Data.Clear()
                        d.Data.TrimExcess()
                    Lists.back(p.Solid.Detach())
                    {Town={p with Trees=woods |> Array.map(fun struct(s,_)->s)};Meshes=meshes;Walls=walls;Woods=woods |> Array.map(fun struct(_,b)->b)}))
        let mutable uploaded=0
        let mutable cost=0.
        let start (load:Load)=struct(load,load.Meshes |> Array.map Pouring)
        let settle key p parts=
            let tile=send p parts
            cost<-cost+tile.GPU
            if times.Count>=4096 then times.RemoveRange(0,1024)
            times.Add(tile.Plot.IO,tile.Plot.CPU,tile.GPU)
            live.Add(key,tile)
            building.Remove key |> ignore
            uploaded<-uploaded+1
        match pouring with
        | ValueSome(struct(key,_,parts)) when not(Array.contains key wanted) || not(building.ContainsKey key)->
            for part in parts do free part.Batch
            pouring<-ValueNone
        | _->()
        for key in building.Keys |> Seq.toArray do
            let job=building[key]
            let half=match pouring with ValueSome(struct(k,_,_))->k=key | _->false
            if job.IsCompleted && not half && not(Array.contains key wanted) then
                building.Remove key |> ignore
            elif blocking then
                match pouring with
                | ValueSome(struct(_,p,parts)) when half->
                    pouring<-ValueNone
                    settle key p parts
                | _->
                    let struct(p,parts)=start job.Result
                    settle key p parts
            elif job.IsCompleted && pouring.IsNone then
                let struct(p,parts)=start job.Result
                pouring<-ValueSome(struct(key,p,parts))
        match pouring with
        | ValueSome(struct(key,p,parts))->
            let clock=Stopwatch.StartNew()
            while clock.Elapsed.TotalMilliseconds<2.2 && not(parts |> Array.forall _.Done) do
                (parts |> Array.find(fun q->not q.Done)).Pour 20000
            cost<-cost+clock.Elapsed.TotalMilliseconds
            // The last strokes, trees and masks, wait for a frame of their own when time has run out.
            if parts |> Array.forall _.Done && cost<1.6 then
                pouring<-ValueNone
                settle key p parts
        | _->()
        let previous,ms=uploadStats
        uploadStats<-previous+uploaded,ms+cost
        square |> Array.filter live.ContainsKey |> Array.map (fun key->key,live[key])
    interface IDisposable with
        member _.Dispose()=
            for t in building.Values do t.Wait()
            match pouring with
            | ValueSome(struct(_,_,parts))->for part in parts do free part.Batch
            | _->()
            for k in live.Keys |> Seq.toArray do release k

