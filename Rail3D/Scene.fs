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

type R = Raylib
type V = Vector3
let rgb (col:int) = Color(byte(col >>> 16),byte(col >>> 8),byte col,255uy)
let white=rgb 0xffffff
let shade (c:Color) (s:float32)=Color(byte(float32 c.R*s),byte(float32 c.G*s),byte(float32 c.B*s),255uy)
// These meshes are immutable and draw only through their VAO. Drop the CPU
// payload once OpenGL has copied it. Raylib still owns the VAO and VBO ids.
let uploadStatic (m:byref<Mesh>)=
    R.UploadMesh(&m,false)
    if m.VaoId<>0u then
        R.MemFree(NativePtr.toVoidPtr m.Vertices)
        R.MemFree(NativePtr.toVoidPtr m.TexCoords)
        R.MemFree(NativePtr.toVoidPtr m.Colors)
        if NativePtr.toNativeInt m.Normals<>0n then R.MemFree(NativePtr.toVoidPtr m.Normals)
        m.Vertices<-NativePtr.nullPtr
        m.TexCoords<-NativePtr.nullPtr
        m.Colors<-NativePtr.nullPtr
        m.Normals<-NativePtr.nullPtr
    R.LoadModelFromMesh m
type Geometry()=
    let verts=ResizeArray<V>()
    let colors=ResizeArray<Color>()
    let centers=ResizeArray<Vector2>()
    let mutable center=Vector2(-2000.f)
    member _.Center with set v=center<-v
    member _.Write(writer:BinaryWriter,offset:V)=
        writer.Write verts.Count
        for i=0 to verts.Count-1 do
            let p=verts[i]+offset
            let c=colors[i]
            writer.Write(p.X);writer.Write(-p.Z);writer.Write(p.Y)
            writer.Write(c.R);writer.Write(c.G);writer.Write(c.B);writer.Write(c.A)
    member val Surveyed=0 with get,set
    member _.Count=verts.Count
    member _.Vertex(v,c)=verts.Add v; colors.Add c;centers.Add center
    member g.Tri(a,b,c,color)=
        g.Vertex(a,color)
        g.Vertex(b,color)
        g.Vertex(c,color)
    member g.Quad(a,b,c,d,col)=
        g.Tri(a,b,c,col)
        g.Tri(c,d,a,col)
    member g.Strip(a:V,b:V,width:float32,col)=
        let diff=b-a
        if diff.LengthSquared()>0.0000001f then
            let off=V.Normalize(V(diff.Z,0.f,-diff.X))*(width*0.5f)
            g.Quad(a-off,a+off,b+off,b-off,col)
    member _.Upload()=
        let mutable m=Mesh()
        m.VertexCount<-verts.Count
        m.TriangleCount<-verts.Count/3
        m.Vertices<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(verts.Count*12)))
        m.Colors<-NativePtr.ofVoidPtr<byte>(R.MemAlloc(uint32(verts.Count*4)))
        m.TexCoords<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(verts.Count*8)))
        let tex=Span<Vector2>(NativePtr.toVoidPtr m.TexCoords,verts.Count)
        CollectionsMarshal.AsSpan(centers).CopyTo tex
        let positions=Span<V>(NativePtr.toVoidPtr m.Vertices,verts.Count)
        let colour=Span<Color>(NativePtr.toVoidPtr m.Colors,verts.Count)
        CollectionsMarshal.AsSpan(verts).CopyTo positions
        CollectionsMarshal.AsSpan(colors).CopyTo colour
        uploadStatic &m

let draw (model:Model) pos angle scale =
    R.DrawModelEx(model,pos,V.UnitY,angle,V(scale,scale,scale),white)

let fleet path =
    use r=new BinaryReader(File.OpenRead(path))
    Array.init 13 (fun _ ->
        let g=Geometry()
        for _ in 1..r.ReadInt32() do
            let p=V(r.ReadSingle(),r.ReadSingle(),r.ReadSingle())
            let c=Color(r.ReadByte(),r.ReadByte(),r.ReadByte(),r.ReadByte())
            g.Vertex(p,c)
        g.Upload())

let at (p:Vector2) y=V(p.X,y,p.Y)
let face (g:Geometry) (parts:Vector2[][]) h col =
    let tess=Tess()
    for part in parts do
        if part.Length>=3 then
            tess.AddContour(part |> Array.map(fun p -> ContourVertex(Vec3(p.X,p.Y,0.f),null)),ContourOrientation.Original)
    tess.Tessellate(WindingRule.EvenOdd,ElementType.Polygons,3)
    let vertex i=
        let pt=tess.Vertices[tess.Elements[i]].Position
        V(pt.X,h,pt.Y)
    for k in 0..tess.ElementCount-1 do
        let i=k*3
        g.Tri(vertex i,vertex(i+1),vertex(i+2),col)
// The position is the centre of the model in the same z16 coordinate system
// as the national vector tiles. 6..12 follow the export order in fleet.py.
let tsukuba x z=58274.+x/(64.*7.72),25716.+z/(64.*7.72)
let landmarks = [|
    "松江城",6,project 133.050694 35.475139,1.02f,8.f
    "大阪城",7,project 135.525833 34.687222,1.32f,-12.f
    "東大寺",8,project 135.839833 34.688972,1.12f,0.f
    "東京タワー",9,project 139.74556 35.65861,1.17f,0.f
    "京都タワー",10,project 135.759361 34.987528,1.19f,-3.f
    "エキスポセンター",11,tsukuba 160. -202.,1.f/7.72f,0.f
    "つくばセンター広場",12,tsukuba 325. 324.,1.f/7.72f,0.f
|]
// Replace just the traced PLATEAU polygons. Avoid clearing an arbitrary
// radius of unrelated structures around either district.
let private replaced tx tz =
    match tx,tz with
    | 58274,25715 -> [|147.,-205.;132.,-230.;164.,-199.|]
    | 58274,25716 -> [|328.,239.;313.,206.;344.,203.;304.,254.;280.,311.;373.,320.|]
    | _ -> [||]
    |> Array.map(fun (x,z)->local (tx,tz) (tsukuba x z))
let private roofColors=[|0x4c5869;0x425568;0x515969;0x394755;0x745952;0x65504c;0x64737b;0x934a36|]
let private plaster=[|0xf3e8d4;0xe3ceb6;0xf9f6ed;0xb9c8cc;0xd3c6b9;0xe7ddd5;0xd0b497;0xe8ddc1|]
let private accents=[|0xd54728;0x2d6393;0x208779;0xffaa34;0xad2a35;0x896942|]
let private tag (c:Color) (n:int)=Color(c.R,c.G,c.B,byte n)
let private block (g:Geometry) (p:V) (w:float32) (height:float32) (d:float32) col=
    let x=V.UnitX*w*0.5f
    let z=V.UnitZ*d*0.5f
    let y=V.UnitY*height
    let a,b,c,e=p-x-z,p+x-z,p+x+z,p-x+z
    let side=shade col 0.77f
    g.Quad(a,b,b+y,a+y,side)
    g.Quad(c,e,e+y,c+y,col)
    g.Quad(e,a,a+y,e+y,side)
    g.Quad(b,c,c+y,b+y,shade col 0.89f)
    g.Quad(a+y,b+y,c+y,e+y,shade col 1.04f)
let private sapling (g:Geometry) (p:V) (k:float32) (seed:int)=
    g.Center<-Vector2(p.X,p.Z)
    let up=V.UnitY*k
    let leaf=rgb ([|0x539865;0x42895b;0x7ab655;0x78b657;0x659e55;0x9abf5a|][seed%6])
    let tip=p+up*1.32f
    let foot=p+up*0.35f
    let q=p+up*0.694f
    let edge j=q+V(cos(float32 j*1.047198f),0.f,sin(float32 j*1.047198f))*k*0.49f
    block g p (0.105f*k) (0.61f*k) (0.102f*k) (rgb 0x785032)
    for j in 0..5 do
        let a,b=edge j,edge (j+1)
        let col=shade leaf (0.94f+0.14f*cos(float32 j*1.047198f))
        let mid v=V.Lerp(v,tip,0.41f)+up*0.145f
        let m,n=mid a,mid b
        g.Quad(a,b,n,m,col)
        g.Tri(m,n,tip,shade col 1.09f)
        g.Tri(b,a,foot,shade col 0.67f)
        g.Tri(p,V(a.X-k*0.27f,0.024f,a.Z),V(b.X-k*0.27f,0.024f,b.Z),rgb 0x81a065)
    g.Center<-Vector2(-2000.f)
let private gable (g:Geometry) (ring:Vector2[]) h (roof:Color) =
    let ab=Vector2.DistanceSquared(ring[0],ring[1])
    let bc=Vector2.DistanceSquared(ring[1],ring[2])
    let index=if ab>bc then 0 else 1
    let v i=at ring[(index+i)%4] h
    let a,b,c,d=v 0,v 1,v 2,v 3
    let up=V.UnitY*(min 0.47f (sqrt(min ab bc)*0.26f))
    let p=(a+d)*0.5f+up
    let q=(b+c)*0.5f+up
    g.Tri(a,d,p,rgb 0xdfc8ac)
    g.Tri(b,c,q,rgb 0xf3e1ce)
    g.Quad(a,b,q,p,tag roof 202)
    g.Quad(c,d,p,q,tag (shade roof 0.76f) 202)
    g.Strip(p+up*0.043f,q+up*0.043f,0.067f,rgb 0x434e57)

let private http=new Net.Http.HttpClient(new Net.Http.HttpClientHandler(AutomaticDecompression=Net.DecompressionMethods.All),Timeout=TimeSpan.FromSeconds(3.))
let private downloads = new Threading.SemaphoreSlim(2)
let private failures=ref 0
let private pending=Collections.Concurrent.ConcurrentDictionary<int*int,byte>()
let private refreshed=Collections.Concurrent.ConcurrentQueue<int*int>()
let offline=Environment.GetEnvironmentVariable("RAIL_OFFLINE")="1"
let limited()=offline || Threading.Volatile.Read(&failures.contents)>=3
let private fallback tx tz =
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
let build (archive:Archive) tx tz =
    let timer=Stopwatch.StartNew()
    let bytes=archive.Tile(16,tx,tz)
    let urban=archive.UrbanTile(tx,tz)
    let io=timer.Elapsed.TotalMilliseconds
    let g=Geometry()
    let mutable buildings,roads,water=0,0,0
    let detail=landmarks |> Array.filter(fun (_,id,_,_,_)->id<11) |> Array.map(fun (_,_,pt,s,_)->local (tx,tz) pt,s) |> Array.filter(fun (p,_)->p.X> -8.f && p.Z> -8.f && p.X<72.f && p.Z<72.f)
    let traced=replaced tx tz
    let meters=611.496f / MathF.Cosh(MathF.PI*(1.f-float32 tz/32768.f)) / 64.f
    let mutable surveyed=0
    let building (f:Feature)=
        let ring=f.Parts[0]
        let mutable area=0.f
        let mutable centroid=Vector2.Zero
        for i in 0..ring.Length-1 do
            let a,b=ring[i],ring[(i+1)%ring.Length]
            area<-area+a.X*b.Y-a.Y*b.X
            centroid<-centroid+a
        centroid<-centroid/float32 ring.Length
        let center=at centroid 0.f
        let size=abs area*0.5f
        if size>0.005f && not(Array.exists(fun (p,s)->V.Distance(center,p)<3.54f*s) detail)
           && not(Array.exists(fun p->V.Distance(center,p)<0.23f) traced) then
            g.Center<-centroid
            let seed=int(size*113.f+abs ring[0].X*97.f+abs ring[0].Y*31.f)
            let known=(f.Height>0.f && f.Height<650.f)
            let high=if known then f.Height>11.3f || size>13.f else f.Code=3102 || f.Code=3112 || size>11.f
            let estimate=if high then (if size>36.f then 3.15f+float32(seed%9)*0.64f else 1.62f+float32(seed%5)*0.52f) else 0.63f+float32(seed%6)*0.096f
            let h=if known then max 0.2f (f.Height/meters) elif f.Floors>0 then 3.2f*float32 f.Floors/meters else estimate
            if known then surveyed<-surveyed+1
            // LndUse is absent in this archive. Extend the actual footprints
            // slightly to suggest paved lots; leave water and roads above them.
            let paving=if high then 0xbfbcb0 elif seed%3=0 then 0xb7b88e else 0xa6b388
            let pad=0.011f+float32(seed%10)*0.001f
            for j in 0..ring.Length-1 do
                let a,b=at ring[j] pad,at ring[(j+1)%ring.Length] pad
                g.Strip(a,b,(if high then 1.25f else 0.59f),tag (rgb paving) 196)
            let span=ring |> Array.fold(fun far v->max far (Vector2.DistanceSquared(v,centroid))) 0.f
            let canopy=h<0.8f || (span>12.f && span>size*1.3f && h<3.f) || f.Group.Contains("駅舎")
            let wall=rgb plaster[seed%8]
            let roof=rgb (if high then [|0xb5b9b9;0xccc9bc;0xd9d6ca;0xa6b8bb|][seed%4] else roofColors[(seed/11)%8])
            let pitched=not high && ring.Length=4 && f.Parts.Length=1 && size>0.61f && seed%7<>0
            if pitched then gable g ring h roof
            else face g f.Parts h (tag roof (if high then 203 else 202))
            if high && not canopy then
                let unit=if size>22.f then 1.03f else 0.54f
                let top=center+V.UnitY*h
                block g top unit (0.45f*unit) (unit*0.79f) (rgb 0xdad7c8)
                for i=0 to (if size>28.f then 2 else 0) do
                    let q=top+V(0.74f*unit,0.f,(float32 i-1.f)*0.446f)
                    block g q 0.29f 0.16f 0.35f (rgb 0x96a8aa)
                    g.Strip(q+V(-0.09f,0.171f,0.f),q+V(0.09f,0.171f,0.f),0.21f,rgb 0x4e6263)
                if seed%4=0 then
                    block g (top+V.UnitY*(0.45f*unit)) 0.06f 0.71f 0.056f (rgb 0x585958)
                    block g (top+V.UnitY*(0.45f*unit+0.68f)) 0.1f 0.09f 0.1f (rgb 0xd4432f)
            let shadow=V(-0.54f,0.f,0.29f)*min 9.f h
            for part in f.Parts do
                for i in 0..part.Length-1 do
                    let a,b=at part[i] 0.028f,at part[(i+1)%part.Length] 0.028f
                    let len=V.Distance(a,b)
                    if len>0.009f then
                        let delta=b-a
                        let n=V(-delta.Z,0.f,delta.X)/len
                        let sun=max 0.f (n.X*0.84f-n.Z*0.51f)
                        let c=shade wall (0.72f+sun*0.28f)
                        let top=V.UnitY*(h-0.028f)
                        g.Quad(a,b,b+top,a+top,tag c (if canopy then 204 elif high then (if f.Group="共同住宅" then 211 elif f.Group="業務施設" then 212 else 210+seed%3) else 216+seed%2))
                        if sun<0.01f then
                            let foot=V.UnitY*(0.003f+0.0003f*float32(seed%11))
                            let tip=shadow*0.84f
                            g.Quad(a+foot,b+foot,b+tip+foot,a+tip+foot,rgb 0x778f79)
                            g.Quad(a+tip+foot,b+tip+foot,b+shadow+foot,a+shadow+foot,rgb 0x8fa882)
                        if not canopy && len>0.79f then
                            let strip y width color=
                                let p=a+delta*0.074f+V.UnitY*y
                                let q=p+delta*0.852f
                                let off=n*0.009f
                                g.Quad(p+off,q+off,q+off+V.UnitY*width,p+off+V.UnitY*width,color)
                                g.Quad(q-off,p-off,p-off+V.UnitY*width,q-off+V.UnitY*width,color)
                            if high then
                                g.Strip(a+top+V.UnitY*0.035f,b+top+V.UnitY*0.035f,0.092f,rgb 0xf1f0e2)
                                if len>2.f && seed%3=1 then strip 0.399f 0.148f (tag (rgb accents[seed%6]) 209)
                            elif seed%5=0 then strip 0.367f 0.09f (rgb accents[(seed/5)%6])
                            if len>1.2f && (seed+i)%9=1 then
                                let p=a+delta*0.15f+V.UnitY*(h*0.45f)
                                let off=n*0.034f
                                g.Quad(p-off,p+off,p+off+V.UnitY*0.47f,p-off+V.UnitY*0.47f,rgb 0xf9efe2)
            g.Center<-Vector2(-2000.f)
            buildings<-buildings+1

    let line (f:Feature) (h:float32) (width:float32) col =
        for part in f.Parts do
            for i in 1..part.Length-1 do
                let a,b=at part[i-1] h,at part[i] h
                let dir=b-a
                if dir.LengthSquared()>0.000001f then
                    let ext=V.Normalize(dir)*width*0.21f
                    g.Strip(a-ext,b+ext,width,col)
    let lakes=ResizeArray<Vector2[]>()
    let lined=ResizeArray<Feature>()
    let wet (p:V)=
        let mutable water=false
        for poly in lakes do
            let mutable a=poly[poly.Length-1]
            for b in poly do
                if (b.Y>p.Z)<>(a.Y>p.Z) && p.X < (a.X-b.X)*(p.Z-b.Y)/(a.Y-b.Y)+b.X then water<-not water
                a<-b
        water
    let forum=local (tx,tz) (tsukuba 325. 324.)
    let openStreet (p:V)=
        (tx<>58274 || tz<>25716 || V.DistanceSquared(p,forum)>33.f) && not(wet p)
    let streets (f:Feature) width main rail=
        for part in f.Parts do
            for i in 1..part.Length-1 do
                let a,b=at part[i-1] 0.117f,at part[i] 0.117f
                let len=V.Distance(a,b)
                if len>0.036f then
                    let axis=(b-a)/len
                    let across=V(-axis.Z,0.f,axis.X)
                    let seed=int(abs(a.X*35.f+a.Z*141.f))
                    if rail then
                        let y=V.UnitY*0.032f
                        let q=across*0.112f
                        for s in [-1.f;1.f] do
                            let off=q*s+y
                            g.Strip(a+off,b+off,0.034f,rgb 0xe4e4d8)
                        for j in 1..int(len/0.32f) do
                            let p=a+axis*(float32 j*0.32f)+V.UnitY*0.015f
                            g.Strip(p-q*1.7f,p+q*1.7f,0.079f,rgb 0x8b7870)
                    elif width>=1.f then
                        for side in [-1.f;1.f] do
                            let d=across*(width*0.426f*side)
                            g.Strip(a+d,b+d,0.022f,rgb 0xf6f0d7)
                        if main then g.Strip(a,b,0.035f,rgb 0xf6b04b)
                        else
                            for j in 0..int(len/1.42f) do
                                let t=float32 j*1.42f
                                if len>t+0.6f then g.Strip(a+axis*t,a+axis*(t+0.61f),0.032f,rgb 0xfff7d9)
                        if len>2.65f && i=1 && seed%3<>0 then
                            for j=0 to 6 do
                                let p=a+axis*0.68f+across*(float32(j-3)*width*0.105f)+V.UnitY*0.01f
                                g.Strip(p,p+axis*0.36f,width*0.061f,rgb 0xf7f5ea)
                            let p=a+axis*1.22f
                            g.Strip(p,p+across*width*0.37f,0.055f,rgb 0xfff9e4)
                        if len>1.79f && (seed%3=0 || main) then
                            for j=0 to int(len/3.7f) do
                                let p=a+axis*(len*(float32 j+0.5f)/float32(1+int(len/3.7f)))+across*((width*0.5f+0.19f)*(if seed%2=0 then -1.f else 1.f))
                                if openStreet p then sapling g p (0.73f+float32(seed%5)*0.103f) (seed+j)
                            if wet ((a+b)*0.5f) then
                                for side in [-1.f;1.f] do
                                    let d=across*(width*0.52f*side)
                                    let up=V.UnitY*0.147f
                                    g.Quad(a+d,b+d,b+d+up,a+d+up,rgb 0x627c82)
                                    g.Strip(a+d+up,b+d+up,0.053f,rgb 0xe3ddca)
                        if len>2.25f && seed%4=2 && openStreet a then
                            let p=a+axis*0.53f-across*(width*0.5f+0.146f)
                            g.Center<-Vector2(p.X,p.Z)
                            block g p 0.043f 0.969f 0.043f (rgb 0x535961)
                            let at=p+V.UnitY*0.92f
                            g.Strip(at,at+across*0.702f,0.061f,rgb 0x595d63)
                            for k=0 to 2 do
                                block g (at+across*(0.44f+float32 k*0.09f)) 0.081f 0.091f 0.084f (rgb ([|0x42cbb0;0xffd252;0xd13c42|][k]))
                            g.Center<-Vector2(-2000.f)
    let shells=ResizeArray<Feature>()
    parse bytes (fun f ->
        match f.Layer with
        | "AdmArea" -> face g f.Parts 0.f (tag (rgb 0xa7c38b) 197)
        | "WA" -> lakes.AddRange f.Parts;water<-water+1;face g f.Parts 0.05f (tag (rgb 0x218bad) 199)
        | "WL" -> line f 0.068f 0.13f (rgb 0xacebeb)
        | "RvrCL" -> water<-water+1;line f 0.066f 0.36f (tag (rgb 0x2faac1) 199)
        | "RdCL" -> lined.Add f
        | "RailCL" when f.Group<>"地下" ->
            line f 0.078f 1.28f (tag (rgb 0x998976) 196)
            line f 0.124f 0.45f (rgb 0x414751)
            streets f 0.46f false true
        | "BldA" -> shells.Add f
        | _ -> ())
    for f in lined do
            roads<-roads+1
            let width=
                match f.Size with
                | "19.5m以上" -> 2.38f
                | "13m-19.5m未満" -> 1.8f
                | "5.5m-13m未満" -> 1.03f
                | "3m-5.5m未満" -> 0.61f
                | _ -> 0.39f
            let main=f.Group.Contains("国道") || f.Group.Contains("都道府県道")
            line f 0.085f (width+0.22f) (rgb 0xcccac2)
            line f 0.10f width (tag (rgb (if main then 0x777880 else 0x858990)) 196)
            streets f width main false
    // Decorative tree groups at the temple courtyard and castle parks.
    for _,id,xy,scale,_ in landmarks do
        let p=local (tx,tz) xy
        if id<=8 && p.X> -27.f && p.X<91.f && p.Z> -27.f && p.Z<91.f then
            let r=Random(id*149)
            for j=1 to 670 do
                let a=r.NextSingle()*6.283185f
                let dist=6.8f*scale+r.NextSingle()*17.2f
                let q=p+V(sin a,0.f,cos a)*dist
                let size=0.76f+r.NextSingle()*1.12f
                let openView=q.Z>p.Z && abs(q.X-p.X)<q.Z-p.Z+2.f
                if not openView && q.X>=0.f && q.Z>=0.f && q.X<64.f && q.Z<64.f && not(wet q) then
                    sapling g q size j
    // Use a single footprint source per tile to avoid double walls and z-fighting.
    if urban.Length>0 then
        parse urban (fun f->if f.Kind=3 && f.Layer="PLATEAU_2023_LOD0" then building f)
    if buildings=0 then
        for f in shells do building f
    if buildings=0 && roads>5 then
        let more=fallback tx tz
        if more.Length>0 then parse more (fun f->if f.Layer="building" && f.Kind=3 then building f)
    g.Surveyed<-surveyed
    g,buildings,roads,water,io,timer.Elapsed.TotalMilliseconds-io

type Tile={Model:Model option;Buildings:int;Roads:int;Water:int;Triangles:int;IO:float;CPU:float;GPU:float}
type Cache(archive:Archive)=
    let live=Dictionary<int*int,Tile>()
    let building=Dictionary<int*int,Task<Geometry*int*int*int*float*float>>()
    let times=ResizeArray<float*float*float>()
    let release key=
        live[key].Model |> Option.iter R.UnloadModel
        live.Remove key |> ignore
    let stale=HashSet<int*int>()
    let mutable uploadStats=0,0.
    member _.Uploads=uploadStats
    member _.ResetStats()=uploadStats<-0,0.
    member _.Timings=times
    member _.Pump((x,z),radius,blocking)=
        let wanted=[|for dx in -radius..radius do for dz in -radius..radius -> x+dx,z+dz|] |> Array.sortBy(fun (i,j)->(i-x)*(i-x)+(j-z)*(j-z))
        for key in live.Keys |> Seq.toArray do
            if abs(fst key-x)>radius+1 || abs(snd key-z)>radius+1 then release key
        let mutable completed=Unchecked.defaultof<int*int>
        while refreshed.TryDequeue(&completed) do
            if building.ContainsKey completed || live.ContainsKey completed then stale.Add completed |> ignore
        for key in stale |> Seq.toArray do
            if not(building.ContainsKey key) then
                if live.ContainsKey key then release key
                stale.Remove key |> ignore
        for key in wanted do
            if not(live.ContainsKey key || building.ContainsKey key) && (blocking || building.Count<5) then
                building.Add(key,Task.Run(fun ()->build archive (fst key) (snd key)))
        let mutable uploaded=0
        let mutable cost=0.
        for key in building.Keys |> Seq.toArray do
            let job=building[key]
            if job.IsCompleted && not(Array.contains key wanted) then
                building.Remove key |> ignore
            elif blocking || (job.IsCompleted && cost<4. && uploaded<2) then
                let g,b,r,w,io,cpu=job.Result
                let clock=Stopwatch.StartNew()
                let model=if g.Count>0 then Some(g.Upload()) else None
                let elapsed=clock.Elapsed.TotalMilliseconds
                cost<-cost+elapsed
                if times.Count>=4096 then times.RemoveRange(0,1024)
                times.Add(io,cpu,elapsed)
                live.Add(key,{Model=model;Buildings=b;Roads=r;Water=w;Triangles=g.Count/3;CPU=cpu;IO=io;GPU=elapsed})
                building.Remove key |> ignore
                uploaded<-uploaded+1
        let previous,ms=uploadStats
        uploadStats<-previous+uploaded,ms+cost
        wanted |> Array.filter live.ContainsKey |> Array.map (fun key->key,live[key])
    interface IDisposable with
        member _.Dispose()=
            for t in building.Values do t.Wait()
            for k in live.Keys |> Seq.toArray do release k