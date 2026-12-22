module Rail3D.Realm

open System
open System.Numerics
open System.Collections.Generic
open System.Collections.Concurrent
open System.Threading.Tasks
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Survey
open Rail3D.Flora
open Rail3D.Town

/// The country around the detailed towns. Its roads, fields, woods, water and
/// relief come from the national map at zoom 14; the houses stand on their real
/// footprints from zoom 16, each reduced to a box under a roof.
let private side=8                        // sheets of zoom 14 along an edge
let private size=side*256                 // one texel for each map unit
let private coarse=size/4
let span=float32 size
/// Tiles around the traveller in which every house is shown.
let ring=7

type private Leaf={
    Roads:struct(Vector2[]*float32)[]
    Water:Vector2[][][]
    Lines:struct(float32*Vector2[])[]     // contours with their altitude
    Marks:struct(Vector2*Mark)[]
    Towers:Vector2[][] }
let private marks=dict [6311,Mark.Paddy;6312,Mark.Field;6313,Mark.Field;6314,Mark.Field;6321,Mark.Broadleaf;6324,Mark.Broadleaf;6322,Mark.Conifer;6325,Mark.Conifer;6323,Mark.Bamboo;6326,Mark.Waste;6327,Mark.Waste]
let private open' (archive:Archive) x z=
    let roads,water,lines,signs,towers=ResizeArray(),ResizeArray(),ResizeArray(),ResizeArray(),ResizeArray()
    let grow (p:Vector2[])=p |> Array.map(fun v->v*4.f)
    let data=archive.Tile(14,x,z)
    if data.Length>0 then
        parse data (fun f->
            match f.Layer with
            | "RdCL" when f.Code<>2704 && f.Code<2711 ->
                let w=Math.Clamp(roadWidth f*0.5f,0.26f,1.4f)
                for p in f.Parts do if p.Length>1 then roads.Add(struct(grow p,w))
            | "WA"->water.Add(f.Parts |> Array.map grow)
            | "Cntr"->for p in f.Parts do if p.Length>1 then lines.Add(struct(f.Height,grow p))
            | "BldA" when f.Code=3103->for p in Array.truncate 1 f.Parts do if p.Length>2 then towers.Add(grow p)
            | "Anno"->
                match marks.TryGetValue f.Code with
                | true,m->for p in f.Parts do signs.Add(struct(p[0]*4.f,m))
                | _->()
            | _->())
    {Roads=roads.ToArray();Water=water.ToArray();Lines=lines.ToArray();Marks=signs.ToArray();Towers=towers.ToArray()}

type private Land={Corner:int*int;Pixels:byte[];Heights:float32[];Spires:Spot[]}
/// The relief on a grid of four units, in metres. Contours are exact, the rest is spanned between them.
let private relief (leaves:Leaf[]) (rough:int->int->float32)=
    let n=coarse
    let sum,weight=Array.zeroCreate<float32>(n*n),Array.zeroCreate<float32>(n*n)
    leaves |> Array.iteri(fun k leaf->
        let ox,oz=float32(k%side)*256.f,float32(k/side)*256.f
        for struct(h,line) in leaf.Lines do
            for i in 1..line.Length-1 do
                let a,b=line[i-1],line[i]
                let steps=1+int(Vector2.Distance(a,b)/2.f)
                for s in 0..steps-1 do
                    let p=Vector2.Lerp(a,b,(float32 s+0.5f)/float32 steps)
                    let x,z=int((p.X+ox)/4.f),int((p.Y+oz)/4.f)
                    if x>=0 && z>=0 && x<n && z<n then
                        sum[z*n+x]<-sum[z*n+x]+h
                        weight[z*n+x]<-weight[z*n+x]+1.f)
    // The relief map of the whole country holds plains and seas without contours down.
    let coarseHeight=Array.zeroCreate<float32>(n*n)
    Parallel.For(0,n,fun z->
        for x in 0..n-1 do
            coarseHeight[z*n+x]<-rough x z
            if weight[z*n+x]>0.f then
                sum[z*n+x]<-sum[z*n+x]/weight[z*n+x]
                weight[z*n+x]<-1.f) |> ignore
    let rec fill (v:float32[]) (w:float32[]) (base':float32[]) m=
        if m<=4 then Array.init (m*m) (fun i->if w[i]>0.f then v[i] else base'[i])
        else
            let k=m/2
            let v2,w2,b2=Array.zeroCreate<float32>(k*k),Array.zeroCreate<float32>(k*k),Array.zeroCreate<float32>(k*k)
            for z in 0..k-1 do
                for x in 0..k-1 do
                    let mutable s,t,b=0.f,0.f,0.f
                    for d in 0..3 do
                        let i=(2*z+d/2)*m+2*x+d%2
                        s<-s+v[i]*w[i];t<-t+w[i];b<-b+base'[i]
                    b2[z*k+x]<-b*0.25f
                    if t>0.f then v2[z*k+x]<-s/t;w2[z*k+x]<-1.f
            // Far from any contour the rough map has its say.
            if m=n/16 then
                for i in 0..k*k-1 do if w2[i]=0.f then v2[i]<-b2[i];w2[i]<-1.f
            let low=fill v2 w2 b2 k
            let out=Array.zeroCreate<float32>(m*m)
            for z in 0..m-1 do
                for x in 0..m-1 do
                    let i=z*m+x
                    if w[i]>0.f then out[i]<-v[i]
                    else
                        let fx,fz=(float32 x-0.5f)*0.5f,(float32 z-0.5f)*0.5f
                        let x0,z0=int(floor fx),int(floor fz)
                        let u,t=fx-float32 x0,fz-float32 z0
                        let at a b=low[Math.Clamp(b,0,k-1)*k+Math.Clamp(a,0,k-1)]
                        out[i]<-(at x0 z0*(1.f-u)+at (x0+1) z0*u)*(1.f-t)+(at x0 (z0+1)*(1.f-u)+at (x0+1) (z0+1)*u)*t
            // Smooth what was spanned, not what is known.
            let mutable a,b=out,Array.zeroCreate<float32>(m*m)
            for _ in 1..(if m=n then 24 else 10) do
                Parallel.For(0,m,fun z->
                    for x in 0..m-1 do
                        let i=z*m+x
                        b[i]<-
                            if w[i]>0.f then a[i]
                            else (a[(if x>0 then i-1 else i)]+a[(if x<m-1 then i+1 else i)]+a[(if z>0 then i-m else i)]+a[(if z<m-1 then i+m else i)])*0.25f) |> ignore
                let c=a
                a<-b;b<-c
            a
    let h=fill sum weight coarseHeight n
    // Slopes run on through a contour instead of breaking at it.
    let mutable a,b=h,Array.zeroCreate<float32>(n*n)
    for _ in 1..2 do
        for step,limit in [1,n;n,n] do
            Parallel.For(0,n,fun z->
                for x in 0..n-1 do
                    let i=z*n+x
                    let at=if step=1 then x else z
                    let p=if at>0 then a[i-step] else a[i]
                    let q=if at<limit-1 then a[i+step] else a[i]
                    b[i]<-0.25f*(p+q)+0.5f*a[i]) |> ignore
            let c=a
            a<-b;b<-c
    a
let private box (g:float32[]) n radius=
    let out,mid=Array.zeroCreate<float32>(n*n),Array.zeroCreate<float32>(n*n)
    let run (src:float32[]) (dst:float32[]) step other=
        Parallel.For(0,n,fun row->
            let at i=src[row*other+Math.Clamp(i,0,n-1)*step]
            let mutable s=0.f
            for i in -radius..radius do s<-s+at i
            for i in 0..n-1 do
                dst[row*other+i*step]<-s/float32(2*radius+1)
                s<-s+at(i+radius+1)-at(i-radius)) |> ignore
    run g mid 1 n
    run mid out n 1
    out
let private survey (leaf:int->int->Leaf) (rough:int->int->float32) (cx:int,cz:int)=
    let leaves=Array.Parallel.init (side*side) (fun k->leaf (cx+k%side) (cz+k/side))
    let heights=relief leaves rough
    let n=size
    let roads,water=Array.zeroCreate<byte>(n*n),Array.zeroCreate<byte>(n*n)
    // Every sheet only writes its own part of the picture.
    Parallel.For(0,side*side,fun k->
        let leaf=leaves[k]
        let x0,z0=(k%side)*256,(k/side)*256
        for struct(line,half) in leaf.Roads do
            for i in 1..line.Length-1 do
                let a,b=line[i-1],line[i]
                let e=b-a
                let l=max 1e-6f (e.LengthSquared())
                let r=half+0.5f
                for z in max 0 (int((min a.Y b.Y)-r))..min 255 (int((max a.Y b.Y)+r)) do
                    for x in max 0 (int((min a.X b.X)-r))..min 255 (int((max a.X b.X)+r)) do
                        let q=Vector2(float32 x+0.5f,float32 z+0.5f)
                        let t=Math.Clamp(Vector2.Dot(q-a,e)/l,0.f,1.f)
                        let c=Math.Clamp(r-Vector2.Distance(q,a+e*t),0.f,1.f)
                        if c>0.f then
                            let i=(z0+z)*n+x0+x
                            let v=byte(255.f*c)
                            if v>roads[i] then roads[i]<-v
        let xs=ResizeArray<float32>()
        let row=Array.zeroCreate<float32> 257
        for parts in leaf.Water do
            let mutable lo,hi=infinityf,-infinityf
            for p in parts do for v in p do lo<-min lo v.Y;hi<-max hi v.Y
            for z in max 0 (int lo)..min 255 (int hi) do
                Array.fill row 0 257 0.f
                for sub in 0..3 do
                    let y=float32 z+(float32 sub+0.5f)*0.25f
                    xs.Clear()
                    for p in parts do
                        let mutable a=p[p.Length-1]
                        for b in p do
                            if (a.Y>y)<>(b.Y>y) then xs.Add(a.X+(b.X-a.X)*(y-a.Y)/(b.Y-a.Y))
                            a<-b
                    xs.Sort()
                    for j in 0..xs.Count/2-1 do
                        let u,v=Math.Clamp(xs[2*j],0.f,256.f),Math.Clamp(xs[2*j+1],0.f,256.f)
                        for x in int u..min 255 (int v) do
                            row[x]<-row[x]+0.25f*max 0.f (min v (float32(x+1))-max u (float32 x))
                for x in 0..255 do
                    if row[x]>0.f then
                        let i=(z0+z)*n+x0+x
                        water[i]<-byte(min 255.f (float32 water[i]+255.f*row[x]))) |> ignore
    // Coarse fields: how built up the land is, and what the nearest map symbols say.
    let m=coarse
    let dense=
        let g=Array.zeroCreate<float32>(m*m)
        Parallel.For(0,m,fun z->
            for x in 0..m-1 do
                let mutable s=0
                for j in 0..3 do for i in 0..3 do s<-s+int roads[(z*4+j)*n+x*4+i]
                g[z*m+x]<-float32 s/4080.f) |> ignore
        box (box g m 4) m 3
    let farm,wood=Array.zeroCreate<float32>(m*m),Array.zeroCreate<float32>(m*m)
    leaves |> Array.iteri(fun k leaf->
        for struct(p,mark) in leaf.Marks do
            let x,z=int((p.X+float32((k%side)*256))/4.f),int((p.Y+float32((k/side)*256))/4.f)
            let g=match mark with Mark.Paddy | Mark.Field->farm | _->wood
            for j in max 0 (z-9)..min (m-1) (z+9) do
                for i in max 0 (x-9)..min (m-1) (x+9) do
                    let d=float32((i-x)*(i-x)+(j-z)*(j-z))
                    if d<81.f then g[j*m+i]<-g[j*m+i]+(1.f-d/81.f)*(1.f-d/81.f))
    let steep=Array.zeroCreate<float32>(m*m)
    Parallel.For(0,m,fun z->
        for x in 0..m-1 do
            let at a b=heights[Math.Clamp(b,0,m-1)*m+Math.Clamp(a,0,m-1)]
            let u,v=at (x+1) z-at (x-1) z,at x (z+1)-at x (z-1)
            steep[z*m+x]<-sqrt(u*u+v*v)/62.f) |> ignore
    let steep=box steep m 1
    let wooded,sown=Array.zeroCreate<float32>(m*m),Array.zeroCreate<float32>(m*m)
    Parallel.For(0,m,fun z->
        for x in 0..m-1 do
            let i=z*m+x
            let town=smooth 0.10f 0.21f dense[i]
            let hill=smooth 0.14f 0.26f steep[i]
            let w,f=wood[i],farm[i]
            let said=smooth 0.02f 0.25f (w+f)
            let trees=max (hill*(1.f-0.75f*town)) (said*w/max 0.01f (w+f)*(1.f-town))
            wooded[i]<-trees
            sown[i]<-(1.f-trees)*(1.f-town)*(said*f/max 0.01f (w+f)+(1.f-said)*0.45f*(1.f-smooth 0.03f 0.12f steep[i]))) |> ignore
    let pixels=Array.zeroCreate<byte>(n*n*4)
    Parallel.For(0,n,fun z->
        for x in 0..n-1 do
            let i=z*n+x
            let fx,fz=(float32 x+0.5f)*0.25f-0.5f,(float32 z+0.5f)*0.25f-0.5f
            let x0,z0=Math.Clamp(int(floor fx),0,m-2),Math.Clamp(int(floor fz),0,m-2)
            let u,v=Math.Clamp(fx-float32 x0,0.f,1.f),Math.Clamp(fz-float32 z0,0.f,1.f)
            let at (g:float32[])=
                let k=z0*m+x0
                (g[k]*(1.f-u)+g[k+1]*u)*(1.f-v)+(g[k+m]*(1.f-u)+g[k+m+1]*u)*v
            pixels[i*4]<-roads[i]
            pixels[i*4+1]<-byte(255.f*Math.Clamp(at wooded,0.f,1.f))
            pixels[i*4+2]<-water[i]
            pixels[i*4+3]<-byte(255.f*Math.Clamp(at sown,0.f,1.f))) |> ignore
    let spires=
        [|for k in 0..side*side-1 do
            for ring in leaves[k].Towers do
                let area=abs(area ring)
                if area>7.f then
                    let seed=seedOf ring
                    let struct(mid,u,h2)=frame ring
                    let r i=chance seed i
                    let tall=8.f+15.f*r 3*r 4+min 5.f (area*0.05f)
                    let tint=glance area seed {High=true;Tall=tall;Known=true;Open=false} "" 7.7f {Redtile=0.f;Old=0.f;Flat=0.f;Metal=0.f;Signs=false} 4
                    yield Spot(v3 (mid.X+float32((k%side)*256)) (h2.Y*2.f) (mid.Y+float32((k/side)*256)),h2.X*2.f,MathF.Atan2(u.Y,u.X),tall,tint)|]
    {Corner=(cx,cz);Pixels=pixels;Heights=heights;Spires=spires}

/// Every house of a tile, as placement for the box below.
let private hamlet (archive:Archive) tx tz=
    let metre=metreAt tz
    let style=region tx tz
    let shells,plateau=ResizeArray<Feature>(),ResizeArray<Feature>()
    let urban=archive.UrbanTile(tx,tz)
    if urban.Length>0 then parse urban (fun f->if f.Kind=3 && f.Layer="PLATEAU_2023_LOD0" then plateau.Add f)
    if plateau.Count=0 then
        let data=archive.Tile(16,tx,tz)
        if data.Length>0 then parse data (fun f->if f.Layer="BldA" then shells.Add f)
    [|for f in (if plateau.Count>0 then plateau else shells) do
        let ring=f.Parts[0]
        let size=if ring.Length>2 then abs(area ring) else 0.f
        if size>0.18f then
            let seed=seedOf ring
            let b=bulk f size seed metre
            let struct(mid,u,h2)=frame ring
            // A winding outline fills only part of its frame.
            let k=sqrt(Math.Clamp(size/max 0.01f (4.f*h2.X*h2.Y),0.35f,1.f))
            if mid.X>=0.f && mid.Y>=0.f && mid.X<unit && mid.Y<unit then
                let tall=if b.Open then min b.Tall 0.75f else b.Tall
                yield Spot(v3 mid.X (h2.Y*2.f*k) mid.Y,h2.X*2.f*k,MathF.Atan2(u.Y,u.X),tall,glance size seed b f.Group metre style ring.Length)|]

/// How built up, wooded and farmed the whole country is, one texel for each tile of zoom 16.
/// Measured from every road and vegetation symbol of the national map; takes under a minute.
let census (archive:Archive) (path:string)=
    let w,h=4864,5120
    let roads,wood,farm=Array.zeroCreate<float32>(w*h),Array.zeroCreate<float32>(w*h),Array.zeroCreate<float32>(w*h)
    Parallel.For(0,h/4,fun j->
        for i in 0..w/4-1 do
            let leaf=open' archive (13760+i) (5824+j)
            let at (p:Vector2)=
                let x,z=int(floor(p.X/64.f)),int(floor(p.Y/64.f))
                if x>=0 && z>=0 && x<4 && z<4 then (j*4+z)*w+i*4+x else -1
            for struct(line,half) in leaf.Roads do
                for k in 1..line.Length-1 do
                    let a,b=line[k-1],line[k]
                    let len=Vector2.Distance(a,b)
                    let n=1+int(len/16.f)
                    for s in 0..n-1 do
                        let c=at(Vector2.Lerp(a,b,(float32 s+0.5f)/float32 n))
                        if c>=0 then roads[c]<-roads[c]+len/float32 n*(half+0.5f)*2.f/4096.f
            for struct(p,mark) in leaf.Marks do
                let c=at p
                if c>=0 then
                    match mark with
                    | Mark.Paddy | Mark.Field->farm[c]<-farm[c]+1.f
                    | _->wood[c]<-wood[c]+1.f) |> ignore
    // A symbol speaks for the kilometre around it.
    let spread (g:float32[])=
        let mutable a,b=g,Array.zeroCreate<float32>(w*h)
        for step,limit in [1,w;w,h] do
            Parallel.For(0,h,fun z->
                for x in 0..w-1 do
                    let at=if step=1 then x else z
                    let i=z*w+x
                    let get d=if at+d>=0 && at+d<limit then a[i+d*step] else 0.f
                    b[i]<-(get -2+4.f*get -1+6.f*a[i]+4.f*get 1+get 2)/16.f) |> ignore
            let c=a
            a<-b;b<-c
        a
    let wood,farm=spread wood,spread farm
    let bytes=Array.zeroCreate<byte>(w*h*3)
    let level steps (v:float32)=byte(MathF.Round(Math.Clamp(v,0.f,1.f)*steps)*255.f/steps)
    for i in 0..w*h-1 do
        let all=wood[i]+farm[i]
        let said=smooth 0.01f 0.12f all
        bytes[3*i]<-level 31.f (roads[i]/0.32f)
        bytes[3*i+1]<-level 21.f (0.5f+said*(wood[i]/max 0.001f all-0.5f))
        bytes[3*i+2]<-level 15.f (said*farm[i]/max 0.001f all)
    use pin=fixed bytes
    let image=Image(Data=NativeInterop.NativePtr.toVoidPtr pin,Width=w,Height=h,Mipmaps=1,Format=PixelFormat.UncompressedR8G8B8)
    if not(CBool.op_Implicit(Raylib.ExportImage(image,path))) then failwithf "%s" path

/// A box with a roof; the shader gives it its size. Height 0 is the foot, 1 the eaves, 2 the ridge.
let private home()=
    let d=Draft()
    let white=Color(255uy,255uy,255uy,255uy)
    let quad code (n:Vector3) a b c e=
        for p in [a;b;c;a;c;e] do d.Put(p,n,code,white,Vector2.Zero)
    let h=0.5f
    quad 0 Vector3.UnitZ (v3 -h 0.f h) (v3 h 0.f h) (v3 h 1.f h) (v3 -h 1.f h)
    quad 0 -Vector3.UnitZ (v3 h 0.f -h) (v3 -h 0.f -h) (v3 -h 1.f -h) (v3 h 1.f -h)
    quad 0 Vector3.UnitX (v3 h 0.f h) (v3 h 0.f -h) (v3 h 1.f -h) (v3 h 1.f h)
    quad 0 -Vector3.UnitX (v3 -h 0.f -h) (v3 -h 0.f h) (v3 -h 1.f h) (v3 -h 1.f -h)
    for s in [-1.f;1.f] do
        for p in [v3 (s*h) 1.f h;v3 (s*h) 1.f -h;v3 (s*h) 2.f 0.f] do d.Put(p,v3 s 0.f 0.f,1,white,Vector2.Zero)
        quad 2 (v3 0.f 0.f s) (v3 -h 1.f (s*h)) (v3 h 1.f (s*h)) (v3 h 2.f 0.f) (v3 -h 2.f 0.f)
    upload d.Data
/// A crown of fifteen faces.
let private crown()=
    let d=Draft()
    let white=Color(255uy,255uy,255uy,255uy)
    let rings=[|struct(0.f,0.34f);struct(0.42f,0.52f);struct(0.80f,0.34f)|]
    let at i r=
        let struct(y,w)=rings[r]
        let a=float32 i*2.f*MathF.PI/5.f+float32 r*0.63f
        v3 (cos a*w) y (sin a*w)
    let put (p:Vector3)=d.Put(p,Vector3.Normalize(v3 p.X ((p.Y-0.36f)*0.9f) p.Z),0,white,Vector2.Zero)
    for i in 0..4 do
        for r in 0..1 do
            put(at i r);put(at i (r+1));put(at (i+1) r)
            put(at (i+1) r);put(at i (r+1));put(at (i+1) (r+1))
        put(at i 2);put(v3 0.f 1.02f 0.f);put(at (i+1) 2)
    upload d.Data

type Realm(archive:Archive,altitude:float->float->float32)=
    let leaves=ConcurrentDictionary<struct(int*int),Lazy<Leaf>>()
    let leaf x z=leaves.GetOrAdd(struct(x,z),fun _->lazy(open' archive x z)).Value
    let box=home()
    let tree=crown()
    // The same loose grid of crowns serves every tile; the map decides which of them exist.
    let copse=
        let r=Random 7
        let k=34
        let step=unit/float32 k
        [|for i in 0..k*k-1 do
            let p=v3 ((float32(i%k)+0.5f+0.8f*(r.NextSingle()-0.5f))*step) 0.f ((float32(i/k)+0.5f+0.8f*(r.NextSingle()-0.5f))*step)
            yield Spot(p,0.75f+0.55f*r.NextSingle(),r.NextSingle()*6.28f,r.NextSingle(),hex 0xffffff)|]
        |> Array.sortBy(fun _->r.Next())
        |> crowd tree
    let near=Dictionary<int*int,struct(Crowd*float32)>()
    let work=Dictionary<int*int,Task<Spot[]>>()
    let mutable job:Task<Land>=null
    let mutable aim=(Int32.MinValue,0)
    let mutable shown:(int*int) voption=ValueNone
    let mutable heights:float32[]=[||]
    let mutable cover,ground=0u,0u
    let mutable spires:Crowd=noCrowd
    // A new sheet is sent to the graphics card in slices.
    let mutable parcel:Land voption=ValueNone
    let mutable nextCover,nextGround,row=0u,0u,0
    let mutable level=0.f
    let mutable strength=0.f
    let sample (x:float32) (z:float32)=
        let fx,fz=Math.Clamp(x/4.f-0.5f,0.f,float32 coarse-1.01f),Math.Clamp(z/4.f-0.5f,0.f,float32 coarse-1.01f)
        let i,j=int fx,int fz
        let u,v=fx-float32 i,fz-float32 j
        let k=j*coarse+i
        (heights[k]*(1.f-u)+heights[k+1]*u)*(1.f-v)+(heights[k+coarse]*(1.f-u)+heights[k+coarse+1]*u)*v
    let send blocking=
        match parcel with
        | ValueSome land->
            if nextCover=0u then
                nextCover<-emptyTexture 4 size
                nextGround<-emptyTexture 0 coarse
                row<-0
            let lines=if blocking then size else 128
            pourBytes nextCover size row (min lines (size-row)) land.Pixels
            row<-row+lines
            if row>=size then
                pourFloats nextGround coarse land.Heights
                mipmaps nextCover
                if cover<>0u then
                    Rlgl.UnloadTexture cover
                    Rlgl.UnloadTexture ground
                    disperse spires
                cover<-nextCover;ground<-nextGround
                nextCover<-0u;nextGround<-0u
                heights<-land.Heights
                spires<-crowd box land.Spires
                shown<-ValueSome land.Corner
                parcel<-ValueNone
        | _->()
    member _.Cover=cover
    member _.Ground=ground
    member _.Spires=spires
    member _.Copse=copse
    member _.Strength=strength
    /// Metres above the sea at the focus.
    member _.Level=level
    /// Corner of the sheet in tiles of zoom 16.
    member _.Corner=match shown with ValueSome(x,z)->x*4,z*4 | _->0,0
    member _.Houses=near
    /// Keep the country around a point of the map, given in tiles.
    member _.Tend(x:float,z:float,dt:float32,blocking)=
        let cx,cz=int(floor(x/4.)),int(floor(z/4.))
        let ax,az=fst aim+side/2,snd aim+side/2
        // Start again when the traveller has left the middle of the sheet.
        if fst aim=Int32.MinValue || abs(x/4.-float ax)>0.85 || abs(z/4.-float az)>0.85 then
            if isNull job || job.IsCompleted || blocking then
                aim<-int(Math.Round(x/4.))-side/2,int(Math.Round(z/4.))-side/2
                let corner=aim
                for KeyValue(struct(a,b),_) in leaves do
                    if abs(a-cx)>9 || abs(b-cz)>9 then leaves.TryRemove(struct(a,b)) |> ignore
                job<-Task.Run(fun ()->
                    let a,b=corner
                    survey leaf (fun i j->altitude (float a*4.+(float i+0.5)/16.) (float b*4.+(float j+0.5)/16.)) corner)
        if blocking && not(isNull job) then job.Wait()
        if not(isNull job) && job.IsCompleted && parcel.IsNone then
            if job.IsCompletedSuccessfully then parcel<-ValueSome job.Result
            job<-null
        send blocking
        let inside=
            match shown with
            | ValueSome(a,b)->
                let u,v=x/4.-float a,z/4.-float b
                if u>1.5 && v>1.5 && u<float side-1.5 && v<float side-1.5 then ValueSome(struct(u,v)) else ValueNone
            | _->ValueNone
        match inside with
        | ValueSome(struct(u,v))->
            let now=sample (float32(u*256.)) (float32(v*256.))
            level<-if blocking || strength<=0.f then now else level+(now-level)*(1.f-exp(-1.5f*dt))
            strength<-if blocking then 1.f else min 1.f (strength+dt*1.4f)
        | _->
            strength<-0.f
            level<-altitude x z
        // Houses, nearest tiles first.
        let tx,tz=int(floor x),int(floor z)
        for key in Seq.toArray near.Keys do
            if abs(fst key-tx)>ring+2 || abs(snd key-tz)>ring+2 then
                let struct(c,_)=near[key]
                disperse c
                near.Remove key |> ignore
        let wanted=[|for i in -ring..ring do for j in -ring..ring do if i*i+j*j<=ring*ring+4 then yield tx+i,tz+j|]
        for key in wanted do
            if not(near.ContainsKey key || work.ContainsKey key) && (blocking || work.Count<3) then
                work.Add(key,Task.Run(fun ()->hamlet archive (fst key) (snd key)))
        let mutable sent=0
        for key in Seq.toArray work.Keys do
            let t=work[key]
            if blocking || (t.IsCompleted && sent<2) then
                near[key]<-struct(crowd box t.Result,(if blocking then 1.f else 0.f))
                work.Remove key |> ignore
                sent<-sent+1
        for key in Seq.toArray near.Keys do
            let struct(c,g)=near[key]
            if g<1.f then near[key]<-struct(c,min 1.f (g+dt*2.2f))
    interface IDisposable with
        member _.Dispose()=
            if not(isNull job) then (try job.Wait() with _->())
            for t in work.Values do (try t.Wait() with _->())
            for struct(c,_) in near.Values do disperse c
            disperse copse
            disperse spires
            free box
            free tree
            for t in [cover;ground;nextCover;nextGround] do if t<>0u then Rlgl.UnloadTexture t
