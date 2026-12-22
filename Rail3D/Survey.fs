module Rail3D.Survey

open System
open System.Numerics
open System.Collections.Concurrent
open System.Collections.Generic
open LibTessDotNet
open Rail3D.Atlas

/// Land cover is not part of the national vector tiles. It is inferred here
/// from vegetation symbols, contour lines, place names and what is built nearby.
let N=128
let cell=0.5f
let private margin=32
let private G=N+2*margin

type Mark=Paddy=1|Field=2|Broadleaf=3|Conifer=4|Bamboo=5|Waste=6|Park=7|Shrine=8|School=9|Precinct=10
type Sheet={
    Base:Feature[]
    Houses:Feature[]
    Metre:float32
    Built:float32[]
    Ways:byte[]          // 1 lane, 2 street, 3 railway
    Wet:byte[]           // 1 inland, 2 sea
    Slope:byte[]
    Marks:struct(Vector2*Mark)[] }

let area (ring:Vector2[])=
    let mutable s=0.f
    for i in 0..ring.Length-1 do
        let a,b=ring[i],ring[(i+1)%ring.Length]
        s<-s+a.X*b.Y-a.Y*b.X
    s*0.5f
let centroid (ring:Vector2[])=
    let mutable c=Vector2.Zero
    for v in ring do c<-c+v
    c/float32 ring.Length
let seedOf (ring:Vector2[])=
    let c=centroid ring
    int((uint32(abs(c.X)*9173.f)*2654435761u ^^^ uint32(abs(c.Y)*7919.f)*2246822519u) >>> 5)
/// Metres per map unit at a tile row.
let metreAt tz=611.496f/MathF.Cosh(MathF.PI*(1.f-(float32 tz+0.5f)/32768.f))/64.f

type Bulk={High:bool;Tall:float32;Known:bool;Open:bool}
let bulk (f:Feature) (size:float32) seed metre=
    let known=f.Height>0.f && f.Height<650.f
    let openSided=f.Code=3003 || f.Code=3111 || f.Group.Contains "駅舎"
    let high=if known then f.Height>11.3f || size>13.f else size*metre*metre>=30.f && (f.Code=3102 || f.Code=3103 || f.Code=3112 || f.Code=3002 || size>11.f)
    let tall=
        if known then max 0.3f (f.Height/metre)
        elif f.Floors>0 then (3.2f*float32 f.Floors+0.6f)/metre
        elif openSided then 5.2f/metre
        // Nobody builds two floors on the ground of a garden shed.
        elif size*metre*metre<16.f then (2.5f+float32(seed%4)*0.15f)/metre
        elif high then (if size>70.f then 13.f+float32(seed%5)*3.2f elif size>36.f then 14.f+float32(seed%9)*4.2f else 10.f+float32(seed%6)*3.4f)/metre
        else (6.2f+float32(seed%5)*0.55f)/metre
    {High=high;Tall=tall;Known=known;Open=openSided && size>0.3f}

let private fill (grid:'a[]) (value:'a) (parts:Vector2[][])=
    let mutable lo,hi=infinityf,-infinityf
    for p in parts do for v in p do lo<-min lo v.Y;hi<-max hi v.Y
    let xs=ResizeArray<float32>()
    for iz in max 0 (int(lo/cell-0.5f))..min (N-1) (int(hi/cell+0.5f)) do
        let z=(float32 iz+0.5f)*cell
        xs.Clear()
        for p in parts do
            let mutable a=p[p.Length-1]
            for b in p do
                if (a.Y>z)<>(b.Y>z) then xs.Add(a.X+(b.X-a.X)*(z-a.Y)/(b.Y-a.Y))
                a<-b
        xs.Sort()
        for k in 0..xs.Count/2-1 do
            for ix in max 0 (int(ceil(xs[2*k]/cell-0.5f)))..min (N-1) (int(floor(xs[2*k+1]/cell-0.5f))) do grid[iz*N+ix]<-value
let private stroke (mark:int->unit) (parts:Vector2[][]) (radius:float32)=
    for p in parts do
        for i in 1..p.Length-1 do
            let a,b=p[i-1],p[i]
            let d=b-a
            let len2=max 1e-6f (d.LengthSquared())
            for iz in max 0 (int((min a.Y b.Y-radius)/cell))..min (N-1) (int((max a.Y b.Y+radius)/cell)) do
                for ix in max 0 (int((min a.X b.X-radius)/cell))..min (N-1) (int((max a.X b.X+radius)/cell)) do
                    let q=Vector2((float32 ix+0.5f)*cell,(float32 iz+0.5f)*cell)
                    let t=Math.Clamp(Vector2.Dot(q-a,d)/len2,0.f,1.f)
                    if Vector2.DistanceSquared(q,a+d*t)<radius*radius then mark(iz*N+ix)

let roadWidth (f:Feature)=
    if f.Width>0.f then f.Width/955.f
    else
        match f.Size with
        | "19.5m以上"->3.0f
        | "13m-19.5m未満"->2.0f
        | "5.5m-13m未満"->1.3f
        | "3m-5.5m未満"->0.66f
        | _->0.40f
let private green=[|"公園";"庭園";"緑地";"御苑";"外苑";"植物園";"動物園";"霊園";"墓園";"神宮";"城跡";"古墳";"苑地";"遊園"|]
let private marksOf (f:Feature)=
    let at m=f.Parts |> Array.collect(fun p->p |> Array.truncate 1 |> Array.map(fun v->struct(v,m)))
    match f.Code with
    | 6311->at Mark.Paddy
    | 6312|6313|6314->at Mark.Field
    | 6321|6324->at Mark.Broadleaf
    | 6322|6325->at Mark.Conifer
    | 6323->at Mark.Bamboo
    | 6326|6327->at Mark.Waste
    | 3231|3232->at Mark.Shrine
    | 885 when f.Text.EndsWith "学校" || f.Text.EndsWith "大学"->at Mark.School
    | _ when green |> Array.exists(fun s->f.Text.EndsWith s)->at Mark.Park
    | _->[||]
let read (archive:Archive) (extra:int->int->byte[]) tx tz=
    let metre=metreAt tz
    let items,shells,plateau=ResizeArray<Feature>(),ResizeArray<Feature>(),ResizeArray<Feature>()
    parse (archive.Tile(16,tx,tz)) (fun f->if f.Layer="BldA" then shells.Add f else items.Add f)
    let urban=archive.UrbanTile(tx,tz)
    if urban.Length>0 then parse urban (fun f->if f.Kind=3 && f.Layer="PLATEAU_2023_LOD0" then plateau.Add f)
    let houses=if plateau.Count>0 then plateau else shells
    if houses.Count=0 && (items |> Seq.filter(fun f->f.Layer="RdCL") |> Seq.length)>5 then
        let more=extra tx tz
        if more.Length>0 then parse more (fun f->if f.Layer="building" && f.Kind=3 then houses.Add f)
    let built=Array.zeroCreate<float32>(N*N)
    let ways,wet,slope=Array.zeroCreate<byte>(N*N),Array.zeroCreate<byte>(N*N),Array.zeroCreate<byte>(N*N)
    for f in items do
        match f.Layer with
        | "WA"->fill wet (if f.Code=5100 then 2uy else 1uy) f.Parts
        | "Cntr"->stroke (fun i->slope[i]<-1uy) f.Parts 0.36f
        | "RdCL"->
            let w=roadWidth f
            let v=if w>=1.2f then 2uy else 1uy
            stroke (fun i->if ways[i]<v then ways[i]<-v) f.Parts (w*0.5f)
        | "RailTrCL" when f.Code<>2804 && f.Code<>2814 && f.Code<2830->stroke (fun i->ways[i]<-3uy) f.Parts 0.36f
        | _->()
    for f in houses do
        let size=abs(area f.Parts[0])
        if size>0.005f then
            let b=bulk f size (seedOf f.Parts[0]) metre
            fill built b.Tall f.Parts
    {Base=items.ToArray();Houses=houses.ToArray();Metre=metre;Built=built;Ways=ways;Wet=wet;Slope=slope
     Marks=items |> Seq.filter(fun f->f.Layer="Anno") |> Seq.collect marksOf |> Seq.toArray}

type Library(archive:Archive,extra:int->int->byte[])=
    let sheets=ConcurrentDictionary<int*int,Lazy<Sheet>>()
    member _.Get(tx,tz)=
        sheets.GetOrAdd((tx,tz),fun (x,z)->lazy(read archive extra x z)).Value
    member _.Forget key=sheets.TryRemove(key:int*int) |> ignore
    member _.Trim(x,z,keep)=
        for key in sheets.Keys do
            if abs(fst key-x)>keep || abs(snd key-z)>keep then sheets.TryRemove key |> ignore

/// Cut a footprint to one tile.
let private within (ring:Vector2[])=
    let cut (inside:Vector2->bool) (cross:Vector2->Vector2->Vector2) (r:Vector2[])=
        [|for i in 0..r.Length-1 do
            let a,b=r[i],r[(i+1)%r.Length]
            if inside a then yield a
            if inside a<>inside b then yield cross a b|]
    let x v (a:Vector2) (b:Vector2)=Vector2.Lerp(a,b,(v-a.X)/(b.X-a.X))
    let y v (a:Vector2) (b:Vector2)=Vector2.Lerp(a,b,(v-a.Y)/(b.Y-a.Y))
    ring |> cut (fun p->p.X>=0.f) (x 0.f) |> cut (fun p->p.X<=64.f) (x 64.f) |> cut (fun p->p.Y>=0.f) (y 0.f) |> cut (fun p->p.Y<=64.f) (y 64.f)

/// Tiles overlap by a narrow margin, so a building on the border is in both of
/// them, cut short in each. Put it together again and give it to one tile only.
let whole (library:Library) tx tz=
    let sheets=Array.init 9 (fun i->library.Get(tx+i%3-1,tz+i/3-1))
    let boxOf (f:Feature)=
        let mutable lo,hi=Vector2 1e9f,Vector2 -1e9f
        for p in f.Parts[0] do lo<-Vector2.Min(lo,p);hi<-Vector2.Max(hi,p)
        struct(lo,hi)
    let boxes=sheets |> Array.map(fun s->lazy(s.Houses |> Array.map boxOf))
    let sides=[|-1,0;1,0;0,-1;0,1|]
    let over struct(lo:Vector2,hi:Vector2) side=
        match side with
        | -1,_->lo.X<0.f && hi.X>0.f
        | 1,_->lo.X<64.f && hi.X>64.f
        | _,-1->lo.Y<0.f && hi.Y>0.f
        | _->lo.Y<64.f && hi.Y>64.f
    // Where the outline passes the border; the same numbers in both tiles.
    let crossing (f:Feature) (sx,sz) at=
        let hits=ResizeArray<float32>()
        for ring in f.Parts do
            for i in 0..ring.Length-1 do
                let a,b=ring[i],ring[(i+1)%ring.Length]
                let struct(a0,b0,a1,b1)=if sx<>0 then struct(a.X,b.X,a.Y,b.Y) else struct(a.Y,b.Y,a.X,b.X)
                if (a0>at)<>(b0>at) then hits.Add(a1+(b1-a1)*(at-a0)/(b0-a0))
        hits.Sort()
        hits
    let partner tile i (sx,sz)=
        let f=sheets[tile].Houses[i]
        let mine=crossing f (sx,sz) (if sx+sz>0 then 64.f else 0.f)
        let other=tile+sx+3*sz
        let list=sheets[other].Houses
        let mutable found= -1
        for j in 0..list.Length-1 do
            if found<0 && over boxes[other].Value[j] (-sx,-sz) && list[j].Code=f.Code && list[j].Height=f.Height then
                let theirs=crossing list[j] (sx,sz) (if sx+sz>0 then 0.f else 64.f)
                if theirs.Count=mine.Count && Seq.forall2(fun a b->abs(a-b)<0.06f) mine theirs then found<-j
        found
    [|for i in 0..sheets[4].Houses.Length-1 do
        let f=sheets[4].Houses[i]
        let struct(lo,hi)=boxes[4].Value[i]
        if lo.X>=0.f && lo.Y>=0.f && hi.X<=64.f && hi.Y<=64.f then yield f
        elif hi.X<=0.f || hi.Y<=0.f || lo.X>=64.f || lo.Y>=64.f then ()
        else
            let pieces=ResizeArray [struct(4,i)]
            let mutable sound=true
            let mutable k=0
            while sound && k<pieces.Count do
                let struct(tile,j)=pieces[k]
                for sx,sz in sides do
                    if sound && over boxes[tile].Value[j] (sx,sz) then
                        let x,z=tile%3+sx,tile/3+sz
                        if x<0 || z<0 || x>2 || z>2 then sound<-false
                        else
                            let n=partner tile j (sx,sz)
                            if n<0 then sound<-false
                            elif not(pieces.Contains(struct(z*3+x,n))) then pieces.Add(struct(z*3+x,n))
                k<-k+1
            // Every tile the building touches must come to the same answer.
            let spread (pick:int->int)=
                let v=pieces |> Seq.map(fun (struct(tile,_))->pick tile)
                Seq.max v-Seq.min v
            if spread(fun t->t%3)>1 || spread(fun t->t/3)>1 then sound<-false
            if not sound then
                // Too large, or not matched: each tile keeps to its own side.
                let parts=f.Parts |> Array.map within |> Array.filter(fun p->p.Length>2)
                if parts.Length>0 && abs(area f.Parts[0])>0.f then yield {f with Parts=parts}
            else
                let owner=
                    pieces |> Seq.maxBy(fun (struct(tile,j))->
                        let struct(lo,hi)=boxes[tile].Value[j]
                        let d=Vector2.Min(hi,Vector2 64.f)-Vector2.Max(lo,Vector2.Zero)
                        struct(MathF.Round(d.X*d.Y,1),tx+tile%3,tz+tile/3))
                if owner=struct(4,i) then
                    let t=Tess()
                    for struct(tile,j) in pieces do
                        let o=Vector2(float32(tile%3-1),float32(tile/3-1))*64.f
                        for p in sheets[tile].Houses[j].Parts do
                            if p.Length>2 then t.AddContour(p |> Array.map(fun v->ContourVertex(Vec3(v.X+o.X,v.Y+o.Y,0.f),null)),ContourOrientation.Original)
                    t.Tessellate(WindingRule.NonZero,ElementType.BoundaryContours,3)
                    let rings=
                        Array.init t.ElementCount (fun e->
                            Array.init t.Elements[2*e+1] (fun v->let q=t.Vertices[t.Elements[2*e]+v].Position in Vector2(q.X,q.Y)))
                        |> Array.filter(fun r->r.Length>2 && abs(area r)>0.002f)
                        |> Array.sortByDescending(fun r->abs(area r))
                    if rings.Length>0 then yield {f with Parts=rings}|]

let private blur (src:float32[]) w r=
    // Two box passes in each direction are close enough to a Gaussian.
    let mutable a=Array.copy src
    let mutable b=Array.zeroCreate<float32> src.Length
    let k=1.f/float32(2*r+1)
    let run (s:float32[]) (d:float32[]) stride step=
        for j in 0..w-1 do
            let o=j*step
            let mutable sum=s[o]*float32 r
            for i in 0..r do sum<-sum+s[o+min i (w-1)*stride]
            for i in 0..w-1 do
                d[o+i*stride]<-sum*k
                sum<-sum+s[o+min (i+r+1) (w-1)*stride]-s[o+max (i-r) 0*stride]
    for _ in 1..2 do
        run a b 1 w
        run b a w 1
    a
/// Exact Euclidean distance to the nearest set cell, in cells.
let private distances (set:bool[]) w=
    let inf=1e9f
    let f=set |> Array.map(fun s->if s then 0.f else inf)
    let line=Array.zeroCreate<float32> w
    let v=Array.zeroCreate<int> w
    let z=Array.zeroCreate<float32>(w+1)
    let pass o stride=
        for i in 0..w-1 do line[i]<-f[o+i*stride]
        let mutable k=0
        v[0]<-0;z[0]<- -inf;z[1]<-inf
        for q in 1..w-1 do
            let cross p=((line[q]+float32(q*q))-(line[p]+float32(p*p)))/float32(2*(q-p))
            let mutable s=cross v[k]
            while k>0 && s<=z[k] do
                k<-k-1
                s<-cross v[k]
            k<-k+1
            v[k]<-q;z[k]<-s;z[k+1]<-inf
        k<-0
        for q in 0..w-1 do
            while z[k+1]<float32 q do k<-k+1
            let d=float32(q-v[k])
            f[o+q*stride]<-min inf (d*d+line[v[k]])
    for x in 0..w-1 do pass x w
    for y in 0..w-1 do pass (y*w) 1
    f |> Array.map sqrt

type Land={
    Relief:byte[]
    Cover:byte[]
    Axis:Vector2
    /// Distance from a point to the nearest building, road, rail or water.
    Room:Vector2->float32
    ToWater:Vector2->float32
    Wood:Vector2->float32
    Park:Vector2->float32
    Soil:Vector2->float32
    Paved:Vector2->float32
    Dense:Vector2->float32
    /// Height of what is built nearby, averaged.
    Tall:Vector2->float32
    Crop:Vector2->float32;Kind:Vector2->Mark
    /// Moles, piers and quays: narrow ground in the sea.
    Pier:Vector2->float32
    Surface:Vector2->int
    /// A street or a lane, but no railway.
    Way:Vector2->bool }        // 0 land, 1 inland water, 2 sea

let smooth a b (x:float32)=
    let t=Math.Clamp((x-a)/(b-a),0.f,1.f)
    t*t*(3.f-2.f*t)
let chance x y=
    let mutable v=uint32 x*1664525u+1013904223u
    let mutable w=uint32 y*1664525u+1013904223u
    v<-v+w*1664525u;w<-w+v*1664525u
    v<-v ^^^ (v>>>16);w<-w ^^^ (w>>>16)
    v<-v+w*1664525u
    float32((v ^^^ (v>>>13)) &&& 0xffffffu)/16777215.f

/// Orientation of a footprint and its tight box: centre, axis, half extents.
let frame (ring:Vector2[])=
    let mutable best=infinityf
    let mutable result=struct(Vector2.Zero,Vector2.UnitX,Vector2.Zero)
    for i in 0..ring.Length-1 do
        let e=ring[(i+1)%ring.Length]-ring[i]
        let len=e.Length()
        if len>0.12f then
            let u=e/len
            let w=Vector2(-u.Y,u.X)
            let mutable a,b,c,d=infinityf,-infinityf,infinityf,-infinityf
            for p in ring do
                let s,t=Vector2.Dot(p,u),Vector2.Dot(p,w)
                a<-min a s;b<-max b s;c<-min c t;d<-max d t
            let size=(b-a)*(d-c)
            if size<best then
                best<-size
                let centre=u*((a+b)*0.5f)+w*((c+d)*0.5f)
                result<-if b-a>=d-c then struct(centre,u,Vector2((b-a)*0.5f,(d-c)*0.5f)) else struct(centre,w,Vector2((d-c)*0.5f,(b-a)*0.5f))
    if best=infinityf then struct(centroid ring,Vector2.UnitX,Vector2(0.1f,0.1f)) else result

let land (library:Library) tx tz (houses:Feature[]) (extra:struct(Vector2*Mark)[])=
    let sheets=Array.init 9 (fun i->library.Get(tx+i%3-1,tz+i/3-1))
    let own=sheets[4]
    let gather (pick:Sheet->int->'a)=
        Array.init (G*G) (fun k->
            let x,z=k%G-margin+N,k/G-margin+N
            pick sheets[z/N*3+x/N] ((z%N)*N+x%N))
    let height=gather(fun s i->s.Built[i])
    let ways=gather(fun s i->s.Ways[i])
    let wet=gather(fun s i->s.Wet[i])
    let density=blur (height |> Array.map(fun h->if h>0.f then 1.f else 0.f)) G 9
    let traffic=blur (ways |> Array.map(fun w->if w>0uy then 1.f else 0.f)) G 9
    let relief=blur (height |> Array.map(min 9.f)) G 2
    let slope=blur (gather(fun s i->float32 s.Slope[i])) G 8
    let obstacles=distances (Array.init (G*G) (fun i->height[i]>0.f || ways[i]>0uy || wet[i]>0uy)) G
    let anyWet=Array.exists((<)0uy) wet
    let shore=
        if not anyWet then Array.create (G*G) 99.f else
        let inside=distances (wet |> Array.map((=)0uy)) G
        let outside=distances (wet |> Array.map((<)0uy)) G
        Array.map2 max inside outside
    let marks=
        [|for i in 0..8 do
            let o=Vector2(float32(i%3-1)*64.f,float32(i/3-1)*64.f)
            for struct(p,m) in sheets[i].Marks do struct(p+o,m)
          yield! extra|]
    // Parks and school grounds fill the street block their name sits in.
    let W=3*N
    let blocks=Array.zeroCreate<float32>(G*G)
    let grounds=Array.zeroCreate<float32>(G*G)
    let gravel=Array.zeroCreate<float32>(G*G)
    let seen=Dictionary<int,int>()
    let mutable visit=0
    let stamp=Array.zeroCreate<int>(W*W)
    let queue=Queue<int>()
    for struct(p,m) in marks do
        if m=Mark.Park || m=Mark.School || m=Mark.Shrine || m=Mark.Precinct then
            let limit=match m with Mark.Park->30.f | Mark.School->15.f | Mark.Precinct->24.f | _->6.5f
            if p.X> -limit-2.f && p.Y> -limit-2.f && p.X<66.f+limit && p.Y<66.f+limit then
                visit<-visit+1
                queue.Clear()
                let push x z=
                    if x>=0 && z>=0 && x<W && z<W && stamp[z*W+x]<>visit then
                        stamp[z*W+x]<-visit
                        let s=sheets[z/N*3+x/N]
                        let i=(z%N)*N+x%N
                        let q=Vector2((float32(x-N)+0.5f)*cell,(float32(z-N)+0.5f)*cell)
                        let d=Vector2.Distance(p,q)
                        if s.Ways[i]<2uy && s.Wet[i]=0uy && d<limit then
                            queue.Enqueue(z*W+x)
                            let gx,gz=x-N+margin,z-N+margin
                            if gx>=0 && gz>=0 && gx<G && gz<G then
                                let k=gz*G+gx
                                let v=1.f-smooth (limit*0.72f) limit d
                                let v=v*(1.f-smooth 0.24f 0.48f density[k])
                                if m=Mark.School then grounds[k]<-max grounds[k] v else blocks[k]<-max blocks[k] v
                                if m=Mark.Shrine || m=Mark.Precinct then gravel[k]<-max gravel[k] v
                push (int(p.X/cell)+N) (int(p.Y/cell)+N)
                while queue.Count>0 do
                    let k=queue.Dequeue()
                    let x,z=k%W,k/W
                    push(x+1) z;push(x-1) z;push x (z+1);push x (z-1)
    ignore seen
    let kinds=Array.create (G*G) Mark.Broadleaf
    let pier=
        if not(Array.exists((=)2uy) wet) then Array.zeroCreate<float32>(G*G) else
        let dry=blur (wet |> Array.map(fun v->if v>0uy then 0.f else 1.f)) G 11
        let sea=blur (wet |> Array.map(fun v->if v=2uy then 1.f else 0.f)) G 11
        Array.init (G*G) (fun k->(1.f-smooth 0.48f 0.62f dry[k])*smooth 0.22f 0.40f sea[k])
    let paved,grass,soil,paddy,field,wood=(let z()=Array.zeroCreate<float32>(G*G) in z(),z(),z(),z(),z(),z())
    let trodden=Array.zeroCreate<float32>(G*G)
    let plants=marks |> Array.filter(fun (struct(_,m))->m<=Mark.Waste)
    for k in 0..G*G-1 do
        let q=Vector2((float32(k%G-margin)+0.5f)*cell,(float32(k/G-margin)+0.5f)*cell)
        let mutable near=infinityf
        let mutable kind=Mark.Waste
        for struct(p,m) in plants do
            let d=Vector2.DistanceSquared(p,q)
            if d<near then near<-d;kind<-m
        let reach=1.f-smooth 9.f 17.f (sqrt near)
        let town=max pier[k] (smooth 0.05f 0.24f (density[k]+traffic[k]*0.10f))
        let hill=smooth 0.11f 0.24f slope[k]*(1.f-0.7f*town)
        let rural=reach*(1.f-town*0.92f)
        let isWood=kind=Mark.Broadleaf || kind=Mark.Conifer || kind=Mark.Bamboo
        let w=max (if isWood then rural else 0.f) (if kind=Mark.Paddy || kind=Mark.Field then hill*0.25f*(1.f-reach) else hill)
        wood[k]<-w
        paddy[k]<-(if kind=Mark.Paddy then rural*(1.f-w) else 0.f)
        field[k]<-(if kind=Mark.Field then rural*(1.f-w) else 0.f)
        let used=min 1.f (w+paddy[k]+field[k])
        let park=blocks[k]
        let school=grounds[k]*smooth 2.f 4.5f obstacles[k]
        paved[k]<-max 0.f (town*(1.f-used)*(1.f-park*0.92f)*(1.f-school))
        soil[k]<-school+park*(0.24f+0.34f*gravel[k])
        // The yard itself is laid out later; the ground around it is trodden and partly paved.
        trodden[k]<-soil[k]-school*0.72f
        grass[k]<-max 0.f ((1.f-used)*(1.f-town)*(1.f-school)+park*(0.72f-0.28f*gravel[k]))
        kinds[k]<-if isWood then kind elif slope[k]>0.17f then Mark.Conifer else Mark.Broadleaf
    let pack=Array.zeroCreate<byte>(130*130*4)
    let pack2=Array.zeroCreate<byte>(130*130*4)
    let b (v:float32)=byte(Math.Clamp(v,0.f,1.f)*255.f+0.5f)
    for z in 0..129 do
        for x in 0..129 do
            let k=(z-1+margin)*G+x-1+margin
            let o=(z*130+x)*4
            pack[o]<-b(paved[k]+0.72f*grounds[k]*smooth 2.f 4.5f obstacles[k]);pack[o+1]<-b grass[k];pack[o+2]<-b trodden[k];pack[o+3]<-b(relief[k]*0.1f)
            pack2[o]<-b paddy[k];pack2[o+1]<-b field[k];pack2[o+2]<-b wood[k];pack2[o+3]<-b(max 0.f (shore[k]-0.5f)*cell/8.f)
    // Streets agree on a direction, modulo a right angle.
    let mutable sum=Vector2.Zero
    for s in sheets do
        for f in s.Base do
            if f.Layer="RdCL" then
                for p in f.Parts do
                    for i in 1..p.Length-1 do
                        let d=p[i]-p[i-1]
                        let a=4.f*MathF.Atan2(d.Y,d.X)
                        sum<-sum+Vector2(cos a,sin a)*d.Length()
    let angle=if sum=Vector2.Zero then 0.f else MathF.Round(MathF.Atan2(sum.Y,sum.X)*0.25f*36.f/MathF.PI)*MathF.PI/36.f
    let look (a:float32[]) (p:Vector2)=
        let x=Math.Clamp(int(floor(p.X/cell))+margin,0,G-1)
        let z=Math.Clamp(int(floor(p.Y/cell))+margin,0,G-1)
        a[z*G+x]
    let index (p:Vector2)=Math.Clamp(int(floor(p.Y/cell))+margin,0,G-1)*G+Math.Clamp(int(floor(p.X/cell))+margin,0,G-1)
    {Relief=pack;Cover=pack2;Axis=Vector2(cos angle,sin angle)
     Room=(fun p->look obstacles p*cell);ToWater=(fun p->look shore p*cell)
     Wood=look wood;Park=look blocks;Soil=look soil;Paved=look paved;Dense=look density;Tall=look relief
     Pier=look pier;Crop=(fun p->look paddy p+look field p);Kind=(fun p->kinds[index p]);Surface=(fun p->int wet[index p])
     Way=(fun p->let w=ways[index p] in w=1uy || w=2uy)}
