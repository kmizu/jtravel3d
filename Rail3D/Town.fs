module Rail3D.Town

open System
open System.Numerics
open System.Collections.Generic
open LibTessDotNet
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Survey
open Rail3D.Flora

let at (p:Vector2) y=Vector3(p.X,y,p.Y)
let side (d:Vector2)=Vector2(-d.Y,d.X)
let norm (d:Vector2)=let l=d.Length() in if l>1e-6f then d/l else Vector2.UnitX

// Clipping -----------------------------------------------------------------

/// Sutherland-Hodgman against the tile square.
let clipRing (ring:Vector2[])=
    let mutable poly=ResizeArray ring
    for edge in 0..3 do
        if poly.Count>0 then
            let inside (p:Vector2)=match edge with 0->p.X>=0.f | 1->p.X<=unit | 2->p.Y>=0.f | _->p.Y<=unit
            let cross (a:Vector2) (b:Vector2)=
                let t=match edge with 0->(0.f-a.X)/(b.X-a.X) | 1->(unit-a.X)/(b.X-a.X) | 2->(0.f-a.Y)/(b.Y-a.Y) | _->(unit-a.Y)/(b.Y-a.Y)
                let p=a+(b-a)*t
                match edge with 0->Vector2(0.f,p.Y) | 1->Vector2(unit,p.Y) | 2->Vector2(p.X,0.f) | _->Vector2(p.X,unit)
            let next=ResizeArray()
            let mutable a=poly[poly.Count-1]
            for b in poly do
                if inside b then
                    if not(inside a) then next.Add(cross a b)
                    next.Add b
                elif inside a then next.Add(cross a b)
                a<-b
            poly<-next
    poly.ToArray()
/// Parts of a polyline inside the tile.
let clipLine (line:Vector2[])=
    let result=ResizeArray<Vector2[]>()
    let current=ResizeArray<Vector2>()
    let flush()=
        if current.Count>1 then result.Add(current.ToArray())
        current.Clear()
    for i in 1..line.Length-1 do
        let a,b=line[i-1],line[i]
        let d=b-a
        let mutable t0,t1=0.f,1.f
        let test p q=
            if p=0.f then (if q<0.f then t1<- -1.f)
            else
                let r=q/p
                if p<0.f then t0<-max t0 r else t1<-min t1 r
        test -d.X a.X;test d.X (unit-a.X);test -d.Y a.Y;test d.Y (unit-a.Y)
        if t0<t1 then
            let p,q=a+d*t0,a+d*t1
            if current.Count=0 then current.Add p
            elif t0>0.f then flush();current.Add p
            current.Add q
            if t1<1.f then flush()
        else flush()
    flush()
    result.ToArray()

[<Struct>]
type private Corner={P:Vector3;U:Vector2}
let private emit (d:Draft) (a:Corner) (b:Corner) (c:Corner) n code col k=
    let inside (v:Corner)=v.P.X>=0.f && v.P.Z>=0.f && v.P.X<=unit && v.P.Z<=unit
    let put (v:Corner)=d.Put(v.P,n,code,col,v.U,k)
    if inside a && inside b && inside c then put a;put b;put c
    else
        let mutable poly=ResizeArray [a;b;c]
        for edge in 0..3 do
            if poly.Count>0 then
                let dist (v:Corner)=match edge with 0->v.P.X | 1->unit-v.P.X | 2->v.P.Z | _->unit-v.P.Z
                let next=ResizeArray()
                let mutable p=poly[poly.Count-1]
                for q in poly do
                    let s,t=dist p,dist q
                    if (s>=0.f)<>(t>=0.f) then
                        let w=s/(s-t)
                        next.Add {P=Vector3.Lerp(p.P,q.P,w);U=Vector2.Lerp(p.U,q.U,w)}
                    if t>=0.f then next.Add q
                    p<-q
                poly<-next
        for i in 2..poly.Count-1 do put poly[0];put poly[i-1];put poly[i]

/// Mitred left and right offsets for each vertex of a polyline.
let miters (line:Vector2[])=
    Array.init line.Length (fun i->
        let n0=if i>0 then side(norm(line[i]-line[i-1])) else Vector2.Zero
        let n1=if i<line.Length-1 then side(norm(line[i+1]-line[i])) else Vector2.Zero
        let n=norm(n0+n1)
        let k=Vector2.Dot(n,(if i>0 then n0 else n1))
        n/max 0.5f k)
let lengths (line:Vector2[])=
    let l=Array.zeroCreate<float32> line.Length
    for i in 1..line.Length-1 do l[i]<-l[i-1]+Vector2.Distance(line[i-1],line[i])
    l
/// Extends ends that touch the tile border, so clipped ribbons meet exactly.
let private overrun (line:Vector2[]) reach=
    let edge (p:Vector2)=p.X<0.03f || p.Y<0.03f || p.X>unit-0.03f || p.Y>unit-0.03f
    let copy=Array.copy line
    let n=copy.Length
    if edge copy[0] then copy[0]<-copy[0]-norm(copy[1]-copy[0])*reach
    if edge copy[n-1] then copy[n-1]<-copy[n-1]+norm(copy[n-1]-copy[n-2])*reach
    copy
let ribbon (d:Draft) (line:Vector2[]) (high:float32[]) (left:float32) (right:float32) (y:float32) code col (k:Vector4)=
    let wide=max (abs left) (abs right)
    let start=if line.Length>1 then Vector2.Distance(line[0],line[1]) else 0.f
    let line=overrun line wide
    let shift=if line.Length>1 then Vector2.Distance(line[0],line[1])-start else 0.f
    let m=miters line
    let l=lengths line
    let corner i s off={P=at (line[i]+m[i]*off) (high[i]+y);U=Vector2(s,l[i]-shift)}
    for i in 1..line.Length-1 do
        let a,b,c,e=corner (i-1) -1.f left,corner (i-1) 1.f right,corner i 1.f right,corner i -1.f left
        emit d a b c Vector3.UnitY code col k
        emit d a c e Vector3.UnitY code col k
/// A vertical strip that follows a polyline at some offset.
let fence (d:Draft) (line:Vector2[]) (high:float32[]) (off:float32) (y0:float32) (y1:float32) code col=
    let line=overrun line (abs off)
    let m=miters line
    let l=lengths line
    for i in 1..line.Length-1 do
        let p,q=line[i-1]+m[i-1]*off,line[i]+m[i]*off
        let n=side(norm(line[i]-line[i-1]))*(if off<0.f then -1.f else 1.f)
        let n=at n 0.f
        let c p i y={P=at p (high[i]+y);U=Vector2(l[i],y)}
        let a,b,e,f=c p (i-1) y0,c q i y0,c q i y1,c p (i-1) y1
        let k=d.Shape
        emit d a b e n code col k
        emit d a e f n code col k
let disc (d:Draft) (p:Vector2) (r:float32) y code col (k:Vector4)=
    let c={P=at p y;U=Vector2.Zero}
    let rim i=
        let a=float32 i*MathF.PI/8.f
        {P=at (p+Vector2(cos a,sin a)*r) y;U=Vector2.Zero}
    for i in 0..15 do emit d c (rim i) (rim(i+1)) Vector3.UnitY code col k

/// The outline around a set of points.
let hull (points:Vector2[])=
    let sorted=points |> Array.sortBy(fun p->struct(p.X,p.Y))
    let chain (list:Vector2[])=
        let keep=ResizeArray<Vector2>()
        for p in list do
            while keep.Count>=2 && (let a,b=keep[keep.Count-2],keep[keep.Count-1] in (b.X-a.X)*(p.Y-a.Y)-(b.Y-a.Y)*(p.X-a.X)<=1e-6f) do keep.RemoveAt(keep.Count-1)
            keep.Add p
        keep.RemoveAt(keep.Count-1)
        keep
    Array.append ((chain sorted).ToArray()) ((chain (Array.rev sorted)).ToArray())
/// A flat convex patch without its own pattern, such as the middle of a crossing.
let patch (d:Draft) (ring:Vector2[]) y code col (k:Vector4)=
    let corner p={P=at p y;U=Vector2.Zero}
    for i in 1..ring.Length-2 do emit d (corner ring[0]) (corner ring[i]) (corner ring[i+1]) Vector3.UnitY code col k

let private tess rule (parts:seq<Vector2[]>)=
    let t=Tess()
    for p in parts do
        if p.Length>=3 then t.AddContour(p |> Array.map(fun p->ContourVertex(Vec3(p.X,p.Y,0.f),null)),ContourOrientation.Original)
    t.Tessellate(rule,ElementType.Polygons,3)
    let v i=let q=t.Vertices[t.Elements[i]].Position in Vector2(q.X,q.Y)
    Array.init (t.ElementCount*3) v
let polygon (d:Draft) parts y code col=
    for p in tess WindingRule.EvenOdd parts do d.Put(at p y,Vector3.UnitY,code,col,p)

// Network -------------------------------------------------------------------

type Track={Line:Vector2[];High:float32[];Length:float32[];Half:float32;Rail:bool;Lanes:int}
let private key (p:Vector2)=int(MathF.Round(p.X*16.f)),int(MathF.Round(p.Y*16.f))
/// Points within a few centimetres count as the same junction.
type Joints()=
    let ids=Dictionary<int*int,int>()
    let spots=ResizeArray<Vector2>()
    member _.Count=spots.Count
    member _.At i=spots[i]
    member _.Find(p:Vector2)=
        let x,z=key p
        let mutable found= -1
        for i in x-1..x+1 do
            for j in z-1..z+1 do
                match ids.TryGetValue((i,j)) with
                | true,n when found<0 && Vector2.DistanceSquared(spots[n],p)<0.0064f->found<-n
                | _->()
        found
    member this.Add p=
        match this.Find p with
        | -1->
            let k=key p
            spots.Add p
            ids[k]<-spots.Count-1
            spots.Count-1
        | n->n
let refine (line:Vector2[]) step=
    [|for i in 1..line.Length-1 do
        let a,b=line[i-1],line[i]
        let n=max 1 (int(ceil(Vector2.Distance(a,b)/step)))
        for j in 0..n-1 do yield Vector2.Lerp(a,b,float32 j/float32 n)
      yield line[line.Length-1]|]

/// A line with fewer points, nowhere further from the old one than the tolerance.
let thin (pts:Vector2[]) tolerance=
    let keep=Array.zeroCreate<bool> pts.Length
    let rec go a b=
        if b>a+1 then
            let e=pts[b]-pts[a]
            let l=max 1e-6f (e.LengthSquared())
            let mutable far,at=0.f,a
            for i in a+1..b-1 do
                let t=Math.Clamp(Vector2.Dot(pts[i]-pts[a],e)/l,0.f,1.f)
                let d=Vector2.Distance(pts[i],pts[a]+e*t)
                if d>far then far<-d;at<-i
            if far>tolerance then
                keep[at]<-true
                go a at
                go at b
    keep[0]<-true
    keep[pts.Length-1]<-true
    go 0 (pts.Length-1)
    [|for i in 0..pts.Length-1 do if keep[i] then yield pts[i]|]
/// The survey bends its lines at single points. A train could not follow that: spread each
/// bend over a stretch, with the ends where they were.
let ease (line:Vector2[])=
    let l=lengths line
    let total=l[l.Length-1]
    let bends=
        seq {for i in 1..line.Length-2 do
                let d=Vector2.Dot(norm(line[i]-line[i-1]),norm(line[i+1]-line[i]))
                if d<0.9995f && d>0.70f then yield i} |> Seq.isEmpty |> not
    if not bends || total<2.4f then line else
    let n=int(ceil(total/0.7f))
    let mutable k=1
    let even=Array.init (n+1) (fun q->
        let s=total*float32 q/float32 n
        while k<l.Length-1 && l[k]<s do k<-k+1
        Vector2.Lerp(line[k-1],line[k],Math.Clamp((s-l[k-1])/max 1e-5f (l[k]-l[k-1]),0.f,1.f)))
    let start=Array.copy even
    for _ in 1..10 do
        let old=Array.copy even
        for q in 1..n-1 do even[q]<-(old[q-1]+old[q]*2.f+old[q+1])*0.25f
    // The middle of a long line keeps its place in spite of the smoothing.
    for q in 1..n-1 do
        let d=start[q]-even[q]
        if d.Length()>0.16f then even[q]<-even[q]+d*(1.f-0.16f/d.Length())
    thin even 0.006f
/// Lines that go on into each other, two and no more at a point, as one.
let chainUp (same:'a->'a->bool) (lines:('a*Vector2[])[])=
    let key (p:Vector2)=struct(int(MathF.Round(p.X*16.f)),int(MathF.Round(p.Y*16.f)))
    let live=lines |> Array.map(fun (f,l)->Some(f,l))
    let ends=System.Collections.Generic.Dictionary<struct(int*int),ResizeArray<int>>()
    let note p i=
        match ends.TryGetValue(key p) with
        | true,l->l.Add i
        | _->ends[key p]<-ResizeArray [i]
    lines |> Array.iteri(fun i (_,l)->note l[0] i;note l[l.Length-1] i)
    for KeyValue(k,l) in ends do
        if l.Count=2 && l[0]<>l[1] then
            match live[l[0]],live[l[1]] with
            | Some(f,a),Some(g,b) when same f g->
                let a=if key a[a.Length-1]=k then a else Array.rev a
                let b=if key b[0]=k then b else Array.rev b
                if key a[a.Length-1]=k && key b[0]=k && key a[0]<>key b[b.Length-1]
                   && Vector2.Dot(norm(a[a.Length-1]-a[a.Length-2]),norm(b[1]-b[0]))>0.75f then
                    let i,j=l[0],l[1]
                    live[i]<-Some(f,Array.append a b[1..])
                    live[j]<-None
                    // The far end of the second line belongs to the first one now.
                    let e=ends[key b[b.Length-1]]
                    for q in 0..e.Count-1 do if e[q]=j then e[q]<-i
            | _->()
    live |> Array.choose id
/// Heights of viaducts. A deck climbs away from every place where it meets the ground.
let decks (sheets:Sheet[]) (raised:Feature->bool) (ground:Feature->bool)=
    let n=int(sqrt(float sheets.Length))
    let lo,hi= -float32(n/2)*unit+0.2f,float32(n/2+1)*unit-0.2f
    let joints=Joints()
    let edges=ResizeArray<struct(int*int*float32)>()
    let grounded=HashSet<int>()
    let mutable any=false
    let border (p:Vector2)=p.X<lo || p.Y<lo || p.X>hi || p.Y>hi
    for i in 0..sheets.Length-1 do
        let o=Vector2(float32(i%n-n/2)*unit,float32(i/n-n/2)*unit)
        for f in sheets[i].Base do
            if raised f then
                for part in f.Parts do
                    for line in clipLine part do
                        any<-true
                        let a,b=joints.Add(line[0]+o),joints.Add(line[line.Length-1]+o)
                        edges.Add(struct(a,b,(lengths line)[line.Length-1]))
    if not any then fun _->[||] else
    for i in 0..sheets.Length-1 do
        let o=Vector2(float32(i%n-n/2)*unit,float32(i/n-n/2)*unit)
        for f in sheets[i].Base do
            if ground f then
                for part in f.Parts do
                    for line in clipLine part do
                        for p in [line[0];line[line.Length-1]] do
                            let j=joints.Find(p+o)
                            if j>=0 then grounded.Add j |> ignore
    let degree=Array.zeroCreate<int> joints.Count
    let links=Array.init joints.Count (fun _->ResizeArray<struct(int*float32)>())
    for struct(a,b,l) in edges do
        degree[a]<-degree[a]+1;degree[b]<-degree[b]+1
        links[a].Add(struct(b,l));links[b].Add(struct(a,l))
    let dist=Array.create joints.Count 1e6f
    let queue=PriorityQueue<int,float32>()
    for j in 0..joints.Count-1 do
        if grounded.Contains j || (degree[j]=1 && not(border(joints.At j))) then
            dist[j]<-0.f
            queue.Enqueue(j,0.f)
    while queue.Count>0 do
        let j=queue.Dequeue()
        for struct(k,l) in links[j] do
            if dist[j]+l<dist[k] then
                dist[k]<-dist[j]+l
                queue.Enqueue(k,dist[k])
    fun (line:Vector2[])->
        let l=lengths line
        let total=l[l.Length-1]
        let a,b=joints.Find line[0],joints.Find line[line.Length-1]
        let da=if a>=0 then dist[a] else 1e6f
        let db=if b>=0 then dist[b] else 1e6f
        l |> Array.map(fun s->min (da+s) (db+total-s))

// Buildings -----------------------------------------------------------------

let simplify (ring:Vector2[])=
    let keep=ResizeArray<Vector2>()
    for p in ring do
        if keep.Count=0 || Vector2.DistanceSquared(p,keep[keep.Count-1])>0.0009f then keep.Add p
    if keep.Count>1 && Vector2.DistanceSquared(keep[0],keep[keep.Count-1])<0.0009f then keep.RemoveAt(keep.Count-1)
    let mutable i=0
    while keep.Count>4 && i<keep.Count do
        let a,b,c=keep[(i+keep.Count-1)%keep.Count],keep[i],keep[(i+1)%keep.Count]
        let d=norm(c-a)
        if abs(Vector2.Dot(b-a,side d))<0.022f then keep.RemoveAt i else i<-i+1
    keep.ToArray()
let inside (ring:Vector2[]) (p:Vector2)=
    let mutable hit=false
    let mutable a=ring[ring.Length-1]
    for b in ring do
        if (a.Y>p.Y)<>(b.Y>p.Y) && p.X<(a.X-b.X)*(p.Y-b.Y)/(a.Y-b.Y)+b.X then hit<-not hit
        a<-b
    hit
/// Sign that turns side(edge) into the outward normal.
let outward (ring:Vector2[])=if area ring>0.f then -1.f else 1.f
let private inset (ring:Vector2[]) (amount:float32)=
    let s= -(outward ring)
    Array.init ring.Length (fun i->
        let n=ring.Length
        let a,b,c=ring[(i+n-1)%n],ring[i],ring[(i+1)%n]
        let n0,n1=side(norm(b-a))*s,side(norm(c-b))*s
        let m=norm(n0+n1)
        b+m*(amount/max 0.45f (Vector2.Dot(m,n0))))
/// Splits a right-angled outline into overlapping rectangles, largest first.
let private rectangles (ring:Vector2[]) (c:Vector2) (u:Vector2)=
    let w=side u
    let local=ring |> Array.map(fun p->Vector2(Vector2.Dot(p-c,u),Vector2.Dot(p-c,w)))
    let steps pick=
        let sorted=local |> Array.map pick |> Array.sort
        let out=ResizeArray<float32>()
        for v:float32 in sorted do if out.Count=0 || v-out[out.Count-1]>0.075f then out.Add v
        out.ToArray()
    let square=
        Seq.forall(fun i->
            let e=local[(i+1)%local.Length]-local[i]
            min (abs e.X) (abs e.Y)<0.085f) (seq{0..local.Length-1})
    if not square then [||] else
    let xs,ys=steps(fun p->p.X),steps(fun p->p.Y)
    let nx,ny=xs.Length-1,ys.Length-1
    if nx<1 || ny<1 || nx>7 || ny>7 then [||] else
    let full=Array2D.init nx ny (fun i j->inside local (Vector2((xs[i]+xs[i+1])*0.5f,(ys[j]+ys[j+1])*0.5f)))
    let left=Array2D.copy full
    let result=ResizeArray<struct(float32*float32*float32*float32)>()
    let mutable go=true
    while go && result.Count<5 do
        let mutable best=0.f
        let mutable pick=0,0,0,0
        for i0 in 0..nx-1 do
            for j0 in 0..ny-1 do
                for i1 in i0..nx-1 do
                    for j1 in j0..ny-1 do
                        let mutable ok,fresh=true,0.f
                        for i in i0..i1 do
                            for j in j0..j1 do
                                if not full[i,j] then ok<-false
                                if left[i,j] then fresh<-fresh+(xs[i+1]-xs[i])*(ys[j+1]-ys[j])
                        if ok && fresh>0.02f then
                            let size=(xs[i1+1]-xs[i0])*(ys[j1+1]-ys[j0])*0.2f+fresh
                            if size>best then best<-size;pick<-i0,j0,i1,j1
        if best<=0.f then go<-false
        else
            let i0,j0,i1,j1=pick
            result.Add(struct(xs[i0],xs[i1+1],ys[j0],ys[j1+1]))
            for i in i0..i1 do for j in j0..j1 do left[i,j]<-false
    result.ToArray()

type Region={Redtile:float32;Old:float32;Flat:float32;Metal:float32;Signs:bool}
let region tx tz=
    let lon=float tx/65536.*360.-180.
    let lat=Math.Atan(Math.Sinh(Math.PI*(1.-2.*float tz/65536.)))*180./Math.PI
    if lat<28.6 then {Redtile=0.22f;Old=0.f;Flat=0.78f;Metal=0.f;Signs=true}
    elif lat>41.4 then {Redtile=0.f;Old=0.f;Flat=0.24f;Metal=0.92f;Signs=true}
    elif lat>38.6 || (lat>36.4 && lon<139.3) then {Redtile=0.02f;Old=0.12f;Flat=0.05f;Metal=0.45f;Signs=true}
    elif lon>130.9 && lon<134.4 && lat>34.35 && lat<35.7 then {Redtile=0.13f;Old=0.20f;Flat=0.04f;Metal=0.10f;Signs=true}
    elif lon>135.6 && lon<135.9 && lat>34.6 && lat<35.1 then {Redtile=0.02f;Old=0.32f;Flat=0.05f;Metal=0.08f;Signs=not(lon>135.66 && lon<135.84 && lat>34.90)}
    else {Redtile=0.04f;Old=0.06f;Flat=0.07f;Metal=0.16f;Signs=true}

let private clay=[|0x4a4d50;0x3f4346;0x55585a;0x34383c;0x5d6163;0x4c4642;0x565049;0x5a4a40;0x3c4450;0x686b6a|]
let private redclay=[|0x6f4a3c;0x64423a;0x774f3e;0x583c33|]
let private sheet=[|0x3d4246;0x565c60;0x6f7678;0x4a3e38;0x5b3a34;0x3c5262;0x44594e;0x7d8486|]
let private snow=[|0x7a2f2a;0x35516d;0x3f6152;0x4a4f54;0x6d7478;0x59423a;0x8c9296;0x33383d|]
let private walls=[|0xe9e5da;0xdcd5c6;0xf0eee8;0xcfc6b4;0xd8d6d0;0xc2b8a6;0xe4dccb;0xb9b2a6;0xa89c8c;0xeceae4;0x8f8880;0xd9ccb8|]
let private slabs=[|0xdedad0;0xcfcac0;0xe8e5de;0xb9b4aa;0xc8bba6;0xa99c8d;0x9a8574;0xd6d4d0;0xbdbcb8;0x8c7466;0xe2dccf;0xadb0b0|]
let private glassy=[|0x7391a3;0x5c7f94;0x8a9ea6;0x4f6f86;0x86a39f;0x6f8a86;0xa3aeb2;0x5e7a80;0x8f8270;0x7d8f9c;0x9b9a94;0x6a7f73|]
let private roofs=[|0x868784;0x96948d;0x7b7e7d;0xa3a097;0x6f7774;0x74807a;0x7f7a71;0xa6a49d;0x636a69|]
let private pick (list:int[]) (seed:int) salt=
    let c=hex list[(seed/salt+salt*7)%list.Length]
    dim c (0.93f+0.13f*chance seed salt)
let private signs=[|0xc3272b;0x1f5fa8;0xf2f0e8;0xe8b21c;0x1c7a52;0xf2f0e8;0x23262b;0xd9601a;0x7a2f7d|]

/// A few buildings that everybody knows wear their own front: the kind of wall and its colour.
/// Around a famous crossing the walls that face it carry screens.
type Style={Region:Region;Metre:float32;Dense:float32;Core:bool;School:bool;Front:Vector2->Vector2->bool;Suit:struct(int*int) voption;Stage:Vector2 voption}
let private unlit=Vector2.Zero

/// Painted walls are never as white as paper.
let private calm (c:Color)=
    let v=(0.30f*float32 c.R+0.59f*float32 c.G+0.11f*float32 c.B)/255.f
    dim c (1.f-0.115f*smooth 0.70f 0.94f v)
let private wall (d:Draft) (a:Vector2) (b:Vector2) (n:Vector3) (y0:float32) (y1:float32) kind (seed:float32) col=
    let len=Vector2.Distance(a,b)
    let k=d.Shape
    // Upper parts keep the height of their building, so that both sink together.
    let k=Vector4(len,(if y0>0.5f then k.Y else y1),seed,k.W+float32 kind)
    let v p u y=struct(at p y,Vector2(u,y))
    for struct(p,u) in [|v a 0.f y0;v b len y0;v b len y1;v a 0.f y0;v b len y1;v a 0.f y1|] do d.Put(p,n,3,col,u,k)
let private plain (d:Draft) a b (n:Vector3) y0 y1 code col=
    let len=Vector2.Distance(a,b)
    let v p u y=struct(at p y,Vector2(u,y))
    for struct(p,u) in [|v a 0.f y0;v b len y0;v b len y1;v a 0.f y0;v b len y1;v a 0.f y1|] do d.Put(p,n,code,col,u)

/// Pitched roof over one rectangle, in the building's own axes.
let private pitched (d:Draft) (c:Vector2) (u:Vector2) (struct(s0,s1,t0,t1)) (eave:float32) (slope:float32) hip code (roof:Color) (gableWall:Color)=
    let along=s1-s0>=t1-t0
    let a0,a1,b0,b1=if along then s0,s1,t0,t1 else t0,t1,s0,s1
    let ux,uz=if along then u,side u else side u,u
    let o=0.062f
    let half=(b1-b0)*0.5f
    let rise=half*slope
    let mid=(b0+b1)*0.5f
    let pt a b y=at (c+ux*a+uz*b) y
    let drop=o*slope
    let top=eave+rise+0.018f
    let e=eave-drop+0.018f
    let len=sqrt((half+o)*(half+o)+(rise+drop)*(rise+drop))
    let cut=if hip then min (half*0.98f) ((a1-a0)*0.46f) else -o
    let r0,r1=a0+cut,a1-cut
    let side0=dim roof 1.f
    let q a b c e ua ub uc ue=
        // Face up whichever way the axes run.
        let n=Vector3.Cross(b-a,e-a)
        if n.Y>=0.f then d.Quad(a,b,c,e,code,side0,ua,ub,uc,ue,d.Shape) else d.Quad(b,a,e,c,code,side0,ub,ua,ue,uc,d.Shape)
    let A0,A1=a0-o,a1+o
    q (pt A0 (b0-o) e) (pt A1 (b0-o) e) (pt r1 mid top) (pt r0 mid top) (Vector2(A0,0.f)) (Vector2(A1,0.f)) (Vector2(r1,len)) (Vector2(r0,len))
    q (pt A0 (b1+o) e) (pt A1 (b1+o) e) (pt r1 mid top) (pt r0 mid top) (Vector2(A0,0.f)) (Vector2(A1,0.f)) (Vector2(r1,len)) (Vector2(r0,len))
    let edge=dim roof 0.72f
    let thick=0.028f
    let under=Vector3.UnitY*thick
    let strip a b=d.Quad(a-under,b-under,b,a,2,edge)
    strip (pt A0 (b0-o) e) (pt A1 (b0-o) e)
    strip (pt A0 (b1+o) e) (pt A1 (b1+o) e)
    if hip then
        let z=Vector2.Zero
        let l=sqrt((cut+o)*(cut+o)+(rise+drop)*(rise+drop))
        for a,r in [A0,r0;A1,r1] do
            let p,q,t=pt a (b0-o) e,pt a (b1+o) e,pt r mid top
            let n=Vector3.Cross(q-p,t-p)
            let ua,ub,uc=Vector2(b0,0.f),Vector2(b1,0.f),Vector2(mid,l)
            if n.Y>=0.f then d.Tri(p,q,t,code,side0,ua,ub,uc) else d.Tri(q,p,t,code,side0,ub,ua,uc)
            strip p q
        ignore z
    else
        for a,s in [A0,a0;A1,a1] do
            strip (pt a (b0-o) e) (pt a mid top)
            strip (pt a (b1+o) e) (pt a mid top)
            d.Tri(pt s b0 (eave-0.01f),pt s b1 (eave-0.01f),pt s mid (eave+rise-0.004f),2,gableWall,unlit,unlit,unlit)
    if code=4 && r1-r0>0.05f then
        d.Beam(pt (if hip then r0 else A0) mid (top+0.012f),pt (if hip then r1 else A1) mid (top+0.012f),0.045f,0.04f,2,dim roof 0.80f)
        if hip then
            for a,r in [A0,r0;A1,r1] do
                for b in [b0-o;b1+o] do d.Beam(pt a b (e+0.012f),pt r mid (top+0.012f),0.036f,0.03f,2,dim roof 0.80f)

let private roofGear (d:Draft) (ring:Vector2[]) y (size:float32) tall seed=
    let struct(c,u,h)=frame ring
    let w=side u
    let fits (p:Vector2) (a:float32) (b:float32)=
        [|u*a+w*b;u*a-w*b;u*(-a)+w*b;u*(-a)-w*b|] |> Array.forall(fun o->inside ring (p+o))
    let grey=hex 0xb9b8b1
    let light=hex 0xb7b5ac
    /// A steel door and a louvre make a plain box read as a stair head or plant room.
    let dress (p:Vector2) (a:float32) (b:float32) (high:float32) k=
        let s=if k<0.5f then 1.f else -1.f
        d.Box(at (p+w*(s*b)+u*(a*(k-0.4f))) y,u,0.11f,min 0.25f (high*0.82f),0.012f,2,hex 0x6c7579,-1)
        if a>0.26f then d.Box(at (p+u*(s*a)) (y+high*0.42f),w,b*0.9f,high*0.34f,0.012f,16,hex 0x7d8486,-1)
        d.Box(at p (y+high),u,2.f*a+0.03f,0.018f,2.f*b+0.03f,2,dim light 0.86f,-1)
    let r i=chance seed (100+i)
    let taken=ResizeArray<struct(Vector2*float32)>()
    let clear (p:Vector2) (rad:float32)=taken |> Seq.forall(fun (struct(q,s))->Vector2.Distance(p,q)>rad+s)
    let place s t a b height code col roof=
        let p=c+u*s+w*t
        let rad=sqrt(a*a+b*b)
        if fits p (a+0.05f) (b+0.05f) && clear p rad then
            taken.Add(struct(p,rad*0.85f))
            d.Box(at p y,u,2.f*a,height,2.f*b,code,withSeed col (r 3),roof)
            true
        else false
    // Lift and stair head.
    if size>0.9f then
        let a=Math.Clamp(h.X*0.22f,0.17f,0.44f)
        let b=Math.Clamp(h.Y*0.32f,0.15f,0.36f)
        let s0=(if r 1>0.5f then 1.f else -1.f)*(h.X-a-0.14f)*(0.25f+0.75f*r 2)
        let t0=(r 4-0.5f)*(h.Y-b)*0.9f
        if place s0 t0 a b (0.34f+0.12f*r 5) 2 light 5 then
            let p=c+u*s0+w*t0
            dress p a b (0.34f+0.12f*r 5) (r 11)
            if r 6>0.55f then d.Box(at (p+u*(a*0.2f)) (y+0.35f+0.12f*r 5),u,a*0.8f,0.17f,b*0.8f,2,withSeed (hex 0xa7a59c) 0.5f,5)
    // A cylindrical or panelled water tank.
    if size>1.3f && size<16.f && r 7>0.42f then
        let s=(r 8-0.5f)*h.X*1.3f
        let t=(r 9-0.5f)*h.Y*1.1f
        let p=c+u*s+w*t
        if fits p 0.17f 0.17f && clear p 0.16f then
            taken.Add(struct(p,0.16f))
            d.Box(at p y,u,0.24f,0.10f,0.24f,16,hex 0x77797a,-1)
            if r 10>0.5f then d.Prism(at p (y+0.10f),0.135f,0.135f,0.24f,10,2,hex 0xc4cbca,true)
            else d.Box(at p (y+0.10f),u,0.27f,0.22f,0.22f,2,hex 0xcfd3cf,-1)
    // Rows of outdoor units on low racks.
    if size>2.2f then
        let rows=if size>14.f then 3 elif size>6.f then 2 else 1
        for row in 0..rows-1 do
            let t=(float32 row+0.5f)/float32 rows*2.f*h.Y-h.Y+(r(20+row)-0.5f)*0.2f
            let count=2+int(r(24+row)*min 10.f (h.X*2.f))
            let s0=(r(28+row)-0.5f)*h.X*0.9f
            for i in 0..count-1 do
                let s=s0+(float32 i-float32 count*0.5f)*0.165f
                if place s t 0.058f 0.042f 0.135f 16 (hex 0xa3a7a5) -1 then
                    let p=c+u*s+w*t
                    d.Box(at p (y+0.137f),u,0.078f,0.004f,0.062f,2,hex 0x2f3436,-1)
    if size>9.f && r 40>0.45f then
        // Ducts.
        let t=(r 41-0.5f)*h.Y
        let s=(r 42-0.5f)*h.X*0.6f
        place s t (min 0.9f (h.X*0.35f)) 0.05f 0.10f 16 (hex 0xa3a8a7) -1 |> ignore
    // Large roofs carry plant rooms, cooling towers, skylights and long ducts.
    if size>11.f then
        let steel=hex 0x9ba1a0
        for i in 0..min 46 (int(size*0.42f)) do
            let q k=chance (seed+i*131) (300+k)
            let s=(q 1-0.5f)*2.f*(h.X-0.35f)
            let t=(q 2-0.5f)*2.f*(h.Y-0.35f)
            let k=q 3
            let p=c+u*s+w*t
            if k<0.34f then
                let n=1+int(q 4*2.99f)
                let a=0.17f*float32 n
                if place s t a 0.17f 0.30f 16 steel -1 then
                    for j in 0..n-1 do
                        let o=p+u*((float32 j-float32(n-1)*0.5f)*0.34f)
                        d.Prism(at o (y+0.30f),0.125f,0.115f,0.05f,10,2,hex 0x4a5052,true)
            elif k<0.52f then
                let a,b=0.24f+0.42f*q 4,0.20f+0.26f*q 5
                let e=0.30f+0.20f*q 6
                if place s t a b e 2 (dim light (0.86f+0.2f*q 7)) 5 then
                    dress p a b e (q 8)
                    d.Box(at (p+u*(a*0.3f)) (y+e),u,0.14f,0.09f,0.14f,16,steel,-1)
            elif k<0.68f then
                let a=0.35f+0.6f*q 4
                if place s t a 0.09f 0.07f 2 (hex 0xc8cbc8) -1 then
                    d.Box(at p (y+0.07f),u,2.f*a-0.04f,0.035f,0.13f,9,hex 0x6d828a,-1)
            elif k<0.86f then
                // A duct with a bend and its supports.
                let a=0.4f+0.8f*q 4
                let u',w'=if q 5>0.5f then u,w else w,u
                let e0,e1=p-u'*a,p+u'*a
                let e2=e1+w'*(0.3f+0.5f*q 6)
                if inside ring e0 && inside ring e1 && inside ring e2 && clear p (a*0.7f) then
                    d.Beam(at e0 (y+0.09f),at e1 (y+0.09f),0.075f,0.07f,16,steel)
                    d.Beam(at e1 (y+0.09f),at e2 (y+0.09f),0.075f,0.07f,16,steel)
                    taken.Add(struct(p,a*0.4f))
            else
                let n=3+int(q 4*4.99f)
                for j in 0..n-1 do place (s+(float32 j-float32 n*0.5f)*0.165f) t 0.058f 0.045f 0.135f 16 (hex 0xa3a7a5) -1 |> ignore
    if tall>5.2f && size>4.f then
        if tall>12.f && size>11.f && r 50>0.45f && fits c 0.95f 0.95f then
            // A deck for helicopters over the plant, with its ring and its letter.
            let y=y+0.42f
            let deck=1.62f
            for a in [-0.62f;0.f;0.62f] do for b in [-0.62f;0.f;0.62f] do d.Box(at (c+u*a+w*b) (y-0.42f),u,0.05f,0.42f,0.05f,16,hex 0x73787a,-1)
            d.Box(at c (y-0.045f),u,deck,0.05f,deck,2,hex 0x667570,-1)
            let paint=hex 0xd2d1c6
            let bar x z a b=
                let q x z=at (c+u*x+w*z) (y+0.009f)
                d.Quad(q (x-a) (z-b),q (x-a) (z+b),q (x+a) (z+b),q (x+a) (z-b),2,paint)
            for s in [-1.f;1.f] do bar (0.17f*s) 0.f 0.035f 0.26f
            bar 0.f 0.f 0.17f 0.035f
            for i in 0..23 do
                let p k r=let a=float32 k*MathF.PI/12.f in at (c+(u*cos a+w*sin a)*r) (y+0.009f)
                d.Quad(p i 0.58f,p (i+1) 0.58f,p (i+1) 0.63f,p i 0.63f,2,hex 0xc9a93a)
        if r 51>0.4f then
            let p=c+u*(h.X*0.6f)
            if inside ring p then
                for k in 0..3 do d.Prism(at p (y+0.4f*float32 k),0.022f,0.018f,0.4f,5,2,(if k%2=0 then hex 0xc4442f else hex 0xe8e6df),false)

let private flatTop (d:Draft) (parts:Vector2[][]) (h:float32) lip roof wallCol size=
    let ring=parts[0]
    let deck=h-lip
    polygon d parts deck 5 roof
    if lip>0.02f then
        for part in parts do
            let inner=inset part (min 0.030f (0.08f*sqrt size))
            for i in 0..part.Length-1 do
                let j=(i+1)%part.Length
                d.Quad(at part[i] h,at part[j] h,at inner[j] h,at inner[i] h,2,dim wallCol 0.93f)
                d.Quad(at inner[i] deck,at inner[j] deck,at inner[j] h,at inner[i] h,2,dim wallCol 0.80f)
    ignore ring

/// Everything above ground for one footprint.
/// Tones of walls seen from afar; the shader holds the same list.
let private tones=[|0xd4cfc4;0xc9c1b1;0xb8ab97;0xb5b4b0;0x94765f;0x7c98a6;0x55707f;0x9fa8a8|]
/// The same building from a distance: colour of its roof, and in alpha a flat roof and the tone of its walls.
let glance (size:float32) (seed:int) (b:Bulk) (group:string) metre (style:Region) corners=
    let r i=chance seed i
    let house=not b.High
    let storeys=b.Tall*metre/3.3f
    let flat=b.High || corners>12 || size>=7.f || r 4<style.Flat || b.Open
    let metal=r 7<style.Metal
    let glass=storeys>13.f && r 2<0.6f && not(group.Contains "共同住宅")
    let shed=group.Contains "工場" || group.Contains "倉庫"
    let roof=
        if b.Open then hex 0x9aa09f
        elif flat then
            if shed then pick [|0x8d979b;0xaab0af;0x6e8a94;0xb9b7af;0x8a5a4c|] seed 19
            elif house && size<3.f then pick (if style.Metal>0.8f then snow else sheet) seed 19
            else pick roofs seed 19
        elif r 8<style.Redtile && not metal then pick redclay seed 17
        elif metal then pick (if style.Metal>0.8f then snow else sheet) seed 17
        else pick clay seed 17
    let wall=(if glass then pick glassy seed 13 elif shed then hex 0xc9cbc8 elif house then pick walls seed 13 else pick slabs seed 13) |> calm
    let mutable best,tone=Int32.MaxValue,0
    for i in 0..tones.Length-1 do
        let t=hex tones[i]
        let a,b,c=int t.R-int wall.R,int t.G-int wall.G,int t.B-int wall.B
        let d=a*a+b*b+c*c
        if d<best then best<-d;tone<-i
    Color(roof.R,roof.G,roof.B,byte((if flat then 128 else 0)+(if b.High then 64 else 0)+(int(r 77*7.99f)<<<3)+tone))
let erect (d:Draft) (f:Feature) (parts:Vector2[][]) (size:float32) (seed:int) (b:Bulk) (style:Style) (platform:float32 voption) (lift:float32)=
    let ring=parts[0]
    let c=centroid ring
    let size'=parts |> Array.sumBy(fun p->abs(area p)*(if obj.ReferenceEquals(p,ring) then 1.f else -1.f))
    let radius=ring |> Array.fold(fun far v->max far (Vector2.Distance(v,c))) 0.f
    let struct(mid,u,h2)=frame ring
    let r i=chance seed i
    let s01=r 77
    let known=f.Group
    let house=not b.High
    let tall=b.Tall
    let storeys=tall*style.Metre/3.3f
    let use' (words:string list)=words |> List.exists(fun (w:string)->known.Contains w)
    let shed=size<0.13f
    let kind=
        if shed then 7
        elif use' ["工場";"倉庫";"供給処理"] || (known="" && not house && tall<1.6f && size>9.f && r 1<0.55f) then 6
        elif use' ["共同住宅"] && storeys>2.2f then 1
        elif use' ["業務"] then (if storeys>9.f && r 2<0.62f then 4 elif r 2<0.55f then 2 else 3)
        elif use' ["商業";"店舗";"作業所併用"] then (if storeys>8.f && r 2<0.4f then 4 else 5)
        elif use' ["宿泊"] then 3
        elif use' ["官公庁";"文教";"厚生"] then (if r 2<0.6f then 2 else 3)
        elif house then (if r 3<style.Region.Old then 8 elif style.Dense>0.42f && r 3>0.86f then 5 else 0)
        elif storeys>13.f then (if r 2<0.6f then 4 else 1)
        elif storeys>3.6f then [|1;3;2;5;1;3|][seed%6]
        elif size>6.f then (if r 2<0.5f then 2 else 3)
        else [|1;5;3;0|][seed%4]
    // A station hall across the tracks: bands of windows on stilts.
    let kind=if lift>0.f then 2 elif style.School && not shed then (if r 2<0.5f then 2 else 3) else kind
    // Between towers small footprints are kiosks and ventilation shafts, not cottages.
    let core=style.Core && house && not style.School
    let kind=if core then (if size>0.7f && r 6<0.6f then 2 else 7) else kind
    let kind=match style.Suit with ValueSome(struct(k,_)) when not house->k | _->kind
    let wallCol=
        match kind with
        | _ when style.Suit.IsSome && not house->(let struct(_,c)=style.Suit.Value in hex c)
        | 4->pick glassy seed 13
        | 6->pick [|0xc9cbc8;0xb2b8b8;0xdad8d0;0x9fb0b4;0xc6bfae|] seed 13
        | 0->pick walls seed 13
        | 8->hex 0xe6e0d2
        | _ when style.School->pick [|0xe2dccf;0xd9d3c2;0xdedad0;0xd2c9b6|] seed 13
        | _->pick slabs seed 13
        |> fun c->if kind=4 then c else calm c
    if b.Open then
        // A platform or carport roof on posts.
        let col=
            if platform.IsNone && style.Region.Old>0.25f then pick [|0x4a4d50;0x3f4346;0x55514b|] seed 5
            elif style.Core then pick [|0x7f888b;0x747d81;0x868a86|] seed 5
            else pick [|0x9aa09f;0x8b9496;0xa7a69e;0x7d898d|] seed 5
        // Next to a railway the canopy shelters a platform at the height of the track.
        let floor'=match platform with ValueSome h->h+0.135f | _->0.f
        let top=match platform with ValueSome h->floor'+0.50f | _->max 0.42f (min tall 1.6f)
        if platform.IsSome then
            d.Loose()
            polygon d parts floor' 12 (withSeed (Color(100uy,100uy,40uy,255uy)) 0.5f)
            for part in parts do
                let s=outward part
                for i in 0..part.Length-1 do
                    let a,b=part[i],part[(i+1)%part.Length]
                    plain d a b (at (side(norm(b-a))*s) 0.f) 0.f floor' 2 (hex 0xa19d93)
        d.Body(c,top,radius)
        d.Canopy()
        polygon d parts top 5 (withSeed col s01)
        for part in parts do
            let s=outward part
            for i in 0..part.Length-1 do
                let a,b=part[i],part[(i+1)%part.Length]
                plain d a b (at (side(norm(b-a))*s) 0.f) (top-0.055f) top 2 (dim col 0.82f)
        let step=1.15f
        let n=int(h2.X*2.f/step)
        for i in 0..n do
            let q=mid+u*((float32 i-float32 n*0.5f)*step)
            for t in (if h2.Y>0.55f then [-0.55f;0.55f] else [0.f]) do
                let p=q+side u*(h2.Y*t)
                if inside ring p then
                    d.Box(at p floor',u,0.045f,top-floor'-0.03f,0.045f,16,hex 0x8b9393,-1)
    elif core && size<1.6f && lift<=0.f && ring.Length<=12 then
        let top=min tall 0.52f
        let stone=[|0xb0aca2;0x9d9a93;0x8f8a80|][seed%3]
        d.Body(c,top,radius)
        let face=inset ring (min 0.018f (0.05f*sqrt size))
        let brim=inset ring -0.055f
        let sgn=outward ring
        for i in 0..ring.Length-1 do
            let j=(i+1)%ring.Length
            let a,b=ring[i],ring[j]
            let len=Vector2.Distance(a,b)
            if len>0.01f then
                let n=at (side(norm(b-a))*sgn) 0.f
                let blind=r (120+i)<0.30f
                plain d a b n 0.f (if blind then top-0.05f else 0.11f) 2 (hex stone)
                if not blind then
                    plain d face[i] face[j] n 0.11f (top-0.05f) 9 (hex 0x7d9196)
                    let posts=max 1 (int(len/0.19f))
                    for k in 0..posts do
                        let p=Vector2.Lerp(a,b,float32 k/float32 posts)
                        d.Box(at p 0.f,norm(b-a),0.016f,top-0.05f,0.016f,16,hex 0x565c5f,-1)
                plain d brim[i] brim[j] n (top-0.05f) top 2 (hex 0xc3c1ba)
        polygon d [|brim|] (top-0.05f) 2 (hex 0x8d8b85)
        polygon d [|brim|] top 5 (withSeed (hex 0x9fa09b) s01)
    else
        let cover=size/max 0.01f (4.f*h2.X*h2.Y)
        let rects=
            if not(house && not shed && parts.Length=1 && size<7.f) then [||] else
            let exact=if ring.Length<=12 then rectangles ring mid u else [||]
            if exact.Length>0 then exact
            else
                // Bays and splayed corners do not keep a house from having one plain roof.
                let coarse=ResizeArray ring
                let mutable go=true
                while go && coarse.Count>4 do
                    let n=coarse.Count
                    let loss i=let a,b,c=coarse[(i+n-1)%n],coarse[i],coarse[(i+1)%n] in abs((b.X-a.X)*(c.Y-a.Y)-(b.Y-a.Y)*(c.X-a.X))*0.5f
                    let k=Seq.minBy loss (seq{0..n-1})
                    if loss k<0.05f*size then coarse.RemoveAt k else go<-false
                let again=if coarse.Count<=12 then rectangles (coarse.ToArray()) mid u else [||]
                if again.Length>0 then again
                elif cover>0.72f then [|struct(-h2.X,h2.X,-h2.Y,h2.Y)|]
                else [||]
        let flat=rects.Length=0 || r 4<style.Region.Flat || size<0.2f || lift>0.f || core
        // Plaster over boards belongs under tiles, not on a box.
        let kind=if flat && kind=8 && style.Region.Old<1.f then (if size<0.6f then 7 else 3) else kind
        let round=parts |> Array.sumBy(fun p->let mutable s=0.f in (for i in 0..p.Length-1 do s<-s+Vector2.Distance(p[i],p[(i+1)%p.Length])); s)
        let deep=0.94f*size'/max 0.01f round
        let rambling=
            rects.Length=0 && not b.High && not shed && deep<1.4f && ring.Length<40
            && (style.Region.Old>=1.f || (house && size<7.f && lift<=0.f && not core && r 4>=style.Region.Flat && parts.Length=1 && (
                    let top=inset ring (deep*0.8f)
                    top |> Array.forall(inside ring) && abs(area top)<0.6f*size)))
        if rambling then
            // Cloisters and rambling halls: the roof rises from every wall towards the middle.
            let eave=max 0.3f (tall*(if style.Region.Old>=1.f then 0.62f else 0.74f))
            let rise=min (deep*0.55f) (tall*0.55f)
            let roof=withSeed (pick clay seed 17) s01
            d.Body(c,eave+rise,radius)
            for part in parts do
                let own=obj.ReferenceEquals(part,ring)
                let sgn=outward part*(if own then 1.f else -1.f)
                let eaves=inset part (if own then -0.085f else 0.085f)
                let ridge=inset part (if own then deep else -deep)
                for i in 0..part.Length-1 do
                    let j=(i+1)%part.Length
                    let a,b=part[i],part[j]
                    let len=Vector2.Distance(a,b)
                    if len>0.01f then
                        let n=side(norm(b-a))*sgn
                        if style.Region.Old>=1.f then wall d a b (at n 0.f) 0.f eave (if len<0.30f then 7 else 8) s01 (hex 0xe6e0d2)
                        else wall d a b (at n 0.f) 0.f eave (if len<0.30f then 7 else kind) s01 wallCol
                        let run=sqrt((deep+0.085f)*(deep+0.085f)+rise*rise)
                        let p0,p1,p2,p3=at eaves[i] (eave-0.03f),at eaves[j] (eave-0.03f),at ridge[j] (eave+rise),at ridge[i] (eave+rise)
                        let nn=Vector3.Normalize(at (n*rise) (deep+0.085f))
                        for p,q in [|p0,Vector2(0.f,0.f);p1,Vector2(len,0.f);p2,Vector2(len,run);p0,Vector2(0.f,0.f);p2,Vector2(len,run);p3,Vector2(0.f,run)|] do d.Put(p,nn,4,roof,q)
                        d.Beam(p3,p2,0.05f,0.05f,2,dim roof 0.8f)
            polygon d (parts |> Array.map(fun p->inset p (if obj.ReferenceEquals(p,ring) then deep else -deep))) (eave+rise-0.004f) 4 roof
        elif not flat then
            let slope=if r 5<style.Region.Metal*0.5f then 0.18f+0.12f*r 6 else 0.36f+0.14f*r 6
            let span=rects |> Array.fold(fun m (struct(a,b,c,e))->max m (min (b-a) (e-c))) 0.f
            let rise=min (span*0.5f*slope) (tall*0.42f)
            let slope=rise/(span*0.5f)
            let eave=max 0.18f (tall-rise)
            let metal=r 7<style.Region.Metal
            let roof=
                if r 8<style.Region.Redtile && not metal then pick redclay seed 17
                elif metal then pick (if style.Region.Metal>0.8f then snow else sheet) seed 17
                else pick clay seed 17
            d.Body(c,eave,radius)
            let sgn=outward ring
            for i in 0..ring.Length-1 do
                let a,b=ring[i],ring[(i+1)%ring.Length]
                let len=Vector2.Distance(a,b)
                if len>0.01f then
                    let n=at (side(norm(b-a))*sgn) 0.f
                    wall d a b n 0.f eave (if len<0.30f then 7 else kind) s01 wallCol
            let hip=cover>0.86f && r 9<(if metal then 0.18f else 0.42f)
            let code=if metal then 5 else 4
            for k in 0..rects.Length-1 do
                let struct(s0,s1,t0,t1)=rects[k]
                // Equal ridges fight; each wing sits a little lower than the last.
                pitched d mid u rects[k] (eave-0.006f*float32 k) slope (hip && k=0) code (withSeed roof s01) (dim wallCol 0.96f)
                ignore(s0,s1,t0,t1)
            // A porch roof, or a balcony facing south.
            if size>0.75f && r 10>0.45f && eave>0.62f then
                let mutable best= -1
                let mutable score=0.f
                for i in 0..ring.Length-1 do
                    let a,b=ring[i],ring[(i+1)%ring.Length]
                    let n=side(norm(b-a))*sgn
                    let v=Vector2.Distance(a,b)*(0.4f+max 0.f n.Y)
                    if v>score then score<-v;best<-i
                let a,b=ring[best],ring[(best+1)%ring.Length]
                let len=Vector2.Distance(a,b)
                let n=side(norm(b-a))*sgn
                let q=Vector2.Lerp(a,b,0.32f+0.36f*r 11)+n*0.075f
                let w=min (len*0.55f) 0.62f
                d.Box(at q (eave*0.47f),norm(b-a),w,0.15f,0.15f,2,dim wallCol (if r 12>0.5f then 0.92f else 0.55f),2)
        else
            let lip=if shed then 0.f elif size<0.6f then 0.04f else 0.07f+0.05f*r 6
            d.Body(c,tall,radius)
            let longest=
                let mutable m=0.f
                for i in 0..ring.Length-1 do m<-max m (Vector2.Distance(ring[i],ring[(i+1)%ring.Length]))
                m
            for part in parts do
                let sgn=outward part*(if obj.ReferenceEquals(part,ring) then 1.f else -1.f)
                for i in 0..part.Length-1 do
                    let a,b=part[i],part[(i+1)%part.Length]
                    let len=Vector2.Distance(a,b)
                    if len>0.008f then
                        let n=side(norm(b-a))*sgn
                        let k=
                            if len<0.30f && kind<>4 then 7
                            elif kind=1 then (if len>longest*0.55f then (if n.Y> -0.35f then 1 else 3) elif len>1.6f then 3 else 7)
                            elif (kind=3 || kind=5) && len<longest*0.62f && r (60+i)<0.34f then 7
                            else kind
                        let k=
                            if k<2 || k>5 || len<0.30f || style.Front ((a+b)*0.5f) n then k
                            else (match k with 2->12 | 4->15 | _->13)
                        wall d a b (at n 0.f) lift tall k s01 wallCol
                        if lift>0.f then plain d a b (at n 0.f) (lift-0.09f) lift 2 (hex 0x8f8d86)
            if lift>0.f then polygon d parts (lift-0.09f) 2 (hex 0x5d5b56)
            let roof=
                if kind=6 then pick [|0x8d979b;0xaab0af;0x6e8a94;0xb9b7af;0x8a5a4c|] seed 19
                elif core then pick roofs seed 19
                elif style.Region.Old>0.9f then pick clay seed 19
                elif house && size<3.f then pick (if style.Region.Metal>0.8f then snow else sheet) seed 19
                else pick roofs seed 19
            flatTop d parts tall lip (withSeed roof s01) (if kind=4 then hex 0xa7adb0 elif style.Region.Old>0.9f then dim roof 0.9f else wallCol) size
            // Towers end in a plant floor set back behind the parapet.
            let crown=
                if tall>8.f && size>5.f && parts.Length=1 && r 21<0.72f then
                    let top=inset ring (0.22f+0.02f*size**0.5f)
                    if top.Length>2 && top |> Array.forall(inside ring) && area top*area ring>0.f && abs(area top)>0.45f*size then ValueSome top else ValueNone
                else ValueNone
            match crown with
            | ValueSome top ->
                let sgn=outward top
                let rise=0.50f+0.55f*r 22
                let y=tall-lip
                for i in 0..top.Length-1 do
                    let a,b=top[i],top[(i+1)%top.Length]
                    if Vector2.Distance(a,b)>0.01f then
                        wall d a b (at (side(norm(b-a))*sgn) 0.f) y (y+rise) 10 s01 (dim wallCol 0.9f)
                polygon d [top] (y+rise-0.05f) 5 (withSeed (dim roof 0.92f) s01)
                roofGear d top (y+rise-0.05f) (abs(area top)) tall seed
            | _->if not house && not shed then roofGear d ring (tall-lip) size tall seed
            match style.Stage with
            | ValueSome heart when tall>1.7f && not shed->
                let sgn=outward ring
                let mutable best,at'=0.75f,-1
                for i in 0..ring.Length-1 do
                    let a,b=ring[i],ring[(i+1)%ring.Length]
                    let way=heart-(a+b)*0.5f
                    let facing=Vector2.Dot(norm way,side(norm(b-a))*sgn)
                    let score=min 1.8f (Vector2.Distance(a,b))*facing
                    if facing>0.55f && way.Length()<8.5f && score>best then best<-score;at'<-i
                if at'>=0 then
                    let a,b=ring[at'],ring[(at'+1)%ring.Length]
                    let t=norm(b-a)
                    let n=side t*sgn
                    let wide=min 1.7f (Vector2.Distance(a,b)*0.80f)*0.5f
                    let high=min (wide*(if r 97<0.35f then 2.3f else 1.15f)) (tall*0.42f)
                    let y=Math.Clamp(tall*0.45f,0.75f,max 0.75f (tall-high-0.25f))
                    let mid=(a+b)*0.5f+n*0.045f
                    d.Box(at mid (y-0.03f),t,2.f*wide+0.07f,high+0.06f,0.07f,16,hex 0x23272b,-1)
                    let o=mid+n*0.040f
                    let l,q=(if sgn>0.f then o+t*wide,o-t*wide else o-t*wide,o+t*wide)
                    d.Quad(at l y,at q y,at q (y+high),at l (y+high),27,withSeed (Color(255uy,255uy,255uy,255uy)) (r 98),Vector2(0.f,0.f),Vector2(1.f,0.f),Vector2(1.f,1.f),Vector2(0.f,1.f),Vector4(wide*2.f,high,0.f,0.f))
            | _->()
            // Vertical signs hang off shopfronts in busy streets.
            if lift<=0.f && (kind=5 || (kind=3 && style.Dense>0.35f)) && tall>1.0f && style.Dense>0.22f && (style.Region.Signs || r 92<0.35f) then
                let sgn=outward ring
                for i in 0..ring.Length-1 do
                    let a,b=ring[i],ring[(i+1)%ring.Length]
                    let len=Vector2.Distance(a,b)
                    if len>0.7f && r (30+i)>0.52f && style.Front ((a+b)*0.5f) (side(norm(b-a))*sgn) then
                        let t=norm(b-a)
                        let n=side t*sgn
                        let tint=hex signs[(seed+i)%signs.Length]
                        let hgt=min (tall*0.62f) (0.72f+0.30f*r (40+i))
                        let y=0.42f+min 2.1f ((tall-hgt-0.42f)*0.7f*r (50+i))
                        let q=a+t*(0.10f)+n*(hgt*0.125f+0.02f)
                        let e=n*(hgt*0.125f)
                        let struct(u0,u1,v0,v1)=uprightSign(seed/7+i)
                        let up=Vector3.UnitY*hgt
                        for flip in [-1.f;1.f] do
                            let off=t*(0.018f*flip*sgn)
                            let p0,p1=at (q-e+off) y,at (q+e+off) y
                            d.Quad((if flip>0.f then p1 else p0),(if flip>0.f then p0 else p1),(if flip>0.f then p0 else p1)+up,(if flip>0.f then p1 else p0)+up,13,withSeed tint (r(70+i)),Vector2(u0,v0),Vector2(u1,v0),Vector2(u1,v1),Vector2(u0,v1),d.Shape)
                        d.Quad(at (q+e+t*0.018f) y,at (q+e-t*0.018f) y,at (q+e-t*0.018f) y+up,at (q+e+t*0.018f) y+up,2,dim tint 0.8f)
                // Rooftop billboard on some corner blocks.
                if style.Region.Signs && tall>1.9f && tall<6.f && size>1.2f && r 90>0.80f then
                    let e=min 0.9f (h2.X*0.8f)
                    let tint=hex signs[(seed/3)%signs.Length]
                    let p=mid+side u*(h2.Y*0.72f)
                    if inside ring p then
                        let steel=hex 0x6e7375
                        let back=if inside ring (p-side u*0.35f) then -side u*0.32f else side u*0.32f
                        for j in [-0.8f;-0.27f;0.27f;0.8f] do
                            let q=p+u*(e*j)
                            d.Box(at q (tall-lip),u,0.03f,lip+0.15f+e*0.95f,0.03f,16,steel,-1)
                            d.Beam(at (q+back) (tall-lip),at q (tall+0.15f+e*0.85f),0.022f,0.022f,16,steel)
                            d.Beam(at (q+back) (tall-lip),at q (tall+0.15f),0.022f,0.022f,16,steel)
                        d.Box(at p (tall+0.14f),u,2.f*e+0.04f,e+0.02f,0.052f,16,steel,-1)
                        let k=d.Shape
                        // Inns and hot springs advertise in the country, offices and shops in the city.
                        let pool=if style.Dense>0.42f || style.Core then [|0;2;4;5;6;9;12;13;14;15;1|] else [|0;2;3;4;5;8;11;12;14;15;1|]
                        let struct(u0,u1,v0,v1)=wideSign pool[(seed/5)%pool.Length]
                        for flip in [-1.f;1.f] do
                            let o=side u*(0.03f*flip)
                            let a,b=p-u*(e*flip)+o,p+u*(e*flip)+o
                            d.Quad(at a (tall+0.15f),at b (tall+0.15f),at b (tall+0.15f+e),at a (tall+0.15f+e),13,withSeed tint (r 91),Vector2(u0,v0),Vector2(u1,v0),Vector2(u1,v1),Vector2(u0,v1),k)
    d.Loose()

// Buildings of a kind of their own --------------------------------------------

/// A strip of wall whose normal points away from the middle.
let private skirt (d:Draft) (lo:Vector2[]) y0 (hi:Vector2[]) y1 code col=
    let n=lo.Length
    let turn=area lo<0.f
    for i in 0..n-1 do
        let j=(i+1)%n
        let i,j=if turn then i,j else j,i
        d.Quad(at lo[i] y0,at lo[j] y0,at hi[j] y1,at hi[i] y1,code,col)

/// Whatever the survey draws as a long house in the water is a ship at its berth.
let vessel (d:Draft) (ring:Vector2[]) seed metre=
    let struct(mid,u,h)=frame ring
    let r i=chance seed i
    let u=if r 1<0.5f then u else -u
    let w=side u
    let L,B=h.X,h.Y
    let k=1.f/metre
    let level= -0.23f
    let free=Math.Clamp(L*2.f*0.045f,0.14f,0.95f)
    d.Body(mid,free*2.4f,L)
    let big=L*metre>32.f
    let paint=pick [|0x27384f;0x2b2d31;0x2f4a40;0x8f959a;0x5c2f2b|] seed 4
    let white=hex 0xd6d5ce
    let beam x=
        if x>0.45f then 1.f-MathF.Pow((x-0.45f)/0.55f,1.9f)
        elif x< -0.8f then 1.f-0.42f*MathF.Pow((-0.8f-x)/0.2f,2.f)
        else 1.f
    let xs=[|-1.f;-0.95f;-0.88f;-0.8f;-0.4f;0.f;0.45f;0.6f;0.72f;0.82f;0.9f;0.96f;1.f|]
    let outline flare grow=
        [|for x in xs do yield mid+u*(x*L*grow)+w*(B*max 0.02f (beam x)*flare)
          for x in Array.rev xs do yield mid+u*(x*L*grow)-w*(B*max 0.02f (beam x)*flare)|]
    let sheer=free
    skirt d (outline 0.86f 0.95f) (level-0.1f) (outline 0.90f 0.96f) (level+0.09f*free) 2 (hex 0x6b2d26)
    skirt d (outline 0.90f 0.96f) (level+0.09f*free) (outline 1.f 1.f) sheer 10 paint
    skirt d (outline 1.f 1.f) sheer (outline 1.f 1.f) (sheer+1.0f*k) 2 white
    polygon d [|outline 1.f 1.f|] sheer 2 (hex 0x7a7f74)
    let deck x0 x1 half y0 y1 windows=
        let q x z=mid+u*x+w*z
        let box=[|q x0 -half;q x1 -half;q x1 half;q x0 half|]
        skirt d box y0 box y1 2 white
        polygon d [|box|] y1 2 (hex 0xb9b8b0)
        if windows then
            let a,b=y0+(y1-y0)*0.42f,y0+(y1-y0)*0.76f
            for s in [-1.f;1.f] do
                let l=s*(half+0.004f)
                let n=max 1 (int((x1-x0)*metre/2.6f))
                for i in 0..n-1 do
                    let p0=x0+(x1-x0)*(float32 i+0.22f)/float32 n
                    let p1=x0+(x1-x0)*(float32 i+0.78f)/float32 n
                    if s>0.f then d.Quad(at (q p1 l) a,at (q p0 l) a,at (q p0 l) b,at (q p1 l) b,2,hex 0x27333c)
                    else d.Quad(at (q p0 l) a,at (q p1 l) a,at (q p1 l) b,at (q p0 l) b,2,hex 0x27333c)
    let pole x z y h thick=d.Box(at (mid+u*x+w*z) y,u,thick,h,thick,16,hex 0xc9c6ba,-1)
    if big then
        let storey=2.7f*k
        let floors=if L*metre>50.f then 3 else 2
        for i in 0..floors-1 do
            let t=float32 i/float32 floors
            deck (-L*(0.74f-0.16f*t)) (L*(0.56f-0.10f*t)) (B*(0.90f-0.10f*t)) (sheer+storey*float32 i) (sheer+storey*float32(i+1)) true
        let top=sheer+storey*float32 floors
        // Bridge with its wings, funnels in the colours of the line, masts with their stays.
        deck (L*0.30f) (L*0.44f) (B*0.96f) top (top+storey*0.95f) true
        for s in (if L*metre>50.f then [-0.52f;0.52f] else [0.f]) do
            let c=mid-u*(L*0.30f)+w*(B*s)
            d.Prism(at c top,1.5f*k,1.35f*k,4.6f*k,12,10,(if r 3<0.5f then hex 0xb9452f else hex 0xd8c27a),true)
            d.Prism(at c (top+4.6f*k),1.37f*k,1.30f*k,1.1f*k,12,2,hex 0x26282b,true)
        for x in [L*0.37f;-L*0.55f] do
            pole x 0.f top (9.f*k) (0.35f*k)
            d.Box(at (mid+u*x) (top+7.f*k),w,4.4f*k,0.22f*k,0.22f*k,16,hex 0xc9c6ba,-1)
        let peak x=at (mid+u*x) (top+8.8f*k)
        d.Wire(peak (L*0.37f),at (mid+u*(L*0.97f)) (sheer+1.f*k),0.06f*k,hex 0x55585a)
        d.Wire(peak (-L*0.55f),at (mid-u*(L*0.96f)) (sheer+1.f*k),0.06f*k,hex 0x55585a)
        d.Wire(peak (L*0.37f),peak (-L*0.55f),0.06f*k,hex 0x55585a)
        for i in 0..3 do
            for s in [-1.f;1.f] do
                let c=mid+u*(L*(-0.10f+0.12f*float32 i))+w*(s*B*0.82f)
                d.Box(at c (top+0.02f),u,6.2f*k,1.5f*k,1.7f*k,2,hex 0xc7793a,-1)
    else
        deck (-L*0.52f) (L*0.08f) (B*0.66f) sheer (sheer+2.3f*k) true
        pole (-L*0.2f) 0.f (sheer+2.3f*k) (3.2f*k) (0.14f*k)

/// A round hall under a shallow dome.
let arena (d:Draft) (ring:Vector2[]) (tall:float32) seed metre=
    let struct(mid,_,h)=frame ring
    let r i=chance seed i
    let c=centroid ring
    d.Body(mid,tall*1.35f,h.X)
    let scaled k=ring |> Array.map(fun p->c+(p-c)*k)
    let stone,roof=hex (if r 1<0.6f then 0xa79f8e else 0xb4b2ab),pick [|0x7f938c;0x8d979a;0xa2a5a2|] seed 2
    let y0,y1=tall*0.22f,tall*0.86f
    skirt d (scaled 0.97f) 0.f (scaled 0.97f) y0 9 (hex 0x6f8389)
    skirt d (scaled 0.98f) y0 ring (tall*0.80f) 8 (withSeed stone 0.4f)
    skirt d (scaled 1.025f) (tall*0.80f) (scaled 1.025f) y1 2 (dim stone 1.05f)
    // Fins stand around it like ribs.
    let l=Array.append ring [|ring[0]|] |> lengths
    let total=l[l.Length-1]
    let n=int(total*metre/7.5f)
    let s=outward ring
    for i in 0..n-1 do
        let at' =(float32 i+0.5f)*total/float32 n
        let j=max 1 (Array.FindIndex(l,fun v->v>=at'))
        let a,b=ring[j-1],ring[j%ring.Length]
        let p=Vector2.Lerp(a,b,(at'-l[j-1])/max 1e-4f (l[j]-l[j-1]))
        let u=norm(b-a)
        d.Box(at (p+side u*(s*0.05f)) 0.f,u,0.07f,tall*0.82f,0.17f,2,dim stone 0.93f,-1)
    let rise=min h.X h.Y*0.30f
    let shape i=let t=float32 i/7.f in 1.025f*cos(t*MathF.PI*0.5f),y1+rise*sin(t*MathF.PI*0.5f)
    for i in 0..5 do
        let a,ya=shape i
        let b,yb=shape (i+1)
        skirt d (scaled a) ya (scaled b) yb 5 (withSeed (dim roof (1.f-0.03f*float32(i%2))) 0.3f)
    let k,y=shape 6
    skirt d (scaled k) y (scaled k) (y+0.10f) 2 (dim roof 0.8f)
    polygon d [|scaled k|] (y+0.10f) 5 (withSeed (dim roof 1.05f) 0.3f)

/// The gymnasium of a school: a vaulted roof over a high hall.
let gym (d:Draft) (ring:Vector2[]) seed metre=
    let struct(mid,u,h)=frame ring
    let r i=chance seed i
    let w=side u
    let wallCol,roof=pick [|0xd9d3c2;0xcfc8b8;0xdedad0|] seed 1 |> calm,pick [|0x6d8a80;0x5f7f94;0x8b6257;0x8a9294|] seed 2
    let eave=6.6f/metre
    let rise=h.Y*0.42f
    d.Body(mid,eave+rise,h.X)
    let q x z=mid+u*x+w*z
    let n=10
    let arc i=let a=MathF.PI*float32 i/float32 n in -cos a,sin a
    for sg in [-1.f;1.f] do
        let long=[|q -h.X (sg*h.Y);q h.X (sg*h.Y)|]
        let a,b=if sg>0.f then long[0],long[1] else long[1],long[0]
        let N=at (w*sg) 0.f
        plain d a b N 0.f (eave*0.62f) 2 wallCol
        plain d a b N (eave*0.62f) (eave*0.90f) 9 (hex 0x6f868f)
        plain d a b N (eave*0.90f) eave 2 (dim wallCol 0.9f)
        let bays=max 2 (int(h.X*2.f*metre/5.f))
        for i in 0..bays do
            d.Box(at (q (-h.X+2.f*h.X*float32 i/float32 bays) (sg*(h.Y+0.02f))) 0.f,u,0.07f,eave,0.07f,2,dim wallCol 0.94f,-1)
        // Gable ends below the vault.
        let x=sg*h.X
        let a,b=if sg>0.f then q x h.Y,q x -h.Y else q x -h.Y,q x h.Y
        plain d a b (at (u*sg) 0.f) 0.f eave 2 wallCol
        for i in 0..n-1 do
            let z0,s0=arc i
            let z1,s1=arc (i+1)
            let p z y=at (q x (z*h.Y)) y
            let a,b,c=p z0 (eave+rise*s0),p z1 (eave+rise*s1),p 0.f eave
            if sg>0.f then d.Tri(c,a,b,2,wallCol,Vector2.Zero,Vector2.Zero,Vector2.Zero) else d.Tri(c,b,a,2,wallCol,Vector2.Zero,Vector2.Zero,Vector2.Zero)
    let x=h.X+0.07f
    for i in 0..n-1 do
        let z0,s0=arc i
        let z1,s1=arc (i+1)
        let p x z y=at (q x (z*(h.Y+0.05f))) y
        d.Quad(p x z0 (eave+rise*s0),p x z1 (eave+rise*s1),p -x z1 (eave+rise*s1),p -x z0 (eave+rise*s0),5,withSeed roof 0.4f)
    d.Box(at (q (h.X+0.16f) 0.f) 0.f,u,0.32f,0.36f,0.7f,2,dim wallCol 0.96f,5)

/// A deck on piles for a house that stands in the water.
let jetty (d:Draft) (ring:Vector2[])=
    let wide=inset ring -0.22f
    let wide=if abs(area wide)>abs(area ring) then wide else ring
    skirt d wide -0.10f wide 0.03f 2 (hex 0x8f8b80)
    polygon d [|wide|] 0.03f 2 (hex 0xa19d92)
    for p in refine (Array.append wide [|wide[0]|]) 0.7f do d.Prism(at p -0.6f,0.05f,0.05f,0.52f,6,2,hex 0x77736a,false)
