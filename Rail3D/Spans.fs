module Rail3D.Spans

open System
open System.Collections.Generic
open System.Numerics
open System.Threading.Tasks
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Flora
open Rail3D.Survey
open Rail3D.Town

type private V=Vector3

// The great bridges over straits and harbours. The map knows their roads but neither towers nor
// cables; spans, heights and kinds are those of the real structures, in metres.

type Kind=
    | Hung=0      // suspension bridge
    | Stayed=1    // cable-stayed
    | Framed=2    // truss without cables

type Bridge={
    Name:string
    X:float;Z:float            // middle of the main span, in tiles of level 16
    U:Vector2                  // direction of the axis
    Main:float32;Side:float32
    Wide:float32;Top:float32;Deck:float32
    Depth:float32              // of the girder below the road
    Kind:Kind
    Form:int                   // towers: 0 portal, 1 braced with crosses, 2 meeting in one mast, 3 like a helmet
    Low:bool                   // a second deck inside the girder
    Hue:int}

let all=
    let hung,stayed,framed=Kind.Hung,Kind.Stayed,Kind.Framed
    [|"明石海峡大橋",57347.935827,26043.477607,0.57751f,-0.81638f,1991.f,960.f,35.5f,298.f,92.f,14.f,hung,1,false,0xa9b5ae
      "レインボーブリッジ",58211.258920,25816.705645,0.93000f,0.36756f,570.f,114.f,29.f,126.f,60.f,8.9f,hung,0,true,0xd9d9d2
      "関門橋",56608.310552,26187.975898,0.84613f,0.53298f,712.f,178.f,29.f,134.f,70.f,9.f,hung,1,false,0xaab0ad
      "大鳴門橋",57280.350485,26127.114460,0.93647f,-0.35074f,876.f,330.f,34.f,144.f,56.f,12.5f,hung,1,false,0xb4bcb8
      "白鳥大橋",58427.198028,24241.393715,0.11710f,-0.99312f,720.f,330.f,23.f,140.f,60.f,2.5f,hung,0,false,0xd8d8d1
      "横浜ベイブリッジ",58194.896607,25857.313356,0.48030f,-0.87710f,460.f,200.f,40.f,172.f,67.f,12.f,stayed,0,true,0xdadad4
      "鶴見つばさ橋",58199.352864,25853.510144,0.88032f,-0.47437f,510.f,255.f,38.f,183.f,58.f,4.f,stayed,2,false,0xd5d6cf
      "名港西大橋",57677.942392,25947.135009,1.00000f,-0.00126f,405.f,176.f,32.f,122.f,44.f,2.8f,stayed,2,false,0xb5493c
      "名港中央大橋",57682.639228,25946.797591,0.99388f,-0.11046f,590.f,290.f,34.f,190.f,53.f,3.5f,stayed,2,false,0xd9d9d3
      "名港東大橋",57686.061044,25946.798053,0.96848f,0.24908f,410.f,145.f,34.f,122.f,46.f,3.5f,stayed,2,false,0x5f86a8
      "因島大橋",57012.721853,26100.968171,0.88650f,-0.46272f,770.f,250.f,26.f,145.f,62.f,9.f,hung,1,false,0xa8b1a6
      "多々羅大橋",56991.324357,26122.514882,0.97536f,-0.22063f,890.f,290.f,31.f,226.f,42.f,2.7f,stayed,2,false,0xb9bdb9
      "来島海峡第三大橋",56977.016249,26154.277904,0.90829f,-0.41834f,1030.f,260.f,32.f,184.f,74.f,4.3f,hung,0,false,0xb9c0bb
      "来島海峡第二大橋",56980.198514,26152.815631,0.90931f,-0.41613f,1020.f,245.f,32.f,184.f,74.f,4.3f,hung,0,false,0xb9c0bb
      "来島海峡第一大橋",56981.951995,26152.014779,0.90800f,-0.41898f,600.f,155.f,32.f,149.f,74.f,4.3f,hung,0,false,0xb9c0bb
      "下津井瀬戸大橋",57126.636927,26084.692522,0.20841f,-0.97804f,940.f,180.f,30.f,149.f,52.f,13.f,hung,0,true,0xb3bab4
      "北備讃瀬戸大橋",57129.283372,26096.253611,0.26243f,0.96495f,990.f,274.f,30.f,184.f,80.f,13.f,hung,1,true,0xb3bab4
      "南備讃瀬戸大橋",57130.141770,26099.396503,0.26339f,0.96469f,1100.f,274.f,30.f,194.f,80.f,13.f,hung,1,true,0xb3bab4
      "櫃石島橋",57126.861800,26089.450000,0.20420f,0.97890f,420.f,185.f,27.5f,150.f,57.f,13.f,stayed,3,true,0xb3bab4
      "岩黒島橋",57127.306500,26091.550000,0.21070f,0.97750f,420.f,185.f,27.5f,159.f,64.f,13.f,stayed,3,true,0xb3bab4
      "若戸大橋",56582.450404,26200.904351,0.89959f,0.43674f,367.f,89.f,18.f,84.f,46.f,7.f,hung,1,false,0xb0402f
      "女神大橋",56406.388438,26458.264530,0.91672f,0.39953f,480.f,200.f,27.f,170.f,72.f,3.f,stayed,0,false,0xd9d9d3
      "生口橋",57007.280710,26112.674732,0.72855f,-0.68499f,490.f,150.f,24.f,127.f,36.f,2.7f,stayed,2,false,0xc3c5bf
      "安芸灘大橋",56921.504219,26134.309948,0.45989f,-0.88798f,750.f,215.f,16.f,118.f,46.f,2.3f,hung,0,false,0xb9c4c8
      "豊島大橋",56937.732018,26140.781886,0.98569f,0.16856f,540.f,100.f,15.f,112.f,60.f,2.3f,hung,0,false,0xd3d3cc
      "平戸大橋",56355.936507,26320.286973,0.96843f,0.24927f,465.f,98.f,14.f,78.f,34.f,5.5f,hung,1,false,0xb4432f
      "東京ゲートブリッジ",58222.691007,25822.457970,0.74779f,-0.66394f,440.f,160.f,24.f,88.f,60.f,8.f,framed,0,false,0xc4cbcb
      "港大橋",57423.717329,26037.527945,0.46495f,-0.88534f,510.f,235.f,24.f,118.f,66.f,14.f,framed,1,true,0xb24a3c|]
    |> Array.map(fun (name,x,z,ux,uz,main,side,wide,top,deck,depth,kind,form,low,hue)->
        {Name=name;X=x;Z=z;U=Vector2.Normalize(Vector2(ux,uz));Main=main;Side=side;Wide=wide;Top=top;Deck=deck;Depth=depth;Kind=kind;Form=form;Low=low;Hue=hue})

let metre (b:Bridge)=float32(611.496/Math.Cosh(Math.PI*(1.-b.Z/32768.))/64.)
let half (b:Bridge)=b.Main*0.5f+b.Side
/// The road rises gently towards the middle. Everything in metres.
let road (b:Bridge) s=let t=min 1.f (abs s/half b) in b.Deck*(0.95f+0.05f*(1.f-t*t))

// Roads and railways on them --------------------------------------------------

/// How far from the bridge, in map units, the approaches climb.
let private reach=118.f
/// The bridges whose approaches may touch a tile.
let near tx tz=
    all |> Array.choose(fun b->
        let c=Vector2(float32((b.X-float tx)*64.),float32((b.Z-float tz)*64.))
        let k=1.f/metre b
        let p=Vector2(32.f)-c
        let s=Math.Clamp(Vector2.Dot(p,b.U),-half b*k,half b*k)
        if Vector2.Distance(p,b.U*s)<reach+50.f then Some struct(b,c,k) else None)
/// Whether the cables or trusses of a bridge carry this point, so that it needs no piers.
let carried (bridges:struct(Bridge*Vector2*float32)[]) (p:Vector2)=
    bridges |> Array.exists(fun (struct(b,c,k))->
        let d=p-c
        abs(Vector2.Dot(d,b.U))<=half b*k && abs(b.U.X*d.Y-b.U.Y*d.X)<=(b.Wide*0.5f+9.f)*k)
/// The lower deck of these belongs to the railway alone, though the road above is no motorway in the survey.
let private trains (b:Bridge)=b.Name.Contains "瀬戸大橋" || b.Name.Contains "櫃石" || b.Name.Contains "岩黒" || b.Name.Contains "鳴門"
/// Height of the deck at a point, for the bridges around it: 0 for motorways, 1 for other roads, 2 for railways.
let private deck (bridges:struct(Bridge*Vector2*float32)[]) level (p:Vector2)=
    let mutable sum,weight=0.f,0.f
    for struct(b,c,k) in bridges do
        let s=Vector2.Dot(p-c,b.U)/k
        let w=exp(-(max 0.f (abs s-half b))*k/6.f)+1e-9f
        weight<-weight+w
        sum<-sum+w*k*(road b s-(if b.Low && (level=2 || level=1 && not(trains b)) then b.Depth-2.2f else 0.f))
    sum/weight
/// Heights of a line over the ground: the share of the bridge's own height it has reached, and that height.
let climb (sheets:Sheet[]) (bridges:struct(Bridge*Vector2*float32)[]) (raised:Feature->bool) (ground:Vector2[]->float32[])=
    let n=int(sqrt(float sheets.Length))
    let joints=Joints()
    let edges=ResizeArray<struct(int*int*float32)>()
    let seeds=ResizeArray<struct(int*float32)>()
    let relax (l:float32[]) (t:float32[])=
        for i in 1..t.Length-1 do t[i]<-min t[i] (t[i-1]+l[i]-l[i-1])
        for i in t.Length-2.. -1..0 do t[i]<-min t[i] (t[i+1]+l[i+1]-l[i])
    let own (line:Vector2[])=
        line |> Array.mapi(fun i p->
            let u=norm(line[min (line.Length-1) (i+1)]-line[max 0 (i-1)])
            if bridges |> Array.exists(fun (struct(b,_,_) as x)->abs(Vector2.Dot(u,b.U))>0.85f && carried [|x|] p) then 0.f else 1e6f)
    for i in 0..sheets.Length-1 do
        let o=Vector2(float32(i%n-n/2)*unit,float32(i/n-n/2)*unit)
        for f in sheets[i].Base do
            if raised f then
                for part in f.Parts do
                    for line in clipLine part do
                        let line=refine (line |> Array.map(fun p->p+o)) 1.5f
                        let l=lengths line
                        let t=own line
                        relax l t
                        let a,b=joints.Add line[0],joints.Add line[line.Length-1]
                        edges.Add(struct(a,b,l[l.Length-1]))
                        seeds.Add(struct(a,t[0]));seeds.Add(struct(b,t[t.Length-1]))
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
    fun (line:Vector2[]) level->
        let l=lengths line
        let t=own line
        let find p=let j=joints.Find p in if j>=0 then dist[j] else 1e6f
        t[0]<-min t[0] (find line[0])
        t[t.Length-1]<-min t[t.Length-1] (find line[line.Length-1])
        relax l t
        let g=ground line
        Array.init line.Length (fun i->
            let d=t[i]
            let down=if g.Length=0 then 1e6f else g[i]
            let q=if d>=reach then 0.f else 1.f-smooth 0.f 1.f (max (d/reach) (d/max 1e-3f (d+down)))
            struct(q,if q>0.f then deck bridges level line[i] else 0.f))

// Towers, cables, girders -----------------------------------------------------

let private plain,steel=2,16
let private draw (b:Bridge)=
    let d=Draft()
    let k=1.f/metre b
    let u,w=V(b.U.X,0.f,b.U.Y),V(-b.U.Y,0.f,b.U.X)
    let at (s:float32) (y:float32) (l:float32):V=(u*s+w*l+V.UnitY*y)*k
    let hue=hex b.Hue
    let stone=hex 0xb3b0a6
    let ends=half b
    /// A body between two outlines, with every face turned outwards.
    let body (lo:V[]) (hi:V[]) code col=
        let n=lo.Length
        let mid=((Array.reduce (+) lo)+(Array.reduce (+) hi))/float32(2*n)
        let face (a:V) (b:V) (c:V) (e:V)=
            let m=(a+b+c+e)*0.25f
            if V.Dot(V.Cross(b-a,e-a),m-mid)>=0.f then d.Quad(a,b,c,e,code,col) else d.Quad(b,a,e,c,code,col)
        for i in 0..n-1 do face lo[i] lo[(i+1)%n] hi[(i+1)%n] hi[i]
        if n=4 then
            face hi[0] hi[1] hi[2] hi[3]
            face lo[0] lo[1] lo[2] lo[3]
        else
            let c=(Array.reduce (+) hi)/float32 n
            for i in 0..n-1 do d.Tri(c,hi[(i+1)%n],hi[i],code,col,Vector2.Zero,Vector2.Zero,Vector2.Zero)
    let outline s y l (a:float32) (c:float32)=[|at (s-a) y (l-c);at (s+a) y (l-c);at (s+a) y (l+c);at (s-a) y (l+c)|]
    let block s0 s1 y0 y1 l0 l1 code col=body (outline ((s0+s1)*0.5f) y0 ((l0+l1)*0.5f) ((s1-s0)*0.5f) ((l1-l0)*0.5f)) (outline ((s0+s1)*0.5f) y1 ((l0+l1)*0.5f) ((s1-s0)*0.5f) ((l1-l0)*0.5f)) code col
    /// A straight member; its sides stay parallel to the axis of the bridge.
    let bar (p:V) (q:V) (thick:float32) (col:Color)=d.Beam(p,q,thick*k,thick*k,plain,col)
    let lamp s y l=block (s-0.45f) (s+0.45f) y (y+0.9f) (l-0.45f) (l+0.45f) 11 (hex 0xff4a35)
    let edge=b.Wide*0.5f
    // The girder: a flat box, or a truss as deep as a house.
    let deep=b.Depth
    let girder s0 s1=
        let step=max 13.f (deep*1.55f)
        let n=max 1 (int(round((s1-s0)/step)))
        let p i=s0+(s1-s0)*float32 i/float32 n
        for i in 0..n-1 do
            let a,c=p i,p (i+1)
            let ya,yc=road b a-0.45f,road b c-0.45f
            // Roadway with a kerb on each side.
            let slab lo hi col=body [|at a (ya-lo) -edge;at c (yc-lo) -edge;at c (yc-lo) edge;at a (ya-lo) edge|] [|at a (ya-hi) -edge;at c (yc-hi) -edge;at c (yc-hi) edge;at a (ya-hi) edge|] plain col
            slab 0.9f 0.f (hex 0x77787a)
            for sg in [-1.f;1.f] do
                let l=sg*edge
                body [|at a ya (l-0.2f);at c yc (l-0.2f);at c yc (l+0.2f);at a ya (l+0.2f)|] [|at a (ya+1.3f) (l-0.2f);at c (yc+1.3f) (l-0.2f);at c (yc+1.3f) (l+0.2f);at a (ya+1.3f) (l+0.2f)|] plain (dim hue 0.94f)
            if deep<7.f then
                body [|at a (ya-deep) (-edge*0.62f);at c (yc-deep) (-edge*0.62f);at c (yc-deep) (edge*0.62f);at a (ya-deep) (edge*0.62f)|] [|at a (ya-0.9f) -edge;at c (yc-0.9f) -edge;at c (yc-0.9f) edge;at a (ya-0.9f) edge|] plain (dim hue 0.86f)
            else
                if b.Low then
                    body [|at a (ya-deep) (0.7f-edge);at c (yc-deep) (0.7f-edge);at c (yc-deep) (edge-0.7f);at a (ya-deep) (edge-0.7f)|] [|at a (ya-deep+0.8f) (0.7f-edge);at c (yc-deep+0.8f) (0.7f-edge);at c (yc-deep+0.8f) (edge-0.7f);at a (ya-deep+0.8f) (edge-0.7f)|] plain (hex 0x7d7e7d)
                for sg in [-1.f;1.f] do
                    let l=sg*(edge-0.4f)
                    bar (at a (ya-1.3f) l) (at c (yc-1.3f) l) 1.1f hue
                    bar (at a (ya-deep) l) (at c (yc-deep) l) 1.1f hue
                    bar (at a (ya-1.3f) l) (at a (ya-deep) l) 0.7f hue
                    let m=(a+c)*0.5f
                    let ym=(ya+yc)*0.5f
                    bar (at a (ya-deep) l) (at m (ym-1.3f) l) 0.75f hue
                    bar (at m (ym-1.3f) l) (at c (yc-deep) l) 0.75f hue
                if not b.Low then
                    bar (at a (ya-deep) (0.4f-edge)) (at a (ya-deep) (edge-0.4f)) 0.8f (dim hue 0.85f)
                    bar (at a (ya-deep) (0.4f-edge)) (at c (yc-deep) (edge-0.4f)) 0.6f (dim hue 0.85f)
    match b.Kind with
    | Kind.Framed->()
    | _->girder -ends ends
    let leg=2.f+b.Top*0.011f                  // half the width of a leg across the bridge
    let thick=2.4f+b.Top*0.017f               // and along it
    let plane=edge+leg*0.7f+0.8f                   // where cables and legs stand
    let base'=5.5f+min 5.f (b.Main*0.003f)
    match b.Kind with
    | Kind.Hung->
        for sg in [-1.f;1.f] do
            let s=sg*b.Main*0.5f
            // Foundation.
            if b.Main>1500.f then
                let ring r y=Array.init 32 (fun i->let a=2.f*MathF.PI*float32 i/32.f in at (s+r*cos a) y (r*sin a))
                body (ring 40.f -8.f) (ring 40.f base') plain stone
                body (ring 37.f base') (ring 37.f (base'+1.6f)) plain (dim stone 1.05f)
            else
                block (s-thick-9.f) (s+thick+9.f) -8.f base' (-plane-leg-8.f) (plane+leg+8.f) plain stone
            let lean y=plane+b.Top*0.022f*(1.f-y/b.Top)
            for q in [-1.f;1.f] do
                let n=4
                for i in 0..n-1 do
                    let y0,y1=base'+(b.Top-base')*float32 i/float32 n,base'+(b.Top-base')*float32(i+1)/float32 n
                    let f y=1.f-0.32f*y/b.Top
                    body (outline s y0 (q*lean y0) (thick*f y0) (leg*f y0)) (outline s y1 (q*lean y1) (thick*f y1) (leg*f y1)) plain hue
                block (s-thick*0.75f) (s+thick*0.75f) b.Top (b.Top+2.4f) (q*plane-leg*0.75f) (q*plane+leg*0.75f) plain (dim hue 0.92f)
                lamp s (b.Top+2.4f) (q*plane)
            let cross y h=block (s-thick*0.55f) (s+thick*0.55f) (y-h) y (-(lean y)) (lean y) plain (dim hue 0.97f)
            let under=road b s-deep-3.f
            cross (b.Top-1.f) (b.Top*0.03f+2.f)
            cross under (b.Top*0.025f+2.f)
            let clear=road b s+9.f
            if b.Form=0 then
                let n=if b.Top-clear>75.f then 2 else 1
                for i in 1..n do cross (clear+(b.Top-clear)*float32 i/float32(n+1)) (b.Top*0.02f+1.6f)
            else
                let braces y0 y1=
                    let n=max 1 (int(round((y1-y0)/(plane*1.85f))))
                    for i in 0..n-1 do
                        let a,c=y0+(y1-y0)*float32 i/float32 n,y0+(y1-y0)*float32(i+1)/float32 n
                        let t=1.6f+b.Top*0.006f
                        bar (at s a (-(lean a))) (at s c (lean c)) t hue
                        bar (at s a (lean a)) (at s c (-(lean c))) t hue
                        if i>0 then bar (at s a (-(lean a))) (at s a (lean a)) t hue
                cross clear 2.6f
                braces clear (b.Top-b.Top*0.03f-3.f)
                braces (base'+2.f) (under-b.Top*0.025f-2.f)
        // Cables hang in parabolas; hangers carry the girder.
        let wire=(0.34f+b.Main*0.00042f)*k
        let pale=dim hue 0.82f
        let low=road b 0.f+3.2f
        let sag=b.Top+1.f-low
        let cable s=
            let a=abs s
            if a<=b.Main*0.5f then low+sag*(2.f*a/b.Main)*(2.f*a/b.Main)
            else
                let t=(a-b.Main*0.5f)/b.Side
                b.Top+1.f+(road b ends+1.5f-b.Top-1.f)*t-4.f*sag*(b.Side/b.Main)*(b.Side/b.Main)*t*(1.f-t)
        let n=int(b.Main/16.f)
        let m=max 3 (int(b.Side/16.f))
        for q in [-1.f;1.f] do
            let l=q*plane
            let line s0 s1 parts=
                for i in 0..parts-1 do
                    let a,c=s0+(s1-s0)*float32 i/float32 parts,s0+(s1-s0)*float32(i+1)/float32 parts
                    d.Wire(at a (cable a) l,at c (cable c) l,wire,pale)
                    if i>0 && cable a-road b a>2.5f then d.Wire(at a (cable a) l,at a (road b a-0.2f) (q*(edge+0.25f)),0.13f*k,pale)
            line (-b.Main*0.5f) (b.Main*0.5f) n
            line (b.Main*0.5f) ends m
            line (-b.Main*0.5f) -ends m
        // Anchorages.
        for sg in [-1.f;1.f] do
            let long=22.f+b.Main*0.014f
            let s=sg*(ends+long*0.62f)
            let y=road b ends-1.6f
            body (outline s -6.f 0.f long (plane+leg+5.f)) (outline s y 0.f (long*0.72f) (plane+leg+1.f)) plain (dim stone 0.98f)
    | Kind.Stayed->
        let single=b.Name.StartsWith "鶴見"
        for sg in [-1.f;1.f] do
            let s=sg*b.Main*0.5f
            let ya=road b s
            block (s-thick-8.f) (s+thick+8.f) -8.f base' (-plane-leg-5.f) (plane+leg+5.f) plain stone
            let limb y0 l0 y1 l1 f0 f1=body (outline s y0 l0 (thick*f0) (leg*f0)) (outline s y1 l1 (thick*f1) (leg*f1)) plain hue
            let beam y=block (s-thick*0.6f) (s+thick*0.6f) (y-4.f) y -plane plane plain (dim hue 0.97f)
            if b.Form=2 then
                let joint=ya+(b.Top-ya)*0.60f
                for q in [-1.f;1.f] do
                    limb base' (q*plane*0.72f) (ya-deep) (q*(plane+1.f)) 1.08f 1.f
                    limb (ya-deep) (q*(plane+1.f)) joint (q*leg*0.7f) 1.f 0.85f
                limb joint 0.f b.Top 0.f 0.95f 0.72f
                beam (ya-deep-1.f)
                lamp s b.Top 0.f
            elif b.Form=3 then
                // Broad at the foot, drawn in to the deck, upright above it and closed by a curved brow.
                for q in [-1.f;1.f] do
                    limb base' (q*(plane+10.f)) (ya-deep) (q*(plane+0.6f)) 1.25f 1.f
                    limb (ya-deep) (q*(plane+0.6f)) b.Top (q*plane) 1.f 0.80f
                    lamp s b.Top (q*plane)
                beam (ya-deep-1.f)
                let brow y0 rise h=
                    let n=8
                    for i in 0..n-1 do
                        let f j=let t=2.f*float32 j/float32 n-1.f in struct(plane*t,y0-rise*t*t)
                        let struct(l0,a),struct(l1,c)=f i,f(i+1)
                        body [|at (s-thick*0.55f) (a-h) l0;at (s+thick*0.55f) (a-h) l0;at (s+thick*0.55f) (c-h) l1;at (s-thick*0.55f) (c-h) l1|]
                             [|at (s-thick*0.55f) a l0;at (s+thick*0.55f) a l0;at (s+thick*0.55f) c l1;at (s-thick*0.55f) c l1|] plain (dim hue 0.97f)
                brow (b.Top-2.f) 7.f 5.f
                brow (ya+(b.Top-ya)*0.46f) 7.f 4.5f
            else
                for q in [-1.f;1.f] do
                    limb base' (q*(plane+2.f)) b.Top (q*plane) 1.1f 0.72f
                    lamp s b.Top (q*plane)
                beam (ya-deep-1.f)
                beam (b.Top-(b.Top-ya)*0.22f)
                if b.Top-ya>95.f then beam (ya+(b.Top-ya)*0.38f)
            let n=if b.Main>650.f then 21 elif single then 17 elif b.Name.StartsWith "横浜" || b.Form=3 then 11 else 15
            for i in 1..n do
                let t=float32 i/float32 n
                let y=ya+(b.Top-ya)*(0.63f+0.34f*t)
                for q in (if single then [0.f] else [-1.f;1.f]) do
                    let from l=if b.Form=2 then l*0.02f else l
                    let foot=q*(edge-0.6f)
                    for reach,dir in [b.Main*0.5f-7.f,-sg;b.Side-4.f,sg] do
                        let e=s+dir*reach*(0.06f+0.94f*t)
                        d.Wire(at (s+dir*thick*0.7f) y (from (q*plane)),at e (road b e) foot,0.22f*k,dim hue 0.92f)
        for sg in [-1.f;1.f] do block (sg*ends-3.f) (sg*ends+3.f) -6.f (road b ends-deep-0.5f) (-edge*0.7f) (edge*0.7f) plain stone
    | _->
        // Two trusses back to back, deepest over their piers.
        let pier=b.Main*0.5f
        let gate=b.Form=0
        let top s=
            let a=abs s
            let y=road b s
            let rise=b.Top-y
            if gate then
                y+1.f+(rise-1.f)*(if a<pier then smooth 62.f (pier-38.f) a else 1.f-smooth (pier+4.f) (ends-6.f) a)
            else
                y+9.f+(rise-9.f)*(if a<pier then MathF.Pow(Math.Clamp((a-70.f)/(pier-70.f),0.f,1.f),1.5f) else MathF.Pow(1.f-Math.Clamp((a-pier)/b.Side,0.f,1.f),1.3f))
        let bottom s=
            let a=abs s
            let y=road b s-deep
            let drop=if gate then 24.f else 16.f
            y-drop*(if a<pier then 1.f-smooth 0.f (pier*0.55f) (pier-a) else 1.f-smooth 0.f (b.Side*0.8f) (a-pier))
        let n=2*int(round(ends/(if gate then 13.f else 15.f)))
        let p i= -ends+2.f*ends*float32 i/float32 n
        let l=edge+0.9f
        for i in 0..n-1 do
            let a,c=p i,p (i+1)
            let ya,yc=road b a-0.45f,road b c-0.45f
            for low in (if b.Low then [0.f;deep-3.f] else [0.f]) do
                body [|at a (ya-0.9f-low) -edge;at c (yc-0.9f-low) -edge;at c (yc-0.9f-low) edge;at a (ya-0.9f-low) edge|] [|at a (ya-low) -edge;at c (yc-low) -edge;at c (yc-low) edge;at a (ya-low) edge|] plain (hex 0x77787a)
            for q in [-1.f;1.f] do
                let l=q*l
                bar (at a (top a) l) (at c (top c) l) 1.7f hue
                bar (at a (bottom a) l) (at c (bottom c) l) 1.7f hue
                bar (at a (bottom a) l) (at a (top a) l) 1.0f hue
                // The diagonals run down towards the piers.
                let inward=(abs c<abs a)=(abs((a+c)*0.5f)>pier)
                if inward then bar (at a (top a) l) (at c (bottom c) l) 1.2f hue
                else bar (at a (bottom a) l) (at c (top c) l) 1.2f hue
            bar (at a (bottom a) -l) (at a (bottom a) l) 1.f (dim hue 0.88f)
            if top a>ya+8.f then
                bar (at a (top a) -l) (at a (top a) l) 1.f hue
                if top c>yc+8.f then
                    bar (at a (top a) -l) (at c (top c) l) 0.7f hue
        for s,big in [-pier,true;pier,true;-ends,false;ends,false] do
            let t=if big then 9.f else 4.f
            let y=bottom s-1.f
            if big then block (s-t-7.f) (s+t+7.f) -8.f base' (-l-9.f) (l+9.f) plain stone
            for q in [-1.f;1.f] do body (outline s (if big then base' else -6.f) (q*l*0.86f) t 5.f) (outline s y (q*l*0.86f) (t*0.7f) 3.6f) plain (dim stone 1.03f)
            block (s-t*0.65f) (s+t*0.65f) (y-6.f) (y-0.5f) (-l*0.9f) (l*0.9f) plain (dim stone 1.01f)
        for s in [-pier;pier] do for q in [-1.f;1.f] do lamp s (top s+1.f) (q*l)
    d.Data.ToArray()

/// The bridges that can be seen from a place.
type Fleet()=
    let drafts=Dictionary<int,Task<Vertex[]>>()
    let meshes=Dictionary<int,Batch>()
    member _.Around(origin:int*int,focus:Vector3,shift:Vector3)=
        [for i in 0..all.Length-1 do
            let b=all[i]
            let q=local origin (b.X,b.Z)+shift
            let far=Vector3.Distance(focus,q)-half b/metre b
            if far<900.f then
                match drafts.TryGetValue i with
                | true,_->()
                | _->drafts[i]<-Task.Run(fun ()->draw b)
                if far<460.f then
                    let mesh=
                        match meshes.TryGetValue i with
                        | true,m->m
                        | _->
                            let m=upload (ResizeArray drafts[i].Result)
                            meshes[i]<-m
                            drafts[i]<-Task.FromResult Array.empty
                            m
                    yield struct(mesh,q)]
    member _.Close()=for m in meshes.Values do free m
