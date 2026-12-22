module Rail3D.Voyage

open System
open System.Numerics
open System.Collections.Generic
open System.Threading.Tasks
open Microsoft.FSharp.NativeInterop
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Transit
open Rail3D.Scene
open Rail3D.Gpu
open Rail3D.Flora
open Rail3D.Town
open Rail3D.Paint
open Rail3D.Spectacle

/// Ships and aircraft cover a town in the blink of an eye, so they travel over the
/// relief map of the whole country instead. One texel of the map is one tile.
let private west,north,wide,tall=215*256,91*256,4864,5120

/// Sea or land for every tile, read once.
let private seas=lazy(
    let img=R.LoadImage "maps/islands.png"
    let p=NativePtr.ofVoidPtr<byte> img.Data
    let data=Array.zeroCreate<bool>(wide*tall)
    let high=Array.zeroCreate<byte>(if img.Width=wide && img.Height=tall then wide*tall else 0)
    if img.Width=wide && img.Height=tall && img.Format=PixelFormat.UncompressedR8G8B8A8 then
        Parallel.For(0,tall,fun y->
            for x in 0..wide-1 do
                let i=y*wide+x
                data[i]<-int(NativePtr.get p (4*i+2))-int(NativePtr.get p (4*i))>140) |> ignore
    for i in 0..high.Length-1 do high[i]<-NativePtr.get (NativePtr.ofVoidPtr<byte> img.Data) (4*i+3)
    R.UnloadImage img
    data,high)

/// A course for a ship from one place to another, by sea only.
let private sail (a:float*float) (b:float*float)=
    let direct=[|a;b|]
    let sea=fst seas.Value
    let x0,y0=fst a-float west,snd a-float north
    let x1,y1=fst b-float west,snd b-float north
    let span=max (abs(x1-x0)) (abs(y1-y0))
    let step=max 1 (int(span/420.))
    let margin=max 50. (span*0.35)
    let left,top=int(max 0. (min x0 x1-margin)),int(max 0. (min y0 y1-margin))
    let right,bottom=int(min (float wide-1.) (max x0 x1+margin)),int(min (float tall-1.) (max y0 y1+margin))
    let w,h=(right-left)/step,(bottom-top)/step
    if w<4 || h<4 then direct else
    let open'=Array.init (w*h) (fun i->
        let x,y=left+(i%w)*step,top+(i/w)*step
        let mutable n=0
        for dy in 0..min 2 (step-1) do
            for dx in 0..min 2 (step-1) do
                if sea[(y+dy*step/3)*wide+x+dx*step/3] then n<-n+1
        let m=min 3 step
        n*4>=m*m*3)
    // Lakes and docks are not the sea: number the connected waters.
    let part=Array.zeroCreate<int>(w*h)
    let sizes=ResizeArray [0]
    let queue=Queue<int>()
    for s in 0..w*h-1 do
        if open'[s] && part[s]=0 then
            let id=sizes.Count
            part[s]<-id
            queue.Enqueue s
            let mutable n=0
            while queue.Count>0 do
                let i=queue.Dequeue()
                n<-n+1
                let x,y=i%w,i/w
                for struct(dx,dy) in [|struct(1,0);struct(-1,0);struct(0,1);struct(0,-1)|] do
                    let u,v=x+dx,y+dy
                    if u>=0 && v>=0 && u<w && v<h then
                        let j=v*w+u
                        if open'[j] && part[j]=0 then
                            part[j]<-id
                            queue.Enqueue j
            sizes.Add n
    let ocean=seq{1..sizes.Count-1} |> Seq.sortByDescending(fun i->sizes[i]) |> Seq.tryHead
    match ocean with
    | None->direct
    | Some ocean->
    // Keep some distance from the shore.
    let room=Array.create (w*h) 9
    for i in 0..w*h-1 do if part[i]<>ocean then room[i]<-0;queue.Enqueue i
    while queue.Count>0 do
        let i=queue.Dequeue()
        let x,y=i%w,i/w
        if room[i]<8 then
            for struct(dx,dy) in [|struct(1,0);struct(-1,0);struct(0,1);struct(0,-1)|] do
                let u,v=x+dx,y+dy
                if u>=0 && v>=0 && u<w && v<h && room[v*w+u]>room[i]+1 then
                    room[v*w+u]<-room[i]+1
                    queue.Enqueue(v*w+u)
    let port (x:float) (y:float)=
        let u,v=(x-float left)/float step,(y-float top)/float step
        let mutable best=Double.MaxValue
        let mutable at= -1
        for i in 0..w*h-1 do
            if part[i]=ocean then
                let dx,dy=float(i%w)-u,float(i/w)-v
                // A berth just off the coast, not on the beach.
                let d=sqrt(dx*dx+dy*dy)+2.2*float(max 0 (4-room[i]))
                if d<best then best<-d;at<-i
        at
    let start,near=port x0 y0,port x1 y1
    // Any berth around the destination will do: weigh the way there against the walk into town.
    let tx,ty=(x1-float left)/float step,(y1-float top)/float step
    let afar i=let dx,dy=float(i%w)-tx,float(i/w)-ty in sqrt(dx*dx+dy*dy)
    let reach=afar near+34./float step
    let cost=Array.create (w*h) Single.MaxValue
    let back=Array.create (w*h) -1
    let heap=PriorityQueue<int,float32>()
    cost[start]<-0.f
    heap.Enqueue(start,0.f)
    let mutable goal= -1
    let mutable best=Single.MaxValue
    let mutable found=false
    while not found && heap.Count>0 do
        let i=heap.Dequeue()
        if cost[i]>=best then found<-true
        else
            let d=afar i
            if d<=reach && room[i]>=min 3 room[near] then
                let c=cost[i]+1.5f*float32 d
                if c<best then best<-c;goal<-i
            let x,y=i%w,i/w
            for dy in -1..1 do
                for dx in -1..1 do
                    let u,v=x+dx,y+dy
                    if (dx<>0 || dy<>0) && u>=0 && v>=0 && u<w && v<h then
                        let j=v*w+u
                        if part[j]=ocean then
                            let c=cost[i]+sqrt(float32(dx*dx+dy*dy))*(1.f+1.6f*(1.f-float32(min 8 room[j])/8.f))
                            if c<cost[j] then
                                cost[j]<-c
                                back[j]<-i
                                heap.Enqueue(j,c)
    if goal<0 then direct else
    let cells=ResizeArray<float*float>()
    let mutable i=goal
    while i>=0 do
        cells.Add(float west+float left+(float(i%w)+0.5)*float step,float north+float top+(float(i/w)+0.5)*float step)
        i<-back[i]
    cells.Reverse()
    // A steady hand on the wheel.
    let n=cells.Count
    let smooth k (pts:(float*float)[])=
        Array.init n (fun i->
            let r=min k (min i (n-1-i))
            let mutable sx,sy=0.,0.
            for j in i-r..i+r do
                let x,y=pts[j]
                sx<-sx+x;sy<-sy+y
            sx/float(2*r+1),sy/float(2*r+1))
    if n<3 then direct else cells.ToArray() |> smooth 7 |> smooth 5

type private Plan={Ends:struct((float*float)*(float*float));Air:bool;Scale:float32;Line:Vector2[];Far:float32[];First:float*float;Shore:struct(Vector2*float32)[]}

/// Direction and distance (in tiles) of a landing place: near, and on low ground.
let private ashore scale (x:float,y:float)=
    let sea,high=seas.Value
    let mutable best=struct(Vector2.UnitY,6.f)
    let mutable least=infinityf
    for i in 0..63 do
        let a=float i*Math.PI/32.
        let at r=int(x-float west+cos a*r),int(y-float north+sin a*r)
        let inside (u,v)=u>=0 && v>=0 && u<wide && v<tall
        let mutable r=1.
        while r<16. && (let u,v=at r in inside(u,v) && sea[v*wide+u]) do r<-r+0.25
        if r<16. && inside(at r) then
            let mutable steep=0.f
            for k in 0..4 do
                let u,v=at(r+float k*0.3/float scale)
                if inside(u,v) then
                    if sea[v*wide+u] then steep<-steep+4.f
                    elif high.Length>0 then steep<-max steep (float32 high[v*wide+u])
            let score=float32 r*scale+steep*0.35f
            if score<least then
                least<-score
                best<-struct(Vector2(float32(cos a),float32(sin a)),float32 r)
    best

/// A jetty with a small terminal at its landward end and a light at its head.
let private jetty (d:Draft) (at:Vector2) (land:Vector2) (away:float32) red (ground:Vector2->float32)=
    let side'=side land
    let p a b y=let q=at+land*a+side'*b in V(q.X,y,q.Y)
    let head=1.45f
    let root=max (head+1.0f) (away+0.10f)
    let pale,dark,cope=hex 0xb9b4a6,hex 0x77736a,hex 0xd3cec0
    d.Beam(p head 0.f 0.17f,p root 0.f 0.17f,0.46f,0.07f,2,pale)
    d.Beam(p head -0.21f 0.215f,p root -0.21f 0.215f,0.03f,0.03f,2,cope)
    d.Beam(p head 0.21f 0.215f,p root 0.21f 0.215f,0.03f,0.03f,2,cope)
    let n=int((root-head)/0.45f)
    for i in 0..n do
        for s in [-0.17f;0.17f] do d.Beam(p (head+0.08f+float32 i*0.45f) s -0.2f,p (head+0.08f+float32 i*0.45f) s 0.15f,0.06f,0.06f,2,dark)
    // The light.
    for i in 0..3 do
        let y=0.20f+float32 i*0.11f
        d.Beam(p (head+0.12f) 0.f y,p (head+0.12f) 0.f (y+0.11f),0.13f-float32 i*0.012f,0.13f-float32 i*0.012f,2,(if (i%2=0)=red then hex 0xd8442c else hex 0xf2efe6))
    d.Beam(p (head+0.12f) 0.f 0.64f,p (head+0.12f) 0.f 0.72f,0.07f,0.07f,11,hex 0xffe2a0)
    // The terminal: a hall under a blue roof with a canopy towards the jetty.
    let q=at+land*(root+0.38f)
    // It stands on a quay above whatever ground there is.
    let floor=0.16f+Seq.max [for a in [-0.35f;0.f;0.35f] do for b in [-0.7f;0.f;0.7f] do yield ground(q+land*a+side'*b)]
    let y h=floor+h
    d.Box(V(q.X,-0.3f,q.Y),side',1.65f,floor+0.3f,0.95f,2,hex 0xb0ab9c,-1)
    if floor>0.24f then d.Beam(p root 0.f 0.17f,(let e=at+land*(root+0.02f) in V(e.X+land.X*0.1f,floor-0.03f,e.Y+land.Y*0.1f)),0.46f,0.07f,2,pale)
    d.Box(V(q.X,y 0.f,q.Y),side',1.25f,0.32f,0.56f,2,hex 0xefeadc,-1)
    d.Box(V(q.X,y 0.32f,q.Y),side',1.35f,0.05f,0.66f,2,hex 0x3c6f94,-1)
    d.Box(V(q.X,y 0.37f,q.Y),side',0.46f,0.16f,0.36f,2,hex 0xefeadc,-1)
    d.Box(V(q.X,y 0.53f,q.Y),side',0.54f,0.04f,0.44f,2,hex 0x3c6f94,-1)
    for i in -3..3 do
        let w=side'*(float32 i*0.165f)-land*0.284f
        d.Box(V(q.X+w.X,y 0.07f,q.Y+w.Y),side',0.125f,0.17f,0.010f,9,hex 0x2c3a44,-1)
    let c=q-land*0.40f
    d.Box(V(c.X,y 0.27f,c.Y),side',0.70f,0.03f,0.24f,2,hex 0xe8893a,-1)

type Voyage(painter:Painter)=
    let mutable work:Task<Plan>=null
    let mutable key:struct((float*float)*(float*float)*bool) voption=ValueNone
    let mutable ribbon'=noBatch
    let mutable quays=noBatch
    let mutable built=false
    let mutable here=Vector2.Zero
    let mutable plan:Plan voption=ValueNone
    let prepare (a:float*float) (b:float*float) air=
        let points=if air then [|a;b|] else sail a b
        let ax,ay=points[0]
        let mutable whole=0.
        for i in 1..points.Length-1 do
            let (x0,y0),(x1,y1)=points[i-1],points[i]
            whole<-whole+sqrt((x1-x0)*(x1-x0)+(y1-y0)*(y1-y0))
        // Short crossings fill the picture, long ones take longer to unroll.
        let span=Math.Clamp(20.+whole*0.16,24.,if air then 170. else 120.)
        let scale=float32(min 1.6 (span/max 1. whole))
        let raw=points |> Array.map(fun (x,y)->Vector2(float32(x-ax)*scale,float32(y-ay)*scale))
        let l=lengths raw
        let total=max 0.01f l[l.Length-1]
        let n=max 8 (int(total/0.35f))
        let mutable k=1
        let line=Array.init (n+1) (fun i->
            let d=total*float32 i/float32 n
            while k<raw.Length-1 && l[k]<d do k<-k+1
            Vector2.Lerp(raw[k-1],raw[k],Math.Clamp((d-l[k-1])/max 1e-6f (l[k]-l[k-1]),0.f,1.f)))
        {Ends=struct(a,b);Air=air;Scale=scale;Line=line;Far=lengths line;First=points[0];Shore=if air then [||] else [|ashore scale points[0];ashore scale points[points.Length-1]|]}
    let along (p:Plan) (d:float32)=
        let total=p.Far[p.Far.Length-1]
        let f=Math.Clamp(d/total,0.f,1.f)*float32(p.Line.Length-1)
        let i=min (p.Line.Length-2) (int f)
        Vector2.Lerp(p.Line[i],p.Line[i+1],f-float32 i)
    let climb k=0.40f+4.8f*ease 0.02f 0.20f k*(1.f-ease 0.80f 0.985f k)
    let forget()=
        free ribbon'
        ribbon'<-noBatch
        free quays
        quays<-noBatch
        built<-false
    member _.Prepare(a,b,air)=
        if key<>ValueSome(struct(a,b,air)) then
            key<-ValueSome(struct(a,b,air))
            plan<-ValueNone
            forget()
            work<-Task.Run(fun ()->prepare a b air)
    /// The place of a point of the map in the picture.
    member _.Where(xy:float*float)=
        match plan with
        | ValueSome p->
            let ax,ay=p.First
            V(float32(fst xy-ax)*p.Scale-here.X,0.35f,float32(snd xy-ay)*p.Scale-here.Y)
        | _->V.Zero
    /// Position in the picture is fixed; heading and height change.
    member this.Course(a,b,air,progress:float32)=
        this.Prepare(a,b,air)
        let p=work.Result
        plan<-ValueSome p
        let total=p.Far[p.Far.Length-1]
        let k=progress-0.45f*sin(progress*tau)/tau
        let d=total*k
        here<-along p d
        let e=along p (d+0.9f)-along p (d-0.9f)
        let turn=MathF.Atan2(-e.Y,e.X)
        let y=if air then climb k else 0.f
        let slope=if air then (climb(min 1.f (k+0.01f))-climb(max 0.f (k-0.01f)))/(0.02f*total) else 0.f
        struct(y,turn,slope,k)
    member _.Draw(cam:Camera3D,craft:Batch,y:float32,turn:float32,slope:float32,k:float32,clock:float32)=
        let p=plan.Value
        let total'=p.Far[p.Far.Length-1]
        if not built then
            built<-true
            let total=p.Far[p.Far.Length-1]
            let d=Draft()
            let m=miters p.Line
            let hue=Color(255uy,255uy,255uy,255uy)
            let r=if p.Air then 0.10f else 0.13f
            let at' i off=
                let q=p.Line[i]+m[i]*off
                V(q.X,(if p.Air then climb(p.Far[i]/total)-0.10f else 0.055f),q.Y)
            // From the far end, so that the part already travelled can be left out.
            for i in p.Line.Length-1.. -1..1 do
                d.Quad(at' (i-1) -r,at' i -r,at' i r,at' (i-1) r,19,hue,Vector2(-1.f,p.Far[i-1]),Vector2(-1.f,p.Far[i]),Vector2(1.f,p.Far[i]),Vector2(1.f,p.Far[i-1]),Vector4.Zero)
            ribbon'<-upload d.Data
            if p.Shore.Length=2 then
                let d=Draft()
                for i,at in [0,p.Line[0];1,p.Line[p.Line.Length-1]] do
                    let struct(land,far)=p.Shore[i]
                    let high=snd seas.Value
                    let ax,ay=p.First
                    let ground (q:Vector2)=
                        let x,y=int(ax-float west+float(q.X/p.Scale)),int(ay-float north+float(q.Y/p.Scale))
                        if high.Length=0 || x<0 || y<0 || x>=wide || y>=tall then 0.f
                        else float32 high[y*wide+x]/255.f*Math.Clamp(14.f*p.Scale,1.5f,7.f)
                    jetty d at land (far*p.Scale) (i=0) ground
                quays<-upload d.Data
        let ahead=Math.Clamp(int((1.f-(total'*k+(if p.Air then 1.6f+16.f*max 0.f -slope else 1.5f))/total')*float32(p.Line.Length-1)),0,p.Line.Length-1)
        let ribbon'={ribbon' with Count=ribbon'.Count/(p.Line.Length-1)*ahead}
        // How the way behind the stern bends.
        let bend=
            let d=total'*k
            let q=along p (max 0.f (d-7.f))-along p d
            let back=min 7.f d
            if back<1.f then 0.f else Math.Clamp(2.f*(q.X* -sin turn-q.Y*cos turn)/(back*back),-0.09f,0.09f)
        let roll=if p.Air then 0.03f*sin(clock*0.9f) else 0.045f*sin(clock*1.5f)
        let pitch=if p.Air then MathF.Atan slope*0.8f else 0.030f*sin(clock*1.1f+0.7f)
        let size=if p.Air then 0.95f else 0.80f
        let bob=if p.Air then 0.05f*sin(clock*1.3f) else -0.30f+0.025f*sin(clock*1.7f)
        let body=Matrix4x4.CreateScale size*Matrix4x4.CreateRotationX roll*Matrix4x4.CreateRotationZ pitch*Matrix4x4.CreateRotationY turn*Matrix4x4.CreateTranslation(0.f,y+bob,0.f)
        let ax,ay=p.First
        let px,py=ax-float west+float(here.X/p.Scale),ay-float north+float(here.Y/p.Scale)
        painter.SetTraffic [||]
        painter.City({nothing with
                        Shadow=26.f;Clock=clock
                        Pieces=[piece craft body
                                {piece ribbon' (Matrix4x4.CreateTranslation(-here.X,0.f,-here.Y)) with Casts=false}
                                if quays.Count>0 then piece quays (Matrix4x4.CreateTranslation(-here.X,0.f,-here.Y))]
                        Air={Light.day with Haze=0.0034f}
                        Chart=Some {Geo=Vector4(float32(px/float wide),float32(py/float tall),1.f/(p.Scale*float32 wide),1.f/(p.Scale*float32 tall))
                                    Relief=Vector4(Math.Clamp(14.f*p.Scale,1.5f,7.f),p.Scale,(if p.Air then 2.4f else 3.4f),(if p.Air then max (1.f-ease 0.02f 0.16f k) (ease 0.80f 0.95f k) else 1.f))
                                    Wake=Vector4(cos turn,-sin turn,(if p.Air then 0.f else ease 0.f 0.05f k*(1.f-ease 0.95f 1.f k)),bend)}},0,true)
        let bx,by=(let struct(_,b)=p.Ends in b)
        let goal=if p.Air then V(float32(bx-ax)*p.Scale-here.X,0.3f,float32(by-ay)*p.Scale-here.Y) else (let q=p.Line[p.Line.Length-1]-here in V(q.X,0.12f,q.Y))
        for i in 0..2 do
            let u=(clock*0.55f+float32 i/3.f)%1.f
            ring goal (0.35f+u*1.9f) (0.05f*(1.f-u)) (alpha 0xff8323 (1.f-u))
        if p.Air then
            // Two thin trails from the wings.
            let f=V(cos turn,0.f,-sin turn)
            let s=V(-f.Z,0.f,f.X)
            let n=26
            for side in [-1.f;1.f] do
                for i in 0..n-1 do
                    let u0,u1=float32 i/float32 n,float32(i+1)/float32 n
                    let q u=V(0.f,y+0.10f,0.f)+s*(side*0.62f)-f*(0.35f+11.f*u)-V.UnitY*(slope*11.f*u)
                    let fade=ease 0.12f 0.3f k*(1.f-ease 0.75f 0.9f k)
                    if fade>0.01f then
                        let a,b=q u0,q u1
                        let wide=V.Normalize(V.Cross(b-a,cam.Position-a))
                        let w0,w1=wide*(0.02f+0.10f*u0),wide*(0.02f+0.10f*u1)
                        let col=alpha 0xffffff (0.62f*(1.f-u0)*(1.f-u0)*min 1.f (u0*9.f+0.15f)*fade)
                        R.DrawTriangle3D(a-w0,b-w1,b+w1,col)
                        R.DrawTriangle3D(a-w0,b+w1,a+w0,col)
                        R.DrawTriangle3D(a-w0,b+w1,b-w1,col)
                        R.DrawTriangle3D(a-w0,a+w0,b+w1,col)
    interface IDisposable with member _.Dispose()=forget()
