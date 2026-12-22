module Rail3D.Course

open System
open System.Numerics
open System.Collections.Generic
open System.Threading.Tasks
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Transit
open Rail3D.Gpu
open Rail3D.Flora
open Rail3D.Town
open Rail3D.Scene
open Rail3D.Journey
open Rail3D.Paint
open Rail3D.Traffic

/// Where a vehicle really goes. The timetable's line is a survey at a coarse scale;
/// here it is laid onto the drawn lane or track. Where a railway has no track on the
/// surface it runs underground, and the street over it turns to glass.
[<Struct>]
type private Step={X:float;Z:float;Y:float32;Under:bool;Hop:bool}

let private pace=0.5            // units between two steps
let private ahead=230
let private horizon=96          // steps looked ahead before giving up a track
let private deep= -0.92f
let private spot' (p:Vector2) y=V(p.X,y,p.Y)
let private white=Color(255uy,255uy,255uy,255uy)

/// Douglas-Peucker on a stretch of points.
type Course(painter:Painter,streets:Streets)=
    let mutable path:Leg[]=[||]
    let mutable traces:((float*float)[]*float[])[]=[||]
    let mutable starts:float[]=[||]
    let mutable ways:Task<(float*float)[] option[]>=null
    let mutable routed=false
    let shortcuts=ResizeArray<struct(float*float*Vector2*float*float*float*float)>()
    let mutable from,upto=0,0          // legs of the present run, one kind of vehicle
    let mutable rail=false
    let mutable here=0.
    /// Where a train leaves the way it came, its last coach becomes the first.
    let mutable shunt=0.
    let mutable live=false
    let steps=ResizeArray<Step>()
    let mutable first=0
    let found=Dictionary<int,bool>()
    let planned=Dictionary<int,Step>()
    let mutable aim:Step voption=ValueNone     // the line itself, before a change of track is eased
    let mutable easeAt,easeFor=0,1
    let mutable easeX,easeZ=0.,0.
    // Drawn parts, relative to one tile
    let mutable home=0,0
    let mutable ribbon',cutting=noBatch,noBatch
    let mutable drawnTo= -1
    let mutable drawnFrom= -1
    let mutable drawnWide=0.f
    let mutable gaps:Vector4[]=[||]
    let mutable ruler:float32[]=[||]          // length of the drawn line at every step
    let release()=
        free ribbon'
        free cutting
        ribbon'<-noBatch
        cutting<-ribbon'
        gaps<-[||]
        drawnTo<- -1
    let tileOf (x:float) (z:float)=int(Math.Floor(x/64.)),int(Math.Floor(z/64.))
    let within (tile:int*int) (x:float) (z:float)=V(float32(x-float(fst tile)*64.),0.f,float32(z-float(snd tile)*64.))
    /// The timetable's line at a distance from the start, and its direction.
    let survey (s:float)=
        let low,high=starts[from],starts[upto+1]
        let over=if s<low then s-low elif s>high then s-high else 0.
        let s=Math.Clamp(s,low,high)
        let mutable leg=from
        while leg<upto && s>starts[leg+1] do leg<-leg+1
        let pts,d=traces[leg]
        let v=(s-starts[leg])/64.
        let i=let j=Array.BinarySearch(d,v) in if j>=0 then Math.Clamp(j,1,d.Length-1) else Math.Clamp(~~~j,1,d.Length-1)
        let f=Math.Clamp((v-d[i-1])/max 1e-9 (d[i]-d[i-1]),0.,1.)
        let x0,y0=pts[i-1]
        let x1,y1=pts[i]
        let u=let e=Vector2(float32((x1-x0)*64.),float32((y1-y0)*64.)) in if e.LengthSquared()>1e-10f then Vector2.Normalize e else Vector2.UnitX
        struct((x0+(x1-x0)*f)*64.+float u.X*over,(y0+(y1-y0)*f)*64.+float u.Y*over,u)
    let raw (k:int)=
        let s=float k*pace
        let mutable result=survey s
        for struct(a,b,u,x0,z0,x1,z1) in shortcuts do
            if s>a && s<b then
                let f=(s-a)/(b-a)
                result<-struct(x0+(x1-x0)*f,z0+(z1-z0)*f,u)
        result
    /// Lines are tied to the coordinates of a station, often some way to the side.
    /// Go straight past instead of there and back.
    let straighten()=
        shortcuts.Clear()
        if rail || not routed then
         for leg in from+1..upto do
            let s=starts[leg]
            let back=Array.init 21 (fun i->survey(max starts[leg-1] (s-float i*0.5)))
            let on=Array.init 21 (fun i->survey(min starts[leg+1] (s+float i*0.5)))
            let mutable best=0.7
            let mutable pick= -1,-1
            for i in 0..20 do
                for j in 0..20 do
                    let struct(x0,z0,_),struct(x1,z1,_)=back[i],on[j]
                    let whole=float(i+j)*0.5
                    let saved=whole-sqrt((x1-x0)*(x1-x0)+(z1-z0)*(z1-z0))-0.06*whole
                    if saved>best then best<-saved;pick<-i,j
            if fst pick>=0 then
                let i,j=pick
                let struct(x0,z0,u0),struct(x1,z1,u1)=back[i],on[j]
                let e=Vector2(float32(x1-x0),float32(z1-z0))
                let u=if e.Length()>0.3f then Vector2.Normalize e else norm(u0+u1)
                shortcuts.Add(struct(s-float i*0.5,s+float j*0.5,u,x0,z0,x1,z1))
    let ready (x:float) (z:float)=
        let has a b=painter.Cache.Tiles.ContainsKey(tileOf a b)
        has (x-3.) (z-3.) && has (x+3.) (z-3.) && has (x-3.) (z+3.) && has (x+3.) (z+3.)
    let near (x:float) (z:float) dir reach agree=
        let tile=tileOf x z
        streets.Nearest(tile,within tile x z,dir,rail,reach,agree)
    let surfaced k=
        match found.TryGetValue k with
        | true,v->v
        | _->
            let struct(x,z,u)=raw k
            let struct(_,d:Vector2)=near x z u 4.f 0.82f
            let v=d<>Vector2.Zero
            found[k]<-v
            v
    let finish()=int(ceil(starts[upto+1]/pace))
    /// Does the line leave a station roughly in the direction it came from?
    let turns leg=
        if leg<=0 || leg>=path.Length then false else
        let point back=
            let pts,d:(float*float)[]*float[]=traces[if back then leg-1 else leg]
            let total=d[d.Length-1]
            let want=min (total*0.5) (24./64.)
            let v=if back then total-want else want
            let i=let j=Array.BinarySearch(d,v) in Math.Clamp((if j>=0 then j else ~~~j),1,d.Length-1)
            let f=Math.Clamp((v-d[i-1])/max 1e-9 (d[i]-d[i-1]),0.,1.)
            let (x0,y0),(x1,y1)=pts[i-1],pts[i]
            x0+(x1-x0)*f,y0+(y1-y0)*f
        let (ax,ay),(bx,by)=point true,point false
        let sx,sy=(fst traces[leg])[0]
        let a,b=Vector2(float32((sx-ax)*64.),float32((sy-ay)*64.)),Vector2(float32((bx-sx)*64.),float32((by-sy)*64.))
        a.Length()>5.f && b.Length()>5.f && Vector2.Dot(norm a,norm b)< -0.55f
    /// The surveyed line may leave the drawn track and come back to it, as at a station.
    /// A train then simply stays on its track until the two agree again.
    let bridge k (p:Step) (u:Vector2)=
        let limit=min (finish()) (k+horizon)
        let mutable r=k+1
        let mutable done'=false
        while not done' && r+8<=limit do
            if Seq.forall surfaced (seq{r..r+8}) then
                let struct(x,z,v)=raw r
                let struct(o:V,d:Vector2)=near x z v 4.f 0.82f
                let tx,tz=x+float o.X,z+float o.Z
                let n=r-k+1
                let reach=sqrt((tx-p.X)*(tx-p.X)+(tz-p.Z)*(tz-p.Z))
                if d<>Vector2.Zero && reach>float n*0.25 && reach<float n*0.75 then
                    let step=reach/float n
                    let walk=ResizeArray<Step>()
                    let mutable at=p
                    let mutable dir=if u<>Vector2.Zero then u else v
                    let mutable lost=0
                    for _ in 1..n do
                        let gx,gz=at.X+float dir.X*step,at.Z+float dir.Y*step
                        let struct(q:V,w:Vector2)=near gx gz dir 0.6f 0.86f
                        at<-if w<>Vector2.Zero then
                                dir<-w
                                {at with X=gx+float q.X;Z=gz+float q.Z;Y=q.Y;Hop=false}
                            else
                                lost<-lost+1
                                {at with X=gx;Z=gz;Hop=false}
                        walk.Add at
                    let ex,ez=tx-at.X,tz-at.Z
                    if ex*ex+ez*ez<16. && lost*3<n then
                        for i in 0..n-1 do
                            let f=float(i+1)/float n
                            let f=f*f*(3.-2.*f)
                            let s=walk[i]
                            planned[k+i]<-{s with X=s.X+ex*f;Z=s.Z+ez*f;Y=s.Y+(o.Y-at.Y)*float32 f}
                        done'<-true
                    else r<-r+6
                else r<-r+3
            else r<-r+1
        done'
    let resolve k (last:Step voption)=
        let struct(x,z,u)=raw k
        match planned.TryGetValue k with
        | true,s->s
        | _->
        if not rail then
            let struct(o:V,d:Vector2)=near x z u 0.85f 0.72f
            if d<>Vector2.Zero then {X=x+float o.X;Z=z+float o.Z;Y=o.Y;Under=false;Hop=false}
            else
                // Keep to the same side of the road through a junction.
                match last with
                | ValueSome p->
                    let struct(x0,z0,_)=raw(k-1)
                    {X=x+(p.X-x0)*0.9;Z=z+(p.Z-z0)*0.9;Y=p.Y;Under=false;Hop=false}
                | _->{X=x;Z=z;Y=0.03f;Under=false;Hop=false}
        else
        let settle()=
            let struct(o:V,d:Vector2)=near x z u 4.f 0.82f
            if d<>Vector2.Zero then ValueSome {X=x+float o.X;Z=z+float o.Z;Y=o.Y;Under=false;Hop=true} else ValueNone
        let below={X=x;Z=z;Y=deep;Under=true;Hop=false}
        match last with
        | ValueSome p when not p.Under ->
            let struct(x0,z0,_)=raw(k-1)
            let gx,gz=x+(p.X-x0),z+(p.Z-z0)
            let struct(o:V,d:Vector2)=near gx gz u 0.8f 0.86f
            let ox,oz=float32(gx-x)+o.X,float32(gz-z)+o.Z
            if d<>Vector2.Zero && ox*ox+oz*oz<100.f then {X=x+float ox;Z=z+float oz;Y=o.Y;Under=false;Hop=false}
            else
                let along=if steps.Count>5 then (let a,b=steps[steps.Count-5],steps[steps.Count-1] in norm(Vector2(float32(b.X-a.X),float32(b.Z-a.Z)))) else u
                if bridge k p along then planned[k] else
                let left=finish()-k
                let gx',gz'=p.X+float along.X*pace,p.Z+float along.Y*pace
                let struct(q:V,w:Vector2)=near gx' gz' along 0.6f 0.86f
                if left<=36 && w<>Vector2.Zero then
                    // The survey turns aside to the station. The train rolls on to its platform.
                    planned[k]<-{X=gx'+float q.X;Z=gz'+float q.Z;Y=q.Y;Under=false;Hop=false}
                    planned[k]
                else
                match settle() with
                | ValueSome s->s
                // A gap in the drawn track, such as a level crossing, is not a tunnel.
                | _->if Seq.exists surfaced (seq{k+1..min (finish()) (k+20)}) then {X=gx;Z=gz;Y=p.Y;Under=false;Hop=false} else below
        | ValueSome _->
            if Seq.forall surfaced (seq{k..min (finish()) (k+24)}) then (match settle() with ValueSome s->s | _->below) else below
        | _->
            match settle() with
            | ValueSome s->{s with Hop=false}
            | _->
                // Leaving a station, the survey may need a moment to reach the track: trace the track back.
                match Seq.tryFind surfaced (seq{k+1..min (finish()) (k+40)}) with
                | Some j when Seq.forall surfaced (seq{j..min (finish()) (j+8)})->
                    let struct(xj,zj,v)=raw j
                    let struct(o:V,_)=near xj zj v 4.f 0.82f
                    let qx,qz=xj+float o.X,zj+float o.Z
                    let tile=tileOf qx qz
                    let trail:ResizeArray<V>=streets.Back(tile,within tile qx qz+V.UnitY*o.Y,v,j-k,float32 pace)
                    for i in 0..trail.Count-1 do
                        planned[k+i]<-{X=float(fst tile)*64.+float trail[i].X;Z=float(snd tile)*64.+float trail[i].Z;Y=trail[i].Y;Under=false;Hop=false}
                    planned[k]
                | _->below
    let extend blocking=
        let mutable n=if blocking then 4000 else 26
        while n>0 do
            let k=first+steps.Count
            let struct(x,z,_)=raw k
            let struct(x1,z1,_)=raw(min (finish()) (k+horizon))
            let blind=not(ready x z) || (rail && not(ready x1 z1))
            if k>finish() || float k*pace>here+float ahead*pace then n<-0
            elif blind then
                // The ground ahead is still being laid out. Rather than run out of track,
                // go on beside the surveyed line just as far as the next moments need.
                if steps.Count>0 && float k*pace<here+14. then
                    let b=steps[steps.Count-1]
                    let struct(x0,z0,_)=raw(k-1)
                    let next={b with X=b.X+x-x0;Z=b.Z+z-z0;Hop=false}
                    aim<-ValueSome next
                    steps.Add next
                    n<-n-1
                else n<-0
            else
                let next=resolve k aim
                if rail && steps.Count>0 && not(planned.ContainsKey k) then
                    match aim with
                    | ValueSome a->
                        let struct(x0,z0,_)=raw(k-1)
                        let dx,dz=a.X+x-x0-next.X,a.Z+z-z0-next.Z
                        if dx*dx+dz*dz>0.36 then
                            // Points and crossings: drift over instead of jumping.
                            let b=steps[steps.Count-1]
                            easeX<-b.X+x-x0-next.X
                            easeZ<-b.Z+z-z0-next.Z
                            easeAt<-k
                            easeFor<-Math.Clamp(int(sqrt(easeX*easeX+easeZ*easeZ)*15.),20,110)
                    | _->()
                aim<-ValueSome next
                let f=float(k-easeAt+1)/float easeFor
                if f<1. then
                    let g=1.-f*f*(3.-2.*f)
                    steps.Add {next with X=next.X+easeX*g;Z=next.Z+easeZ*g}
                else steps.Add next
                n<-n-1
    /// Begin again at the present position, with enough behind it for a whole train.
    let restart blocking (tail':Step voption)=
        steps.Clear()
        found.Clear()
        planned.Clear()
        aim<-ValueNone
        easeX<-0.
        easeZ<-0.
        release()
        first<-int(floor(here/pace))
        let struct(x,z,u)=raw first
        if ready x z then
            let p=resolve first tail'
            let tail=64
            if rail && not p.Under then
                let tile=tileOf p.X p.Z
                let trail=streets.Back(tile,within tile p.X p.Z+V.UnitY*p.Y,u,tail,float32 pace)
                for q:V in trail do steps.Add {X=float(fst tile)*64.+float q.X;Z=float(snd tile)*64.+float q.Z;Y=q.Y;Under=false;Hop=false}
            else
                for j in tail.. -1..1 do
                    let struct(x,z,_)=raw(first-j)
                    steps.Add {p with X=x+(if rail then 0. else p.X-(let struct(a,_,_)=raw first in a));Z=z+(if rail then 0. else p.Z-(let struct(_,b,_)=raw first in b))}
            steps.Add p
            aim<-ValueSome p
            first<-first-tail
            extend blocking
    /// Averaged over the neighbours, so that corners become curves and ramps climb gently.
    let mean k=
        let k=Math.Clamp(k-first,0,steps.Count-1)
        let room=min k (steps.Count-1-k)
        let average w (f:Step->float)=
            let w=min w room
            let mutable s=0.
            for i in k-w..k+w do s<-s+f steps[i]
            s/float(2*w+1)
        let ramp=
            let w=min 15 room
            let mutable any=false
            if rail then
                for i in k-w+1..k+w do
                    if steps[i].Hop || steps[i].Under<>steps[i-1].Under then any<-true
            any
        // Underground only the survey's corners are known, so they are rounded more.
        let w=
            if not rail then 3
            else
                let mutable d=0
                while d<14 && d<room && steps[k-d].Under && steps[k+d].Under do d<-d+1
                6+d/2
        struct(average w (fun s->s.X),average w (fun s->s.Z),float32(average (if ramp then 15 else 2) (fun s->float s.Y)))
    let at (s:float)=
        let k=s/pace
        let i=int(floor k)
        let f=k-float i
        let struct(x0,z0,y0)=mean i
        let struct(x1,z1,y1)=mean(i+1)
        struct(x0+(x1-x0)*f,z0+(z1-z0)*f,y0+(y1-y0)*float32 f)
    let strip (d:Draft) (line:Vector2[]) (high:float32[]) left right y0 y1 code col (k:Vector4)=
        let l=lengths line
        let m=miters line
        let p i off y=spot' (line[i]+m[i]*off) (high[i]+y)
        for i in 1..line.Length-1 do
            let u s j=Vector2(s,l[j])
            d.Quad(p (i-1) left y0,p i left y0,p i right y1,p (i-1) right y1,code,col,u -1.f (i-1),u -1.f i,u 1.f i,u 1.f (i-1),k)
    let build wide=
        release()
        let n=steps.Count
        if n>2 then
            home<-tileOf steps[n/2].X steps[n/2].Z
            let pts=Array.init n (fun i->
                let struct(x,z,y)=mean(first+i)
                let q=within home x z
                struct(Vector2(q.X,q.Z),y))
            let line=pts |> Array.map(fun struct(p,_)->p)
            let high=pts |> Array.map(fun struct(_,y)->y)
            ruler<-lengths line
            let road=Draft()
            strip road line high -wide wide (if rail then 0.016f else 0.034f) (if rail then 0.016f else 0.034f) 19 white Vector4.Zero
            ribbon'<-upload road.Data
            // The tunnel, and the ramps that lead into it.
            let cut=Draft()
            let holes=ResizeArray<Vector2[]>()
            let deepAt i=rail && (steps[i].Under || (let a,b=max 0 (i-15),min (n-1) (i+15) in steps[a].Under || steps[b].Under))
            let mutable i=0
            while i<n do
                if deepAt i then
                    let a=i
                    while i<n && deepAt i do i<-i+1
                    let b=i-1
                    if b-a>3 then
                        let line,high=line[a..b],high[a..b]
                        let none=Vector4.Zero
                        let l=lengths line
                        let m=miters line
                        let total=l[l.Length-1]
                        strip cut line high -0.47f 0.47f -0.035f -0.035f 2 (hex 0x4d4842) none
                        strip cut line high -0.27f 0.27f 0.f 0.f 7 (withSeed white 0.5f) (Vector4(total,0.27f,0.f,0.f))
                        let inner=hex 0x5f5c56
                        for s in [-1.f;1.f] do
                            for j in 1..line.Length-1 do
                                let p j off y=spot' (line[j]+m[j]*(off*s)) y
                                let uv j y=Vector2(l[j],y)
                                let wall off y0 y1 y2 y3 col=
                                    cut.Quad(p (j-1) off y0,p j off y1,p j off y2,p (j-1) off y3,2,col,uv (j-1) y0,uv j y1,uv j y2,uv (j-1) y3,none)
                                if high[j]< -0.36f && high[j-1]< -0.36f then
                                    wall 0.47f (high[j-1]-0.035f) (high[j]-0.035f) (min -0.30f (high[j]+0.62f)) (min -0.30f (high[j-1]+0.62f)) inner
                                    // Earth beside it shows where ground and water turn to glass.
                                    let y0,y1=min -0.30f (high[j-1]+0.62f),min -0.30f (high[j]+0.62f)
                                    let a,b,c,e=p (j-1) 0.47f y0,p j 0.47f y1,p j 1.75f y1,p (j-1) 1.75f y0
                                    if s>0.f then cut.Quad(e,c,b,a,2,hex 0x39362f) else cut.Quad(a,b,c,e,2,hex 0x39362f)
                        // Lamps along the walls.
                        let mutable next=1.2f
                        for j in 1..line.Length-1 do
                            if l[j]>=next then
                                next<-next+2.4f
                                let u=norm(line[j]-line[j-1])
                                let w=side u
                                if high[j]< -0.6f then
                                    let s=if int(next/2.4f)%2=0 then 1.f else -1.f
                                    cut.Box(spot' (line[j]+u*1.2f+w*(0.445f*s)) (high[j]+0.52f),u,0.16f,0.05f,0.03f,11,hex 0xffd9a0,-1)
                        // Only over the track that lies below it does the surface turn to glass.
                        let mutable j=0
                        while j<line.Length do
                            if high[j]< -0.03f then
                                let s=j
                                while j<line.Length && high[j]< -0.03f do j<-j+1
                                if j-s>1 then holes.Add line[s..j-1]
                            j<-j+1
                i<-i+1
            cutting<-upload cut.Data
            let mutable tolerance=0.04f
            let segments()=
                [|for h in holes do
                    let t=thin h tolerance
                    for k in 1..t.Length-1 do yield Vector4(t[k-1].X,t[k-1].Y,t[k].X,t[k].Y)|]
            let mutable list=segments()
            while list.Length>maxCuts && tolerance<3.f do
                tolerance<-tolerance*1.6f
                list<-segments()
            gaps<-Array.truncate maxCuts list
        drawnTo<-first+steps.Count
        drawnFrom<-first
        drawnWide<-wide
    let measure (pts:(float*float)[])=
        let d=Array.zeroCreate<float> pts.Length
        for k in 1..pts.Length-1 do
            let (a,b),(c,e)=pts[k-1],pts[k]
            d[k]<-d[k-1]+sqrt((c-a)*(c-a)+(e-b)*(e-b))
        pts,d
    let total()=
        let sum=Array.zeroCreate<float>(path.Length+1)
        traces |> Array.iteri(fun i (_,d)->sum[i+1]<-sum[i]+d[d.Length-1]*64.)
        starts<-sum
    /// Gather way before the vehicle runs, and brake for the stop.
    let motion (track:Rail3D.Transit.Track) p=
        let time=Math.Clamp(track.Meters/(if track.Kind=0 then 58. else 240.),1.35,16.)
        let a=Math.Clamp(1.25/time,0.06,0.42)
        let v=1./(1.-a)
        if p<a then v*p*p/(2.*a) elif p<1.-a then v*(p-a*0.5) else 1.-v*(1.-p)*(1.-p)/(2.*a)
    member _.Live=live && steps.Count>2
    /// From the first coach to the last.
    member val Span=0. with get,set
    /// How far the front moved when a train changed its direction, for the camera to make up.
    member val Jolt=Vector2.Zero with get,set
    member _.Rail=rail
    /// Follow the trip. False when it has nothing to lay out: ships, flights, new lines.
    member this.Update(trip:Trip,zoom:float32,blocking)=
        if trip.Ready then
            let fits' (l:Leg)=(l.Track.Kind=0 || l.Track.Kind=1) && not(express l.Track)
            let fresh=not(obj.ReferenceEquals(path,trip.Path))
            if fresh then
                path<-trip.Path
                // Lengths in tiles: the trip itself counts in metres.
                traces<-Array.init path.Length (fun i->measure(fst(trip.Trace i)))
                total()
                routed<-false
                // Buses find their way over the streets; every unbroken run of legs is planned on its own.
                let bus=path |> Array.map(fun l->l.Track.Kind=0)
                ways<-
                    if Array.contains true bus then
                        let lines=traces |> Array.map fst
                        Task.Run(fun ()->
                            let result=Array.create<(float*float)[] option> lines.Length None
                            let mutable i=0
                            while i<lines.Length do
                                if bus[i] then
                                    let a=i
                                    while i<lines.Length && bus[i] do i<-i+1
                                    Array.blit (Way.plan painter.Cache.Roads lines[a..i-1]) 0 result a (i-a)
                                else i<-i+1
                            result)
                    else null
            // Under way the line must not change any more, so wait a moment for it.
            if not(isNull ways) && (blocking || trip.Active) then
                try ways.Wait(if blocking then 20000 else 900) |> ignore with _->()
                if not ways.IsCompleted then ways<-null
            let mutable fresh=fresh
            if not(isNull ways) && ways.IsCompleted then
                if ways.IsCompletedSuccessfully then
                    ways.Result |> Array.iteri(fun i way->match way with Some pts->traces[i]<-measure pts | None->())
                    total()
                    routed<-true
                    fresh<-true
                ways<-null
            let i=trip.Index
            if not(fits' path[i]) then live<-false
            else
                let running()=
                    let run=starts[i+1]-starts[i]
                    let lead=if i=from then min shunt (run*0.5) else 0.
                    here<-starts[i]+lead+motion path[i].Track trip.Progress*(run-lead)
                running()
                if fresh || not live || i<from || i>upto then
                    let before=
                        if live && rail && i=upto+1 && steps.Count>70 && turns i then
                            let struct(fx,fz,_),struct(tx,tz,ty)=at starts[i],at(starts[i]-this.Span)
                            ValueSome(struct(fx,fz,{X=tx;Z=tz;Y=ty;Under=false;Hop=false}))
                        else ValueNone
                    from<-i;upto<-i
                    let rail'=path[i].Track.Kind=1
                    while from>0 && path[from-1].Track.Kind=path[i].Track.Kind && fits' path[from-1] && not(rail' && turns from) do from<-from-1
                    while upto<path.Length-1 && path[upto+1].Track.Kind=path[i].Track.Kind && fits' path[upto+1] && not(rail' && turns(upto+1)) do upto<-upto+1
                    rail<-path[i].Track.Kind=1
                    live<-true
                    shunt<-0.
                    straighten()
                    match before with
                    | ValueSome(struct(fx,fz,t))->
                        // The new front stands where the old end stood.
                        let far (s:float)=let struct(x,z,_)=survey(starts[i]+s) in (x-t.X)*(x-t.X)+(z-t.Z)*(z-t.Z)
                        shunt<-Seq.init 121 (fun j->float j*0.5) |> Seq.takeWhile(fun s->s<0.45*(starts[i+1]-starts[i])) |> Seq.fold(fun b s->if far s<far b then s else b) 0.
                        running()
                        restart blocking (ValueSome t)
                        if steps.Count>2 then
                            let struct(x,z,_)=at here
                            this.Jolt<-Vector2(float32(fx-x),float32(fz-z))
                    | _->
                        running()
                        restart blocking ValueNone
        elif live then
            // Arrived: stay where the line ended until the traveller goes elsewhere.
            let struct(x,z,_)=raw(finish())
            let px,py=trip.XY
            if abs(px*64.-x)+abs(py*64.-z)>1.5 then
                live<-false
                path<-[||]
            else here<-starts[upto+1]
        painter.Cache.Route<-
            if live && trip.Active then
                let k=int(here/pace)
                [|for j in k..24..min (finish()) (k+420) do
                    let struct(x,z,_)=raw j
                    for dx,dz in [0.,0.;-3.5,-3.5;3.5,-3.5;-3.5,3.5;3.5,3.5] do yield tileOf (x+dx) (z+dz)|] |> Array.distinct
            else [||]
        if live then
            let k=int(here/pace)
            if steps.Count=0 || k<first || k>first+steps.Count then restart blocking ValueNone
            else
                extend blocking
                if k-first>200 then
                    let drop=k-first-90
                    steps.RemoveRange(0,drop)
                    first<-first+drop
            if steps.Count>2 then
                let wide=if rail then Math.Clamp(zoom*0.0026f,0.05f,0.17f) else Math.Clamp(zoom*0.0036f,0.07f,0.24f)
                let end'=first+steps.Count
                if drawnTo<0 || drawnFrom<>first || end'-drawnTo>=20 || (end'<>drawnTo && end'>finish()) || abs(wide-drawnWide)>0.22f*drawnWide then build wide
        elif drawnTo>=0 then release()
        this.Live
    /// Position and heading, some way behind the front of the vehicle; includes the slope.
    member _.Pose(origin:int*int,behind:float,scale:float32)=
        let wheel=if rail then 1.1 else 0.55
        let s=here-behind
        let struct(x,z,y)=at s
        let struct(x0,z0,y0)=at(s-wheel)
        let struct(x1,z1,y1)=at(s+wheel)
        let o=within origin x z
        let e=V(float32(x1-x0),y1-y0,float32(z1-z0))
        let flat=sqrt(e.X*e.X+e.Z*e.Z)
        let turn=if flat>1e-4f then MathF.Atan2(-e.Z,e.X) else 0.f
        let tilt=if flat>1e-4f then MathF.Atan2(e.Y,flat) else 0.f
        let p=V(o.X,y,o.Z)
        struct(p,turn*180.f/MathF.PI,
               Matrix4x4.CreateScale scale*Matrix4x4.CreateRotationZ tilt*Matrix4x4.CreateRotationY turn*Matrix4x4.CreateTranslation(p+V.UnitY*0.02f))
    member this.Pieces(origin:int*int)=
        let shift=Matrix4x4.CreateTranslation(float32(fst home-fst origin)*unit,0.f,float32(snd home-snd origin)*unit)
        // The way ahead is marked, not the track under the vehicle.
        let front=
            let k=(here+(if rail then this.Span/6. else 0.9))/pace-float drawnFrom
            let i=Math.Clamp(int(floor k),0,max 0 (ruler.Length-2))
            if ruler.Length<2 then 0.f else ruler[i]+(ruler[i+1]-ruler[i])*float32(k-float i)
        [if ribbon'.Count>0 && path.Length>0 then yield {piece ribbon' shift with Casts=false;Slice=Vector4(0.f,0.f,front,0.25f)}
         if cutting.Count>0 then yield piece cutting shift]
    /// The lane ahead of a bus, which other traffic leaves to it.
    member _.Lane(origin:int*int)=
        if rail || not live || steps.Count<3 then [||] else
        let last=float(first+steps.Count-1)*pace
        [|for i in -3..64 do
            let s=here+float i
            if s<=last then
                let struct(x,z,_)=at s
                let o=within origin x z
                yield Vector2(o.X,o.Z)|]
    /// Segments along which the ground is glass, in the space of the tile.
    member _.Cuts(origin:int*int)=
        let x,z=float32(fst home-fst origin)*unit,float32(snd home-snd origin)*unit
        gaps |> Array.map(fun g->g+Vector4(x,z,x,z))
    interface IDisposable with member _.Dispose()=release()

/// The new direct line leaves its station on a viaduct, along +x.
let viaduct()=
    let d=Draft()
    let n=100
    let line=Array.init (n+1) (fun i->Vector2(float32 i*2.f,0.f))
    let rise x=let k=Math.Clamp((x-3.f)/34.f,0.f,1.f) in 1.05f+3.1f*k*k*(3.f-2.f*k)
    let high=line |> Array.map(fun p->rise p.X)
    let none=Vector4.Zero
    let strip z0 y0 z1 y1 code col (k:Vector4)=
        for i in 1..n do
            let p j z y=V(line[j].X,high[j]+y,z)
            let uv j s=Vector2(s,line[j].X)
            d.Quad(p (i-1) z0 y0,p i z0 y0,p i z1 y1,p (i-1) z1 y1,code,col,uv (i-1) -1.f,uv i -1.f,uv i 1.f,uv (i-1) 1.f,k)
    let pale,dark,cope=hex 0xaaa69b,hex 0x7f7b72,hex 0xbdb9ae
    strip -0.52f -0.035f 0.52f -0.035f 2 (hex 0x5a554c) none
    strip -0.27f 0.f 0.27f 0.f 7 (withSeed white 0.5f) (Vector4(200.f,0.27f,0.f,0.f))
    for s in [-1.f;1.f] do
        strip (s*0.52f) -0.04f (s*0.52f) 0.15f 2 dark none
        strip (s*0.60f) -0.24f (s*0.60f) 0.15f 2 pale none
        strip (s*0.52f) 0.15f (s*0.60f) 0.15f 2 cope none
    strip -0.60f -0.24f 0.60f -0.24f 2 dark none
    for i in 1..32 do
        let x=float32 i*6.f
        let h=rise x-0.24f
        d.Beam(V(x,0.f,0.f),V(x,h-0.16f,0.f),0.42f,0.34f,2,pale)
        d.Beam(V(x,h-0.12f,-0.56f),V(x,h-0.12f,0.56f),0.40f,0.24f,2,pale)
    for i in 0..48 do
        let x=float32 i*4.f+1.f
        let y=rise x
        d.Beam(V(x,y,-0.47f),V(x,y+0.92f,-0.47f),0.035f,0.035f,16,hex 0x6d726f)
        d.Beam(V(x,y+0.80f,-0.47f),V(x,y+0.80f,0.06f),0.02f,0.02f,16,hex 0x6d726f)
        if i<48 then
            let y'=rise(x+4.f)
            d.Beam(V(x,y+0.72f,0.f),V(x+4.f,y'+0.72f,0.f),0.010f,0.010f,16,hex 0x35322d)
    upload d.Data
