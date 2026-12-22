module Rail3D.Traffic

open System
open System.Numerics
open System.Collections.Generic
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Survey
open Rail3D.Flora
open Rail3D.Town
open Rail3D.Scene
open Rail3D.Paint

let private along (t:Track) (s:float32)=
    let i=max 1 (min (t.Length.Length-1) (let k=Array.BinarySearch(t.Length,s) in if k>=0 then max 1 k else ~~~k))
    let k=Math.Clamp((s-t.Length[i-1])/max 1e-5f (t.Length[i]-t.Length[i-1]),0.f,1.f)
    let d=norm(t.Line[i]-t.Line[i-1])
    struct(Vector2.Lerp(t.Line[i-1],t.Line[i],k),d,t.High[i-1]+(t.High[i]-t.High[i-1])*k)

/// A car knows its lane and the distance it has covered on it.
[<AllowNullLiteral>]
type private Car(kind:int,tint:Color)=
    member _.Kind=kind
    member _.Tint=tint
    member val Tile=(0,0) with get,set
    member val Street=0 with get,set
    member val Forward=true with get,set
    member val At=0.f with get,set
    member val Speed=0.f with get,set
    member val Cruise=1.6f with get,set
    member val Lane=0 with get,set
    member val Grow=0.f with get,set
    member val Give=0.f with get,set
    member val Leaving=false with get,set
    member val Order=0 with get,set
    /// How long it has stood for others, and how long it may then push on.
    member val Patience=0.f with get,set
    member val Turn=0.f with get,set
    member val Place=Vector3.Zero with get,set
    member val Fresh=true with get,set

/// People on the footways. Where they are follows from the clock alone.
type Walkers(painter:Painter)=
    let capacity=900
    let shapes=painter.Stock.People
    let crowds=[|for b in shapes -> crowd b (Array.create capacity (Spot(Vector3.Zero,0.f,0.f,0.f,white)))|]
    let buffers=Array.init shapes.Length (fun _->Array.zeroCreate<Spot> capacity)
    let coats=[|0x3b4658;0xe0dacb;0x9c4238;0x55759c;0x7d8462;0xc9ad7c;0x9c5876;0x4c7560;0xb9c0c6;0x2c323c;0xa8906a;0xf0ebdf|] |> Array.map hex
    let mutable clock=0.f
    member _.Walk(origin:int*int,focus:V,dt:float32,range:float32)=
        clock<-clock+dt
        let counts=Array.zeroCreate<int> shapes.Length
        for KeyValue(tile,t) in painter.Cache.Tiles do
            let ox,oz=float32(fst tile-fst origin)*unit,float32(snd tile-snd origin)*unit
            let dx,dz=max 0.f (abs(ox+32.f-focus.X)-32.f),max 0.f (abs(oz+32.f-focus.Z)-32.f)
            if dx*dx+dz*dz<range*range then
                let put shape (x:float32) y z size (dir:Vector2) coat=
                    if counts[shape]<capacity then
                        buffers[shape][counts[shape]]<-Spot(V(x,y,z),size,MathF.Atan2(dir.X,dir.Y),0.f,coats[int(coat*float32 coats.Length-0.01f)])
                        counts[shape]<-counts[shape]+1
                t.Plot.Walks |> Array.iteri(fun i w->
                  let mx,mz=ox+w.Mid.X-focus.X,oz+w.Mid.Y-focus.Z
                  if mx*mx+mz*mz<(range+w.Size)*(range+w.Size) then
                    let span=w.Till-w.From
                    let seed=(fst tile*7919+snd tile*104729+i*613) &&& 0xffffff
                    let r k=chance seed k
                    let n=int(w.Folk*span+r 0)
                    for j in 0..n-1 do
                        let d k=chance (seed+j*37) k
                        let who=d 1
                        let kind=if who<0.30f then 0 elif who<0.56f then 1 elif who<0.82f then 2 elif who<0.90f then 3 else 4
                        let kind=if kind=4 && w.Edge<0.12f then 1 else kind
                        let speed=if kind=4 then 0.46f+0.12f*d 2 else 0.135f+0.05f*d 2
                        let forward=d 3<0.5f
                        let s=d 4*span+speed*clock
                        let s=s-span*floor(s/span)
                        let near=min s (span-s)
                        let at=w.From+(if forward then s else span-s)
                        let k=let k=Array.BinarySearch(w.Reach,at) in Math.Clamp((if k<0 then ~~~k else k),1,w.Reach.Length-1)
                        let a,b=w.Path[k-1],w.Path[k]
                        let e=norm(b-a)
                        let p=Vector2.Lerp(a,b,(at-w.Reach[k-1])/max 1e-4f (w.Reach[k]-w.Reach[k-1]))
                        // Bicycles keep left on the road, people take either side.
                        let hand=if kind=4 then (if forward then -1.f else 1.f) elif d 5<0.5f then -1.f else 1.f
                        let off=(if kind=4 then w.Edge else w.Off+(d 6-0.5f)*0.09f)*hand
                        let q=p+side e*off
                        let x,z=ox+q.X,oz+q.Y
                        let far=(x-focus.X)*(x-focus.X)+(z-focus.Z)*(z-focus.Z)
                        if far<range*range then
                            let dir=if forward then e else -e
                            let stride=s/(if kind=4 then 0.32f else 0.17f)
                            let shape=kind*2+(int stride&&&1)
                            let bob=if kind=4 then 0.f else 0.004f*abs(sin(stride*MathF.PI))
                            let grow=min (Survey.smooth 0.f 0.25f near) (1.f-Survey.smooth (0.86f*range) range (sqrt far))
                            if grow>0.02f then
                                put shape x ((if kind=4 then w.Floor+0.004f else w.Floor)+bob) z (grow*(0.98f+0.12f*d 7)) dir (d 8)
                    // Some wait at the corners, mostly in twos and threes, for the lights to change.
                    let waiting=if w.Off>w.Edge && w.Edge>0.f && span>1.2f then int(min 9.f (w.Folk*3.2f)+r 9) else 0
                    for j in 0..waiting-1 do
                        let d k=chance (seed+5003+j*41) k
                        let first=r (20+j/3)<0.5f
                        let at=if first then w.From+0.05f+0.42f*d 1 else w.Till-0.05f-0.42f*d 1
                        let k=let k=Array.BinarySearch(w.Reach,at) in Math.Clamp((if k<0 then ~~~k else k),1,w.Reach.Length-1)
                        let a,b=w.Path[k-1],w.Path[k]
                        let e=norm(b-a)
                        let p=Vector2.Lerp(a,b,(at-w.Reach[k-1])/max 1e-4f (w.Reach[k]-w.Reach[k-1]))
                        let hand=if r (40+j/3)<0.5f then -1.f else 1.f
                        let q=p+side e*(hand*(w.Edge+0.12f+(w.Off-w.Edge)*0.9f*d 2))
                        let x,z=ox+q.X,oz+q.Y
                        let far=(x-focus.X)*(x-focus.X)+(z-focus.Z)*(z-focus.Z)
                        let grow=1.f-Survey.smooth (0.86f*range) range (sqrt far)
                        if grow>0.02f then
                            let look=norm((if r (60+j/3)<0.6f then e*(if first then -1.f else 1.f) else -(side e)*hand)+side e*((d 3-0.5f)*0.7f))
                            put (2*int(d 4*3.49f)+(if d 5<0.5f then 0 else 1)) x w.Floor z (grow*(0.97f+0.12f*d 7)) look (d 8))
        // At the great crossing everybody waits, and then everybody walks.
        do
            let px,pz=scramble
            let tile=int(floor px),int(floor pz)
            let ox,oz=float32(px-float(fst origin))*unit,float32(pz-float(snd origin))*unit
            let away=sqrt((ox-focus.X)*(ox-focus.X)+(oz-focus.Z)*(oz-focus.Z))
            if painter.Cache.Tiles.ContainsKey tile && away<range then
                let round=int(floor(clock/wholeTime))
                let now=clock-float32 round*wholeTime
                for j in 0..209 do
                    let d k=chance (j*7919+17) k
                    let corner c=int(chance (j*104729+c*131) 3*3.999f)
                    let spot c=
                        let p=corners[corner c]
                        let out=norm p
                        let a,l=(chance (j*61+c*977) 5-0.5f)*2.2f,0.10f+0.95f*sqrt(chance (j*83+c*571) 6)
                        p+out*0.16f+Vector2(out.X*cos a-out.Y*sin a,out.X*sin a+out.Y*cos a)*l
                    let a,b=spot round,spot(round+1)
                    let way=b-a
                    let far=way.Length()
                    // The slow ones set off first; nobody is left on the road when the lights change.
                    let speed=max (0.150f+0.055f*d 2) (far/(walkTime-3.4f))
                    let t=Math.Clamp((now-0.4f-2.6f*d 4)*speed/max 0.01f far,0.f,1.f)
                    let moving=t>0.f && t<1.f && far>0.3f
                    let dir=if far>0.01f then way/far else Vector2.UnitX
                    // Streams that meet give way to the left.
                    let q=Vector2.Lerp(a,b,t)-side dir*(0.16f*sin(t*MathF.PI)*(0.4f+d 5))
                    let look=if moving || t<=0.f then dir else norm(-b)
                    let kind=let who=d 1 in if who<0.34f then 0 elif who<0.64f then 1 elif who<0.93f then 2 else 3
                    let stride=t*far/0.17f
                    let grow=1.f-Survey.smooth (0.86f*range) range away
                    let shape=kind*2+(int stride&&&1)
                    if grow>0.02f && counts[shape]<capacity then
                        buffers[shape][counts[shape]]<-Spot(V(ox+q.X,0.050f+(if moving then 0.004f*abs(sin(stride*MathF.PI)) else 0.f),oz+q.Y),grow*(0.97f+0.12f*d 7),MathF.Atan2(look.X,look.Y),0.f,coats[int(d 8*float32 coats.Length-0.01f)])
                        counts[shape]<-counts[shape]+1
        for k in 0..shapes.Length-1 do moveCrowd crowds[k] buffers[k] counts[k]
        Array.map2 (fun c n->c,n) crowds counts

/// Ordinary traffic. Cars keep left, follow each other and choose a way on at junctions.
type Streets(painter:Painter)=
    let capacity=700
    let crowds=[|for k in 0..2 -> crowd painter.Stock.Things[k] (Array.create capacity (Spot(Vector3.Zero,0.f,0.f,0.f,white)))|]
    let buffers=Array.init 3 (fun _->Array.zeroCreate<Spot> capacity)
    let cars=ResizeArray<Car>()
    let rng=Random(20261222)
    let ends=Dictionary<struct(int*int),ResizeArray<struct((int*int)*int*bool)>>()
    let mutable known=HashSet<int*int>()
    let mutable route:Vector2[]=[||]     // the way of the traveller's own bus
    let node (tile:int*int) (p:Vector2)=struct(fst tile*512+int(MathF.Round(p.X*8.f)),snd tile*512+int(MathF.Round(p.Y*8.f)))
    let around (struct(x,z)) f=
        for i in x-1..x+1 do
            for j in z-1..z+1 do
                match ends.TryGetValue(struct(i,j)) with
                | true,l->for e in l do f e
                | _->()
    let street (c:Car)=painter.Cache.Tiles[c.Tile].Plot.Streets[c.Street]
    let refresh()=
        let now=HashSet painter.Cache.Tiles.Keys
        if not(now.SetEquals known) then
            known<-now
            ends.Clear()
            for KeyValue(key,t) in painter.Cache.Tiles do
                t.Plot.Streets |> Array.iteri(fun i s->
                    if not s.Rail then
                        for p,start in [s.Line[0],true;s.Line[s.Line.Length-1],false] do
                            let k=node key p
                            match ends.TryGetValue k with
                            | true,l->l.Add(struct(key,i,start))
                            | _->ends[k]<-ResizeArray [struct(key,i,start)])
            cars.RemoveAll(fun c->not(known.Contains c.Tile) || painter.Cache.Tiles[c.Tile].Plot.Streets.Length<=c.Street) |> ignore
    let pickKind()=
        let r=rng.NextSingle()
        if r<0.50f then 0 elif r<0.86f then 1 else 2
    let make()=
        let kind=pickKind()
        let lorry=[|0xe9e8e2;0x3c6c9c;0xdedcd2;0x9c3a2c|]
        Car(kind,(if kind=2 then hex lorry[rng.Next 4] else paints[rng.Next paints.Length]))
    let follow (c:Car)=
        // Continue on the street that bends least; leave quietly where there is none.
        let s=street c
        let last=s.Length[s.Length.Length-1]
        let struct(p,d,_)=along s (if c.Forward then last else 0.f)
        let dir=if c.Forward then d else -d
        let options=ResizeArray<struct((int*int)*int*bool*float32)>()
        around (node c.Tile p) (fun (struct(tile,i,start))->
            if not(tile=c.Tile && i=c.Street) then
                let o=painter.Cache.Tiles[tile].Plot.Streets[i]
                let total=o.Length[o.Length.Length-1]
                let struct(_,e,_)=along o (if start then 0.f else total)
                let e=if start then e else -e
                let bend=Vector2.Dot(e,dir)
                if bend> -0.35f && total>0.4f then options.Add(struct(tile,i,start,max 0.04f (bend*bend*bend)*(0.35f+o.Half))))
        if options.Count=0 then c.Leaving<-true
        else
            let sum=options |> Seq.sumBy(fun (struct(_,_,_,w))->w)
            let mutable r=rng.NextSingle()*sum
            let mutable pick=options[0]
            for o in options do
                let struct(_,_,_,w)=o
                if r>0.f then pick<-o
                r<-r-w
            let struct(tile,i,start,_)=pick
            c.Tile<-tile;c.Street<-i;c.Forward<-start
            let o=street c
            c.At<-0.f
            c.Lane<-min c.Lane (o.Lanes-1)
    let place (c:Car)=
        let s=street c
        let total=s.Length[s.Length.Length-1]
        let struct(p,d,h)=along s (if c.Forward then c.At else total-c.At)
        let d=if c.Forward then d else -d
        // Left of the direction of travel.
        let off=if s.Lanes>1 then s.Half*(if c.Lane=0 then 0.70f else 0.27f) else s.Half*0.46f
        struct(p-side d*(off+c.Give),d,h)
    /// Distance to the way of the bus, and whether the car goes in the same direction.
    let beside (origin:int*int) (c:Car)=
        if route.Length<2 then struct(infinityf,false,0) else
        let struct(p,d,_)=place c
        let q=Vector2(float32(fst c.Tile-fst origin)*unit+p.X,float32(snd c.Tile-snd origin)*unit+p.Y)
        let mutable best,at=infinityf,0
        for i in 0..route.Length-1 do
            let r=Vector2.DistanceSquared(route[i],q)
            if r<best then best<-r;at<-i
        if best>9.f then struct(infinityf,false,at) else
        let i=Math.Clamp(at,1,route.Length-1)
        let e=norm(route[i]-route[i-1])
        struct(abs(Vector2.Dot(q-route[at],side e))+max 0.f (abs(Vector2.Dot(q-route[at],e))-0.8f),Vector2.Dot(e,d)>0.f,at)
    let near=Dictionary<struct(int*int),ResizeArray<struct(Car*Vector2*Vector2)>>()
    /// Free road ahead across lanes and junctions. Of two whose ways cross, the later one waits.
    let clear()=
        for l in near.Values do l.Clear()
        let cell (p:Vector2)=struct(int(floor(p.X/2.f)),int(floor(p.Y/2.f)))
        let spots=cars |> Seq.map(fun c->
                            let struct(p,d,_)=place c
                            struct(c,Vector2(float32(fst c.Tile&&&1023)*unit+p.X,float32(snd c.Tile&&&1023)*unit+p.Y),d)) |> Seq.toArray
        for struct(_,p,_) as s in spots do
            let k=cell p
            match near.TryGetValue k with
            | true,l->l.Add s
            | _->near[k]<-ResizeArray [s]
        spots |> Array.map(fun (struct(c,p,d))->
            let struct(x,z)=cell p
            let mutable free=9.f
            for i in x-1..x+1 do
                for j in z-1..z+1 do
                    match near.TryGetValue(struct(i,j)) with
                    | true,l->
                        for struct(o,q,e) in l do
                            if not(obj.ReferenceEquals(o,c)) then
                                let r=q-p
                                let ahead,aside,facing=Vector2.Dot(r,d),abs(Vector2.Dot(r,side d)),Vector2.Dot(d,e)
                                let long=(if o.Kind=2 then 1.0f else 0.66f)
                                if ahead>0.f && ahead<2.f then
                                    if facing>0.75f then
                                        if aside<0.17f then free<-min free (ahead-long)
                                    elif facing> -0.80f && aside<0.95f then
                                        // The other comes from the side: does it reach this lane at all?
                                        let reach=0.5f*long+0.16f
                                        let into=Vector2.Dot(r,side d)*Vector2.Dot(e,side d)<0.f || aside<reach
                                        if into && (aside<reach || c.Order>o.Order) then free<-min free (ahead-0.62f)
                    | _->()
            free)
    let mutable serial=0
    let mutable clock=0.f
    /// Road left before the great crossing while the people have it.
    let halted (c:Car)=
        let px,pz=scramble
        if clock%wholeTime>walkTime || abs(fst c.Tile-int px)>1 || abs(snd c.Tile-int pz)>1 then 9.f else
        let struct(p,d,_)=place c
        let r=Vector2(float32(px-float(fst c.Tile))*unit-p.X,float32(pz-float(snd c.Tile))*unit-p.Y)
        let ahead=Vector2.Dot(r,d)
        if ahead>2.2f && ahead<8.f && abs(Vector2.Dot(r,side d))<1.7f then max 0.f (ahead-2.75f) else 9.f
    let step (origin:int*int) (focus:V) (dt:float32) (range:float32)=
        clock<-clock+dt
        refresh()
        let open'=clear()
        cars |> Seq.iteri(fun i c->
            if open'[i]<0.25f then c.Patience<-c.Patience+dt
            elif c.Patience>0.f then c.Patience<-max 0.f (c.Patience-dt*0.5f)
            if c.Patience>9.f then c.Patience<- -2.5f elif c.Patience<0.f then c.Patience<-min 0.f (c.Patience+dt))
        let room=Dictionary<Car,float32>(HashIdentity.Reference)
        cars |> Seq.iteri(fun i c->room[c]<-(if c.Patience<0.f then 9.f else open'[i]))
        let away (tile:int*int) (p:Vector2)=
            let q=V(float32(fst tile-fst origin)*unit+p.X-focus.X,0.f,float32(snd tile-snd origin)*unit+p.Y-focus.Z)
            sqrt(q.X*q.X+q.Z*q.Z)
        // Occupancy per lane keeps a headway.
        let lanes=Dictionary<struct((int*int)*int*bool*int),ResizeArray<Car>>()
        for c in cars do
            let k=struct(c.Tile,c.Street,c.Forward,c.Lane)
            match lanes.TryGetValue k with
            | true,l->l.Add c
            | _->lanes[k]<-ResizeArray [c]
        for l in lanes.Values do l.Sort(fun a b->compare b.At a.At)
        for l in lanes.Values do
            for i in 0..l.Count-1 do
                let c=l[i]
                let gap=if i=0 then 9.f else l[i-1].At-c.At-(if l[i-1].Kind=2 then 1.0f else 0.66f)
                let gap=min (min gap (room[c]+0.06f)) (halted c)
                let want=c.Cruise*Math.Clamp((gap-0.12f)*1.6f,0.f,1.f)
                c.Speed<-c.Speed+(want-c.Speed)*min 1.f (dt*(if want<c.Speed then 6.f else 1.6f))
        for c in cars do
            // The lane of the bus is left clear well ahead of it, and others move over.
            let struct(d,same,at)=beside origin c
            if d<(if at<14 then 0.56f elif c.Kind=2 then 0.46f else 0.36f) && (same || at>5 || d<0.36f) then
                if dt=0.f then c.Grow<-0.f
                c.Leaving<-true
            let want=if d<0.80f && not same then 0.16f elif d<0.80f then -0.10f else 0.f
            c.Give<-c.Give+(want-c.Give)*min 1.f (dt*3.f)
        for c in cars do
            c.At<-c.At+c.Speed*dt
            let s=street c
            let total=s.Length[s.Length.Length-1]
            if c.At>=total && not c.Leaving then
                let over=c.At-total
                follow c
                if not c.Leaving then c.At<-over else c.At<-total
            c.Grow<-if c.Leaving then c.Grow-dt*2.5f else min 1.f (c.Grow+dt*2.5f)
        cars.RemoveAll(fun c->
            (c.Leaving && c.Grow<=0.f) || (let struct(p,_,_)=place c in away c.Tile p>range+14.f)) |> ignore
        // Fill up beyond the edge of the picture, or anywhere on the first call.
        let first=cars.Count=0
        // Few cars where few people live.
        let mutable town,land=0.f,0.f
        for KeyValue(tile,t) in painter.Cache.Tiles do
            if away tile (Vector2(32.f,32.f))<range+45.f then
                town<-town+t.Plot.Mean.X*t.Plot.Mean.W
                land<-land+t.Plot.Mean.W
        let busy=Math.Clamp(0.10f+1.7f*town/max 0.01f land,0.f,1.f)
        // The great bridges are trunk roads, though nobody lives at sea.
        let busy=if (Spans.near (fst origin) (snd origin)).Length>0 then max busy 0.45f else busy
        let want=min 420 (int(range*range*0.052f*busy))
        let mutable tries=if first then want*7 else 14
        let keys=painter.Cache.Tiles.Keys |> Seq.toArray
        while keys.Length>0 && cars.Count<want && tries>0 do
            tries<-tries-1
            let tile=keys[rng.Next keys.Length]
            let list=painter.Cache.Tiles[tile].Plot.Streets
            if list.Length>0 then
                let i=rng.Next list.Length
                let s=list[i]
                let total=s.Length[s.Length.Length-1]
                if not s.Rail && total>1.2f && rng.NextSingle()<total*0.06f*(0.12f+s.Half*s.Half*1.6f) then
                    let at=rng.NextSingle()*total
                    let struct(p,_,_)=along s at
                    let d=away tile p
                    if d<range+10.f && (first || d>range*0.86f) then
                        let c=make()
                        c.Tile<-tile;c.Street<-i;c.Forward<-rng.Next 2=0;c.At<-at
                        c.Lane<-rng.Next s.Lanes
                        c.Cruise<-(1.15f+0.75f*rng.NextSingle())*(if s.Half>0.6f then 1.35f else 0.85f)
                        c.Speed<-c.Cruise
                        serial<-serial+1
                        c.Order<-serial
                        c.Grow<-if first then 1.f else 0.f
                        let clash=cars.Exists(fun o->o.Tile=tile && o.Street=i && o.Forward=c.Forward && o.Lane=c.Lane && abs(o.At-c.At)<1.2f)
                        let struct(d,_,_)=beside origin c
                        if not clash && d>0.5f then cars.Add c
    let pack (origin:int*int) dt=
        let counts=Array.zeroCreate<int> 3
        for c in cars do
            let struct(p,d,h)=place c
            let q=V(float32(fst c.Tile-fst origin)*unit+p.X,h,float32(snd c.Tile-snd origin)*unit+p.Y)
            // Ease through junctions instead of snapping to the next lane.
            let globe=V(float32(fst c.Tile&&&1023)*unit+p.X,h,float32(snd c.Tile&&&1023)*unit+p.Y)
            let turn=MathF.Atan2(d.X,d.Y)
            if c.Fresh || V.DistanceSquared(globe,c.Place)>9.f then
                c.Place<-globe;c.Turn<-turn;c.Fresh<-false
            else
                c.Place<-V.Lerp(c.Place,globe,1.f-exp(-7.f*dt))
                let e=MathF.Atan2(sin(turn-c.Turn),cos(turn-c.Turn))
                c.Turn<-c.Turn+e*(1.f-exp(-8.f*dt))
            let k=c.Kind
            if counts[k]<capacity then
                buffers[k][counts[k]]<-Spot(q+(c.Place-globe),1.12f*Survey.smooth 0.f 1.f c.Grow,c.Turn,0.f,c.Tint)
                counts[k]<-counts[k]+1
        for k in 0..2 do moveCrowd crowds[k] buffers[k] counts[k]
        Array.map2 (fun c n->c,n) crowds counts
    member _.Drive(origin,focus:V,dt,range,way)=
        route<-way
        step origin focus dt range
        pack origin dt
    /// Parked where they were: cinematics only borrow the last positions.
    member _.Still(origin)=
        route<-[||]
        refresh()
        if cars.Count=0 then step origin (V(32.f,0.f,32.f)) 0.f 90.f
        else step origin (V(32.f,0.f,32.f)) 0.016f 90.f
        pack origin 0.016f
    /// Offset from a surveyed position to the closest drawn lane or track.
    member this.Snap(origin:int*int,p:V,heading:float32,rail,reach:float32)=
        let angle=heading*MathF.PI/180.f
        let struct(offset,_)=this.Nearest(origin,p,Vector2(cos angle,-sin angle),rail,reach,0.72f)
        offset
    /// Is there a building, not just a platform roof, over this point?
    member _.Built(origin:int*int,p:V)=
        let x,z=int(floor(p.X/unit)),int(floor(p.Z/unit))
        match painter.Cache.Tiles.TryGetValue((fst origin+x,snd origin+z)) with
        | true,t->
            let q=Vector2(p.X-float32 x*unit,p.Z-float32 z*unit)
            t.Plot.Blocks |> Array.exists(fun b->not b.Roof && Vector2.DistanceSquared(b.Centre,q)<b.Radius*b.Radius && inside b.Ring q)
        | _->false
    /// Where a train can wait near p: carriages that all have drawn track below them and no building above.
    member this.Park(origin:int*int,p:V,heading:float32,length:float32,most:int)=
        let angle=heading*MathF.PI/180.f
        let struct(o:V,u:Vector2)=this.Nearest(origin,p,Vector2(cos angle,-sin angle),true,10.f,-1.f)
        if u=Vector2.Zero then [||] else
        let step=0.35f
        let start=V(p.X+o.X,o.Y,p.Z+o.Z)
        let whole=int(float32 most*length/step)+2
        let walk (dir:Vector2)=
            let trail=ResizeArray<V>()
            let mutable dir,at,go=dir,start,true
            while go && trail.Count<whole do
                let guess=V(at.X+dir.X*step,0.f,at.Z+dir.Y*step)
                let struct(q:V,w:Vector2)=this.Nearest(origin,guess,dir,true,0.16f,0.90f)
                let next=V(guess.X+q.X,q.Y,guess.Z+q.Z)
                if w=Vector2.Zero || this.Built(origin,next) then go<-false
                else
                    dir<-w
                    at<-next
                    trail.Add next
            trail
        if this.Built(origin,start) then [||] else
        let front,back=walk u,walk -u
        let room=front.Count+back.Count
        let per=length/step
        let cars=min most (int(float32 room/per))
        if cars=0 then [||] else
        let need=int(ceil(float32 cars*per))
        // Around the stop if there is room, or else pushed along.
        let lead=Math.Clamp(need/2,need-back.Count,front.Count)
        let line=[|for i in lead-1.. -1..0 do yield front[i]
                   yield start
                   for q in back do yield q|]
        let at (s:float32)=
            let k=Math.Clamp(s/step,0.f,float32(line.Length-1)-0.001f)
            V.Lerp(line[int k],line[int k+1],k-floor k)
        [|for car in 0..cars-1 do
            let s=(float32 car+0.5f)*length
            let a,b=at(s-0.21f*length*1.3f),at(s+0.21f*length*1.3f)
            let e=a-b
            yield struct((a+b)*0.5f,MathF.Atan2(-e.Z,e.X)*180.f/MathF.PI)|]
    /// Points along the track behind a train that has only just appeared, farthest first.
    member this.Trace(origin:int*int,p:V,heading:float32,length:float32)=
        let angle=heading*MathF.PI/180.f
        let mutable dir= -Vector2(cos angle,-sin angle)
        let mutable at=p
        let mutable gone=0.f
        let trail=ResizeArray<struct(float*float)>()
        let world (q:V)=struct(float(fst origin)+float q.X/64.,float(snd origin)+float q.Z/64.)
        while gone<length do
            let guess=at+V(dir.X,0.f,dir.Y)*0.7f
            let struct(o:V,u:Vector2)=this.Nearest(origin,guess,dir,true,0.45f,0.86f)
            let next=guess+V(o.X,0.f,o.Z)
            if u<>Vector2.Zero then dir<-u
            at<-next
            gone<-gone+0.7f
            trail.Add(world at)
        trail.Reverse()
        trail
    /// The same, as evenly spaced points with their heights.
    member this.Back(origin:int*int,p:V,dir:Vector2,count:int,step:float32)=
        let mutable dir= -dir
        let mutable at=p
        let trail=ResizeArray<V>()
        for _ in 1..count do
            let guess=at+V(dir.X,0.f,dir.Y)*step
            let struct(o:V,u:Vector2)=this.Nearest(origin,V(guess.X,0.f,guess.Z),dir,true,0.45f,0.80f)
            if u<>Vector2.Zero then
                dir<-u
                at<-V(guess.X+o.X,o.Y,guess.Z+o.Z)
            else at<-guess
            trail.Add at
        trail.Reverse()
        trail
    member _.Nearest(origin:int*int,p:V,dir:Vector2,rail,reach:float32,agree:float32)=
        let mutable best=reach*reach
        let mutable result=V.Zero
        let mutable along=Vector2.Zero
        for dx in -1..1 do
            for dz in -1..1 do
                let key=fst origin+dx,snd origin+dz
                match painter.Cache.Tiles.TryGetValue key with
                | true,t->
                    let q=Vector2(p.X-float32 dx*unit,p.Z-float32 dz*unit)
                    if q.X> -3.f && q.Y> -3.f && q.X<unit+3.f && q.Y<unit+3.f then
                        for s in t.Plot.Streets do
                            if s.Rail=rail then
                                for i in 1..s.Line.Length-1 do
                                    let a,b=s.Line[i-1],s.Line[i]
                                    let e=b-a
                                    let w=Math.Clamp(Vector2.Dot(q-a,e)/max 1e-6f (e.LengthSquared()),0.f,1.f)
                                    let c=a+e*w
                                    let u=norm e
                                    let straight=Vector2.Dot(u,dir)
                                    if abs straight>agree then
                                        let u=if straight<0.f then -u else u
                                        let c=if rail then c else c-side u*(if s.Lanes>1 then s.Half*0.70f else s.Half*0.42f)
                                        let d=Vector2.DistanceSquared(c,q)
                                        if d<best then
                                            best<-d
                                            along<-u
                                            result<-V(c.X-q.X,s.High[i-1]+(s.High[i]-s.High[i-1])*w,c.Y-q.Y)
                | _->()
        struct(result,along)
    /// Centre and heading of a carriage some distance behind the front one.
    member _.Behind(origin:int*int,crumbs:ResizeArray<struct(float*float)>,p:V,heading:float32,gap:float32)=
        let angle=heading*MathF.PI/180.f
        let straight=V(cos angle,0.f,-sin angle)
        if gap<=0.f then p,heading else
        let mutable left=gap
        let mutable from=p
        let mutable found=None
        let mutable i=crumbs.Count-1
        while found.IsNone && i>=0 do
            let struct(x,y)=crumbs[i]
            let q=local origin (x,y)
            let d=V.Distance(q,from)
            if d>=left then
                let u=(from-q)/d
                found<-Some(from-u*left,MathF.Atan2(-u.Z,u.X)*180.f/MathF.PI)
            left<-left-d
            from<-q
            i<-i-1
        found |> Option.defaultValue(from-straight*(max 0.f left),heading)
    interface IDisposable with member _.Dispose()=for c in crowds do disperse c

/// Buildings between the camera and the vehicle fade to a quarter, as a whole.
type Screens(painter:Painter)=
    let shares=Dictionary<struct(int*int*Vector2),struct(float32*float32)>()     // share kept, seconds in the clear
    /// Does the line from q towards the eye, up to the height of the roof, touch the footprint?
    let hides (b:Block) (q:V) (eye:V) margin=
        if q.Y>=b.Top || eye.Y<=q.Y then false else
        let t=min 1.f ((b.Top-q.Y)/(eye.Y-q.Y))
        let a=Vector2(q.X,q.Z)
        let e=(Vector2(eye.X,eye.Z)-a)*t
        let near (p:Vector2)=Vector2.Distance(p,a+e*Math.Clamp(Vector2.Dot(p-a,e)/max 1e-6f (e.LengthSquared()),0.f,1.f))
        if near b.Centre>b.Radius+margin then false else
        inside b.Ring a || inside b.Ring (a+e) ||
        (let cross (u:Vector2) (v:Vector2)=u.X*v.Y-u.Y*v.X
         let mutable hit=false
         for i in 0..b.Ring.Length-1 do
            let c,d=b.Ring[i],b.Ring[(i+1)%b.Ring.Length]
            if not hit then
                let f=d-c
                let k=cross e f
                if near c<margin then hit<-true
                elif abs k>1e-7f then
                    let u,v=cross (c-a) f/k,cross (c-a) e/k
                    if u>=0.f && u<=1.f && v>=0.f && v<=1.f then hit<-true
         hit)
    member _.Find(origin:int*int,spots:V[],eye:V,margin,dt:float32)=
        let now=HashSet<struct(int*int*Vector2)>()
        if spots.Length>0 then
            for KeyValue((x,z),t) in painter.Cache.Tiles do
                let o=V(float32(x-fst origin)*unit,0.f,float32(z-snd origin)*unit)
                let far=spots[0]-o-V(32.f,0.f,32.f)
                if abs far.X<110.f && abs far.Z<110.f then
                    for b in t.Plot.Blocks do
                        if spots |> Array.exists(fun q->hides b (q-o) (eye-o) margin) then now.Add(struct(x,z,b.Centre)) |> ignore
        for k in now do if not(shares.ContainsKey k) then shares[k]<-struct(1.f,0.f)
        for k in Seq.toArray shares.Keys do
            let struct(share,free)=shares[k]
            if now.Contains k then shares[k]<-struct(max 0.25f (share-dt*2.6f),0.f)
            elif free<0.45f then shares[k]<-struct(share,free+dt)
            elif share+dt*1.6f>=1.f then shares.Remove k |> ignore
            else shares[k]<-struct(share+dt*1.6f,free)
        [|for KeyValue(struct(x,z,c),struct(share,_)) in shares do yield struct(x,z,c,share)|]
