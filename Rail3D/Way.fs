module Rail3D.Way

open System
open System.Numerics
open System.Collections.Generic
open System.Threading.Tasks
open Rail3D.Atlas
open Rail3D.Survey
open Rail3D.Town

/// The bus maps only trace a line roughly, across houses and rivers. Here the way from
/// stop to stop is found again on the streets of the vector tiles.
type private Edge={From:int;To:int;Points:Vector2[];Sum:float32[];Length:float32;Cost:float32}

let private roads (source:int*int->Feature[]) (keys:(int*int)[]) (origin:int*int)=
    let nodes=ResizeArray<Vector2>()
    let grid=Dictionary<struct(int*int),ResizeArray<int>>()
    let cellOf (p:Vector2)=struct(int(floor(p.X*4.f)),int(floor(p.Y*4.f)))
    let node (p:Vector2)=
        let struct(x,y)=cellOf p
        let mutable best= -1
        let mutable near=0.13f*0.13f
        for i in x-1..x+1 do
            for j in y-1..y+1 do
                match grid.TryGetValue(struct(i,j)) with
                | true,l->
                    for n in l do
                        let d=Vector2.DistanceSquared(nodes[n],p)
                        if d<near then near<-d;best<-n
                | _->()
        if best>=0 then best
        else
            nodes.Add p
            match grid.TryGetValue(struct(x,y)) with
            | true,l->l.Add(nodes.Count-1)
            | _->grid[struct(x,y)]<-ResizeArray [nodes.Count-1]
            nodes.Count-1
    let edges=ResizeArray<Edge>()
    let sheets=Array.zeroCreate<Feature[]> keys.Length
    Parallel.For(0,keys.Length,fun i->sheets[i]<-source keys[i]) |> ignore
    for i in 0..keys.Length-1 do
        let shift=Vector2(float32(fst keys[i]-fst origin)*64.f,float32(snd keys[i]-snd origin)*64.f)
        for f in sheets[i] do
            if f.Code<>2704 && f.Level>=0 && not(f.Code>=2711 && f.Code<2730) then
                let wide=roadWidth f
                let cost=
                    (if wide>=1.8f then 1.f elif wide>=1.2f then 1.05f elif wide>=0.6f then 1.25f else 2.2f)
                    *(if f.Group.Contains "高速" then 1.5f elif f.Group.Contains "国道" || f.Group.Contains "都道府県" then 0.92f else 1.f)
                for part in f.Parts do
                    for line in clipLine part do
                        if line.Length>1 then
                            let pts=line |> Array.map(fun p->p+shift)
                            let sum=lengths pts
                            let l=sum[sum.Length-1]
                            if l>0.01f then
                                edges.Add {From=node pts[0];To=node pts[pts.Length-1];Points=pts;Sum=sum;Length=l;Cost=cost}
    nodes.Count,edges.ToArray()

/// A place on a street, with the direction of travel.
[<Struct>]
type private Berth={Edge:int;Back:bool;At:float32;Penalty:float32}

let private closest (e:Edge) (p:Vector2)=
    let mutable best,at=infinityf,0.f
    let mutable left=0.f
    for i in 1..e.Points.Length-1 do
        let a,d=e.Points[i-1],e.Points[i]-e.Points[i-1]
        let t=Math.Clamp(Vector2.Dot(p-a,d)/max 1e-6f (d.LengthSquared()),0.f,1.f)
        let q=a+d*t
        let r=Vector2.Distance(p,q)
        if r<best then
            best<-r
            at<-e.Sum[i-1]+(e.Sum[i]-e.Sum[i-1])*t
            left<-d.X*(p.Y-q.Y)-d.Y*(p.X-q.X)
    struct(best,at,left)

let private cut (e:Edge) (a:float32) (b:float32)=
    let place s=
        let i=Math.Clamp((let k=Array.BinarySearch(e.Sum,s) in if k>=0 then k else ~~~k),1,e.Sum.Length-1)
        Vector2.Lerp(e.Points[i-1],e.Points[i],Math.Clamp((s-e.Sum[i-1])/max 1e-6f (e.Sum[i]-e.Sum[i-1]),0.f,1.f))
    let low,high=min a b,max a b
    let inner=[|for i in 0..e.Points.Length-1 do if e.Sum[i]>low+0.01f && e.Sum[i]<high-0.01f then yield e.Points[i]|]
    let list=Array.concat [[|place low|];inner;[|place high|]]
    if a<=b then list else Array.rev list

/// Lay consecutive legs onto the streets. A leg without a sensible way is None.
let plan (source:int*int->Feature[]) (legs:(float*float)[][])=
    let result=Array.create<(float*float)[] option> legs.Length None
    if legs.Length=0 then result else
    let ox,oz=let x,z=legs[0][0] in int x,int z
    let toLocal (x:float,z:float)=Vector2(float32((x-float ox)*64.),float32((z-float oz)*64.))
    let lines=legs |> Array.map(Array.map toLocal)
    let span (l:Vector2[])=(lengths l)[l.Length-1]
    // Streets within a short walk of the surveyed line.
    let keys=HashSet<int*int>()
    let fine=lines |> Array.map(fun l->if span l>1500.f then [||] else refine l 8.f)
    for l in fine do
        for p in l do
            for dx in [-20.f;20.f] do
                for dz in [-20.f;20.f] do
                    keys.Add(ox+int(floor((p.X+dx)/64.f)),oz+int(floor((p.Y+dz)/64.f))) |> ignore
    if keys.Count=0 || keys.Count>420 then result else
    let count,edges=roads source (Seq.toArray keys) (ox,oz)
    if edges.Length=0 then result else
    let out=Array.init count (fun _->ResizeArray<struct(int*bool)>())
    edges |> Array.iteri(fun i e->out[e.From].Add(struct(i,false));out[e.To].Add(struct(i,true)))
    let heading (i:int) back start=
        let p=edges[i].Points
        let n=p.Length
        let d=
            match back,start with
            | false,true->p[1]-p[0]
            | false,false->p[n-1]-p[n-2]
            | true,true->p[n-2]-p[n-1]
            | _->p[0]-p[1]
        norm d
    let berths (p:Vector2)=
        [|for i in 0..edges.Length-1 do
            let e=edges[i]
            if e.Length>0.05f then
                let struct(d,at,left)=closest e p
                if d<7.f then yield struct(d+(e.Cost-1.f)*1.5f,i,at,left)|]
        |> Array.sortBy(fun struct(d,_,_,_)->d) |> Array.truncate 6
        |> Array.collect(fun struct(d,i,at,left)->
            // Buses keep left, so the stop stands on the left of its lane. Left is negative here.
            [|for back in [false;true] do
                let wrong=if back then left<0.f else left>0.f
                yield {Edge=i;Back=back;At=(if back then edges[i].Length-at else at);Penalty=d*1.6f+(if wrong && abs left>0.15f then 1.8f else 0.f)}|])
    let away (line:Vector2[]) (p:Vector2)=
        let mutable best=infinityf
        for i in 1..line.Length-1 do
            let a,d=line[i-1],line[i]-line[i-1]
            let t=Math.Clamp(Vector2.Dot(p-a,d)/max 1e-6f (d.LengthSquared()),0.f,1.f)
            best<-min best (Vector2.Distance(p,a+d*t))
        best
    // Best state per stop: cost, the previous state and the edges in between.
    let mutable states=berths (lines[0][0]) |> Array.map(fun b->b,b.Penalty)
    let trail=ResizeArray<(Berth*int*int list)[]>()
    trail.Add(states |> Array.map(fun (b,_)->b,-1,[]))
    let mutable from=0
    let close last=
        // Read the finished stretch from..last back out.
        if last>=from && states.Length>0 then
            let mutable k=states |> Array.indexed |> Array.minBy(fun (_,(_,c))->c) |> fst
            for leg in last.. -1..from do
                let b,previous,way=trail[leg-from+1][k]
                let a,_,_=trail[leg-from][previous]
                let on (i:int) back x y=if back then cut edges[i] (edges[i].Length-x) (edges[i].Length-y) else cut edges[i] x y
                let parts=
                    match way with
                    | []->[on a.Edge a.Back a.At b.At]
                    | _->[yield on a.Edge a.Back a.At edges[a.Edge].Length
                          for s in way do yield on (s/2) (s%2=1) 0.f edges[s/2].Length
                          yield on b.Edge b.Back 0.f b.At]
                let pts=ResizeArray<Vector2>()
                for part in parts do
                    for p in part do if pts.Count=0 || Vector2.Distance(pts[pts.Count-1],p)>0.004f then pts.Add p
                if pts.Count=1 then pts.Add(pts[0]+heading b.Edge b.Back false*0.01f)
                result[leg]<-Some(pts.ToArray() |> Array.map(fun p->float ox+float p.X/64.,float oz+float p.Y/64.))
                k<-previous
    for leg in 0..lines.Length-1 do
        let line=lines[leg]
        let whole=span line
        let goals=if fine[leg].Length=0 then [||] else berths (line[line.Length-1])
        let next=
            if goals.Length=0 || states.Length=0 then [||]
            else
                let weigh=Dictionary<int,float32>()
                let cost i=
                    match weigh.TryGetValue i with
                    | true,v->v
                    | _->
                        let e=edges[i]
                        let d=away line (cut e 0.f (e.Length*0.5f) |> Array.last)
                        let v=e.Cost*(1.f+min 3.f (d*0.16f))
                        weigh[i]<-v
                        v
                let limit=whole*4.f+110.f
                let options=Array.create goals.Length (infinityf,-1,[])
                states |> Array.iteri(fun si (s,c0)->
                    // Dijkstra over directed streets; the cost counts up to the start of each.
                    let far=Dictionary<int,float32>()
                    let back=Dictionary<int,int>()
                    let queue=PriorityQueue<int,float32>()
                    let leave i (isBack:bool) (c:float32) key=
                        let node=if isBack then edges[i].From else edges[i].To
                        let u=heading i isBack false
                        for struct(j,b) in out[node] do
                            let turn=
                                if j=i && b<>isBack then (if out[node].Count=1 then 14.f else 45.f)
                                else
                                    let bend=Vector2.Dot(u,heading j b true)
                                    if bend< -0.6f then 12.f elif bend<0.5f then 1.6f elif bend<0.8f then 0.4f else 0.f
                            let k=j*2+(if b then 1 else 0)
                            let v=c+turn
                            match far.TryGetValue k with
                            | true,o when o<=v->()
                            | _->
                                far[k]<-v
                                back[k]<-key
                                queue.Enqueue(k,v)
                    let start=edges[s.Edge].Length-s.At
                    leave s.Edge s.Back (start*cost s.Edge) -1
                    let done'=HashSet<int>()
                    while queue.Count>0 do
                        let k=queue.Dequeue()
                        if done'.Add k && far[k]<limit then
                            let i=k/2
                            leave i (k%2=1) (far[k]+edges[i].Length*cost i) k
                    goals |> Array.iteri(fun gi g->
                        let direct=if g.Edge=s.Edge && g.Back=s.Back && g.At>=s.At-0.02f then (g.At-s.At)*cost g.Edge else infinityf
                        let around=
                            match far.TryGetValue(g.Edge*2+(if g.Back then 1 else 0)) with
                            | true,v->v+g.At*cost g.Edge
                            | _->infinityf
                        let total=c0+min direct around+g.Penalty
                        let old,_,_=options[gi]
                        if total<old then
                            let way=
                                if direct<=around then []
                                else
                                    let mutable k=back[g.Edge*2+(if g.Back then 1 else 0)]
                                    let mutable list=[]
                                    while k>=0 do
                                        list<-k::list
                                        k<-back[k]
                                    list
                            options[gi]<-total,si,way))
                Array.zip goals options |> Array.filter(fun (_,(c,_,_))->c<infinityf)
        let base'=if states.Length=0 then 0.f else states |> Array.map snd |> Array.min
        // A long way round is a sign that the streets do not connect here.
        if next.Length>0 && (next |> Array.map(fun (_,(c,_,_))->c) |> Array.min)-base'<whole*3.2f+90.f then
            trail.Add(next |> Array.map(fun (g,(_,si,way))->g,si,way))
            states<-next |> Array.map(fun (g,(c,_,_))->g,c)
        else
            close(leg-1)
            from<-leg+1
            trail.Clear()
            states<-if fine[leg].Length=0 then [||] else goals |> Array.map(fun b->b,b.Penalty)
            if states.Length=0 && leg+1<lines.Length then states<-berths (lines[leg+1][0]) |> Array.map(fun b->b,b.Penalty)
            trail.Add(states |> Array.map(fun (b,_)->b,-1,[]))
    close(lines.Length-1)
    // Keep the pieces together where a leg had to stay on the surveyed line.
    for i in 0..legs.Length-1 do
        match result[i] with
        | None->
            let own=legs[i]
            let first=if i>0 then result[i-1] |> Option.map Array.last else None
            let last=if i<legs.Length-1 then result[i+1] |> Option.map Array.head else None
            if first.IsSome || last.IsSome then
                result[i]<-Some(Array.concat [Option.toArray first;own;Option.toArray last])
        | _->()
    result
