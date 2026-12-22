module Rail3D.Parcel

open System
open System.Collections.Generic
open System.Numerics
open Rail3D.Atlas
open Rail3D.Survey

/// The map has no plots of land. They are cut here the way a surveyor would: a block between
/// streets is divided by straight lines through the gaps between its houses, and what is left
/// over becomes parking, gravel, a kitchen garden or a vacant lot.
type Use=Natural=0|Concrete=1|Asphalt=2|Gravel=3|Garden=4|Vacant=5|Kitchen=6|Parking=7|Plaza=8
type Lot={
    Use:Use
    Seed:int
    Homes:int
    Size:float32          // of the largest building
    High:bool
    Axis:Vector2
    Centre:Vector2        // of the rectangle that lies free of streets
    Half:Vector2 }
type private Item={X0:float32;X1:float32;Y0:float32;Y1:float32;Big:bool;Size:float32;High:bool}
[<Struct>]
type private Rect={A0:float32;A1:float32;B0:float32;B1:float32}

let private margin=16.f
let private R=0.25f
let private W=384
/// Texels of the plot map along a side: an eighth of a unit each, and a border of one.
let side=514
let private pace=0.125f

let plan (sheets:Sheet[]) (land:Land) tx tz (natural:Vector2->bool)=
    let block=Array.zeroCreate<bool>(W*W)
    let cell (p:Vector2)=
        let x,z=int(floor((p.X+margin)/R)),int(floor((p.Y+margin)/R))
        if x<0 || z<0 || x>=W || z>=W then -1 else z*W+x
    let sweep (line:Vector2[]) (o:Vector2) radius=
        for i in 1..line.Length-1 do
            let a,b=line[i-1]+o+Vector2 margin,line[i]+o+Vector2 margin
            let d=b-a
            let len2=max 1e-6f (d.LengthSquared())
            for iz in max 0 (int((min a.Y b.Y-radius)/R))..min (W-1) (int((max a.Y b.Y+radius)/R)) do
                for ix in max 0 (int((min a.X b.X-radius)/R))..min (W-1) (int((max a.X b.X+radius)/R)) do
                    let q=Vector2((float32 ix+0.5f)*R,(float32 iz+0.5f)*R)
                    let t=Math.Clamp(Vector2.Dot(q-a,d)/len2,0.f,1.f)
                    if Vector2.DistanceSquared(q,a+d*t)<radius*radius then block[iz*W+ix]<-true
    let flood (parts:Vector2[][]) (o:Vector2)=
        let xs=ResizeArray<float32>()
        let mutable lo,hi=infinityf,-infinityf
        for p in parts do for v in p do lo<-min lo (v.Y+o.Y+margin);hi<-max hi (v.Y+o.Y+margin)
        for iz in max 0 (int(lo/R-0.5f))..min (W-1) (int(hi/R+0.5f)) do
            let z=(float32 iz+0.5f)*R-margin-o.Y
            xs.Clear()
            for p in parts do
                let mutable a=p[p.Length-1]
                for b in p do
                    if (a.Y>z)<>(b.Y>z) then xs.Add(a.X+(b.X-a.X)*(z-a.Y)/(b.Y-a.Y)+o.X+margin)
                    a<-b
            xs.Sort()
            for k in 0..xs.Count/2-1 do
                for ix in max 0 (int(ceil(xs[2*k]/R-0.5f)))..min (W-1) (int(floor(xs[2*k+1]/R-0.5f))) do block[iz*W+ix]<-true
    let offset i=Vector2(float32(i%3-1)*64.f,float32(i/3-1)*64.f)
    for i in 0..8 do
        let o=offset i
        for f in sheets[i].Base do
            match f.Layer with
            | "RdCL" when f.Code<>2704 && f.Code<>2703 && f.Level>=0->for p in f.Parts do sweep p o (max 0.19f (roadWidth f*0.5f))
            | "RailTrCL" when f.Code=2801 || f.Code=2811->for p in f.Parts do sweep p o 0.5f
            | "WA"->flood f.Parts o
            | _->()
    // Blocks are what the streets enclose. Open country without an end is cut along a lattice,
    // so that neighbouring tiles come to the same plots.
    let label=Array.zeroCreate<int>(W*W)
    let stack=Stack<int>()
    let mutable count=0
    let spread start (allowed:int->bool)=
        count<-count+1
        let own=count
        let mutable x0,x1,z0,z1=W,0,W,0
        stack.Push start
        label[start]<-own
        while stack.Count>0 do
            let k=stack.Pop()
            let x,z=k%W,k/W
            x0<-min x0 x;x1<-max x1 x;z0<-min z0 z;z1<-max z1 z
            let go j=if not block[j] && allowed j then label[j]<-own;stack.Push j
            if x>0 then go(k-1)
            if x<W-1 then go(k+1)
            if z>0 then go(k-W)
            if z<W-1 then go(k+W)
        max (x1-x0) (z1-z0)
    let wide=HashSet<int>()
    for k in 0..W*W-1 do
        if not block[k] && label[k]=0 then
            if spread k (fun j->label[j]=0)>int(14.f/R) then wide.Add count |> ignore
    if wide.Count>0 then
        let lattice k=((k%W)+32)/64*100+((k/W)+32)/64
        for k in 0..W*W-1 do
            let old=label[k]
            if old>0 && wide.Contains old then
                let cell=lattice k
                spread k (fun j->label[j]=old && lattice j=cell) |> ignore
    // Houses, each with the block it stands in.
    let homes=Array.init (count+1) (fun _->ResizeArray<struct(Vector2[]*float32*bool)>())
    let turn=Array.zeroCreate<Vector2>(count+1)
    for i in 0..8 do
        let o=offset i
        for f in sheets[i].Houses do
            let ring=f.Parts[0]
            let size=abs(area ring)
            if size>0.02f then
                let c=centroid ring+o
                if c.X> -margin && c.Y> -margin && c.X<64.f+margin && c.Y<64.f+margin then
                    let k=cell c
                    let own=
                        if k>=0 && label[k]>0 then label[k]
                        else ring |> Array.tryPick(fun p->let k=cell(p+o) in if k>=0 && label[k]>0 then Some label[k] else None) |> Option.defaultValue 0
                    if own>0 then
                        let ring=ring |> Array.map((+) o)
                        homes[own].Add(struct(ring,size,(bulk f size 0 sheets[4].Metre).High))
                        for j in 0..ring.Length-1 do
                            let d=ring[(j+1)%ring.Length]-ring[j]
                            let a=4.f*MathF.Atan2(d.Y,d.X)
                            turn[own]<-turn[own]+Vector2(cos a,sin a)*d.Length()
    let axis=turn |> Array.map(fun t->
        if t.LengthSquared()<1e-4f then land.Axis else
        let a=MathF.Atan2(t.Y,t.X)*0.25f
        Vector2(cos a,sin a))
    let across=axis |> Array.map(fun u->Vector2(-u.Y,u.X))
    let bounds=Array.init (count+1) (fun _->[|infinityf;-infinityf;infinityf;-infinityf|])
    let cells=Array.zeroCreate<int>(count+1)
    for k in 0..W*W-1 do
        let l=label[k]
        if l>0 then
            cells[l]<-cells[l]+1
            let p=Vector2((float32(k%W)+0.5f)*R-margin,(float32(k/W)+0.5f)*R-margin)
            let s,t=Vector2.Dot(p,axis[l]),Vector2.Dot(p,across[l])
            let b=bounds[l]
            b[0]<-min b[0] s;b[1]<-max b[1] s;b[2]<-min b[2] t;b[3]<-max b[3] t
    let lots=ResizeArray<Lot>()
    // Two bytes a texel: the surface, and the distance to the border of the plot.
    let map=Array.zeroCreate<byte>(side*side*2)
    // Under the edge of the street the plot simply goes on.
    let broad=Array.copy label
    for _ in 1..2 do
        let old=Array.copy broad
        for z in 1..W-2 do
            for x in 1..W-2 do
                let k=z*W+x
                if old[k]=0 then broad[k]<-(if old[k-1]>0 then old[k-1] elif old[k+1]>0 then old[k+1] elif old[k-W]>0 then old[k-W] else old[k+W])
    // Ground that belongs to no house looks alike for a stretch, wherever it was cut.
    let bare=Array.zeroCreate<bool>(side*side)
    let drift (p:Vector2)=
        let gx,gz=float(tx &&& 1023)*64.+float p.X,float(tz &&& 1023)*64.+float p.Y
        let ix,iz=int(floor(gx/22.)),int(floor(gz/22.))
        let mutable best,value=infinity,0.f
        for x in ix-1..ix+1 do
            for z in iz-1..iz+1 do
                let dx=(float x+0.1+0.8*float(chance (x*31+z) 71))*22.-gx
                let dz=(float z+0.1+0.8*float(chance (x*31+z) 72))*22.-gz
                let d=dx*dx+dz*dz
                if d<best then best<-d;value<-chance (x*31+z) 73
        value
    for own in 1..count do
        if cells[own]>3 then
            let u,w=axis[own],across[own]
            let point (s:float32) (t:float32):Vector2=u*s+w*t
            let seed s t=
                let p=point s t
                let q (v:float32) (tile:int)=int(MathF.Round((float32(tile &&& 1023)*64.f+v)*2.f))
                int(chance (q p.X tx) (q p.Y tz)*16777215.f)
            let dice s t salt=chance (seed s t) salt
            let island=float32 cells[own]*0.0625f<26.f
            let settle (r:Rect) homes' size high=
                let sm,tm=(r.A0+r.A1)*0.5f,(r.B0+r.B1)*0.5f
                let near:Vector2=point sm tm
                if near.X> -12.f && near.Y> -12.f && near.X<76.f && near.Y<76.f then
                    let seed=seed sm tm
                    let mutable a0,a1,b0,b1=r.A0,r.A1,r.B0,r.B1
                    // Draw the sides in until they lie within the block.
                    let free s0 t0 s1 t1=
                        let n=max 2 (int((abs(s1-s0)+abs(t1-t0))/0.2f))
                        let mutable ok=0
                        for i in 0..n-1 do
                            let k=(float32 i+0.5f)/float32 n
                            let c=cell(point (s0+(s1-s0)*k) (t0+(t1-t0)*k))
                            if c>=0 && label[c]=own then ok<-ok+1
                        float32 ok>=0.90f*float32 n
                    let mutable moving=true
                    while moving && a1-a0>0.4f && b1-b0>0.4f do
                        moving<-false
                        let e=0.06f
                        if not(free (a0+e) b0 (a0+e) b1) then a0<-a0+0.12f;moving<-true
                        if not(free (a1-e) b0 (a1-e) b1) then a1<-a1-0.12f;moving<-true
                        if not(free a0 (b0+e) a1 (b0+e)) then b0<-b0+0.12f;moving<-true
                        if not(free a0 (b1-e) a1 (b1-e)) then b1<-b1-0.12f;moving<-true
                    let c=point ((a0+a1)*0.5f) ((b0+b1)*0.5f)
                    let half=Vector2((a1-a0)*0.5f,(b1-b0)*0.5f)
                    let d=MathF.Round(land.Dense c,2)
                    let tall=MathF.Round(land.Tall c,1)
                    let roll i=chance seed i
                    let grown=land.Crop c+land.Wood c+land.Park c
                    let small=min half.X half.Y<0.30f || half.X*half.Y<0.25f
                    // Only a plot with four proper sides is laid out for something.
                    let square=(a1-a0)*(b1-b0)>0.72f*(r.A1-r.A0)*(r.B1-r.B0)
                    let common=if homes'>0 then roll 1 else drift c
                    // Between towers nobody keeps a lawn: what looks empty there is paved.
                    let city=
                        let mutable high=tall
                        for k in 0..7 do
                            let a=float32 k*0.7854f
                            for r in [3.5f;7.f] do high<-max high (land.Tall(c+Vector2(cos a,sin a)*r))
                        high>3.1f
                    let use'=
                        if natural c || land.Park c>0.4f then Use.Natural
                        // School grounds outside the yard: trodden earth, lawns and paving.
                        elif land.Soil c>0.42f then (if homes'>0 then Use.Concrete elif common<0.40f then Use.Gravel elif common<0.72f then Use.Garden else Use.Concrete)
                        elif homes'>0 then
                            if high || size>7.f then (if (tall>4.f || city) && roll 1<0.6f then Use.Plaza elif roll 1<0.62f then Use.Asphalt else Use.Concrete)
                            elif d<0.06f then (if roll 1<0.36f then Use.Gravel elif roll 1<0.80f then Use.Garden else Use.Concrete)
                            elif city then (if roll 1<0.55f then Use.Concrete elif roll 1<0.94f then Use.Asphalt else Use.Garden)
                            else (if roll 1<0.36f then Use.Concrete elif roll 1<0.56f then Use.Gravel elif roll 1<0.90f then Use.Garden else Use.Asphalt)
                        elif grown>0.40f || (land.Paved c<0.22f && land.Pier c<0.4f) then Use.Natural
                        elif tall>4.2f then (if small || common<0.80f then Use.Plaza else Use.Asphalt)
                        elif land.Pier c>0.4f then (if common<0.6f then Use.Concrete else Use.Asphalt)
                        // Traffic islands and forecourts between streets are planted or paved.
                        elif island then (if small || chance own 5<0.42f then Use.Concrete elif city && chance own 6<0.82f then Use.Plaza else Use.Garden)
                        elif city && not(square && min half.X half.Y>0.78f && roll 1<0.40f) then (if half.X*half.Y>2.6f && common<0.75f then Use.Plaza elif common<0.5f then Use.Concrete else Use.Asphalt)
                        elif square && min half.X half.Y>0.78f && roll 1<0.40f then Use.Parking
                        elif square && not small && d<0.16f && roll 1>0.90f then Use.Kitchen
                        elif common<0.42f then Use.Gravel
                        elif common<0.52f then Use.Asphalt
                        elif d>0.16f && common<0.74f then Use.Concrete
                        else Use.Vacant
                    lots.Add {Use=use';Seed=seed;Homes=homes';Size=size;High=high;Axis=u;Centre=c;Half=half}
                    do
                        let plain=homes'=0 && use'<>Use.Parking && use'<>Use.Kitchen
                        let code=if use'=Use.Natural then 1uy else byte(int use'*28+(if plain then 13 else seed%28))
                        let mutable lo,hi=Vector2 1e9f,Vector2 -1e9f
                        for s in [r.A0;r.A1] do for t in [r.B0;r.B1] do (let p=point s t in lo<-Vector2.Min(lo,p);hi<-Vector2.Max(hi,p))
                        for iz in max 0 (int(lo.Y/pace))..min (side-1) (int(hi.Y/pace)+2) do
                            for ix in max 0 (int(lo.X/pace))..min (side-1) (int(hi.X/pace)+2) do
                                let p=Vector2((float32 ix-0.5f)*pace,(float32 iz-0.5f)*pace)
                                let s,t=Vector2.Dot(p,u),Vector2.Dot(p,w)
                                if s>=r.A0 && s<r.A1 && t>=r.B0 && t<r.B1 then
                                    let c=cell p
                                    if c>=0 && broad[c]=own then
                                        let d=min (min (s-r.A0) (r.A1-s)) (min (t-r.B0) (r.B1-t))
                                        map[2*(iz*side+ix)]<-code
                                        bare[iz*side+ix]<-plain
                                        map[2*(iz*side+ix)+1]<-byte(min 255.f (d*1020.f+0.5f))
            let rec open' (r:Rect)=
                let a,b=r.A1-r.A0,r.B1-r.B0
                if a>0.05f && b>0.05f then
                    let k=dice ((r.A0+r.A1)*0.5f) ((r.B0+r.B1)*0.5f) 11
                    if (a*b>17.f || max a b>5.5f*min a b) && max a b>3.f then
                        let f=0.38f+0.24f*k
                        if a>b then open' {r with A1=r.A0+a*f};open' {r with A0=r.A0+a*f}
                        else open' {r with B1=r.B0+b*f};open' {r with B0=r.B0+b*f}
                    else settle r 0 0.f false
            /// A plot does not reach far beyond its house; the rest is let.
            let trim (r:Rect) (items:Item[])=
                let lo pick=items |> Array.fold(fun m i->min m (pick i)) infinityf
                let hi pick=items |> Array.fold(fun m i->max m (pick i)) -infinityf
                let x0,x1,y0,y1=lo _.X0,hi _.X1,lo _.Y0,hi _.Y1
                let size=hi _.Size
                let yard=if size>8.f then 1.15f else 0.40f+0.34f*dice ((x0+x1)*0.5f) ((y0+y1)*0.5f) 12
                let mutable r=r
                let mutable go=true
                while go do
                    let gaps=[|x0-r.A0;r.A1-x1;y0-r.B0;r.B1-y1|]
                    let k=Array.IndexOf(gaps,Array.max gaps)
                    if gaps[k]<yard+0.85f then go<-false
                    else
                        match k with
                        | 0->open' {r with A1=x0-yard};r<-{r with A0=x0-yard}
                        | 1->open' {r with A0=x1+yard};r<-{r with A1=x1+yard}
                        | 2->open' {r with B1=y0-yard};r<-{r with B0=y0-yard}
                        | _->open' {r with B0=y1+yard};r<-{r with B1=y1+yard}
                settle r items.Length size (items |> Array.exists _.High)
            let rec divide (r:Rect) (items:Item[]) depth=
                if items.Length=0 then open' r
                elif depth>14 || (items |> Array.sumBy(fun i->if i.Big then 1 else 0))<2 then trim r items
                else
                    let mutable best=0.f
                    let mutable where=struct(false,0.f)
                    for along in [true;false] do
                        let sorted=items |> Array.sortBy(fun i->if along then i.X0 else i.Y0)
                        let lo,hi=(if along then r.A0,r.A1 else r.B0,r.B1)
                        let mutable reach= -infinityf
                        for i in sorted do
                            let s,e=if along then i.X0,i.X1 else i.Y0,i.Y1
                            if reach> -1e9f && s-reach>0.015f then
                                let middle=(s+reach)*0.5f
                                let balance=min (middle-lo) (hi-middle)/max 0.01f (hi-lo)
                                // A long block is cut across first.
                                let score=min 1.f (s-reach)+0.8f*balance+0.5f*(hi-lo)/((r.A1-r.A0)+(r.B1-r.B0))
                                if score>best then best<-score;where<-struct(along,middle)
                            reach<-max reach e
                    if best=0.f then trim r items
                    else
                        let struct(along,v)=where
                        let low,high=items |> Array.partition(fun i->if along then i.X1<=v else i.Y1<=v)
                        if along then divide {r with A1=v} low (depth+1);divide {r with A0=v} high (depth+1)
                        else divide {r with B1=v} low (depth+1);divide {r with B0=v} high (depth+1)
            let items=
                [|for struct(ring,size,high) in homes[own] do
                    let mutable x0,x1,y0,y1=infinityf,-infinityf,infinityf,-infinityf
                    for p in ring do
                        let s,t=Vector2.Dot(p,u),Vector2.Dot(p,w)
                        x0<-min x0 s;x1<-max x1 s;y0<-min y0 t;y1<-max y1 t
                    yield {X0=x0;X1=x1;Y0=y0;Y1=y1;Big=size>0.42f;Size=size;High=high}|]
            let b=bounds[own]
            divide {A0=b[0]-0.7f;A1=b[1]+0.7f;B0=b[2]-0.7f;B1=b[3]+0.7f} items 0
    // Where the same surface goes on behind the line there is no line.
    for z in 2..side-3 do
        for x in 2..side-3 do
            let k=z*side+x
            if bare[k] && map[2*k+1]<255uy then
                let mutable same=true
                for dz in -2..2 do for dx in -2..2 do (if map[2*(k+dz*side+dx)]<>map[2*k] then same<-false)
                if same then map[2*k+1]<-255uy
    // Where the end of a block, and not a straight side, parts two surfaces, the border comes in
    // the steps of the grid it was found on. A wide average straightens it.
    let reach=4
    // Paths are narrower than the gap that was kept for them.
    for _ in 1..5 do
        let old=Array.copy map
        for z in 1..side-2 do
            for x in 1..side-2 do
                let k=z*side+x
                if old[2*k]=0uy then
                    let j=if old[2*k-2]>0uy then k-1 elif old[2*k+2]>0uy then k+1 elif old[2*(k-side)]>0uy then k-side else k+side
                    if old[2*j]>0uy then
                        map[2*k]<-old[2*j]
                        map[2*k+1]<-255uy
    let old=Array.copy map
    let codes=Array.zeroCreate<int> 256
    let around=[|for a in 0..7->(let v=float a*Math.PI/4. in int(Math.Round(3.*cos v)),int(Math.Round(3.*sin v)))|]
    for z in reach..side-1-reach do
        for x in reach..side-1-reach do
            let k=z*side+x
            let own=old[2*k]
            if own>0uy then
                let mutable edge=false
                for dx,dz in around do
                    let c=old[2*(k+dz*side+dx)]
                    if c<>own && c>0uy then edge<-true
                if edge then
                    // Straight sides know their distance already.
                    let mutable near=255uy
                    for dx,dz in around do near<-min near old[2*(k+dz*side+dx)+1]
                    let straight=min near old[2*k+1]
                    if straight>115uy then
                        let mutable mine,most,other,all=0,0,0uy,0
                        Array.Clear codes
                        for dz in -reach..reach do
                            for dx in -reach..reach do
                                let c=old[2*(k+dz*side+dx)]
                                if c>0uy then
                                    all<-all+1
                                    codes[int c]<-codes[int c]+1
                        mine<-codes[int own]
                        for c in 1..255 do if c<>int own && codes[c]>most then most<-codes[c];other<-byte c
                        let share=float32(max mine most)/float32(max 1 (mine+most))
                        if most>mine then map[2*k]<-other
                        map[2*k+1]<-byte(min 255.f ((share-0.5f)*float32(2*reach+1)*pace*1020.f+0.5f))
    lots.ToArray(),map

/// What a plot is used for, from the map that the ground is painted with.
let useAt (map:byte[]) (p:Vector2)=
    let x,z=Math.Clamp(int(p.X/pace)+1,0,side-1),Math.Clamp(int(p.Y/pace)+1,0,side-1)
    enum<Use>(int map[2*(z*side+x)]/28)
