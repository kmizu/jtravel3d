module Rail3D.Ridge

open System
open System.IO
open System.Numerics
open System.Threading.Tasks
open Raylib_cs
open Rail3D.Gpu
open Rail3D.Flora
open Rail3D.Paint

/// The country along a newly built line. The relief is the real one between both
/// stations, squeezed to 150 units; x follows the track, which lies at z=0.
let half=75.f
let bed=1.25f            // formation level
let rail=1.67f           // top of the rails
let private seaBed= -1.4f

let private white=Color(255uy,255uy,255uy,255uy)
let private sat (x:float32)=Math.Clamp(x,0.f,1.f)
let private smooth a b (x:float32)=let k=sat((x-a)/(b-a)) in k*k*(3.f-2.f*k)
let private mix (a:float32) (b:float32) t=a+(b-a)*t
let private hash (x:int) (y:int)=
    let mutable h=uint32 x*374761393u+uint32 y*668265263u
    h<-(h^^^(h>>>13))*1274126177u
    float32((h^^^(h>>>16))&&&0xffffffu)/16777215.f
let private noise (x:float32) (y:float32)=
    let i,j=floor x,floor y
    let u,v=x-i,y-j
    let u,v=u*u*(3.f-2.f*u),v*v*(3.f-2.f*v)
    let i,j=int i,int j
    mix (mix (hash i j) (hash (i+1) j) u) (mix (hash i (j+1)) (hash (i+1) (j+1)) u) v
let private fbm x y=
    let mutable n,a,p,q=0.f,0.5f,x,y
    for _ in 0..3 do
        n<-n+noise p q*a
        a<-a*0.5f
        let p',q'=1.6f*p-1.2f*q+17.3f,1.2f*p+1.6f*q+9.1f
        p<-p';q<-q'
    n/0.9375f

let private V3Normal (l:float32) (r:float32) (dx:float32) (b:float32) (f:float32) (dz:float32)=
    Vector3.Normalize(v3 (-(r-l)/dx) 1.f (-(f-b)/dz))

/// Height of the cutting above the formation, u units away from its foot.
let private bench (u:float32)=
    if u<=0.f then 0.f else
    let run=2.45f
    let n=floor(u/run)
    n*2.3f+min 2.3f ((u-n*run)*1.22f)

type Scape={
    Outer:ResizeArray<Vertex>
    Before:ResizeArray<Vertex>
    After:ResizeArray<Vertex>
    Track:ResizeArray<Vertex>
    Posts:ResizeArray<Vertex>
    Wires:ResizeArray<Vertex>
    Sheet:ResizeArray<Vertex>
    Shore:byte[]
    Woods:Spot[][][]          // chunk, species
    Doomed:Spot[][]           // species, sorted from the far end of the line
    Natural:float32->float32->float32
    Built:float32->float32->float32 }

let private span=270.f
let private chunk=30.f
let private chunks=8
let private coverSize=256
let private coverSpan=320.f

let survey (heights:byte[]) (a:float*float) (b:float*float)=
    let dx,dz=fst b-fst a,snd b-snd a
    // Resample the relief on an even grid, then round off what the squeeze made jagged.
    let cell=1.25f
    let nx,nz=433,241
    let x0,z0= -270.f,-200.f
    let raw px pz=
        let x=int((px-55040.)*0.5)
        let z=int((pz-23296.)*0.5)
        let h=if x>=0 && z>=0 && x<2432 && z<2560 then heights[z*2432+x] else 0uy
        if h=0uy then seaBed else 0.28f+sqrt(float32 h-1.f)*0.85f
    let mutable grid=Array.zeroCreate<float32>(nx*nz)
    Parallel.For(0,nz,fun j->
        for i in 0..nx-1 do
            let mutable sum=0.f
            for k in 0..15 do
                let x=float(x0+(float32 i+(float32(k%4)-1.5f)*0.25f)*cell)
                let z=float(z0+(float32 j+(float32(k/4)-1.5f)*0.25f)*cell)
                let v,w=x/150.+0.5,z/214.
                sum<-sum+raw (fst a+dx*v-dz*w) (snd a+dz*v+dx*w)
            grid[j*nx+i]<-sum/16.f) |> ignore
    for _ in 1..2 do
        let blur step limit=
            let next=Array.zeroCreate<float32> grid.Length
            for j in 0..nz-1 do
                for i in 0..nx-1 do
                    let k=j*nx+i
                    let at,n=(if step=1 then i,nx else j,nz)
                    let p=if at>0 then grid[k-step] else grid[k]
                    let q=if at<n-1 then grid[k+step] else grid[k]
                    next[k]<-0.25f*(p+q)+0.5f*grid[k]
            grid<-next
        blur 1 nx
        blur nx nz
    let relief=grid
    let spline (x:float32) (z:float32)=
        let fx,fz=Math.Clamp((x-x0)/cell,1.f,float32 nx-3.01f),Math.Clamp((z-z0)/cell,1.f,float32 nz-3.01f)
        let i,j=int fx,int fz
        let w (t:float32)=
            let s=1.f-t
            struct(s*s*s/6.f,(4.f-6.f*t*t+3.f*t*t*t)/6.f,(4.f-6.f*s*s+3.f*s*s*s)/6.f,t*t*t/6.f)
        let struct(a0,a1,a2,a3)=w(fx-float32 i)
        let struct(b0,b1,b2,b3)=w(fz-float32 j)
        let row k=
            let o=(j+k)*nx+i
            a0*relief[o-1]+a1*relief[o]+a2*relief[o+1]+a3*relief[o+2]
        b0*row -1+b1*row 0+b2*row 1+b3*row 2
    // Spurs and gullies grow with the height of the mountain.
    let hills x z=
        let h=spline x z
        if h<0.25f then h else
        let k=smooth 0.4f 4.5f h
        let ridge=1.f-abs(2.f*noise (x*0.085f+3.f) (z*0.085f-7.f)-1.f)
        let gully=1.f-abs(2.f*noise (x*0.21f-31.f) (z*0.21f+5.f)-1.f)
        h+k*((ridge-0.55f)*(1.1f+h*0.30f)+(gully-0.55f)*(0.55f+h*0.09f)+(fbm (x*0.55f) (z*0.55f)-0.5f)*0.9f)
    let natural x z=
        let h=hills x z
        // The near side stays low, the camera travels there.
        let h=if z>0.f then min h (mix (1.55f+0.05f*z+0.35f*fbm (x*0.12f) (z*0.12f)) h (smooth 26.f 48.f z)) else h
        min h (if z>1.2f then 60.f else 1.62f+(1.2f-z)*(0.46f+0.16f*fbm (x*0.09f) 3.f))
    let wet x=natural x 0.f<0.12f
    let built x z=
        let h=natural x z
        let u=abs z
        if u>=14.f then h
        elif wet x then min h 0.8f
        else
        let low=bed-max 0.f (u-1.7f)*0.66f
        let high=bed+bench(u-1.75f)
        mix (Math.Clamp(h,low,high)) h (smooth 11.5f 14.f u)
    let lines (fine:(float32*float32)[]) limit=
        // Spacing grows away from the track.
        let r=ResizeArray [fst fine[0]]
        while r[r.Count-1]<limit do
            let at=r[r.Count-1]
            let step=fine |> Array.fold(fun s (from,d)->if at>=from then d else s) 0.7f
            r.Add(min limit (at+step))
        r.ToArray()
    let mirrored (a:float32[])=Array.append (a |> Array.skip 1 |> Array.rev |> Array.map(fun x-> -x)) a
    let xs=lines [|0.f,0.75f;92.f,1.6f;130.f,4.f;180.f,8.f|] span |> mirrored
    let patch (zs:float32[]) (h:float32->float32->float32) cutting (into:Draft)=
        let w=xs.Length
        let all=Array.zeroCreate<float32>(w*zs.Length)
        Parallel.For(0,zs.Length,fun j->for i in 0..w-1 do all[j*w+i]<-h xs[i] zs[j]) |> ignore
        let at i j=all[j*w+i]
        let e=0.35f
        let vertex=
            Array.Parallel.init all.Length (fun k->
                let i,j=k%w,k/w
                let x,z=xs[i],zs[j]
                let y=all[k]
                let n=
                    if j>0 && j<zs.Length-1 && i>0 && i<w-1 then
                        V3Normal (at (i-1) j) (at (i+1) j) (xs[i+1]-xs[i-1]) (at i (j-1)) (at i (j+1)) (zs[j+1]-zs[j-1])
                    else V3Normal (h (x-e) z) (h (x+e) z) (2.f*e) (h x (z-e)) (h x (z+e)) (2.f*e)
                // Level ground away from the track goes back to the farmers.
                let cut=if cutting then smooth 0.10f 0.35f (natural x z-y)*(1.f-smooth 0.94f 0.985f n.Y*smooth 2.6f 3.8f (abs z)) else 0.f
                let fields=(1.f-smooth 0.10f 0.24f (1.f-n.Y))*smooth 0.35f 0.6f y*(1.f-smooth 2.6f 3.6f y)*(if z>2.4f then 1.f else 0.f)
                let wood=smooth 1.4f 2.4f y*smooth 0.32f 0.46f (fbm (x*0.07f+40.f) (z*0.07f))*(1.f-fields)
                let b (v:float32)=byte(255.f*sat v)
                let along=if z=0.f then 0.f else abs z*1.55f
                struct(v3 x y z,n,Color(b cut,b fields,b wood,128uy),v2 x along))
        for j in 1..zs.Length-1 do
            for i in 1..w-1 do
                let put k=let struct(p,n,c,u)=vertex[k] in into.Put(p,n,17,c,u)
                let a,b,c,d=(j-1)*w+i-1,(j-1)*w+i,j*w+i,j*w+i-1
                // Split along the shorter diagonal, which keeps ridges sharp.
                if abs(all[a]-all[c])<abs(all[b]-all[d]) then (put a;put c;put b;put a;put d;put c)
                else (put a;put d;put b;put b;put d;put c)
    let near=[|for i in 0..int(30.f/0.42f) -> min 14.f (-16.f+float32 i*0.42f)|] |> Array.distinct
    let outer,before,after=Draft(),Draft(),Draft()
    patch near natural false before
    patch near built true after
    patch (lines [|16.f,0.75f;60.f,1.6f;95.f,4.f|] 190.f |> Array.map(fun z-> -z) |> Array.rev) natural false outer
    patch (lines [|14.f,0.9f;40.f,3.f|] 100.f) natural false outer
    // The line itself ------------------------------------------------------------
    let d=after
    let wires=Draft()
    let track,posts=Draft(),Draft()
    let concrete=hex 0xb4b0a6
    let steel=hex 0x8f989c
    let from,till= -(half+16.f),half+16.f
    let step=1.5f
    let count=int((till-from)/step)
    let xAt i=from+float32 i*step
    let block x0 x1 y0 y1 zc w code col=
        d.Box(v3 ((x0+x1)*0.5f) y0 zc,Vector2.UnitX,x1-x0,y1-y0,w,code,col,-1)
    for i in 0..count-1 do
        let x,x'=xAt i,xAt(i+1)
        let bridge=wet x || wet x'
        if bridge then
            block x x' 1.06f 1.44f 0.f 1.7f 2 concrete
            block x x' 1.34f 1.50f 0.f 2.7f 2 (dim concrete 1.03f)
            for s in [-1.f;1.f] do
                block x x' 1.50f 1.83f (s*1.30f) 0.09f 2 (hex 0xc9c5ba)
        else
            for s in [-1.f;1.f] do block x x' 1.12f 1.62f (s*1.36f) 0.14f 2 concrete
            d.Quad(v3 x 1.27f -1.3f,v3 x 1.27f 1.3f,v3 x' 1.27f 1.3f,v3 x' 1.27f -1.3f,18,white)
        // Ballast shoulders, sleepers, rails.
        let quad z0 y0 z1 y1=d.Quad(v3 x y0 z0,v3 x y1 z1,v3 x' y1 z1,v3 x' y0 z0,18,white)
        quad -1.22f 1.36f -0.88f 1.56f
        quad -0.88f 1.56f 0.88f 1.56f
        quad 0.88f 1.56f 1.22f 1.36f
        for n in 0..7 do
            let q=x+0.1875f*(float32 n+0.5f)
            track.Box(v3 q 1.55f 0.f,Vector2.UnitX,0.085f,0.05f,1.10f,2,hex 0xa8a297,-1)
        for s in [-1.f;1.f] do
            track.Box(v3 ((x+x')*0.5f) 1.59f (s*0.348f),Vector2.UnitX,x'-x,0.065f,0.05f,2,hex 0x6b4a36,-1)
            track.Box(v3 ((x+x')*0.5f) 1.655f (s*0.348f),Vector2.UnitX,x'-x,rail-1.655f,0.058f,16,hex 0xd8dcde,-1)
        if bridge && i%4=2 then
            block (x-0.42f) (x+0.42f) (seaBed-0.4f) 1.08f 0.f 1.15f 2 (hex 0xa8a499)
            block (x-0.62f) (x+0.62f) 0.86f 1.08f 0.f 1.75f 2 concrete
            block (x-0.75f) (x+0.75f) (seaBed-0.4f) -0.05f 0.f 1.9f 2 (hex 0x8f8b80)
        if i%3=0 then
            // Masts, brackets and the overhead line.
            let foot=if bridge then 1.5f else 1.24f
            let p=v3 x foot -1.62f
            let d=posts
            d.Prism(p,0.055f,0.045f,4.35f-foot,8,16,steel,true)
            d.Box(p,Vector2.UnitX,0.24f,0.12f,0.24f,2,concrete,-1)
            let tip=v3 x 3.28f 0.12f
            d.Beam(v3 x 3.92f -1.6f,v3 x 3.80f -0.02f,0.03f,0.03f,16,steel)
            d.Beam(v3 x 3.30f -1.6f,v3 x 3.80f -0.02f,0.03f,0.03f,16,steel)
            d.Beam(v3 x 3.42f -1.0f,tip,0.022f,0.022f,16,steel)
            d.Prism(v3 x 3.86f -1.36f,0.05f,0.05f,0.12f,7,10,hex 0xe9ece8,true)
            if i+3<=count then
                let far=xAt(i+3)
                let wire a b w=wires.Beam(a,b,w,w,2,hex 0x3a3532)
                let sag t=3.80f-0.27f*4.f*t*(1.f-t)
                for n in 0..5 do
                    let t,t'=float32 n/6.f,float32(n+1)/6.f
                    let q,q'=mix x far t,mix x far t'
                    wire (v3 q (sag t) -0.02f) (v3 q' (sag t') -0.02f) 0.016f
                    wire (v3 q 3.24f 0.f) (v3 q' 3.24f 0.f) 0.018f
                    if n>0 then wire (v3 q (sag t) -0.02f) (v3 q 3.24f 0.f) 0.010f
    // Cable-stayed spans where the line leaves the shore for long enough.
    let mutable i=0
    while i<count do
        if wet(xAt i) then
            let mutable j=i
            while j<count && wet(xAt j) do j<-j+1
            let a,b=xAt i,xAt j
            let n=int((b-a)/26.f)
            for k in 0..n-1 do
                let x=a+(b-a)*(float32 k+0.5f)/float32 n
                let ivory=hex 0xe4ddcd
                for s in [-1.f;1.f] do
                    let foot,head=v3 x (seaBed-0.4f) (s*1.85f),v3 x 8.3f (s*0.55f)
                    d.Beam(foot,head,0.42f,0.34f,2,ivory)
                    for m in 1..7 do
                        for e in [-1.f;1.f] do
                            d.Beam(v3 x (8.0f-0.42f*float32 m) (s*(0.60f+0.05f*float32 m)),v3 (x+e*1.62f*float32 m) 1.82f (s*1.30f),0.030f,0.030f,10,hex 0xeef0ee)
                d.Box(v3 x 0.62f 0.f,Vector2.UnitX,0.42f,0.42f,3.1f,2,ivory,-1)
                d.Box(v3 x 7.75f 0.f,Vector2.UnitX,0.40f,0.55f,1.5f,2,ivory,-1)
            i<-j
        else i<-i+1
    // Road and houses on the near side ------------------------------------------
    let d=outer
    let ground x z=natural x z
    for i in 0..259 do
        let x,x'= -110.f+float32 i*0.85f,-110.f+float32(i+1)*0.85f
        let mid x=16.6f+0.9f*sin(x*0.05f)
        if ground x (mid x)>0.3f && ground x' (mid x')>0.3f then
            let w=0.62f
            let k=Vector4(1000.f,0.44f,0.f,0.f)
            let p x s=let z=mid x+s*w in v3 x (max (ground x z) (ground x (mid x))+0.05f) z
            d.Quad(p x -1.f,p x 1.f,p x' 1.f,p x' -1.f,6,Color(60,8,90,255),v2 -1.f (x*0.7f+400.f),v2 1.f (x*0.7f+400.f),v2 1.f (x'*0.7f+400.f),v2 -1.f (x'*0.7f+400.f),k)
    let roofs=[|0x3f4346;0x4a4d50;0x34373b;0x5a3a2c;0x474b4e|]
    let walls=[|0xd9d2c1;0xcfc6b4;0xe4dfd2;0xb8ab95;0xc4bfb4|]
    let house x z=
        let r k=hash (int(x*31.f)+k) (int(z*37.f)-k)
        let y=ground x z-0.05f
        let l,w,h=2.3f+r 1*0.9f,1.7f+r 2*0.4f,(if r 3>0.35f then 1.25f else 0.72f)
        let turn=(r 4-0.5f)*0.5f+(if r 9>0.6f then MathF.PI*0.5f else 0.f)
        let c,s=cos turn,sin turn
        let at a b up=v3 (x+c*a-s*b) (y+up) (z+s*a+c*b)
        let roof=withSeed (hex roofs[int(r 5*4.99f)]) (r 6)
        let wall=withSeed (hex walls[int(r 7*4.99f)]) (r 8)
        let l2,w2=l*0.5f,w*0.5f
        let side (a0,b0) (a1,b1) len=
            d.Quad(at a0 b0 0.f,at a1 b1 0.f,at a1 b1 h,at a0 b0 h,3,wall,v2 0.f 0.f,v2 len 0.f,v2 len h,v2 0.f h,Vector4(len,h,r 10,0.f))
        side (-l2,w2) (l2,w2) l
        side (l2,w2) (l2,-w2) w
        side (l2,-w2) (-l2,-w2) l
        side (-l2,-w2) (-l2,w2) w
        let e,rise=0.16f,w*0.27f
        let slope=sqrt(w2*w2+rise*rise)*1.2f
        for q in [-1.f;1.f] do
            let y0=h-e*rise/w2
            d.Quad(at (-l2-e) (q*(w2+e)) y0,at (l2+e) (q*(w2+e)) y0,at (l2+e) 0.f (h+rise),at (-l2-e) 0.f (h+rise),4,roof,v2 0.f slope,v2 l slope,v2 l 0.f,v2 0.f 0.f,Vector4.Zero)
            d.Tri(at (q*l2) -w2 h,at (q*l2) w2 h,at (q*l2) 0.f (h+rise-0.02f),2,wall,Vector2.Zero,Vector2.Zero,Vector2.Zero)
        d.Beam(at (-l2-e) 0.f (h+rise+0.02f),at (l2+e) 0.f (h+rise+0.02f),0.09f,0.07f,4,dim roof 0.8f)
    let homes=ResizeArray<Vector2>()
    for i in 0..63 do
        let x= -104.f+float32 i*3.35f+hash i 5*1.2f
        if fbm (x*0.06f+9.f) 2.f>0.44f then
            for k in 0..2 do
                let z=18.9f+float32 k*3.3f+hash i (k+20)*1.1f+0.9f*sin(x*0.05f)
                if ground x z>0.45f && hash (i+7) (k*3)>0.25f then
                    house x z
                    homes.Add(v2 x z)
    // Woods -------------------------------------------------------------------------
    let woods=Array.init chunks (fun _->Array.init 7 (fun _->ResizeArray<Spot>()))
    let doomed=Array.init 7 (fun _->ResizeArray<Spot>())
    let greens=[|0x39452a;0x323e25;0x434b2d;0x2e3a26;0x4a5030;0x36432c|]
    let plant x z spacing=
        let i,j=int(x*17.f),int(z*17.f)
        let y=natural x z
        let slope=abs(natural (x+0.5f) z-natural (x-0.5f) z)+abs(natural x (z+0.5f)-natural x (z-0.5f))
        if y>0.42f && slope<4.2f then
            let r k=hash (i+k*13) (j-k*7)
            let grove=fbm (x*0.07f+40.f) (z*0.07f)
            let field=z>2.4f && slope<0.35f && y<3.f
            let keep=if field then 0.012f else mix 0.12f 0.98f (smooth 0.30f 0.44f grove)*(if y<1.4f then 0.35f else 1.f)
            let clear=(z>14.5f && z<18.6f) || homes.Exists(fun h->Vector2.DistanceSquared(h,v2 x z)<4.4f)
            if r 1<keep && not clear then
                let kind=
                    if field then 1
                    elif fbm (x*0.045f+7.f) (z*0.045f-3.f)>0.52f then (if r 2>0.12f then 2 else 0)
                    elif y<1.6f && r 2>0.7f then 3
                    else (if r 2>0.18f then 0 else 2)
                let size=spacing*(1.0f+0.42f*r 3)*(if kind=2 then 1.12f else 1.f)
                let tint=dim (hex greens[int(r 4*5.99f)]) (0.84f+0.30f*r 5)
                let spot=Spot(v3 x (y-0.06f*size) z,size,r 6*6.28f,r 7,tint)
                if abs z<14.f && not(wet x) && natural x z-built x z>0.08f || abs z<2.3f then doomed[kind].Add spot
                else
                    let part=woods[Math.Clamp(int((x+chunk*float32 chunks/2.f)/chunk),0,chunks-1)]
                    part[kind].Add spot
    let rec rows z=
        if z> -88.f then
            let spacing=if z> -34.f then 1.02f elif z> -56.f then 1.35f else 1.8f
            for i in 0..int(236.f/spacing) do
                let k=int(z*53.f)
                plant (-118.f+(float32 i+0.8f*hash i k)*spacing) (z+(hash k i-0.5f)*0.8f*spacing) (0.86f+0.24f*spacing)
            rows(z-spacing)
    rows -1.f
    for j in 0..34 do
        for i in 0..230 do
            plant (-118.f+(float32 i+0.8f*hash i (j+900))*1.02f) (2.6f+(float32 j+0.7f*hash (j+31) i)*1.02f) 1.05f
    // Distance to the shore steers the waves -----------------------------------------
    let n=coverSize
    let k=coverSpan/float32 n
    let far=Array.init (n*n) (fun q->
        let x,z=(float32(q%n)+0.5f)*k-coverSpan*0.5f,(float32(q/n)+0.5f)*k-coverSpan*0.62f
        if (if abs z<14.f then built x z else natural x z)< -0.23f then 99.f else 0.f)
    let relax q o w=if q+o>=0 && q+o<n*n then far[q]<-min far[q] (far[q+o]+w*k)
    for q in 0..n*n-1 do (relax q -1 1.f;relax q -n 1.f;relax q (-n-1) 1.414f;relax q (-n+1) 1.414f)
    for q in n*n-1.. -1..0 do (relax q 1 1.f;relax q n 1.f;relax q (n+1) 1.414f;relax q (n-1) 1.414f)
    let shore=Array.zeroCreate<byte>(n*n*4)
    for q in 0..n*n-1 do shore[q*4+3]<-byte(255.f*sat(far[q]/13.f))
    let sheet=Draft()
    for i in 0..26 do
        for j in 0..18 do
            let x,z= -270.f+float32 i*20.f,-250.f+float32 j*20.f
            sheet.Quad(v3 x -0.23f z,v3 x -0.23f (z+20.f),v3 (x+20.f) -0.23f (z+20.f),v3 (x+20.f) -0.23f z,0,white)
    {Outer=outer.Data;Before=before.Data;After=after.Data;Track=track.Data;Posts=posts.Data;Wires=wires.Data;Sheet=sheet.Data;Shore=shore
     Woods=woods |> Array.map Scene.varied
     Doomed=doomed |> Scene.varied |> Array.map(fun s->s |> Array.sortBy(fun t-> -t.P.X))
     Natural=natural;Built=built}

type private Loaded={Batches:Batch[];Cover:uint32;Near:Crowd[][];Far:Crowd[][];LostNear:Crowd[];LostFar:Crowd[];Scape:Scape}

type Country(painter:Painter)=
    let heights=lazy(File.ReadAllBytes "maps/fourth-height.bin")
    let mutable key=ValueNone
    let mutable work:Task<Scape>=null
    let mutable live:Loaded voption=ValueNone
    let drop()=
        match live with
        | ValueSome l->
            for b in l.Batches do free b
            Rlgl.UnloadTexture l.Cover
            for c in Array.concat [Array.concat l.Near;Array.concat l.Far;l.LostNear;l.LostFar] do disperse c
            live<-ValueNone
        | _->()
    let plain batch={piece batch Matrix4x4.Identity with Ghost=false}
    member _.Prepare(a:float*float,b:float*float)=
        if key<>ValueSome(struct(a,b)) then
            key<-ValueSome(struct(a,b))
            drop()
            work<-Task.Run(fun ()->survey heights.Value a b)
    /// Draws everything except the machine and the train. Front is the x reached by the works.
    member this.Draw(a,b,front:float32,focus:Vector3,eye:Vector3,clock:float32,casters,train:(Batch*Matrix4x4) list)=
        this.Prepare(a,b)
        if live.IsNone then
            let s=work.Result
            let woods=painter.Stock.Woods
            let grow pick (spots:Spot[][])=Array.map2 (fun w s->crowd (pick w) s) woods spots
            live<-ValueSome {
                Batches=[|upload s.Outer;upload s.Before;upload s.After;upload s.Sheet;upload s.Wires;upload s.Track;upload s.Posts|]
                Cover=dataTexture 4 coverSize s.Shore
                Near=s.Woods |> Array.map(grow (fun w->w.Near));Far=s.Woods |> Array.map(grow (fun w->w.Far))
                LostNear=grow (fun w->w.Near) s.Doomed;LostFar=grow (fun w->w.Far) s.Doomed;Scape=s}
        let l=live.Value
        let standing=l.Scape.Doomed |> Array.map(fun s->
            let mutable n=0
            while n<s.Length && s[n].P.X>front+0.4f do n<-n+1
            n)
        let middle i=(float32 i+0.5f)*chunk-chunk*float32 chunks*0.5f
        let pick reach (near:bool)=
            [|for i in 0..chunks-1 do
                let d=abs(middle i-focus.X)
                if d<reach then
                    for c in (if near && abs(middle i-eye.X)<66.f then l.Near[i] else l.Far[i]) do yield c,c.Number
              for k in 0..standing.Length-1 do yield (if near then l.LostNear[k] else l.LostFar[k]),standing[k]|]
        let pieces=
            [yield plain l.Batches[0]
             if front<half+15.f then yield {plain l.Batches[1] with Slice=Vector4(1.f,0.f,front,1.f)}
             // Bed, sleepers and rails, then masts and wires: each gang follows the last.
             let done' behind=if front<half+15.f then Vector4(-1.f,0.f,behind-front,1.f) else Vector4.Zero
             yield {plain l.Batches[2] with Slice=done' 0.f}
             yield {plain l.Batches[5] with Slice=done' 6.5f}
             yield {plain l.Batches[6] with Slice=done' 13.f}
             yield {plain l.Batches[4] with Slice=done' 17.f;Casts=false}
             for batch,m in train do yield {piece batch m with Ghost=false}]
        painter.SetTraffic [||]
        painter.City({nothing with
                        Focus=focus;Shadow=44.f;Clock=clock;Pieces=pieces;Casters=casters
                        Air={Light.day with Haze=0.0052f}
                        Diorama=Some {Sheet=l.Batches[3];Cover=l.Cover;CoverMap=Vector3(1.f/coverSpan,0.5f,0.62f);Metre=4.2f
                                      Trees=pick 130.f true;Shade=pick 75.f false;Things=[||]}},0,true)
    /// The raw face at the head of the works.
    member _.Face(front:float32,draw:Vector3->Vector3->Vector3->Color->unit)=
        match live with
        | ValueSome l->
            let s=l.Scape
            for i in 0..69 do
                let z,z'= -14.f+float32 i*0.4f,-14.f+float32(i+1)*0.4f
                let a,b,c,d=v3 front (s.Built front z) z,v3 front (s.Built front z') z',v3 front (s.Natural front z') z',v3 front (s.Natural front z) z
                if abs(a.Y-d.Y)+abs(b.Y-c.Y)>0.02f then
                    let tint=dim (hex 0x7d6750) (0.62f+0.45f*noise (z*1.7f) (front*0.8f))
                    draw a b c tint
                    draw a c d tint
        | _->()
    interface IDisposable with
        member _.Dispose()=drop()
