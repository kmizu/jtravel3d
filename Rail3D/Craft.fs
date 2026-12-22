module Rail3D.Craft

open System
open System.Numerics
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Flora

type private V=Vector3
let private tau=2.f*MathF.PI

// The ferry and the airliner of the long crossings. They stay in the middle of the
// picture for a whole trip, so they are lofted instead of being put together from boxes.
// Bow and nose point along +x.

let private flat,enamel,glass,lamp,steel=2,10,9,11,16
let private white,cream',navy,keel,teal,sun=hex 0xd9d7cf,hex 0xe9e2cf,hex 0x24476b,hex 0xb8402c,hex 0x1f8078,hex 0xe4572e

/// A curved sheet through f(u,v); normals follow from the neighbouring points.
let private sheet (d:Draft) nu nv code (col:Color) flip (f:float32->float32->V)=
    let p=Array2D.init (nu+1) (nv+1) (fun i j->f (float32 i/float32 nu) (float32 j/float32 nv))
    let n=Array2D.init (nu+1) (nv+1) (fun i j->
        // Look a little beyond a pole, where one direction has no length.
        let mutable r=V.Zero
        let mutable k=1
        while r.LengthSquared()<1e-14f && k<4 do
            let a=p[min nu (i+k),j]-p[max 0 (i-k),j]
            let at=if i=0 then min nu k elif i=nu then max 0 (nu-k) else i
            let b=p[at,min nv (j+1)]-p[at,max 0 (j-1)]
            r<-V.Cross(a,b)
            k<-k+1
        let r=if r.LengthSquared()<1e-14f then V.UnitY else V.Normalize r
        if flip then -r else r)
    let put i j=d.Put(p[i,j],n[i,j],code,col,Vector2.Zero)
    for i in 0..nu-1 do
        for j in 0..nv-1 do
            if flip then
                put i j;put i (j+1);put (i+1) (j+1)
                put i j;put (i+1) (j+1);put (i+1) j
            else
                put i j;put (i+1) (j+1);put i (j+1)
                put i j;put (i+1) j;put (i+1) (j+1)

/// A body of revolution along x; r and y give its radius and centre line.
let private tube d n sides code col (x0:float32) x1 (z:float32) (r:float32->float32) (y:float32->float32)=
    sheet d n sides code col true (fun u v->
        let a=v*tau
        V(x0+(x1-x0)*u,y u+r u*sin a,z+r u*cos a))

/// An upright block with rounded corners, optionally smaller at the top and raked in front.
let private block (d:Draft) x0 x1 half y0 y1 r code col (rake:float32)=
    let n=6
    let ring=
        [|for q in 0..3 do
            for i in 0..n do
                let a=(float32 q+float32 i/float32 n)*MathF.PI*0.5f
                let sx,sz=(if q=0 || q=3 then 1.f else -1.f),(if q<2 then 1.f else -1.f)
                let cx=if sx>0.f then x1-r else x0+r
                yield struct(V(cx+r*cos a,0.f,sz*(half-r)+r*sin a),V(cos a,0.f,sin a))|]
    let m=ring.Length
    let at i y=
        let struct(p,_)=ring[i%m]
        let back=if p.X>x1-r-1e-4f then rake*(y-y0) else 0.f
        V(p.X-back,y,p.Z)
    let normal i=let struct(_,n)=ring[i%m] in n
    let put p n=d.Put(p,n,code,col,Vector2.Zero)
    let mid y=V((x0+x1)*0.5f,y,0.f)
    for i in 0..m-1 do
        let a,b=normal i,normal(i+1)
        put (at i y0) a;put (at i y1) a;put (at (i+1) y1) b
        put (at i y0) a;put (at (i+1) y1) b;put (at (i+1) y0) b
        put (mid y1) V.UnitY;put (at (i+1) y1) V.UnitY;put (at i y1) V.UnitY
        put (mid y0) -V.UnitY;put (at i y0) -V.UnitY;put (at (i+1) y0) -V.UnitY

let private pane (d:Draft) (x:float32) y z w h=
    let s=float32(sign z)
    let c dx dy=V(x+dx*w*0.5f,y+dy*h*0.5f,z)
    let put p=d.Put(p,V(0.f,0.f,s),glass,white,Vector2.Zero)
    for p in [c -1.f -1.f;c 1.f -1.f;c 1.f 1.f;c -1.f -1.f;c 1.f 1.f;c -1.f 1.f] do put p

let private rail (d:Draft) (pts:V[]) high=
    for i in 1..pts.Length-1 do
        let a,b=pts[i-1],pts[i]
        for h in [high;high*0.55f] do d.Beam(a+V.UnitY*h,b+V.UnitY*h,0.009f,0.009f,flat,white)
        let n=max 1 (int(V.Distance(a,b)/0.13f))
        for k in 0..n do
            let p=V.Lerp(a,b,float32 k/float32 n)
            d.Beam(p,p+V.UnitY*high,0.009f,0.009f,flat,white)

let ferry()=
    let d=Draft()
    d.Loose()
    // Hull. t runs from keel to deck.
    let stern= -1.62f
    let stem t=1.36f+0.36f*t
    let ahead x t=Math.Clamp((x-0.25f)/(stem t-0.25f),0.f,1.f)
    let deck s=0.76f+0.17f*s*s
    let hull t0 t1 side u v=
        let t=t0+(t1-t0)*v
        let x=stern+(stem t-stern)*u
        let s=ahead x t
        let aft=Math.Clamp((-1.05f-x)/0.57f,0.f,1.f)
        let half=0.565f*(1.f-MathF.Pow(s,2.3f+0.9f*t))*(0.70f+0.30f*MathF.Sqrt t)*(1.f-0.16f*aft*aft)
        V(x,0.05f+(deck s-0.05f)*t,side*half)
    for side in [-1.f;1.f] do
        for t0,t1,col in [0.f,0.52f,keel;0.52f,0.565f,white;0.565f,0.93f,navy;0.93f,1.f,white] do
            sheet d 40 4 enamel col (side<0.f) (hull t0 t1 side)
    // Transom with the car ramp.
    for t0,t1,col in [0.f,0.52f,keel;0.52f,0.565f,white;0.565f,0.93f,navy;0.93f,1.f,white] do
        let a,b,c,e=hull t0 t1 1.f 0.f 0.f,hull t0 t1 1.f 0.f 1.f,hull t0 t1 -1.f 0.f 1.f,hull t0 t1 -1.f 0.f 0.f
        d.Quad(e,a,b,c,enamel,col)
    d.Quad(V(stern-0.012f,0.46f,-0.27f),V(stern-0.012f,0.46f,0.27f),V(stern-0.012f,0.71f,0.27f),V(stern-0.012f,0.71f,-0.27f),flat,hex 0xb9bdbb)
    for z in [-0.18f;-0.06f;0.06f;0.18f] do d.Beam(V(stern-0.02f,0.46f,z),V(stern-0.02f,0.71f,z),0.012f,0.012f,flat,hex 0x8d9391)
    // Deck inside a low bulwark.
    let floor=hex 0x4e7565
    sheet d 40 2 flat floor false (fun u v->
        let a=hull 0.94f 1.f 1.f u 0.f
        V(a.X,a.Y,a.Z*(1.f-2.f*v)*0.985f))
    for side in [-1.f;1.f] do
        sheet d 40 1 flat white (side>0.f) (fun u v->let p=hull 0.94f 1.f side u v in V(p.X-0.012f*u,p.Y,p.Z*0.965f))
    // Two decks of cabins under overhanging promenades.
    block d -1.26f 0.86f 0.475f 0.72f 1.00f 0.10f enamel white 0.25f
    block d -1.42f 0.90f 0.535f 1.00f 1.03f 0.12f flat (hex 0xc3bfb3) 0.f
    block d -0.98f 0.62f 0.40f 1.03f 1.29f 0.10f enamel white 0.30f
    block d -1.10f 0.66f 0.475f 1.29f 1.32f 0.12f flat (hex 0xc3bfb3) 0.f
    for side in [-1.f;1.f] do
        for i in 0..12 do
            pane d (-1.10f+float32 i*0.143f) 0.885f (side*0.477f) 0.098f 0.105f
        for i in 0..8 do
            pane d (-0.83f+float32 i*0.150f) 1.175f (side*0.402f) 0.112f 0.120f
        // A teal ribbon along the lower deck, as on the timetable.
        d.Beam(V(-1.18f,0.785f,side*0.478f),V(0.74f,0.785f,side*0.478f),0.006f,0.030f,enamel,teal)
        rail d [|V(-1.40f,1.03f,side*0.515f);V(0.80f,1.03f,side*0.515f)|] 0.10f
        rail d [|V(-1.08f,1.32f,side*0.455f);V(0.10f,1.32f,side*0.455f)|] 0.09f
        // Lifeboats under their davits.
        for x in [-0.72f;-0.18f] do
            tube d 14 14 enamel sun (x-0.19f) (x+0.19f) (side*0.485f) (fun u->0.066f*MathF.Pow(max 0.f (1.f-MathF.Pow(abs(2.f*u-1.f),2.6f)),0.5f)) (fun _->1.415f)
            d.Beam(V(x-0.17f,1.427f,side*0.550f),V(x+0.17f,1.427f,side*0.550f),0.006f,0.016f,flat,white)
            for e in [-0.13f;0.13f] do
                d.Beam(V(x+e,1.32f,side*0.42f),V(x+e,1.55f,side*0.43f),0.016f,0.016f,flat,white)
                d.Beam(V(x+e,1.55f,side*0.43f),V(x+e,1.54f,side*0.49f),0.016f,0.016f,flat,white)
        // Portholes in the hull.
        for i in 0..9 do
            let x= -1.05f+float32 i*0.19f
            let q=hull 0.80f 0.80f side ((x-stern)/(stem 0.8f-stern)) 0.f
            let z=q.Z+side*0.004f
            for k in 0..9 do
                let a k=let a=float32 k*tau/10.f in V(q.X+0.028f*cos a,q.Y+0.028f*sin a,z)
                for p in [V(q.X,q.Y,z);a k;a(k+1)] do d.Put(p,V(0.f,0.f,side),glass,white,Vector2.Zero)
    rail d [|V(-1.40f,1.03f,-0.515f);V(-1.40f,1.03f,0.515f)|] 0.10f
    rail d [|V(-1.08f,1.32f,-0.455f);V(-1.08f,1.32f,0.455f)|] 0.09f
    // Bridge, with windows all around and wings to both sides.
    block d 0.12f 0.60f 0.345f 1.32f 1.555f 0.07f enamel white 0.10f
    d.Beam(V(0.36f,1.335f,-0.53f),V(0.36f,1.335f,0.53f),0.20f,0.03f,flat,white)
    for side in [-1.f;1.f] do
        d.Beam(V(0.36f,1.385f,side*0.525f),V(0.36f,1.385f,side*0.535f),0.20f,0.10f,enamel,white)
        for i in 0..2 do pane d (0.235f+float32 i*0.125f) 1.465f (side*0.348f) 0.105f 0.095f
    for i in 0..4 do
        let z=(float32 i-2.f)*0.125f
        let x y=0.603f-0.10f*(y-1.32f)
        let put y z=d.Put(V(x y,y,z),V(0.99f,0.12f,0.f),glass,white,Vector2.Zero)
        put 1.415f (z-0.054f);put 1.515f (z-0.054f);put 1.515f (z+0.054f)
        put 1.415f (z-0.054f);put 1.515f (z+0.054f);put 1.415f (z+0.054f)
    block d 0.08f 0.64f 0.385f 1.555f 1.585f 0.08f enamel sun 0.f
    // Mast with radar and lights.
    d.Beam(V(0.27f,1.58f,0.f),V(0.23f,2.02f,0.f),0.030f,0.030f,flat,white)
    d.Beam(V(0.25f,1.82f,-0.17f),V(0.25f,1.82f,0.17f),0.016f,0.016f,flat,white)
    d.Beam(V(0.31f,1.70f,-0.12f),V(0.31f,1.70f,0.12f),0.030f,0.034f,flat,hex 0xd9dcd8)
    d.Box(V(0.23f,2.02f,0.f),Vector2.UnitX,0.030f,0.035f,0.030f,lamp,hex 0xffe2a0,-1)
    // Funnel: oval, raked, with a sun on either side.
    let funnel y0 y1 col code=
        sheet d 4 28 code col true (fun u v->
            let a=v*tau
            let y=y0+(y1-y0)*u
            let k=1.f-0.10f*(y-1.32f)/0.52f
            V(-0.56f-0.16f*(y-1.32f)+0.205f*k*cos a,y,-0.130f*k*sin a))
    funnel 1.32f 1.70f sun enamel
    funnel 1.70f 1.745f white enamel
    funnel 1.745f 1.84f (hex 0x22303e) enamel
    d.Prism(V(-0.643f,1.775f,0.f),0.10f,0.10f,0.004f,20,flat,hex 0x14181c,true)
    for z in [-0.045f;0.045f] do d.Prism(V(-0.66f,1.78f,z),0.026f,0.026f,0.10f,10,flat,hex 0x8c9291,true)
    for side in [-1.f;1.f] do
        for k in 0..19 do
            let a k=let a=float32 k*tau/20.f in V(-0.59f+0.062f*cos a,1.51f+0.062f*sin a,side*0.1295f)
            for p in [V(-0.59f,1.51f,side*0.1315f);a k;a(k+1)] do d.Put(p,V(0.f,0.f,side),flat,hex 0xf4e9c8,Vector2.Zero)
    // Foredeck: hatch, winches, and the jack staff; ensign at the stern.
    block d 0.98f 1.24f 0.13f 0.74f 0.84f 0.03f flat (hex 0xcfcabb) 0.f
    for z in [-0.10f;0.10f] do d.Prism(V(1.36f,0.80f,z),0.035f,0.030f,0.07f,10,flat,hex 0x3b4650,true)
    d.Beam(V(1.60f,0.90f,0.f),V(1.63f,1.13f,0.f),0.012f,0.012f,flat,white)
    d.Beam(V(-1.52f,0.76f,0.f),V(-1.60f,1.22f,0.f),0.014f,0.014f,flat,white)
    let flag x y=V(-1.595f-x,1.20f-y-0.035f*x/0.24f,0.016f*sin(x*26.f))
    for i in 0..5 do
        let x0,x1=float32 i*0.04f,float32(i+1)*0.04f
        d.Quad(flag x0 0.15f,flag x1 0.15f,flag x1 0.f,flag x0 0.f,flat,white)
    for s in [-1.f;1.f] do
        for k in 0..11 do
            let a k=let a=float32 k*tau/12.f in flag (0.12f+0.045f*cos a) (0.075f+0.045f*sin a)+V(0.f,0.f,s*0.005f)
            for p in [flag 0.12f 0.075f+V(0.f,0.f,s*0.005f);a k;a(k+1)] do d.Put(p,V(0.f,0.f,s),flat,hex 0xc8322a,Vector2.Zero)
    upload d.Data

let airliner()=
    let d=Draft()
    d.Loose()
    let y0=1.65f
    // Fuselage: u from the nose to the tail cone.
    let nose,tail=1.98f,-1.98f
    let radius u=
        if u<0.17f then 0.292f*MathF.Pow(max 0.f (1.f-(1.f-u/0.17f)*(1.f-u/0.17f)),0.56f)
        elif u<0.66f then 0.292f
        else let k=(u-0.66f)/0.34f in 0.292f*(1.f-0.90f*MathF.Pow(k,1.7f))
    let spine u=
        (if u<0.17f then let k=1.f-u/0.17f in -0.075f*k*k else 0.f)+(if u>0.66f then let k=(u-0.66f)/0.34f in 0.175f*MathF.Pow(k,1.6f) else 0.f)
    let skin off u deg side=
        let a=deg*MathF.PI/180.f
        let r=radius u+off
        V(nose+(tail-nose)*u,y0+spine u+r*sin a,side*r*cos a)
    let belly=hex 0xc9ced0
    for side in [-1.f;1.f] do
        for a0,a1,n,col in [-90.f,-20.f,8,belly;-20.f,-12.f,1,sun;-12.f,-1.f,2,teal;-1.f,90.f,11,white] do
            sheet d 72 n enamel col (side<0.f) (fun u v->skin 0.f u (a0+(a1-a0)*v) side)
        // Cabin windows and doors.
        for i in 0..27 do
            let u=0.215f+float32 i*0.0172f
            if i<>9 && i<>18 then
                let c du dv=skin 0.0022f (u+du*0.0044f) (15.f+dv*5.6f) side
                let n=V.Normalize(V(0.f,sin 0.26f,side*cos 0.26f))
                for a,b in [-1.f,-1.f;1.f,-1.f;1.f,1.f;-1.f,-1.f;1.f,1.f;-1.f,1.f] do d.Put(c a b,n,glass,white,Vector2.Zero)
        for u in [0.182f;0.700f] do
            let line u0 v0 u1 v1=d.Beam(skin 0.001f u0 v0 side,skin 0.001f u1 v1 side,0.006f,0.006f,flat,hex 0x9aa3a6)
            let a,b=u-0.011f,u+0.011f
            for k in 0..4 do
                let v0,v1= -6.f+float32 k*9.f,-6.f+float32(k+1)*9.f
                line a v0 a v1;line b v0 b v1
            line a -6.f b -6.f;line a 39.f b 39.f
        // Windscreen in two panes a side, and the eyebrow over it.
        for u0,u1,a0,a1 in [0.050f,0.083f,52.f,86.f;0.056f,0.096f,24.f,49.f] do
            sheet d 5 5 glass white (side<0.f) (fun u v->skin 0.003f (u0+(u1-u0)*(if a0>50.f then u else u*(1.f-0.25f*v)+0.12f*v)) (a0+(a1-a0)*v) side)
    // Wings and tail surfaces: an aerofoil carried along the span.
    let foil thick (t:float32)=
        // Once around the section, from the trailing edge over the top.
        let k=if t<0.5f then 1.f-2.f*t else 2.f*t-1.f
        let c=k*k*(3.f-2.f*k)
        let h=5.f*thick*(0.2969f*sqrt c-0.1260f*c-0.3516f*c*c+0.2843f*c*c*c-0.1036f*c*c*c*c)
        struct(c,(if t<0.5f then h else -h*0.72f))
    /// place gives leading edge and chord at w, up the direction of thickness.
    let wing n code col thick flip (place:float32->struct(V*float32)) (up:float32->V)=
        sheet d n 30 code col flip (fun w v->
            let struct(p,chord)=place w
            let struct(c,h)=foil thick v
            p-V.UnitX*(c*chord)+up w*(h*chord))
    for side in [-1.f;1.f] do
        let root,tip=0.10f,1.90f
        let edge w=
            // The inner third is deeper behind, as on most airliners.
            let z=root+(tip-root)*w
            let front=0.66f-0.56f*z
            let back=if z<0.72f then -0.42f-0.05f*z else -0.456f-0.50f*(z-0.72f)
            struct(V(front,y0-0.17f+0.105f*z+0.030f*z*z,side*z),front-back)
        wing 26 enamel (hex 0xb9c1c5) 0.115f (side<0.f) edge (fun _->V.UnitY)
        // Winglet.
        let struct(q,c)=edge 1.f
        wing 10 enamel sun 0.09f (side<0.f) (fun w->
            let a=w*1.35f
            struct(q+V(-0.34f*w,0.20f*(1.f-cos a)+0.10f*w,side*0.11f*sin a),c*(1.f-0.55f*w))) (fun w->V(0.f,cos(w*1.35f),-side*sin(w*1.35f)))
        // Flap line and fairings.
        for z in [0.55f;1.00f;1.38f] do
            let struct(p,c)=edge((z-root)/(tip-root))
            tube d 12 10 enamel (hex 0xc3cacd) (p.X-c*0.52f) (p.X-c*1.10f) (side*z) (fun u->0.026f*MathF.Pow(max 0.f (1.f-MathF.Pow(abs(2.f*u-1.f),2.2f)),0.5f)) (fun _->p.Y-0.030f)
        // Engine on its pylon.
        let ez,ex,ey=side*0.64f,0.66f,y0-0.30f
        let cowl u=0.128f+0.018f*sin(MathF.PI*min 1.f (u*1.25f))-0.030f*MathF.Pow(u,3.f)
        tube d 16 26 enamel (hex 0xd9dee0) ex (ex-0.055f) ez (fun u->cowl(0.10f*u)) (fun _->ey)
        tube d 20 26 enamel teal (ex-0.055f) (ex-0.52f) ez (fun u->cowl(0.10f+0.90f*u)) (fun _->ey)
        sheet d 8 26 steel (hex 0x8a9296) false (fun u v->let a=v*tau in let r=0.128f-0.014f*u in V(ex-0.10f*u,ey+r*sin a,ez+r*cos a))
        tube d 8 20 steel (hex 0x6d7375) (ex-0.46f) (ex-0.68f) ez (fun u->0.078f*(1.f-0.55f*u)) (fun _->ey)
        // Fan blades behind the lip.
        for k in 0..17 do
            let a0,a1=float32 k*tau/18.f,(float32 k+0.62f)*tau/18.f
            let p r a x=V(x,ey+r*sin a,ez+r*cos a)
            d.Quad(p 0.03f a0 (ex-0.085f),p 0.03f a1 (ex-0.10f),p 0.113f a1 (ex-0.10f),p 0.113f a0 (ex-0.085f),steel,hex 0x53595c)
        d.Quad(V(ex-0.105f,ey-0.12f,ez-0.12f),V(ex-0.105f,ey-0.12f,ez+0.12f),V(ex-0.105f,ey+0.12f,ez+0.12f),V(ex-0.105f,ey+0.12f,ez-0.12f),flat,hex 0x15181a)
        tube d 8 14 enamel white (ex-0.045f) (ex-0.105f) ez (fun u->0.036f*sqrt u) (fun _->ey)
        d.Quad(V(ex-0.12f,ey+0.13f,ez),V(ex-0.52f,ey+0.12f,ez),V(ex-0.56f,ey+0.24f,ez),V(ex-0.30f,ey+0.24f,ez),enamel,hex 0xc9ced0)
        for t in [-0.018f;0.018f] do
            d.Quad(V(ex-0.12f,ey+0.13f,ez+t),V(ex-0.52f,ey+0.12f,ez+t),V(ex-0.56f,ey+0.24f,ez+t),V(ex-0.30f,ey+0.24f,ez+t),enamel,hex 0xc9ced0)
        // Tailplane.
        wing 12 enamel (hex 0xb9c1c5) 0.10f (side<0.f) (fun w->
            let z=0.06f+0.66f*w
            struct(V(-1.45f-0.48f*z,y0+0.155f+0.06f*z,side*z),0.40f-0.24f*w)) (fun _->V.UnitY)
    // Fin with a rising sun.
    let fin w=struct(V(-1.26f-0.64f*w,y0+0.235f+0.74f*w,0.f),0.62f-0.30f*w)
    wing 16 enamel teal 0.09f false fin (fun _->V.UnitZ)
    d.Beam(V(-1.90f,y0+0.975f,0.f),V(-2.22f,y0+0.975f,0.f),0.022f,0.014f,enamel,teal)
    for side in [-1.f;1.f] do
        for k in 0..23 do
            let a k=let a=float32 k*tau/24.f in V(-1.83f+0.135f*cos a,y0+0.60f+0.135f*sin a,side*0.0245f)
            for p in [V(-1.83f,y0+0.60f,side*0.0275f);a k;a(k+1)] do d.Put(p,V(0.f,0.f,side),enamel,sun,Vector2.Zero)
    // Fairing between fin and fuselage, wing box below.
    tube d 24 20 enamel belly 0.86f -0.70f 0.f (fun u->0.20f*MathF.Pow(max 0.f (1.f-MathF.Pow(abs(2.f*u-1.f),2.6f)),0.5f)) (fun _->y0-0.155f)
    d.Box(V(0.30f,y0+0.291f,0.f),Vector2.UnitX,0.05f,0.05f,0.010f,enamel,white,-1)
    d.Box(V(0.05f,y0+0.291f,0.f),Vector2.UnitX,0.025f,0.018f,0.025f,lamp,hex 0xff5a40,-1)
    upload d.Data

/// What a railway carriage stands on: two bogies with their wheels, springs and brakes, and between
/// them the cases, tanks and grilles that hang below the floor. Rails lie at y=0.06.
let underframe (d:Draft)=
    let low=0.061f
    let frame,case,pale,tyre,black=hex 0x4b4f52,hex 0x5d6264,hex 0x7c8183,hex 0x8d8f8d,hex 0x22262a
    let box x y z long high wide code col=d.Box(V(x,y,z),Vector2.UnitX,long,high,wide,code,col,-1)
    let r=0.150f
    let disc x y (z:float32) out radius code col=
        sheet d 1 20 code col (out>0.f) (fun u v->V(x+u*radius*cos(v*tau),y+u*radius*sin(v*tau),z))
    for x0 in [-1.83f;1.81f] do
        for w in [-0.37f;0.37f] do
            let x,y=x0+w,low+r
            for s in [-1.f;1.f] do
                let z=0.150f*s
                sheet d 1 24 steel tyre (s<0.f) (fun u v->V(x+r*cos(v*tau),y+r*sin(v*tau),z+0.045f*s*u))
                disc x y (z+0.045f*s) s r steel (hex 0x6a6c6b)
                disc x y (z+0.048f*s) s (r*0.74f) flat (hex 0x3a3532)
                // Axle box with its cover, and the coil springs beside it.
                box x (y-0.055f) (0.300f*s) 0.125f 0.115f 0.075f flat frame
                disc x y (0.341f*s) s 0.036f steel pale
                for e in [-0.090f;0.090f] do box (x+e) (y-0.02f) (0.300f*s) 0.040f 0.105f 0.050f flat black
            box x (y-0.018f) 0.f 0.036f 0.036f 0.30f steel (hex 0x55514c)
        for s in [-1.f;1.f] do
            // The side beam hangs low in the middle and carries an air spring.
            box x0 (low+0.215f) (0.300f*s) 1.00f 0.045f 0.070f flat frame
            box x0 (low+0.120f) (0.300f*s) 0.40f 0.100f 0.070f flat frame
            box x0 (low+0.258f) (0.300f*s) 0.21f 0.030f 0.130f flat black
            box (x0+0.13f) (low+0.150f) (0.342f*s) 0.030f 0.120f 0.016f steel pale
        box x0 (low+0.130f) 0.f 0.26f 0.100f 0.56f flat black
    // Equipment between the bogies: an inverter with cooling fins, batteries, a compressor, tanks.
    let row s items=
        for x,long,high,col in items do
            box x (0.318f-high) (0.375f*s) long high 0.200f flat col
            box x (0.318f-high*0.94f) (0.476f*s) (long-0.03f) (high*0.80f) 0.004f flat (dim col 1.18f)
    row 1.f [-0.86f,0.50f,0.215f,case;-0.31f,0.42f,0.180f,pale;0.24f,0.50f,0.215f,case;0.86f,0.48f,0.165f,frame]
    row -1.f [-0.92f,0.38f,0.165f,frame;-0.36f,0.56f,0.215f,case;0.88f,0.44f,0.200f,pale]
    for k in 0..9 do box (-1.055f+0.043f*float32 k) 0.135f 0.482f 0.012f 0.130f 0.012f steel pale
    for k in 0..11 do box (-0.60f+0.043f*float32 k) 0.135f -0.482f 0.012f 0.130f 0.012f steel pale
    for z in [-0.335f;-0.425f] do
        let a,b=0.05f,0.52f
        sheet d 1 16 enamel (hex 0x8e9496) true (fun u v->V(a+(b-a)*u,0.232f+0.042f*sin(v*tau),z+0.042f*cos(v*tau)))
        for x in [a;b] do sheet d 1 16 enamel (hex 0x7f8587) (x=a) (fun u v->V(x,0.232f+0.042f*u*sin(v*tau),z+0.042f*u*cos(v*tau)))
    box 0.f 0.295f 0.f 3.0f 0.03f 0.70f flat black

/// One end of the monorail of Naha: it rides astride a beam whose top is y=0. The cab points to +x.
let monorail()=
    let d=Draft()
    d.Loose()
    let silver,grey,red,dark=hex 0xbfc4c6,hex 0x7d8486,hex 0xa8352c,hex 0x1b2024
    let half,tail,nose=0.41f,-2.46f,2.44f
    // Skirts reach down on both sides of the beam and hide the guide wheels.
    for s in [-1.f;1.f] do
        d.Box(V(-0.05f,-0.27f,s*0.275f),Vector2.UnitX,4.62f,0.36f,0.19f,enamel,grey,-1)
        d.Box(V(-0.05f,-0.05f,s*0.375f),Vector2.UnitX,4.70f,0.13f,0.05f,enamel,dim silver 0.8f,-1)
    block d tail nose half 0.07f 0.44f 0.13f enamel silver 0.12f
    block d tail (nose-0.045f) half 0.44f 0.80f 0.13f enamel silver 0.62f
    block d (tail+0.02f) (nose-0.30f) (half-0.06f) 0.80f 0.85f 0.12f enamel (dim silver 0.86f) 0.4f
    for x in [-1.35f;0.55f] do
        block d (x-0.42f) (x+0.42f) 0.25f 0.85f 0.92f 0.04f enamel (hex 0x9aa1a3) 0.f
        for k in -3..3 do d.Box(V(x+float32 k*0.10f,0.92f,0.f),Vector2.UnitX,0.035f,0.004f,0.36f,flat,dark,-1)
    for s in [-1.f;1.f] do
        // A red belt under a dark band of windows.
        d.Box(V(-0.14f,0.31f,s*half),Vector2.UnitX,4.42f,0.045f,0.010f,enamel,red,-1)
        d.Box(V(-0.14f,0.265f,s*half),Vector2.UnitX,4.42f,0.018f,0.009f,enamel,hex 0xd9b45a,-1)
        d.Box(V(-0.10f,0.43f,s*half),Vector2.UnitX,4.36f,0.27f,0.006f,enamel,dark,-1)
        for x,w in [-1.98f,0.50f;-0.62f,0.62f;0.02f,0.62f;1.42f,0.56f] do pane d x 0.565f (s*(half+0.006f)) w 0.225f
        for x in [-1.38f;0.78f] do
            for e in [-0.135f;0.135f] do
                d.Box(V(x+e,0.10f,s*half),Vector2.UnitX,0.255f,0.62f,0.013f,enamel,dim silver 0.93f,-1)
                pane d (x+e) 0.545f (s*(half+0.0095f)) 0.17f 0.26f
            d.Box(V(x,0.10f,s*(half+0.004f)),Vector2.UnitX,0.012f,0.62f,0.010f,flat,dark,-1)
    // The windscreen leans back in one piece from side to side.
    let front y=if y<0.44f then nose-0.12f*(y-0.07f) else nose-0.045f-0.62f*(y-0.44f)
    let put code col z0 z1 y0 y1 off=
        let p z y=V(front y+off,y,z)
        d.Quad(p z1 y0,p z0 y0,p z0 y1,p z1 y1,code,col)
    put enamel dark -0.29f 0.29f 0.445f 0.785f 0.004f
    put glass white -0.265f 0.265f 0.455f 0.735f 0.008f
    put lamp (hex 0xffc873) -0.13f 0.13f 0.745f 0.780f 0.010f
    put enamel red -0.28f 0.28f 0.31f 0.355f 0.004f
    for z in [-0.24f;0.24f] do
        put enamel dark (z-0.055f) (z+0.055f) 0.17f 0.27f 0.004f
        put lamp (hex 0xfff0cf) (z-0.040f) (z+0.040f) 0.185f 0.255f 0.008f
    // Gangway to the other car.
    d.Box(V(tail-0.03f,0.10f,0.f),Vector2.UnitX,0.08f,0.62f,0.44f,flat,dark,-1)
    upload d.Data

/// A carriage of the new express, rails at y=0: 0 the leading car with its cab towards +x,
/// 1 a car with a pantograph, 2 a car without one.
let express kind=
    let d=Draft()
    d.Loose()
    let half,len=0.44f,1.43f
    let body,grey,red,band,dark=hex 0xd6d4cc,hex 0x8f9496,hex 0xc4482a,hex 0x1d2f49,hex 0x23272b
    let cab=kind=0
    let nose x=if cab then Math.Clamp((x-0.50f)/(len-0.50f),0.f,1.f) else 0.f
    /// The section at x: s runs from the sill up the side to the middle of the roof.
    let skin off side x s=
        let y,z=
            if s<0.72f then let t=s/0.72f in 0.20f+0.68f*t,half-0.016f*t*t
            else let a=(s-0.72f)/0.28f*MathF.PI*0.5f in 0.88f+0.22f*sin a,(half-0.016f)*MathF.Pow(cos a,0.72f)
        let k=nose x
        let top=1.10f-0.50f*MathF.Pow(k,1.75f)
        let y=0.20f+(y-0.20f)*(top-0.20f)/0.90f
        let z=z*(1.f-0.42f*MathF.Pow(k,2.6f))
        V(x+off*k,y+off*(if s>0.72f then 1.f else 0.f),side*(z+(if s<=0.80f then off else 0.f)))
    let strip off x0 x1 s0 s1 code col=
        for side in [1.f;-1.f] do
            let n=if cab && x1>0.5f then 18 else 1
            sheet d n (if s1>0.72f then 9 else 2) code col (side<0.f) (fun u v->skin off side (x0+(x1-x0)*u) (s0+(s1-s0)*v))
    let ends=[|0.f,0.10f,enamel,grey;0.10f,0.30f,enamel,body;0.30f,0.375f,enamel,red;0.375f,0.44f,enamel,body;0.44f,0.70f,enamel,band;0.70f,0.86f,enamel,body;0.86f,1.f,enamel,dim body 0.80f|]
    for s0,s1,code,col in ends do
        strip 0.f -len (if cab then 0.50f else len) s0 s1 code col
        if cab then strip 0.f 0.50f len s0 s1 code col
    // Ends: the coupling side is flat, the nose is closed by its own last section.
    let close x col=
        let ring=[|for i in 0..14 do yield skin 0.f 1.f x (float32 i/14.f)
                   for i in 13.. -1..0 do yield skin 0.f -1.f x (float32 i/14.f)|]
        let mid=V(x,0.55f,0.f)
        for i in 0..ring.Length-1 do
            let a,b=ring[i],ring[(i+1)%ring.Length]
            let a,b=if x>0.f then b,a else a,b
            for p in [mid;a;b] do d.Put(p,V(float32(sign x),0.f,0.f),enamel,col,Vector2.Zero)
    close -len (dim body 0.72f)
    close len (if cab then body else dim body 0.72f)
    if cab then
        // One windscreen from pillar to pillar, lamps under it, a snow plough.
        for side in [1.f;-1.f] do
            sheet d 10 10 enamel band (side<0.f) (fun u v->skin 0.004f side (0.66f+0.62f*u) (0.60f+0.40f*v))
            sheet d 10 10 glass white (side<0.f) (fun u v->skin 0.009f side (0.72f+0.47f*u) (0.655f+0.345f*v))
            let z=side*0.17f
            d.Box(V(len+0.004f,0.36f,z),Vector2.UnitX,0.012f,0.055f,0.10f,enamel,dark,-1)
            d.Box(V(len+0.010f,0.37f,z),Vector2.UnitX,0.012f,0.036f,0.075f,lamp,hex 0xfff0cf,-1)
        d.Box(V(len-0.10f,0.06f,0.f),Vector2.UnitX,0.22f,0.15f,0.56f,flat,dark,-1)
        d.Box(V(len+0.05f,0.13f,0.f),Vector2.UnitX,0.16f,0.05f,0.07f,flat,hex 0x55595c,-1)
    // Windows and doors.
    let last=if cab then 0.42f else 1.20f
    for side in [1.f;-1.f] do
        let z=side*(half+0.001f)
        for i in 0..5 do
            let x= -0.94f+0.375f*float32 i
            if x+0.15f<last-0.08f then pane d x 0.735f z 0.30f 0.185f
        for x in (if cab then [-1.22f] else [-1.22f;1.22f]) do
            d.Box(V(x,0.215f,side*(half-0.002f)),Vector2.UnitX,0.24f,0.665f,0.012f,enamel,dim body 0.90f,-1)
            d.Box(V(x,0.215f,side*(half+0.001f)),Vector2.UnitX,0.012f,0.665f,0.010f,flat,dark,-1)
            pane d x 0.735f (side*(half+0.008f)) 0.13f 0.20f
    // Gangway, underframe, bogies.
    d.Box(V(-len-0.03f,0.22f,0.f),Vector2.UnitX,0.09f,0.74f,0.50f,flat,dark,-1)
    d.Box(V(0.f,0.10f,0.f),Vector2.UnitX,1.05f,0.13f,0.72f,flat,hex 0x4a4f52,-1)
    d.Box(V(-0.28f,0.07f,0.f),Vector2.UnitX,0.34f,0.12f,0.80f,flat,hex 0x5a5f61,-1)
    for x in [-0.93f;0.93f] do
        for side in [1.f;-1.f] do
            d.Box(V(x,0.085f,side*0.385f),Vector2.UnitX,0.62f,0.06f,0.05f,flat,hex 0x3a3e41,-1)
            for e in [-0.19f;0.19f] do
                let c=V(x+e,0.095f,side*0.352f)
                sheet d 1 16 steel (hex 0x6d6a66) (side>0.f) (fun u v->c+V(0.095f*u*cos(v*tau),0.095f*u*sin(v*tau),side*0.012f*(1.f-u)))
                sheet d 1 16 flat (hex 0x33302d) (side>0.f) (fun u v->c+V(0.095f*cos(v*tau),0.095f*sin(v*tau),-side*0.07f*u))
    // Roof: cooling units, and on some cars the pantograph up to the contact wire at 1.57.
    let units=if kind=1 then [-0.62f] elif cab then [-0.55f] else [-0.62f;0.62f]
    for x in units do
        block d (x-0.34f) (x+0.34f) 0.27f 1.06f 1.175f 0.05f enamel (hex 0xa9adad) 0.f
        for k in -4..4 do d.Box(V(x+float32 k*0.065f,1.175f,0.f),Vector2.UnitX,0.026f,0.004f,0.38f,flat,dark,-1)
    if kind=1 then
        let steelGrey=hex 0x565c60
        let beam a b w=d.Beam(a,b,w,w,flat,steelGrey)
        for z in [-0.17f;0.17f] do
            beam (V(0.38f,1.14f,z)) (V(0.98f,1.14f,z)) 0.028f
            for x in [0.42f;0.94f] do d.Prism(V(x,1.06f,z),0.026f,0.022f,0.08f,8,enamel,hex 0xe4ded0,true)
        beam (V(0.44f,1.14f,-0.17f)) (V(0.44f,1.14f,0.17f)) 0.03f
        beam (V(0.94f,1.14f,-0.17f)) (V(0.94f,1.14f,0.17f)) 0.03f
        beam (V(0.50f,1.16f,0.f)) (V(0.98f,1.33f,0.f)) 0.036f
        beam (V(0.98f,1.33f,0.f)) (V(0.62f,1.535f,0.f)) 0.024f
        for x in [0.58f;0.66f] do
            beam (V(x,1.55f,-0.24f)) (V(x,1.55f,0.24f)) 0.020f
            for s in [-1.f;1.f] do beam (V(x,1.55f,s*0.24f)) (V(x,1.49f,s*0.33f)) 0.016f
    upload d.Data
