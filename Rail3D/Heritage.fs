module Rail3D.Heritage

open System
open System.Numerics
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Flora

type private V=Vector3

// The castles of Matsue and Osaka, the hall of the Great Buddha and the brick station of
// Tokyo. Everything here is given in metres, x to the east and z to the front, on the
// footprints of the national survey; one map unit is about 7.75 m.
let private m=1.f/7.75f
let private plain,enamel,steel,tile,boards,brick=2,10,16,21,22,11
let private tau=2.f*MathF.PI
let private mix (a:float32) b t=a+(b-a)*t

let private quad (d:Draft) (a:V) (b:V) (c:V) (e:V) code col=
    let w,h=V.Distance(a,b)*m,V.Distance(a,e)*m
    d.Quad(a*m,b*m,c*m,e*m,code,col,Vector2.Zero,Vector2(w,0.f),Vector2(w,h),Vector2(0.f,h),d.Shape)
let private box (d:Draft) x y z (sx:float32) (sy:float32) (sz:float32) code col=
    d.Box(V(x,y,z)*m,Vector2.UnitX,sx*m,sy*m,sz*m,code,col,-1)
let private beam (d:Draft) (a:V) (b:V) w h code col=d.Beam(a*m,b*m,w*m,h*m,code,col)
let private post (d:Draft) x y z r h code col=d.Prism(V(x,y,z)*m,r*m,r*0.94f*m,h*m,10,code,col,true)

/// A curved surface with smooth normals. The texture runs in map units.
let private surf (d:Draft) nu nv code (col:Color) (f:float32->float32->V) (tex:float32->float32->Vector2)=
    let p=Array2D.init (nu+1) (nv+1) (fun i j->f (float32 i/float32 nu) (float32 j/float32 nv))
    let n=Array2D.init (nu+1) (nv+1) (fun i j->
        let a=p[min nu (i+1),j]-p[max 0 (i-1),j]
        let a=if a.LengthSquared()>1e-8f then a else p[min nu (i+1),max 0 (j-1)]-p[max 0 (i-1),max 0 (j-1)]
        let b=p[i,min nv (j+1)]-p[i,max 0 (j-1)]
        let c=V.Cross(a,b)
        if c.LengthSquared()<1e-12f then V.UnitY else V.Normalize c)
    let put i j=d.Put(p[i,j]*m,n[i,j],code,col,tex (float32 i/float32 nu) (float32 j/float32 nv))
    for i in 0..nu-1 do
        for j in 0..nv-1 do
            put i j;put (i+1) j;put (i+1) (j+1)
            put i j;put (i+1) (j+1);put i (j+1)

type private Roof={Tile:Color;Rim:Color;Under:Color;Ridge:Color;Board:Color;Ornament:Color}

/// Height along a roof from the eave (0) to the ridge (1): flat below, steep above.
let private sweep t=t*(0.66f+0.34f*t)

/// Four slopes between an eave rectangle and a smaller one higher up.
let private skirt (d:Draft) (style:Roof) (A:float32,B:float32) (a:float32,b:float32) (wa:float32,wb:float32) (height:float32->float32) lift=
    let corner s t=lift*MathF.Pow(abs s,6.f)*(1.f-t)*(1.f-t)
    let at side s t=
        let x,z=mix A a t,mix B b t
        let y=height t+corner s t
        match side with
        | 0->V(s*x,y,z) | 1->V(-s*x,y,-z)
        | 2->V(x,y,-s*z) | _->V(-x,y,s*z)
    for side in 0..3 do
        let sign u=u*2.f-1.f
        let run=if side<2 then B-b else A-a
        let slope=sqrt(run*run+(height 1.f-height 0.f)*(height 1.f-height 0.f))
        surf d 20 7 tile style.Tile (fun u t->at side (sign u) t) (fun u t->
            let q=at side (sign u) t
            Vector2((if side<2 then q.X else q.Z)*m,t*slope*m))
        // The edge shows the round tile ends over a pale board.
        let drop k (q:V)=V(q.X,q.Y-k,q.Z)
        surf d 20 1 plain (dim style.Tile 0.72f) (fun u t->drop (0.28f*t) (at side (sign u) 0.f)) (fun _ _->Vector2.Zero)
        surf d 20 1 plain style.Rim (fun u t->let q=drop (0.28f+0.20f*t) (at side (sign u) 0.f) in V(q.X*0.994f,q.Y,q.Z*0.994f)) (fun _ _->Vector2.Zero)
        let wall s=match side with 0->V(s*wa,0.f,wb) | 1->V(-s*wa,0.f,-wb) | 2->V(wa,0.f,-s*wb) | _->V(-wa,0.f,s*wb)
        surf d 20 2 plain style.Under (fun u t->
            let q=drop 0.48f (at side (sign u) 0.f)
            let w=wall (sign u)
            let y=height 0.f-0.30f+(q.Y-height 0.f+0.30f)*(1.f-t)
            V(mix (q.X*0.994f) w.X t,y+0.25f*t,mix (q.Z*0.994f) w.Z t)) (fun _ _->Vector2.Zero)
    // Hip ridges with a demon tile at the foot.
    for sx in [-1.f;1.f] do
        for sz in [-1.f;1.f] do
            let p t=V(sx*mix A a t,height t+corner 1.f t+0.22f,sz*mix B b t)
            for i in 0..6 do beam d (p(float32 i/7.f)) (p(float32(i+1)/7.f)) 0.55f 0.50f plain style.Ridge
            let q=p 0.02f
            box d q.X (q.Y-0.1f) q.Z 0.75f 0.95f 0.75f plain (dim style.Ridge 0.8f)

/// Ornamental fish on a ridge end, head down and tail up. The tail points to s.
let private fish (d:Draft) x y z s (size:float32) col=
    let spine t=V(x-s*size*(0.10f+0.42f*sin(t*2.6f)),y+size*(0.05f+1.05f*t),z)
    for i in 0..6 do
        let t0,t1=float32 i/7.f,float32(i+1)/7.f
        let w=size*(0.36f-0.27f*t0)
        beam d (spine t0) (spine t1) w (w*1.15f) enamel col
    let tip=spine 1.f
    for k in [-0.34f;0.f;0.34f] do
        let e=tip+V(-s*size*(k-0.05f),size*(0.42f-0.35f*abs k),0.f)
        beam d (tip-V(0.f,size*0.08f,0.f)) e (size*0.09f) (size*0.15f) enamel col
    for side in [-1.f;1.f] do beam d (spine 0.25f) (spine 0.25f+V(s*size*0.1f,size*0.05f,side*size*0.30f)) (size*0.05f) (size*0.18f) enamel col

/// The front of a gable: a recessed wall, the boards that follow the roof, a pendant.
/// The profile gives the height for a distance from the middle; q places points in the plane.
let private pediment (d:Draft) (style:Roof) (half:float32) foot (profile:float32->float32) (q:float32->float32->float32->V) wallCol lattice=
    let n=10
    for i in -n..n-1 do
        let a,b=half*float32 i/float32 n,half*float32(i+1)/float32 n
        let ya,yb=max foot (profile(abs a)-0.35f),max foot (profile(abs b)-0.35f)
        quad d (q a foot -0.75f) (q b foot -0.75f) (q b yb -0.75f) (q a ya -0.75f) plain wallCol
        // Barge boards.
        let ya,yb=profile(abs a),profile(abs b)
        let deep=0.60f
        quad d (q a (ya-0.10f-deep) 0.f) (q b (yb-0.10f-deep) 0.f) (q b (yb-0.10f) 0.f) (q a (ya-0.10f) 0.f) plain style.Board
        quad d (q a (ya-0.10f-deep) 0.f) (q b (yb-0.10f-deep) 0.f) (q b (yb-0.10f-deep) -0.75f) (q a (ya-0.10f-deep) -0.75f) plain (dim style.Board 0.7f)
        quad d (q a (ya-0.10f) 0.02f) (q b (yb-0.10f) 0.02f) (q b (yb+0.22f) 0.02f) (q a (ya+0.22f) 0.02f) plain (dim style.Tile 0.75f)
    if lattice then
        let count=int(half/0.55f)
        for i in -count..count do
            let x=float32 i*0.55f
            let top=profile(abs x)-0.8f
            if top>foot+0.2f then
                let a,b=q (x-0.09f) foot -0.70f,q (x+0.09f) foot -0.70f
                quad d a b (b+V(0.f,top-foot,0.f)) (a+V(0.f,top-foot,0.f)) plain (dim wallCol 0.55f)
        let top=profile 0.f-0.9f
        for y in foot+0.6f .. 0.7f .. top do
            let mutable w=half
            while w>0.1f && profile w-0.8f<y do w<-w-0.1f
            quad d (q -w (y-0.07f) -0.69f) (q w (y-0.07f) -0.69f) (q w (y+0.07f) -0.69f) (q -w (y+0.07f) -0.69f) plain (dim wallCol 0.62f)
    let y=profile 0.f-0.55f
    let k=0.14f*sqrt half
    for i in 0..7 do
        let a j=let a=float32 j*tau/8.f in q (2.6f*k*0.62f*cos a) (y-2.6f*k*0.55f+2.6f*k*0.75f*sin a) 0.05f
        for p in [q 0.f (y-2.6f*k*0.55f) 0.06f;a i;a(i+1)] do d.Put(p*m,V.Normalize(q 0.f 0.f 1.f-q 0.f 0.f 0.f),plain,style.Ornament,Vector2.Zero)

/// Hip-and-gable roof with its ridge along x. b is where the slopes turn into the gable.
let private irimoya (d:Draft) style (A:float32,B:float32) (wa,wb) y0 rise (g:float32) (b:float32) lift gable lattice finial=
    let height tau'=y0+rise*sweep tau'
    let tb=1.f-b/B
    skirt d style (A,B) (g-0.9f,b) (wa,wb) (fun t->height(t*tb)) lift
    for s in [-1.f;1.f] do
        surf d 2 9 tile style.Tile (fun u t->let k=mix tb 1.f t in V((u*2.f-1.f)*g*s,height k,s*B*(1.f-k))) (fun u t->Vector2((u*2.f-1.f)*g*m,t*(b*1.3f)*m))
        // The descending ridges beside the gable.
        for e in [-1.f;1.f] do
            let p t=let k=mix tb 1.f t in V(e*(g-1.25f),height k+0.2f,s*B*(1.f-k))
            for i in 0..5 do beam d (p(float32 i/6.f)) (p(float32(i+1)/6.f)) 0.45f 0.42f plain style.Ridge
        pediment d style (b+0.25f) (height tb-0.15f) (fun x->height(1.f-min x B/B)) (fun x y z->V(s*(g+z),y,-s*x)) gable lattice
    let top=y0+rise
    beam d (V(-g-0.1f,top+0.35f,0.f)) (V(g+0.1f,top+0.35f,0.f)) 0.75f 1.0f plain style.Ridge
    beam d (V(-g-0.1f,top+0.92f,0.f)) (V(g+0.1f,top+0.92f,0.f)) 0.95f 0.16f plain (dim style.Ridge 0.75f)
    for s in [-1.f;1.f] do box d (s*(g+0.05f)) (top-0.4f) 0.f 0.45f 1.9f 1.3f plain (dim style.Ridge 0.8f)
    finial (g-0.5f) (top+0.95f)

/// A gable standing on a slope: side 0 front, 1 back, 2 right, 3 left. curl 1 gives the
/// undulating form, 0 the straight one.
let private dormer (d:Draft) style side offset (front:float32) (half:float32) foot (high:float32) back curl gable lattice=
    let q x y z=
        match side with
        | 0->V(offset+x,y,front+z) | 1->V(offset-x,y,-front-z)
        | 2->V(front+z,y,offset-x) | _->V(-front-z,y,offset+x)
    let profile x=
        let t=min 1.f (x/half)
        if curl then foot+high*(0.5f+0.5f*cos(t*MathF.PI))*(1.f-0.12f*t)+0.10f*high*t*t
        else foot+high*sweep(1.f-t)+0.05f*high*t*t*t
    let n=if curl then 16 else 12
    surf d (2*n) 1 tile style.Tile (fun u t->let x=(u*2.f-1.f)*half in q x (profile(abs x)+0.22f) (-back*t)) (fun u t->Vector2(back*t*m,(u*2.f-1.f)*half*1.3f*m))
    pediment d style half (foot-0.1f) (fun x->profile x) q gable lattice
    beam d (q 0.f (profile 0.f+0.45f) 0.1f) (q 0.f (profile 0.f+0.45f) -back) 0.5f 0.55f plain style.Ridge
    let p=q 0.f (profile 0.f+0.1f) 0.12f
    box d p.X p.Y p.Z 0.8f 1.1f 0.8f plain (dim style.Ridge 0.8f)

/// Battered walls of fitted stone with a slightly hollow face.
let private rampart=23
let private masonry (d:Draft) (cx:float32,cz:float32) (A:float32,B:float32) y0 y1 (batter:float32) col=
    let out t=batter*(1.f-t)*(1.f-0.45f*t)
    for side in 0..3 do
        surf d 1 6 rampart (withSeed col (0.2f+0.17f*float32 side)) (fun u t->
            let s=u*2.f-1.f
            let e=out t
            let y=mix y0 y1 t
            match side with
            | 0->V(cx+s*(A+e),y,cz+B+e) | 1->V(cx-s*(A+e),y,cz-B-e)
            | 2->V(cx+A+e,y,cz-s*(B+e)) | _->V(cx-A-e,y,cz+s*(B+e))) (fun u t->
            // The stones follow the slope, so that the corner blocks stay at the corner.
            let half=(if side<2 then A else B)+batter
            Vector2(half*m+(u*2.f-1.f)*((if side<2 then A else B)+out t)*m,t*(y1-y0)*1.03f*m))
    quad d (V(cx-A,y1,cz+B)) (V(cx+A,y1,cz+B)) (V(cx+A,y1,cz-B)) (V(cx-A,y1,cz-B)) plain (hex 0x9a958a)

/// Four walls. Bands list (from, to, code, colour) as shares of the height.
let private storey (d:Draft) (cx:float32,cz:float32) (A:float32,B:float32) y0 y1 bands=
    for t0,t1,out,code,col in bands do
        let y0,y1=mix y0 y1 t0,mix y0 y1 t1
        let a,b=A+out,B+out
        for p,q in [V(-a,0.f,b),V(a,0.f,b);V(a,0.f,b),V(a,0.f,-b);V(a,0.f,-b),V(-a,0.f,-b);V(-a,0.f,-b),V(-a,0.f,b)] do
            let at (p:V) y=V(p.X+cx,y,p.Z+cz)
            quad d (at p y0) (at q y0) (at q y1) (at p y1) code col
        if out>0.f then
            quad d (V(cx-a,y1,cz+b)) (V(cx+a,y1,cz+b)) (V(cx+a,y1,cz-b)) (V(cx-a,y1,cz-b)) plain (dim col 0.8f)

/// Evenly spaced windows on one side of a storey; bars stand in front of a dark opening.
let private windows (d:Draft) side (cx:float32,cz:float32) (A:float32,B:float32) count (span:float32) y w h frame bars=
    let face,_=if side<2 then B,A else A,B
    let q x y z=
        match side with
        | 0->V(cx+x,y,cz+face+z) | 1->V(cx-x,y,cz-face-z)
        | 2->V(cx+face+z,y,cz-x) | _->V(cx-face-z,y,cz+x)
    for i in 0..count-1 do
        let c=if count=1 then 0.f else span*(2.f*float32 i/float32(count-1)-1.f)
        let rect x0 x1 y0 y1 z col=quad d (q x0 y0 z) (q x1 y0 z) (q x1 y1 z) (q x0 y1 z) plain col
        rect (c-w*0.5f-0.16f) (c+w*0.5f+0.16f) (y-0.16f) (y+h+0.16f) 0.05f frame
        rect (c-w*0.5f) (c+w*0.5f) y (y+h) 0.09f (hex 0x15181a)
        for k in 1..bars do
            let x=c-w*0.5f+w*float32 k/float32(bars+1)
            rect (x-0.07f) (x+0.07f) y (y+h) 0.13f (dim frame 0.9f)

let private railing (d:Draft) (A:float32,B:float32) y (high:float32) step col=
    for p,q in [V(-A,y,B),V(A,y,B);V(A,y,B),V(A,y,-B);V(A,y,-B),V(-A,y,-B);V(-A,y,-B),V(-A,y,B)] do
        for k in [0.45f;1.f] do beam d (p+V(0.f,high*k,0.f)) (q+V(0.f,high*k,0.f)) 0.12f 0.12f plain col
        let n=max 1 (int(V.Distance(p,q)/step))
        for i in 0..n-1 do
            let c=V.Lerp(p,q,float32 i/float32 n)
            beam d c (c+V(0.f,high+0.12f,0.f)) 0.12f 0.12f plain col

/// Matsue: four roofs, black boards under white plaster, a broad gable to the front.
let matsue()=
    let d=Draft()
    d.Loose()
    let roof={Tile=hex 0x4b4f51;Rim=hex 0xb9b4a6;Under=hex 0x4a4038;Ridge=hex 0x5c6060;Board=hex 0x2f2925;Ornament=hex 0x8b7a55}
    let black,white=hex 0x2c2926,hex 0xd8d2c4
    let cx,cz=6.f,-2.3f
    let shift=Draft()
    shift.Loose()
    // Built around the middle of the keep and moved onto its footprint afterwards.
    let k=shift
    masonry k (0.f,0.f) (12.7f,10.8f) 0.f 7.0f 3.6f (hex 0x625f58)
    storey k (0.f,0.f) (11.8f,9.9f) 7.0f 11.4f [0.f,0.74f,0.10f,boards,black;0.74f,1.f,0.f,plain,white]
    for side in 0..3 do windows k side (0.f,0.f) (11.9f,10.f) (if side<2 then 6 else 5) (if side<2 then 9.4f else 7.6f) 8.35f 1.25f 1.15f (hex 0x3c342d) 4
    skirt k roof (13.5f,11.6f) (11.5f,9.6f) (11.8f,9.9f) (fun t->11.0f+1.35f*sweep t) 0.55f
    storey k (0.f,0.f) (11.5f,9.6f) 12.1f 15.6f [0.f,0.80f,0.10f,boards,black;0.80f,1.f,0.f,plain,white]
    for side in 0..3 do windows k side (0.f,0.f) (11.6f,9.7f) (if side<2 then 7 else 6) (if side<2 then 9.6f else 7.8f) 13.1f 1.05f 1.10f (hex 0x3c342d) 3
    // The large roof of the second storey carries the turret above.
    irimoya k roof (13.6f,11.7f) (11.5f,9.6f) 15.2f 9.6f 10.6f 6.4f 0.7f white true (fun _ _->())
    storey k (0.f,0.f) (7.9f,5.9f) 17.4f 23.6f [0.f,0.82f,0.10f,boards,black;0.82f,1.f,0.f,plain,white]
    for side in 0..3 do windows k side (0.f,0.f) (8.f,6.f) (if side<2 then 4 else 3) (if side<2 then 5.9f else 4.1f) 20.9f 1.1f 1.2f (hex 0x3c342d) 3
    // Bay with its own gable and bell-shaped windows, front and back.
    for side in [0;1] do
        let s=if side=0 then 1.f else -1.f
        storey k (0.f,s*7.4f) (3.5f,2.3f) 16.6f 20.6f [0.f,0.36f,0.08f,boards,black;0.36f,1.f,0.f,plain,white]
        windows k side (0.f,s*7.4f) (3.5f,2.3f) 2 1.7f 18.3f 1.05f 1.55f (hex 0x241f1b) 2
        dormer k roof side 0.f 10.9f 5.1f 20.3f 3.7f 7.5f false white true
    skirt k roof (9.7f,7.7f) (6.0f,4.6f) (7.9f,5.9f) (fun t->23.2f+1.9f*sweep t) 0.55f
    storey k (0.f,0.f) (5.9f,4.5f) 24.6f 28.0f [0.f,0.36f,0.10f,boards,black;0.36f,0.86f,-0.35f,plain,hex 0x191a1a;0.86f,1.f,0.f,plain,white]
    for x in [-5.75f;-2.9f;0.f;2.9f;5.75f] do for z in [-4.35f;4.35f] do box k x 25.6f z 0.32f 2.3f 0.32f plain (hex 0x3f352c)
    for z in [-1.5f;1.5f] do for x in [-5.75f;5.75f] do box k x 25.6f z 0.32f 2.3f 0.32f plain (hex 0x3f352c)
    irimoya k roof (7.6f,6.1f) (5.9f,4.5f) 27.6f 4.7f 5.4f 3.3f 0.6f white true (fun x y->for s in [-1.f;1.f] do fish k (s*x) y 0.f s 1.7f (hex 0x3a4a44))
    // The entrance tower in front.
    let front=Draft()
    front.Loose()
    masonry front (0.f,0.f) (5.6f,4.9f) 0.f 3.4f 1.5f (hex 0x625f58)
    storey front (0.f,0.f) (5.2f,4.5f) 3.4f 7.4f [0.f,0.70f,0.10f,boards,black;0.70f,1.f,0.f,plain,white]
    windows front 0 (0.f,0.f) (5.3f,4.6f) 3 3.3f 4.7f 1.2f 1.1f (hex 0x3c342d) 4
    windows front 2 (0.f,0.f) (5.3f,4.6f) 2 2.2f 4.7f 1.2f 1.1f (hex 0x3c342d) 4
    windows front 3 (0.f,0.f) (5.3f,4.6f) 2 2.2f 4.7f 1.2f 1.1f (hex 0x3c342d) 4
    irimoya front roof (6.8f,6.1f) (5.2f,4.5f) 7.1f 4.0f 4.6f 3.0f 0.45f white true (fun _ _->())
    let move (part:Draft) (o:V)=for v in part.Data do d.Data.Add(Vertex(v.P+o*m,v.N,v.C,v.Centre,v.UV,Half.op_Explicit v.A,Half.op_Explicit v.B,Half.op_Explicit v.D,Half.op_Explicit v.E))
    move k (V(cx,0.f,cz))
    move front (V(cx-1.5f,0.f,cz+17.6f))
    upload d.Data

/// Osaka: white walls, green copper, gold on every edge, and a black top storey.
let osaka()=
    let d=Draft()
    d.Loose()
    let gold=hex 0xc99a3c
    let roof={Tile=hex 0x7d9a8d;Rim=hex 0xd8d2c2;Under=hex 0xc9c3b5;Ridge=hex 0x86a295;Board=hex 0xe6decb;Ornament=gold}
    let white,black=hex 0xdad5c9,hex 0x1d1d1f
    let pane=hex 0x4b5552
    masonry d (0.f,0.f) (17.6f,15.8f) 0.f 13.3f 6.2f (hex 0x747067)
    // Small stone forecourt and its stairs on the south.
    masonry d (0.f,22.5f) (8.6f,5.6f) 0.f 7.0f 2.0f (hex 0x747067)
    for i in 0..9 do box d 0.f (0.7f*float32 i) (34.2f-1.05f*float32 i) 4.6f 0.70f 1.1f plain (hex 0x8d877a)
    for i in 0..8 do box d 0.f (7.f+0.7f*float32 i) (24.4f-1.0f*float32 i) 4.4f 0.70f 1.05f plain (hex 0x8d877a)
    let floor (A,B) y0 y1=storey d (0.f,0.f) (A,B) y0 y1 [0.f,1.f,0.f,plain,white;0.f,0.09f,0.10f,plain,hex 0xcfc8b8]
    floor (15.3f,13.5f) 13.3f 19.6f
    for side in 0..3 do windows d side (0.f,0.f) (15.3f,13.5f) (if side<2 then 7 else 6) (if side<2 then 12.2f else 10.4f) 15.4f 1.7f 1.9f pane 4
    skirt d roof (17.6f,15.8f) (13.6f,11.8f) (15.3f,13.5f) (fun t->19.2f+2.9f*sweep t) 0.7f
    for side in [0;1] do for x in [-7.2f;7.2f] do dormer d roof side x 15.6f 4.2f 19.9f 3.7f 5.f false white true
    floor (13.4f,11.6f) 21.2f 26.6f
    for side in 0..3 do windows d side (0.f,0.f) (13.4f,11.6f) (if side<2 then 6 else 5) (if side<2 then 10.6f else 8.8f) 22.9f 1.6f 1.8f pane 4
    irimoya d roof (15.6f,13.8f) (13.4f,11.6f) 26.2f 8.4f 13.4f 8.7f 0.8f white true (fun _ _->())
    for side in [0;1] do dormer d roof side 0.f 13.9f 6.2f 26.8f 5.4f 6.f false white true
    floor (10.8f,9.2f) 28.6f 36.0f
    for side in 0..3 do windows d side (0.f,0.f) (10.8f,9.2f) (if side<2 then 5 else 4) (if side<2 then 8.2f else 6.6f) 32.6f 1.5f 1.7f pane 4
    skirt d roof (12.8f,11.2f) (9.0f,7.4f) (10.8f,9.2f) (fun t->35.6f+2.6f*sweep t) 0.7f
    for side in [2;3] do dormer d roof side 0.f 11.0f 4.4f 36.2f 3.9f 5.f false white true
    floor (8.8f,7.3f) 37.3f 41.6f
    for side in 0..3 do windows d side (0.f,0.f) (8.8f,7.3f) (if side<2 then 4 else 3) (if side<2 then 6.2f else 4.6f) 38.7f 1.4f 1.6f pane 4
    skirt d roof (10.8f,9.3f) (7.4f,6.0f) (8.8f,7.3f) (fun t->41.2f+2.2f*sweep t) 0.7f
    for side in [0;1] do dormer d roof side 0.f 9.3f 4.0f 41.9f 2.2f 4.f true white false
    // Top storey: black lacquer, gold fittings, a gallery all around.
    storey d (0.f,0.f) (7.1f,5.7f) 42.8f 48.3f [0.f,1.f,0.f,plain,black;0.f,0.10f,0.9f,plain,hex 0x2a2624;0.30f,0.34f,0.06f,enamel,gold;0.90f,0.95f,0.06f,enamel,gold]
    railing d (7.9f,6.5f) 43.35f 1.05f 1.3f (hex 0xb8372a)
    for side in 0..3 do
        windows d side (0.f,0.f) (7.1f,5.7f) 3 (if side<2 then 4.3f else 3.3f) 44.9f 1.7f 2.2f gold 2
        // Crouching tigers in gold leaf below the windows, cranes above them.
        for x in [-1.f;1.f] do
            let face=if side<2 then 5.7f else 7.1f
            let at u y z=match side with 0->V(u,y,face+z) | 1->V(-u,y,-face-z) | 2->V(face+z,y,-u) | _->V(-face-z,y,u)
            let c=x*(if side<2 then 2.2f else 1.7f)
            for a,b,w in [V(-1.f,0.35f,0.f),V(0.7f,0.45f,0.f),0.48f;V(0.7f,0.5f,0.f),V(1.15f,0.75f,0.f),0.42f;V(-0.9f,0.3f,0.f),V(-1.2f,-0.1f,0.f),0.2f;V(0.6f,0.3f,0.f),V(0.95f,-0.1f,0.f),0.2f;V(-1.f,0.4f,0.f),V(-1.5f,0.9f,0.f),0.14f] do
                beam d (at (c+a.X*x) (43.75f+a.Y*0.8f) 0.12f) (at (c+b.X*x) (43.75f+b.Y*0.8f) 0.12f) 0.10f w enamel gold
    irimoya d {roof with Board=black} (9.7f,8.3f) (7.1f,5.7f) 48.0f 6.6f 7.6f 4.9f 0.8f black true (fun x y->for s in [-1.f;1.f] do fish d (s*x) y 0.f s 2.3f gold)
    upload d.Data

/// The gallery around the court of the Great Buddha, its two-storeyed gate and the paved way.
/// Everything follows the survey: 146 m from side to side, open towards the court.
let private cloister (d:Draft) (hallRoof:Roof)=
    let red,white,green,stone=hex 0x9c4a34,hex 0xddd6c6,hex 0x4f6a4a,hex 0xb1aa99
    let roof={hallRoof with Rim=hex 0xd6cfbd;Under=hex 0x8a5a45;Board=red}
    /// One wing between two points of the middle line; the outside lies to the left of the way.
    /// 1 at an end joins it to the next wing with a mitre.
    let wing (a:V) (b:V) (joinA:float32) joinB=
        let len=V.Distance(a,b)
        let dir=(b-a)/len
        let out=V(-dir.Z,0.f,dir.X)
        let at along across y=a+dir*along+out*across+V(0.f,y,0.f)
        let eave,wall,foot,ridge=5.3f,3.7f,4.5f,7.7f
        let point s u ac y=
            let lo,hi= -joinA*ac,len+joinB*ac
            at (if s>0.f then mix lo hi u else mix hi lo u) ac y
        let steps=max 1 (int(len/12.f))
        for s in [1.f;-1.f] do
            surf d steps 4 tile roof.Tile (fun u t->point s u (s*eave*(1.f-t)) (mix foot ridge (sweep t))) (fun u t->
                let q=point s u (s*eave*(1.f-t)) 0.f
                Vector2(V.Dot(q-a,dir)*m*s,t*eave*1.17f*m))
            surf d steps 1 plain (dim roof.Tile 0.72f) (fun u t->point s u (s*eave) (foot-0.24f*(1.f-t))) (fun _ _->Vector2.Zero)
            surf d steps 1 plain roof.Rim (fun u t->point s u (s*eave*0.99f) (foot-0.42f+0.18f*t)) (fun _ _->Vector2.Zero)
            surf d steps 1 plain roof.Under (fun u t->point s u (s*mix wall (eave*0.99f) t) (foot-0.07f-0.35f*t)) (fun _ _->Vector2.Zero)
        beam d (at 0.f 0.f (ridge+0.18f)) (at len 0.f (ridge+0.18f)) 0.6f 0.75f plain roof.Ridge
        // The stone base is a step high.
        for s in [1.f;-1.f] do surf d 1 1 plain stone (fun u t->point s u (s*4.6f) (0.6f*t)) (fun _ _->Vector2.Zero)
        quad d (point 1.f 0.f 4.6f 0.6f) (point 1.f 1.f 4.6f 0.6f) (point 1.f 1.f -4.6f 0.6f) (point 1.f 0.f -4.6f 0.6f) plain (dim stone 0.92f)
        let bays=max 1 (int(len/3.75f+0.5f))
        let bay=len/float32 bays
        // The wall stands on the outer row of columns; the inner row is open.
        surf d steps 1 plain white (fun u t->point 1.f u wall (mix 0.6f foot t)) (fun _ _->Vector2.Zero)
        surf d steps 1 plain (dim white 0.9f) (fun u t->point -1.f u wall (mix 0.6f foot t)) (fun _ _->Vector2.Zero)
        for i in 0..bays do
            for ac in [wall;-wall] do
                let along=float32 i*bay
                if ac>0.f || ((joinA=0.f || along>4.5f) && (joinB=0.f || along<len-4.5f)) then
                    d.Prism((at along ac 0.6f)*m,0.24f*m,0.23f*m,3.75f*m,6,plain,red,false)
        for join,along in [joinA,wall;joinB,len-wall] do if join>0.f then d.Prism((at along -wall 0.6f)*m,0.24f*m,0.23f*m,3.75f*m,6,plain,red,false)
        for y,k in [1.5f,0.22f;3.55f,0.24f;4.15f,0.26f] do
            beam d (point 1.f 0.f wall y) (point 1.f 1.f wall y) 0.40f k plain red
        beam d (point 1.f 0.f -wall 4.05f) (point 1.f 1.f -wall 4.05f) 0.34f 0.34f plain red
        // Green bars fill a window in every bay.
        for i in 0..bays-1 do
            let c=(float32 i+0.5f)*bay
            for z,s in [wall+0.06f,1.f;wall-0.06f,-1.f] do
                let rect x0 x1 y0 y1 (e:float32) col=
                    let p,q=(if s>0.f then x0,x1 else x1,x0)
                    quad d (at p (z+s*e) y0) (at q (z+s*e) y0) (at q (z+s*e) y1) (at p (z+s*e) y1) plain col
                rect (c-1.15f) (c+1.15f) 1.75f 3.35f 0.f (hex 0x26312a)
                for k in 0..6 do
                    let x=c-1.0f+2.f*float32 k/6.f
                    rect (x-0.09f) (x+0.09f) 1.75f 3.35f 0.05f green
    let west,east,south,north= -74.5f,71.0f,124.2f,21.8f
    let p x z=V(x,0.f,z)
    // The middle line runs so that the outside is on the left.
    let gateX,gateZ= -1.24f,123.6f
    wing (p west south) (p (gateX-12.4f) south) 1.f 0.f
    wing (p (gateX+12.4f) south) (p east south) 0.f 1.f
    wing (p east south) (p east north) 1.f 1.f
    wing (p east north) (p 35.4f north) 1.f 0.f
    wing (p -35.4f north) (p west north) 0.f 1.f
    wing (p west north) (p west south) 1.f 1.f
    // The gate: columns and guardians below, a balcony, one broad roof above.
    let k=Draft()
    k.Loose()
    storey k (0.f,0.f) (13.4f,6.6f) 0.f 0.9f [0.f,1.f,0.f,plain,stone]
    storey k (0.f,0.f) (10.8f,0.3f) 0.9f 7.2f [0.f,1.f,0.f,plain,white]
    for z in [-4.3f;0.f;4.3f] do
        for i in 0..5 do post k (-11.f+4.4f*float32 i) 0.9f z 0.42f 6.2f plain red
        for y in [3.6f;5.9f;6.9f] do beam k (V(-11.2f,y,z)) (V(11.2f,y,z)) 0.36f 0.42f plain red
    for x in [-11.f;11.f] do
        for y in [3.6f;6.9f] do beam k (V(x,y,-4.4f)) (V(x,y,4.4f)) 0.36f 0.42f plain red
        box k x 0.9f 0.f 0.3f 6.2f 8.4f plain white
    for i in 0..4 do
        let x= -8.8f+4.4f*float32 i
        for s in [-1.f;1.f] do
            if i=0 || i=4 then
                // Bars before the guardians.
                for j in 0..8 do beam k (V(x-1.8f+0.45f*float32 j,0.9f,s*4.3f)) (V(x-1.8f+0.45f*float32 j,3.6f,s*4.3f)) 0.13f 0.13f plain red
            else quad k (V(x-s*1.75f,0.9f,s*0.34f)) (V(x+s*1.75f,0.9f,s*0.34f)) (V(x+s*1.75f,5.6f,s*0.34f)) (V(x-s*1.75f,5.6f,s*0.34f)) plain (hex 0x4c2a20)
    storey k (0.f,0.f) (12.6f,5.9f) 7.1f 7.7f [0.f,0.5f,-0.7f,plain,dim red 0.8f;0.5f,1.f,0.f,plain,red]
    railing k (12.3f,5.6f) 7.7f 1.1f 2.2f red
    storey k (0.f,0.f) (10.6f,3.9f) 7.7f 12.4f [0.f,1.f,0.f,plain,white]
    for side in 0..3 do
        let n,span,face=if side<2 then 5,10.6f,3.9f else 2,3.9f,10.6f
        let q u y z=match side with 0->V(u,y,face+z) | 1->V(-u,y,-face-z) | 2->V(face+z,y,-u) | _->V(-face-z,y,u)
        for i in 0..n do
            let u=span*(2.f*float32 i/float32 n-1.f)
            let c=q u 7.7f 0.f
            post k c.X c.Y c.Z 0.34f 4.5f plain red
            for j in 0..2 do
                let r=0.7f+0.85f*float32 j
                beam k (q u (10.5f+0.62f*float32 j) -0.2f) (q u (10.5f+0.62f*float32 j) r) 0.42f 0.34f plain red
        for y in [9.0f;10.3f] do beam k (q -span y 0.05f) (q span y 0.05f) 0.3f 0.34f plain red
        windows k side (0.f,0.f) (10.62f,3.92f) (if side<2 then 5 else 2) (if side<2 then 8.5f else 1.95f) 9.2f 2.3f 0.95f green 5
    irimoya k roof (15.7f,8.2f) (10.6f,3.9f) 12.2f 6.6f 10.9f 4.2f 0.9f white false (fun _ _->())
    let o=V(gateX,0.f,gateZ)*m
    for v in k.Data do d.Data.Add(Vertex(v.P+o,v.N,v.C,v.Centre,v.UV,Half.op_Explicit v.A,Half.op_Explicit v.B,Half.op_Explicit v.D,Half.op_Explicit v.E))
    // The way to the hall: grey slabs with a dark band in the middle.
    let slab x0 x1 z0 z1 y col=
        let n=max 1 (int((z1-z0)/2.4f))
        for i in 0..n-1 do
            let a,b=mix z0 z1 (float32 i/float32 n),mix z0 z1 (float32(i+1)/float32 n)
            box d ((x0+x1)*0.5f) 0.f ((a+b)*0.5f) (x1-x0) (y+0.012f*float32(i%2)) (b-a-0.10f) plain (dim col (0.93f+0.05f*float32((i*7+int x0)%4)))
    for x0,x1,col in [-6.2f,-3.7f,hex 0xa39e92;-3.6f,-1.3f,hex 0x8f8b82;-1.2f,1.2f,hex 0x5d5e60;1.3f,3.6f,hex 0x8f8b82;3.7f,6.2f,hex 0xa39e92] do
        slab x0 x1 37.4f 116.6f 0.26f col
    for x0,x1,col in [-7.4f,-1.3f,hex 0x9c978b;-1.2f,1.2f,hex 0x6a6a69;1.3f,4.9f,hex 0x9c978b] do slab x0 x1 130.6f 142.f 0.26f col
/// The hall of the Great Buddha: two sweeping hipped roofs, golden ridge ends, a curved
/// gable over the window through which the statue looks out.
let hall()=
    let d=Draft()
    d.Loose()
    let gold=hex 0xc9a14a
    let roof={Tile=hex 0x565b5d;Rim=hex 0xcfc9b8;Under=hex 0x6a5140;Ridge=hex 0x6b7070;Board=hex 0x5b3f2f;Ornament=gold}
    let wood,white=hex 0x5c493c,hex 0xd8d2c2
    // Podium with a broad flight of steps.
    storey d (0.f,0.f) (33.8f,30.2f) 0.f 2.1f [0.f,0.86f,0.f,8,hex 0xb1aa99;0.86f,1.f,0.25f,plain,hex 0xc0b9a7]
    for i in 0..6 do
        box d 0.f (0.3f*float32 i) (34.7f-0.62f*float32 i) 17.f 0.30f 0.66f plain (hex 0xbdb6a4)
        for x in [-24.f;24.f] do box d x (0.3f*float32 i) (34.7f-0.62f*float32 i) 6.f 0.30f 0.66f plain (hex 0xbdb6a4)
    let frame (A:float32,B:float32) y0 y1 nx nz (radius:float32)=
        storey d (0.f,0.f) (A-0.5f,B-0.5f) y0 y1 [0.f,1.f,0.f,plain,white]
        for side in 0..3 do
            let n,span,face=if side<2 then nx,A,B else nz,B,A
            let q u y z=match side with 0->V(u,y,face+z) | 1->V(-u,y,-face-z) | 2->V(face+z,y,-u) | _->V(-face-z,y,u)
            for i in 0..n do
                let u=span*(2.f*float32 i/float32 n-1.f)
                let p=q u y0 0.f
                post d p.X p.Y p.Z radius (y1-y0) plain wood
                // Brackets reach out under the eaves in steps.
                for k in 0..4 do
                    let r=0.6f+0.75f*float32 k
                    beam d (q u (y1-3.6f+0.72f*float32 k) -0.4f) (q u (y1-3.6f+0.72f*float32 k) r) 0.55f 0.42f plain wood
                    let e=q u (y1-3.25f+0.72f*float32 k) (r-0.2f)
                    box d e.X e.Y e.Z 1.05f 0.30f 1.05f plain (dim wood 1.15f)
            // Tie beams run through the columns.
            for h in [0.30f;0.52f;0.74f] do
                let y=mix y0 y1 h
                beam d (q -span y 0.1f) (q span y 0.1f) 0.5f 0.75f plain wood
    frame (28.5f,25.2f) 2.1f 14.9f 7 7 0.72f
    // Doors in the three middle bays, lattice windows beside them.
    for i,u in [-16.3f;-8.15f;0.f;8.15f;16.3f] |> List.indexed do
        let door=i>=1 && i<=3
        for side in [0;1] do windows d side (0.f,0.f) (28.6f,25.35f) 1 0.f (if door then 2.2f else 5.4f) 0.f 0.f wood 0
        let w,h,y=if door then 6.6f,7.4f,2.2f else 5.8f,3.2f,5.6f
        let z=25.45f
        quad d (V(u-w*0.5f,y,z)) (V(u+w*0.5f,y,z)) (V(u+w*0.5f,y+h,z)) (V(u-w*0.5f,y+h,z)) plain (if door then hex 0x2a2019 else hex 0x57633f)
        for k in 0..(if door then 8 else 13) do
            let x=u-w*0.5f+w*float32 k/(if door then 8.f else 13.f)
            beam d (V(x,y,z+0.1f)) (V(x,y+h,z+0.1f)) 0.18f 0.18f plain (dim wood 0.9f)
        if door then for k in 1..5 do beam d (V(u-w*0.5f,y+h*float32 k/6.f,z+0.12f)) (V(u+w*0.5f,y+h*float32 k/6.f,z+0.12f)) 0.16f 0.16f plain (dim wood 0.9f)
    skirt d roof (34.8f,31.4f) (22.6f,19.4f) (28.f,24.7f) (fun t->14.2f+7.6f*sweep t) 1.7f
    dormer d {roof with Tile=hex 0x7b9085} 0 0.f 31.7f 10.4f 14.7f 4.9f 9.f true wood false
    // The window through which the Buddha looks out lies under the curved gable.
    let z=25.5f
    quad d (V(-3.5f,10.0f,z)) (V(3.5f,10.0f,z)) (V(3.5f,14.0f,z)) (V(-3.5f,14.0f,z)) plain (hex 0x4a382c)
    for s in [-1.f;1.f] do
        quad d (V(s*1.6f-1.35f,10.4f,z+0.1f)) (V(s*1.6f+1.35f,10.4f,z+0.1f)) (V(s*1.6f+1.35f,13.6f,z+0.1f)) (V(s*1.6f-1.35f,13.6f,z+0.1f)) plain (hex 0x7a5c42)
        for y in [11.0f;12.0f;13.0f] do beam d (V(s*1.6f-1.35f,y,z+0.16f)) (V(s*1.6f+1.35f,y,z+0.16f)) 0.12f 0.14f plain gold
    // The upper body: white fields, with barred windows between the columns.
    frame (22.3f,19.0f) 20.6f 30.6f 5 5 0.72f
    for side in 0..3 do windows d side (0.f,0.f) (22.4f,19.1f) 3 (if side<2 then 8.92f else 7.6f) 22.6f 4.2f 1.9f (dim wood 0.8f) 7
    skirt d roof (32.4f,29.0f) (9.6f,0.15f) (21.8f,18.5f) (fun t->29.8f+16.6f*sweep t) 2.0f
    beam d (V(-9.8f,46.7f,0.f)) (V(9.8f,46.7f,0.f)) 1.1f 1.5f plain roof.Ridge
    beam d (V(-9.8f,47.5f,0.f)) (V(9.8f,47.5f,0.f)) 1.35f 0.22f plain (dim roof.Ridge 0.75f)
    // Ridge ends curl inwards like a breaking wave.
    for s in [-1.f;1.f] do
        let p t=V(s*(10.f-0.3f*t-1.9f*t*t*t),46.4f+4.0f*t-0.6f*t*t*t,0.f)
        for i in 0..6 do
            let t=float32 i/7.f
            beam d (p t) (p(t+1.f/7.f)) (1.15f-0.55f*t) (1.9f-1.35f*t) enamel gold
    // The octagonal lantern before the steps.
    let z=44.f
    d.Prism(V(0.f,0.f,z)*m,1.5f*m,1.3f*m,0.8f*m,8,plain,hex 0xa49d8d,true)
    d.Prism(V(0.f,0.8f,z)*m,0.35f*m,0.30f*m,1.4f*m,8,plain,hex 0x4d6156,true)
    d.Prism(V(0.f,2.2f,z)*m,0.75f*m,0.75f*m,1.2f*m,8,plain,hex 0x5b7264,true)
    d.Prism(V(0.f,3.4f,z)*m,1.35f*m,0.15f*m,0.8f*m,8,plain,hex 0x4d6156,true)
    cloister d roof
    upload d.Data

/// The Marunouchi side of Tokyo station: brick with granite bands, slate, two domes.
let marunouchi()=
    let d=Draft()
    d.Loose()
    let red=hex 0x9c6450
    let slate,copper,stone=hex 0x55585a,hex 0x869c8f,hex 0xd0cabc
    /// A brick block with the windows drawn by the facade shader.
    let block (cx:float32) (cz:float32) (A:float32) (B:float32) (h:float32) seed=
        for p,q,n in [V(-A,0.f,B),V(A,0.f,B),V.UnitZ;V(A,0.f,B),V(A,0.f,-B),V.UnitX;V(A,0.f,-B),V(-A,0.f,-B),-V.UnitZ;V(-A,0.f,-B),V(-A,0.f,B),-V.UnitX] do
            let len=V.Distance(p,q)*m
            let o=V(cx,0.f,cz)
            let k=Vector4(len,h*m,seed,float32 brick)
            let v (p:V) u y=struct((p+o+V(0.f,y,0.f))*m,Vector2(u,y*m))
            for struct(p,u) in [|v p 0.f 0.f;v q len 0.f;v q len h;v p 0.f 0.f;v q len h;v p 0.f h|] do d.Put(p,n,3,red,u,k)
        // Cornice and a low parapet.
        for y,e,t in [h-0.55f,0.55f,0.40f;h-0.15f,0.85f,0.35f] do
            box d cx y cz (2.f*(A+e)) t (2.f*(B+e)) plain stone
    /// Steep slate slopes with a flat top edged in copper.
    let mansard cx cz (A:float32) (B:float32) y0 y1 (run:float32)=
        let at side s t=
            let e=run*t*(1.6f-0.6f*t)
            let a,b=A-e,B-e
            let y=mix y0 y1 t
            match side with 0->V(cx+s*a,y,cz+b) | 1->V(cx-s*a,y,cz-b) | 2->V(cx+a,y,cz-s*b) | _->V(cx-a,y,cz+s*b)
        for side in 0..3 do
            surf d 1 5 tile slate (fun u t->at side (u*2.f-1.f) t) (fun u t->let q=at side (u*2.f-1.f) t in Vector2((if side<2 then q.X else q.Z)*m,t*(y1-y0)*1.2f*m))
        let e=run
        quad d (V(cx-A+e,y1,cz+B-e)) (V(cx+A-e,y1,cz+B-e)) (V(cx+A-e,y1,cz-B+e)) (V(cx-A+e,y1,cz-B+e)) 5 (hex 0x7d8584)
        for side in 0..3 do beam d (at side -1.f 1.f) (at side 1.f 1.f) 0.6f 0.55f plain copper
    /// Dormer windows with white surrounds in the slate.
    let lucarne x z y s=
        box d x y z 2.3f 2.5f 1.8f plain stone
        quad d (V(x-0.7f,y+0.35f,z+s*0.93f)) (V(x+0.7f,y+0.35f,z+s*0.93f)) (V(x+0.7f,y+1.95f,z+s*0.93f)) (V(x-0.7f,y+1.95f,z+s*0.93f)) plain (hex 0x2a3238)
        let a,b,c=V(x-1.5f,y+2.5f,z+s*1.0f),V(x+1.5f,y+2.5f,z+s*1.0f),V(x,y+3.6f,z+s*1.0f)
        d.Tri(a*m,b*m,c*m,plain,stone,Vector2.Zero,Vector2.Zero,Vector2.Zero)
        let back=V(0.f,0.f,-s*2.6f)
        quad d a c (c+back) (a+back) plain copper
        quad d c b (b+back) (c+back) plain copper
    /// An eight-sided turret with narrow windows between the bands.
    let turret x z (r:float32) h=
        d.Prism(V(x,0.f,z)*m,r*m,r*m,h*m,8,plain,red,true)
        let floors=int(h/5.f)
        for f in 0..floors do
            let y=min (h-0.4f) (5.3f*float32 f)
            for e,t in [0.f,0.5f;1.75f,0.24f;3.1f,0.24f] do
                if y+e<h-0.3f then d.Prism(V(x,y+e,z)*m,(r+(if e=0.f then 0.28f else 0.07f))*m,(r+(if e=0.f then 0.28f else 0.07f))*m,t*m,8,plain,stone,true)
            if y+4.2f<h then
                for k in 0..7 do
                    let a=(float32 k+0.5f)*tau/8.f
                    let n=V(cos a,0.f,sin a)
                    let s=V(-sin a,0.f,cos a)*(r*0.19f)
                    let c=V(x,y,z)+n*(r*cos(tau/16.f)+0.10f)
                    let up h=V(0.f,h,0.f)
                    quad d (c-s*1.35f+up 1.05f) (c+s*1.35f+up 1.05f) (c+s*1.35f+up 4.15f) (c-s*1.35f+up 4.15f) plain stone
                    let c=c+n*0.05f
                    quad d (c-s+up 1.25f) (c+s+up 1.25f) (c+s+up 3.9f) (c-s+up 3.9f) plain (hex 0x2a3238)
    /// A tall opening under a round arch, set in stone, on a wall that faces south or north.
    let portal x z s (half:float32) (spring:float32) depth=
        let disc r top off code col=
            let p=ResizeArray [V(x-r,0.f,z+s*off);V(x+r,0.f,z+s*off)]
            for i in 0..12 do
                let a=float32 i*MathF.PI/12.f
                p.Add(V(x+r*cos a,top+r*sin a,z+s*off))
            for i in 1..p.Count-2 do d.Tri(p[0]*m,p[i]*m,p[i+1]*m,code,col,Vector2.Zero,Vector2.Zero,Vector2.Zero)
        disc (half+0.75f) spring depth plain stone
        disc half spring (depth+0.06f) plain (hex 0x20262b)
        // Glazing bars and a transom.
        for i in -1..1 do box d (x+float32 i*half*0.5f) 0.f (z+s*(depth+0.10f)) 0.14f (spring+half*(if i=0 then 0.95f else 0.80f)) 0.10f plain (hex 0x8f8a7c)
        box d x (spring-0.15f) (z+s*(depth+0.10f)) (2.f*half) 0.28f 0.12f plain (hex 0x8f8a7c)
        box d x (spring+half+0.2f) (z+s*(depth+0.1f)) 0.8f 1.2f 0.4f plain stone
    let wing x0 x1=
        let c,a=(x0+x1)*0.5f,(x1-x0)*0.5f
        block c -1.5f a 9.5f 16.2f 0.31f
        mansard c -1.5f a 9.5f 16.4f 22.6f 3.4f
        let n=int((x1-x0)/8.4f)
        for i in 0..n-1 do
            let x=x0+(x1-x0)*(float32 i+0.5f)/float32 n
            lucarne x 7.2f 17.4f 1.f
            lucarne x -10.2f 17.4f -1.f
        for i in 0..n/3-1 do
            let x=x0+(x1-x0)*(float32 i+0.5f)/float32(n/3)
            box d x 22.4f -4.f 1.6f 3.2f 1.2f plain (hex 0x8a4a38)
            box d x 25.4f -4.f 1.9f 0.4f 1.5f plain stone
    wing -159.f -116.f;wing -88.f -20.f;wing 20.f 88.f;wing 116.f 159.f
    // Pavilions at both ends.
    for s in [-1.f;1.f] do
        block (s*151.f) 0.f 9.f 12.f 17.4f 0.31f
        mansard (s*151.f) 0.f 9.f 12.f 17.6f 26.f 5.2f
        lucarne (s*151.f) 10.2f 18.8f 1.f
    // Middle pavilion with the entrance of the imperial family.
    block 0.f 1.f 20.5f 13.5f 17.6f 0.31f
    mansard 0.f 1.f 20.5f 13.5f 17.8f 26.6f 6.2f
    block 0.f 6.5f 7.5f 11.f 20.6f 0.31f
    for s in [-1.f;1.f] do
        dormer d {Tile=slate;Rim=stone;Under=stone;Ridge=copper;Board=stone;Ornament=stone} 0 0.f 18.2f 8.2f 20.6f 5.4f 10.5f false red false
        for x in [-15.f;15.f] do lucarne x 12.2f 19.2f 1.f
        turret (s*8.4f) 17.4f 1.35f 23.4f
        d.Prism(V(s*8.4f,23.4f,17.4f)*m,1.6f*m,0.2f*m,2.6f*m,8,plain,copper,true)
    for x in [-4.6f;0.f;4.6f] do portal x 17.5f 1.f 1.5f 4.1f 0.12f
    // The carriage porch: a flat roof on paired columns, open to all sides.
    let pale=hex 0xb4ad9d
    box d 0.f 0.f 20.4f 13.f 0.35f 6.4f plain (hex 0x8d877a)
    box d 0.f 5.5f 20.4f 13.4f 0.9f 6.8f plain pale
    box d 0.f 6.4f 20.4f 13.8f 0.18f 7.2f plain (hex 0x7f8d86)
    for x in [-5.9f;-5.1f;-2.1f;-1.3f;1.3f;2.1f;5.1f;5.9f] do post d x 0.35f 23.1f 0.30f 5.2f plain pale
    for x in [-5.9f;5.9f] do post d x 0.35f 20.2f 0.30f 5.2f plain pale
    // The two halls under their domes.
    for s in [-1.f;1.f] do
        let cx=s*102.f
        block cx 0.f 14.4f 13.6f 18.2f 0.31f
        for x in [-1.f;1.f] do
            for z in [-1.f;1.f] do
                let px,pz=cx+x*13.6f,z*12.8f
                turret px pz 2.9f 20.8f
                d.Prism(V(px,20.9f,pz)*m,3.1f*m,1.9f*m,2.6f*m,8,tile,slate,true)
                d.Prism(V(px,23.5f,pz)*m,1.9f*m,0.15f*m,2.6f*m,8,plain,copper,true)
        mansard cx 0.f 13.6f 12.8f 18.4f 21.6f 2.2f
        // Three great arches lead into the hall; a gable breaks the eaves above them.
        for w in [-1.f;1.f] do
            for x in [-5.7f;0.f;5.7f] do portal (cx+x) (w*13.6f) w 2.05f 7.6f 0.16f
            box d cx 11.0f (w*14.f) 19.f 0.5f 1.2f plain stone
            let g x y=V(cx+x,y,w*13.9f)
            d.Tri(g -6.4f 18.0f*m,g 6.4f 18.0f*m,g 0.f 23.0f*m,plain,red,Vector2.Zero,Vector2.Zero,Vector2.Zero)
            for a,b in [g -7.0f 17.9f,g 0.f 23.4f;g 7.0f 17.9f,g 0.f 23.4f] do beam d a b 0.7f 0.8f plain stone
            let back=V(0.f,0.f,-w*4.5f)
            for a,b in [g -6.8f 18.0f,g 0.f 23.3f;g 0.f 23.3f,g 6.8f 18.0f] do quad d a b (b+back) (a+back) tile slate
            // The station clock.
            let c=V(cx,19.9f,w*14.0f)
            for r,o,col in [1.35f,0.05f,stone;1.10f,0.12f,hex 0xf2efe4] do
                for i in 0..19 do
                    let e i=let a=float32 i*tau/20.f in (c+V(r*cos a,r*sin a,w*o))*m
                    for p in [(c+V(0.f,0.f,w*o))*m;e i;e(i+1)] do d.Put(p,V(0.f,0.f,w),plain,col,Vector2.Zero)
            beam d (c+V(0.f,0.f,w*0.16f)) (c+V(0.f,0.85f,w*0.16f)) 0.10f 0.03f plain (hex 0x22272b)
            beam d (c+V(0.f,0.f,w*0.16f)) (c+V(w*0.52f,0.25f,w*0.16f)) 0.13f 0.03f plain (hex 0x22272b)
        let ring r y k=let a=(float32 k+0.5f)*tau/8.f in V(cx+r*cos a,y,r*sin a)
        // Drum with round-headed windows.
        for k in 0..7 do
            let a,b=ring 11.2f 21.f k,ring 11.2f 21.f (k+1)
            let up h=V(0.f,h,0.f)
            quad d a b (b+up 3.2f) (a+up 3.2f) plain red
            for y,t in [0.f,0.35f;2.9f,0.55f] do
                let g=1.03f
                let o=V(cx,0.f,0.f)
                quad d (o+(a-o)*V(g,1.f,g)+up y) (o+(b-o)*V(g,1.f,g)+up y) (o+(b-o)*V(g,1.f,g)+up(y+t)) (o+(a-o)*V(g,1.f,g)+up(y+t)) plain stone
            for f in [0.30f;0.70f] do
                let p=V.Lerp(a,b,f)
                let t=V.Normalize(b-a)
                let out=V.Normalize(V(p.X-cx,0.f,p.Z))*0.12f
                quad d (p-t*0.75f+out+up 0.7f) (p+t*0.75f+out+up 0.7f) (p+t*0.75f+out+up 2.5f) (p-t*0.75f+out+up 2.5f) plain (hex 0x2a3238)
        // Eight curved faces; copper follows every arris.
        let bulge t=11.6f*MathF.Pow(max 0.f (1.f-t*t*0.94f),0.62f)
        let at k (f:float32) (t:float32)=
            let r=bulge t
            let a:V=ring r (24.2f+8.0f*t) k
            let b:V=ring r (24.2f+8.0f*t) (k+1)
            a+(b-a)*f
        for k in 0..7 do
            surf d 1 10 tile slate (fun u t->at k u t) (fun u t->Vector2(float32 k*2.f+u*1.1f*bulge t/11.6f,t*1.7f))
            for i in 0..9 do beam d (at k 0.f (float32 i/10.f)) (at k 0.f (float32(i+1)/10.f)) 0.5f 0.5f plain copper
            // Small round lights in every face, low on the curve.
            do
                let c=at k 0.5f 0.20f
                let n=V.Normalize(V(c.X-cx,3.6f,c.Z))
                let t=V.Normalize(at k 1.f 0.20f-at k 0.f 0.20f)
                let w=V.Cross(t,n)
                for r,o,col in [0.92f,0.40f,copper;0.62f,0.48f,hex 0x2a3238] do
                    for i in 0..15 do
                        let e i=let a=float32 i*tau/16.f in (c+n*o+t*(r*cos a)+w*(r*sin a))*m
                        for p in [(c+n*o)*m;e i;e(i+1)] do d.Put(p,n,plain,col,Vector2.Zero)
        d.Prism(V(cx,32.0f,0.f)*m,3.1f*m,2.7f*m,1.2f*m,8,plain,copper,true)
        d.Prism(V(cx,33.2f,0.f)*m,1.7f*m,0.25f*m,1.7f*m,8,plain,copper,true)
        beam d (V(cx,34.6f,0.f)) (V(cx,38.f,0.f)) 0.16f 0.16f plain (hex 0xd8d2c4)
    upload d.Data

/// A surface of revolution: heights and radii from below to above, smooth between them.
let private lathe (d:Draft) cx cz sides code col (profile:struct(float32*float32)[])=
    let n=profile.Length-1
    surf d sides n code col (fun u v->
        let x=v*float32 n
        let i=min (n-1) (int x)
        let struct(y0,r0)=profile[i]
        let struct(y1,r1)=profile[i+1]
        let t=x-float32 i
        let r,a=mix r0 r1 t,u*tau
        V(cx+r*cos a,mix y0 y1 t,cz-r*sin a)) (fun _ _->Vector2.Zero)

/// A block over any outline, with floors of ribbon windows between pale spandrels.
let private ribbons (d:Draft) (ring:Vector2[]) y0 (floors:int) (storey:float32) (sill:float32) wall roofCol=
    let n=ring.Length
    let mid=(ring |> Array.fold(fun (s:Vector2) p->s+p) Vector2.Zero)/float32 n
    let grown e=ring |> Array.mapi(fun i p->
        let a,b=ring[(i+n-1)%n],ring[(i+1)%n]
        let side (p:Vector2) (q:Vector2)=let e=Vector2.Normalize(q-p) in let s=Vector2(e.Y,-e.X) in if Vector2.Dot(s,p-mid)<0.f then -s else s
        let u,w=side a p,side p b
        let m=Vector2.Normalize(u+w)
        p+m*(e/max 0.4f (Vector2.Dot(m,u))))
    let turn=ring |> Array.mapi(fun i p->let q=ring[(i+1)%n] in p.X*q.Y-q.X*p.Y) |> Array.sum
    let wallAt (r:Vector2[]) lo hi code col=
        for i in 0..n-1 do
            let p,q=(if turn>0.f then r[(i+1)%n],r[i] else r[i],r[(i+1)%n])
            quad d (V(p.X,lo,p.Y)) (V(q.X,lo,q.Y)) (V(q.X,hi,q.Y)) (V(p.X,hi,p.Y)) code col
    let lid (r:Vector2[]) y col=
        for i in 0..n-1 do
            let p,q=(if turn>0.f then r[(i+1)%n],r[i] else r[i],r[(i+1)%n])
            d.Tri(V(mid.X,y,mid.Y)*m,V(p.X,y,p.Y)*m,V(q.X,y,q.Y)*m,plain,col,Vector2.Zero,Vector2.Zero,Vector2.Zero)
    let outer,inner=grown 0.f,grown -0.45f
    let top=y0+float32 floors*storey
    for f in 0..floors-1 do
        let y=y0+float32 f*storey
        wallAt inner (y+sill) (y+storey) plain (if f=0 then hex 0x3a3f42 else hex 0x2f3a42)
        wallAt outer y (y+sill) plain wall
        lid outer (y+sill) (dim wall 0.8f)
        lid outer y (dim wall 0.6f)
        // Mullions, lit rooms and blinds break up the glass.
        for i in 0..n-1 do
            let p,q=(if turn>0.f then inner[(i+1)%n],inner[i] else inner[i],inner[(i+1)%n])
            let len=Vector2.Distance(p,q)
            let bays=max 1 (int(len/3.1f))
            let dir=(q-p)/len
            let out=Vector2(-dir.Y,dir.X)
            for k in 0..bays-1 do
                let a=p+dir*(len*(float32 k+0.06f)/float32 bays)+out*0.05f
                let b=p+dir*(len*(float32 k+0.94f)/float32 bays)+out*0.05f
                let dice=(k*37+i*19+f*53)%11
                let col=if f=0 then (if dice<5 then hex 0x6d675b else hex 0x4c5257) elif dice<3 then hex 0x6c7377 elif dice<5 then hex 0x55616a else hex 0x3b4851
                quad d (V(a.X,y+sill,a.Y)) (V(b.X,y+sill,b.Y)) (V(b.X,y+storey,b.Y)) (V(a.X,y+storey,a.Y)) plain col
    wallAt outer top (top+1.1f) plain wall
    wallAt (grown -0.5f) top (top+1.1f) plain (dim wall 0.85f)
    lid outer (top+0.25f) roofCol
    for i in 0..n-1 do
        let r=grown -0.25f
        let p,q=r[i],r[(i+1)%n]
        beam d (V(p.X,top+1.1f,p.Y)) (V(q.X,top+1.1f,q.Y)) 0.55f 0.16f plain (dim wall 1.05f)

/// Kyoto: a building of 31 m with a tower of 100 m on it, a tapering white tube 10 to 5.5 m
/// wide that needs no frame, with its saucer 100 m above the street.
let kyoto()=
    let d=Draft()
    d.Loose()
    let k=7.83f
    let ring=[|2.88f,-2.81f;2.99f,2.06f;2.18f,2.92f;-3.67f,3.00f;-3.79f,2.94f;-3.65f,-2.77f|] |> Array.map(fun (x,z)->Vector2(x*k,z*k))
    let white,vermilion,glass=hex 0xd3cfc5,hex 0xc8502c,hex 0x27323a
    ribbons d ring 0.f 8 3.75f 1.75f (hex 0xc9c2b2) (hex 0x918d84)
    let cx,cz= -1.f,0.f
    // Plant and lounge around the foot.
    lathe d cx cz 40 plain (hex 0xbfb9ab) [|struct(30.f,15.2f);struct(32.6f,15.2f)|]
    lathe d cx cz 40 plain glass [|struct(32.6f,14.7f);struct(34.6f,14.7f)|]
    lathe d cx cz 40 plain (hex 0xc9c4b7) [|struct(34.6f,15.6f);struct(35.3f,15.6f)|]
    lathe d cx cz 40 plain (hex 0xa7a295) [|struct(35.3f,15.6f);struct(35.5f,8.f)|]
    for x,z,w,l,h in [14.f,-12.f,7.f,8.f,3.4f;-20.f,13.f,8.f,6.f,2.8f;14.f,14.f,6.f,5.f,2.4f;-20.f,-13.f,7.f,6.f,3.1f] do
        box d x 30.2f z w h l plain (hex 0xb7b1a4)
        box d x (30.2f+h) z (w*0.6f) 0.5f (l*0.6f) plain (hex 0x7d8080)
    // The candle.
    lathe d cx cz 48 enamel white [|struct(35.4f,9.4f);struct(36.4f,8.0f);struct(38.f,6.9f);struct(40.5f,6.05f);struct(44.f,5.45f);struct(50.f,4.95f);struct(58.f,4.50f);struct(68.f,4.02f);struct(78.f,3.60f);struct(87.f,3.22f);struct(93.f,3.00f);struct(94.6f,3.05f);struct(96.f,3.7f);struct(97.4f,5.3f);struct(98.6f,7.2f);struct(99.3f,8.3f)|]
    // Portholes climb the shaft on four sides.
    for q in 0..3 do
        for i in 0..11 do
            let y=43.f+4.2f*float32 i
            let r=(if y<50.f then mix 5.55f 4.95f ((y-43.f)/7.f) elif y<68.f then mix 4.95f 4.02f ((y-50.f)/18.f) else mix 4.02f 3.0f ((y-68.f)/25.f))+0.03f
            let a=float32 q*tau/4.f+0.5f
            let n=V(cos a,0.f,-sin a)
            let t=V(-sin a,0.f,-cos a)
            let c=V(cx,y,cz)+n*r
            for j in 0..9 do
                let e j=let b=float32 j*tau/10.f in (c+t*(0.42f*cos b)+V(0.f,0.42f*sin b,0.f))*m
                for p in [c*m;e j;e(j+1)] do d.Put(p,n,plain,glass,Vector2.Zero)
    // Saucer: a rim, a band of windows leaning out, vermilion above it, a smaller storey on top.
    lathe d cx cz 48 enamel white [|struct(99.3f,8.7f);struct(100.4f,8.8f)|]
    lathe d cx cz 48 plain (dim white 0.7f) [|struct(99.3f,8.0f);struct(99.3f,8.7f)|]
    lathe d cx cz 48 9 (hex 0x5c7480) [|struct(100.4f,8.3f);struct(103.4f,8.7f)|]
    for i in 0..23 do
        let a=float32 i*tau/24.f
        let n=V(cos a,0.f,-sin a)
        beam d (V(cx,100.4f,cz)+n*8.42f) (V(cx,103.4f,cz)+n*8.82f) 0.24f 0.16f plain white
    lathe d cx cz 48 enamel vermilion [|struct(103.4f,9.1f);struct(105.1f,9.1f)|]
    lathe d cx cz 48 plain (dim vermilion 0.6f) [|struct(103.4f,8.6f);struct(103.4f,9.1f)|]
    lathe d cx cz 48 enamel white [|struct(105.1f,9.1f);struct(105.7f,7.4f);struct(106.0f,5.6f)|]
    lathe d cx cz 40 plain glass [|struct(106.0f,5.3f);struct(107.9f,5.3f)|]
    lathe d cx cz 40 enamel vermilion [|struct(107.9f,5.8f);struct(109.1f,5.8f)|]
    lathe d cx cz 40 enamel white [|struct(109.1f,5.8f);struct(109.8f,4.4f);struct(110.8f,2.6f);struct(113.2f,2.2f)|]
    for i in 0..5 do
        let y=113.2f+3.0f*float32 i
        let r y=1.25f-0.95f*(y-113.2f)/18.f
        lathe d cx cz 16 enamel (if i%2=0 then vermilion else white) [|struct(y,r y);struct(y+3.0f,r(y+3.f))|]
    box d cx 131.1f cz 0.5f 0.5f 0.5f 11 (hex 0xff5a40)
    upload d.Data

/// Tokyo Tower at its true size: 333 m, legs 88 m apart, decks at 150 and 250 m, seven bands of
/// orange and white. The legs are lattice masts themselves until they grow together.
let tokyo()=
    let d=Draft()
    d.Loose()
    let orange,white=hex 0xc4472a,hex 0xd6d3ca
    let paint y=if int(y/47.57f)%2=0 then orange else white
    // Half the distance between the legs.
    let curve=[|struct(0.f,44.f);struct(18.f,37.6f);struct(38.f,31.4f);struct(60.f,25.6f);struct(84.f,20.4f);struct(108.f,16.3f);struct(130.f,13.4f);struct(150.f,11.4f);struct(175.f,9.1f);struct(200.f,7.2f);struct(225.f,5.7f);struct(250.f,4.5f);struct(262.f,3.4f)|]
    let half y=
        let i=max 1 (min (curve.Length-1) (Array.FindIndex(curve,fun (struct(h,_))->h>=y)))
        let struct(a,p)=curve[i-1]
        let struct(b,q)=curve[i]
        mix p q (Math.Clamp((y-a)/(b-a),0.f,1.f))
    let strut a b (w:float32)=beam d a b w w plain (paint((a:V).Y*0.5f+(b:V).Y*0.5f))
    let corners=[|1.f,1.f;1.f,-1.f;-1.f,-1.f;-1.f,1.f|]
    // Lattice legs.
    let joined=112.f
    let thick y=mix 4.3f 1.9f (min 1.f (y/joined))
    let levels=[|0.f;8.f;16.5f;25.f;33.5f;42.f;50.5f;59.f;67.f;75.f;83.f;90.5f;98.f;105.f;112.f|]
    for sx,sz in corners do
        let at y (i:int)=
            let a,b=corners[i%4]
            let h,t=half y,thick y
            V(sx*h+a*t*0.5f,y,sz*h+b*t*0.5f)
        for l in 1..levels.Length-1 do
            let y0,y1=levels[l-1],levels[l]
            for i in 0..3 do
                strut (at y0 i) (at y1 i) (mix 1.35f 0.85f (y0/joined))
                strut (at y1 i) (at y1 (i+1)) 0.45f
                strut (at y0 i) (at y1 (i+1)) 0.42f
                strut (at y0 (i+1)) (at y1 i) 0.42f
        // Feet of concrete.
        box d (sx*44.6f) 0.f (sz*44.6f) 8.4f 2.6f 8.4f plain (hex 0xa39e92)
    // Trusses between the legs, and crosses over every field.
    let face side u y z=match side with 0->V(u,y,z) | 1->V(-u,y,-z) | 2->V(z,y,-u) | _->V(-z,y,u)
    let ties=[|42.f;59.f;75.f;90.5f;105.f|]
    for side in 0..3 do
        for i in 0..ties.Length-1 do
            let y=ties[i]
            let h=half y
            let inner=h-thick y*0.5f
            for z in [h+thick y*0.5f;h-thick y*0.5f] do
                strut (face side -inner y z) (face side inner y z) 0.75f
                strut (face side -(inner+0.4f) (y-4.2f) z) (face side (inner+0.4f) (y-4.2f) z) 0.75f
                let n=max 4 (int(inner/2.4f)*2)
                for k in 0..n-1 do
                    let a,b= -inner+2.f*inner*float32 k/float32 n,-inner+2.f*inner*float32(k+1)/float32 n
                    if k%2=0 then strut (face side a (y-4.2f) z) (face side b y z) 0.36f else strut (face side a y z) (face side b (y-4.2f) z) 0.36f
            if i>0 then
                let y0=ties[i-1]
                let h0=half y0
                let a,b=h0-thick y0*0.5f,h-thick y*0.5f
                for s in [-1.f;1.f] do strut (face side (s*a) y0 h0) (face side (-s*b) (y-4.2f) h) 0.62f
        // Arches spring from leg to leg above the building.
        let arch t=
            let a=(1.f-t)*MathF.PI
            face side (33.f*cos a) (15.f+22.6f*MathF.Pow(sin a,0.8f)) (mix 38.4f 32.4f (sin a))
        for k in 0..15 do strut (arch(float32 k/16.f)) (arch(float32(k+1)/16.f)) 0.7f
    // The shaft above, one frame of four posts.
    let panels=ResizeArray [joined]
    while panels[panels.Count-1]<248.f do
        let y=panels[panels.Count-1]
        panels.Add(min 253.f (y+max 5.2f (half y*0.92f)))
    for l in 1..panels.Count-1 do
        let y0,y1=panels[l-1],panels[l]
        for side in 0..3 do
            let h0,h1=half y0+0.7f,half y1+0.7f
            strut (face side h0 y0 h0) (face side h1 y1 h1) (mix 1.7f 0.8f ((y0-joined)/140.f))
            strut (face side -h1 y1 h1) (face side h1 y1 h1) 0.6f
            strut (face side 0.f y0 h0) (face side h1 y1 h1) 0.45f
            strut (face side 0.f y0 h0) (face side -h1 y1 h1) 0.45f
            strut (face side 0.f y0 h0) (face side 0.f y1 h1) 0.38f
    // Lifts in their shaft, with the stairs around it.
    for y0,y1 in [22.f,140.f;158.f,246.f] do
        let w=if y0<100.f then 3.6f else 1.7f
        for i in 0..3 do
            let a,b=corners[i]
            let c,e=corners[(i+1)%4]
            beam d (V(a*w,y0,b*w)) (V(a*w,y1,b*w)) 0.5f 0.5f plain (hex 0xb9bbb7)
            let steps=int((y1-y0)/5.f)
            for k in 0..steps do
                let y=y0+(y1-y0)*float32 k/float32 steps
                beam d (V(a*w,y,b*w)) (V(c*w,y,e*w)) 0.34f 0.34f plain (hex 0xb9bbb7)
        box d 0.f y0 0.f (w*1.1f) (y1-y0) (w*1.1f) plain (hex 0x80878a)
    // Main deck: two glazed storeys between white belts.
    let deck y h (half:float32) code col=
        let c=half*0.80f
        let ring=[|V(c,0.f,half);V(half,0.f,c);V(half,0.f,-c);V(c,0.f,-half);V(-c,0.f,-half);V(-half,0.f,-c);V(-half,0.f,c);V(-c,0.f,half)|]
        for i in 0..7 do
            let a,b=ring[i],ring[(i+1)%8]
            let up=V.UnitY
            quad d (a+up*y) (b+up*y) (b+up*(y+h)) (a+up*(y+h)) code col
            d.Tri(V(0.f,y+h,0.f)*m,(a+up*(y+h))*m,(b+up*(y+h))*m,plain,dim col 0.92f,Vector2.Zero,Vector2.Zero,Vector2.Zero)
            d.Tri(V(0.f,y,0.f)*m,(b+up*y)*m,(a+up*y)*m,plain,dim col 0.6f,Vector2.Zero,Vector2.Zero,Vector2.Zero)
        ring
    let belt=hex 0xd2cfc6
    deck 138.4f 2.2f 13.6f plain (hex 0x9a9c99) |> ignore
    deck 140.6f 2.0f 16.6f plain belt |> ignore
    for y in [142.6f;147.6f] do
        let ring=deck y 3.4f 16.1f 9 (hex 0x5f7884)
        for i in 0..7 do
            let a,b=ring[i],ring[(i+1)%8]
            let n=max 2 (int(V.Distance(a,b)/2.4f))
            for k in 0..n do
                let p=V.Lerp(a,b,float32 k/float32 n)*1.004f
                beam d (p+V.UnitY*y) (p+V.UnitY*(y+3.4f)) 0.26f 0.26f plain belt
    deck 146.0f 1.6f 16.6f plain belt |> ignore
    deck 151.0f 2.2f 16.8f plain belt |> ignore
    deck 153.2f 3.6f 11.8f plain (hex 0xbdbab1) |> ignore
    railing d (15.4f,15.4f) 153.2f 1.6f 2.4f belt
    // Top deck.
    lathe d 0.f 0.f 24 enamel belt [|struct(244.6f,4.6f);struct(246.4f,6.6f);struct(247.4f,7.0f)|]
    lathe d 0.f 0.f 24 9 (hex 0x5f7884) [|struct(247.4f,6.7f);struct(250.4f,6.9f)|]
    lathe d 0.f 0.f 24 enamel belt [|struct(250.4f,7.2f);struct(251.8f,7.1f);struct(253.0f,5.2f);struct(253.4f,3.0f)|]
    // Aerials: a lattice mast with panels, then the slender tip.
    let mast y=if y<286.f then mix 2.6f 1.7f ((y-253.f)/33.f) else mix 1.3f 0.35f ((y-286.f)/47.f)
    let mutable y=253.f
    while y<332.5f do
        let next=min 333.f (y+(if y<286.f then 3.6f else 4.2f))
        for i in 0..3 do
            let a,b=corners[i]
            let c,e=corners[(i+1)%4]
            let p,q=mast y,mast next
            strut (V(a*p,y,b*p)) (V(a*q,next,b*q)) 0.55f
            strut (V(a*p,y,b*p)) (V(c*q,next,e*q)) 0.30f
            strut (V(a*q,next,b*q)) (V(c*q,next,e*q)) 0.38f
        if y<322.f && y>256.f then
            let w=mast y
            for side in 0..3 do
                let p=face side 0.f (y+0.4f) (w+0.55f)
                box d p.X p.Y p.Z (if side<2 then w*1.5f else 0.35f) 2.7f (if side<2 then 0.35f else w*1.5f) plain (dim (paint y) 1.04f)
        y<-next
    for y,h in [333.f,0.3f;286.f,1.6f;157.f,11.f] do
        for sx,sz in corners do box d (sx*h) y (sz*h) 0.6f 0.6f 0.6f 11 (hex 0xff4a35)
    // Foot Town, four floors of shops between the legs.
    let a=34.1f*MathF.PI/180.f
    let ring=
        [|-3.86f,-4.91f;4.23f,0.56f;1.03f,5.35f;-7.11f,-0.10f|] |> Array.map(fun (x,z)->
            let x,z=(x+1.48f)*7.763f,(z-0.40f)*7.763f
            Vector2(x*cos a+z*sin a,z*cos a-x*sin a))
    ribbons d ring 0.f 4 5.2f 2.7f (hex 0xc6bfae) (hex 0x8f8c84)
    for x,z,w,l,h in [-20.f,6.f,9.f,7.f,3.2f;18.f,-7.f,10.f,6.f,2.8f;22.f,9.f,6.f,6.f,3.6f;-24.f,-8.f,7.f,8.f,2.4f] do
        box d x 21.f z w h l plain (hex 0xb3aea2)
        box d x (21.f+h) z (w*0.5f) 0.6f (l*0.5f) plain (hex 0x7d8080)
    upload d.Data
