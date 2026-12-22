module Rail3D.Duel

open System
open System.Numerics
open Raylib_cs
open Rail3D.Scene
open Rail3D.Spectacle

let length=42.f
let beats=[|12.f;21.f;31.5f|]
// Resolve from the recorded input slots. A negative slot means the player has not answered.
let window=0.65f
let cpu=[|62;74;85|]
let pointsAt dt=max 0 (100-int(abs dt*300.f))
let needle j dt=
    let x=max -1.f (min 1.f (dt/window))
    if j=1 then -x elif j=2 then x*(1.35f-0.35f*abs x) else x
let winner paired (scores:int[])=
    let mutable balance=0
    let mutable margin=0
    let mutable rounds=0
    for j=0 to 2 do
        let a,b=scores[2*j],scores[2*j+1]
        if a>=0 && b>=0 then
            rounds<-rounds+1
            margin<-margin+b-a
            balance<-balance+(if b>a || (not paired && a=b) then 1 elif a>b then -1 else 0)
    if abs balance>3-rounds then Some(balance>0)
    elif rounds=3 then Some(margin>=0)
    else None

let audit()=
    if winner true [|90;90;80;60;60;99|]<>Some true || winner true [|80;60;90;80;-1;-1|]<>Some false || winner true [|60;60;45;55;-1;-1|]<>None then failwith "Duel tiebreak"
    for j=0 to 2 do
        if abs(needle j window)<>1.f || needle j -window <> -(needle j window) || pointsAt 0.4f<>0 || pointsAt -0.4f<>0 || pointsAt 0.f<>100 then failwith "Duel timing"
    printfn "PASS Symmetric duel windows, early decision, aggregate tiebreak"

let gold=0xff8426
let blue=0x128cff
let y h=V(0.f,h,0.f)
let disk p axis t r width c=
    let u=V.Normalize(V.Cross(axis,V.UnitY))
    let v=V.Cross(axis,u)
    let at a d=p+(u*cos a+v*sin a)*d
    for j in 0..63 do
        let a=t+tau*float32 j/64.f
        ray (at a r) (at (a+tau/64.f) r) width c
        if j%2=0 then ray (at a (r+width*3.f)) (at a (r+width*(if j%8=0 then 13.f else 6.f))) width c

type Encounter(strike:Strike,fourth:Fourth.System4)=
    let mutable target=0.,0.
    let mutable age=0.f
    let mutable active=false
    let mutable station=""

    let mutable mode="watch"
    let mutable points=[||] : int[]
    let mutable persist=ignore
    let score j side=max 0 points[j*2+side]
    let defended j=score j 1>=score j 0
    let mutable abbreviated=false
    let saved()=winner (mode="versus") points |> Option.defaultValue false
    let burst (p:V) dt col size=
        if dt>=0.f && dt<2.f then
            let fade=1.f-ease 0.04f 1.85f dt
            for i in 1..84 do
                let a=float32 i*2.4f
                let u=sin(19.f*a)
                let v=V(sin a,u,cos a)*((12.f+8.f*sin(a*7.f))*size)
                let pt s=p+v*s-y(6.f*s*s)
                ray (pt dt) (pt(max 0.f (dt-0.12f))) (0.049f*fade*size) (alpha (if i%4=0 then 0xffffc7 else col) fade)
            ring p (size*(1.f+24.f*dt)) (0.22f*fade) (alpha col fade)
            sphere p (size*(0.3f+4.f*dt)) (alpha 0xffead0 (1.f-ease 0.f 0.46f dt))
    let beam (a:V) (b:V) rad tint=
        if rad>0.01f && V.DistanceSquared(a,b)>0.05f then
            ray a b (rad*0.34f) (rgb 0xffffec)
            // The glow falls off softly, without an edge.
            for i in 0..8 do
                let k=float32 i/8.f
                ray a b (rad*(0.46f+1.75f*k*k)) (alpha tint (0.34f*(1.f-k)*(1.f-k)+0.012f))
            let dir=V.Normalize(b-a)
            let u=V.Normalize(V.Cross(dir,V.UnitZ))
            let v=V.Cross(dir,u)
            let coil k s=
                let ang=s+k*15.f-age*13.f
                blend a b k+(u*sin ang+v*cos ang)*rad*(1.f+0.25f*sin(37.f*k+age*23.f))
            for i in 0..31 do
                for j=0 to 1 do
                    let c=float32 j*3.14f
                    let z=float32 i/32.f
                    ray (coil z c) (coil (z+0.03125f) c) (0.064f*rad) (alpha tint 0.83f)
    member val ShortIntro=false with get,set
    member _.Decided=abbreviated
    member _.Threshold j=
        if mode="versus" then cpu[j] else max 0 points[j*2+(if mode="attack" then 1 else 0)]
    member _.Active=active
    member _.Target=target
    member _.Age=age
    member _.Name=station
    member _.Mode=mode
    member _.Saved=saved()
    member _.Score(j,side)=points[j*2+side]
    member _.Defended j=defended j
    member this.Start(name,xy,kind,values,save)=
        station<-name;target<-xy;mode<-kind;points<-values;persist<-save
        abbreviated<-false; this.ShortIntro<-false;age<-0.f;active<-true
    member this.Preview(name,xy,play)=
        if play then this.Start(name,xy,"drill",[|cpu[0];-1;cpu[1];-1;cpu[2];-1|],ignore)
        else this.Start(name,xy,"watch",[|56;96;91;49;75;100|],ignore)
    member _.Stop()=active<-false;persist<-ignore
    member _.Tick(dt:float)=
        let prev=age
        age<-age+float32 dt
        for j=0 to 2 do
            if not abbreviated && prev<beats[j]+window && age>=beats[j]+window then
                for i in [2*j;2*j+1] do points[i]<-max 0 points[i]
                if j=1 && mode<>"watch" && (winner (mode="versus") points).IsSome then abbreviated<-true
                persist()
    member _.Hit(side)=
        for j=0 to 2 do
            let d=abs(age-beats[j])
            let i=j*2+side
            if not abbreviated && d<=window && points[i]<0 then
                points[i]<-pointsAt d
                persist()
    member _.Draw(city:float32->unit)=
        let t=age
        let w,h=R.GetScreenWidth(),R.GetScreenHeight()
        let ramp a b=ease a b t
        let hit j=t-beats[j]-window
        let window a b c d=ramp a b*(1.f-ramp c d)
        let guard=saved()
        let kick j side=if defended j=side then ease 0.f 0.49f (hit j)*(1.f-ease 0.53f 2.59f (hit j)) else 0.f
        // The beam holds the loser for a moment before it is thrown out of the picture.
        let loss side=if side=guard then (let k=ramp 35.95f 38.6f in k*k*0.5f+k*0.5f) else 0.f
        let pressed side=if side=guard then ramp 34.6f 35.4f*(1.f-ramp 35.95f 36.2f) else 0.f
        let bk=kick 0 true+kick 1 true+0.48f*kick 2 true
        let mk=kick 0 false+kick 1 false+0.48f*kick 2 false
        let jolt side=pressed side*V(0.16f*sin(t*71.f),0.13f*sin(t*83.f),0.12f*sin(t*59.f))
        let b=V(-10.f-5.f*bk-55.f*(1.f-ramp 0.f 3.f)-3.4f*pressed true-150.f*loss true,18.f+0.62f*sin(t*1.6f)+bk*1.6f+74.f*loss true,-50.f*loss true)+jolt true
        let m=V(10.f+6.f*mk+57.f*(1.f-ramp 3.f 6.f)+3.4f*pressed false+53.f*loss false,18.f+0.63f*cos(t*1.6f)-mk*3.f-21.f*loss false,0.f)+jolt false
        let ba=40.f+27.f*ramp 6.f 10.f+bk*72.f+loss true*900.f-45.f*ramp 35.f 39.f
        let yaw= -0.73f-0.42f*ramp 6.f 10.f-0.76f*mk+0.59f*ramp 35.f 39.f
        let lean=0.08f+0.72f*(1.f-ramp 3.f 5.96f)-0.49f*mk-1.86f*loss false
        let face=b+y 11.f
        let head=m+y 11.7f
        let palm=b+orient (V(-1.56f,3.475f,1.26f)*2.18f) ba
        let shield=V(3.5f,25.7f,2.f)+V(4.f,-5.f,1.f)*(1.f-window 15.f 17.72f 21.39f 23.94f)+V(4.f,0.f,0.f)*mk
        let cross=V(2.3f*sin(6.f*t)+7.f*(mk-bk),26.6f+sin(10.f*t),2.f)
        let pos,look,fov=
            if t<3.f then face+V(15.f-3.f*t,-4.f+t,9.f+3.f*t),face-y 1.2f,39.f
            elif t<6.f then head+V(-11.f+2.f*(t-3.f),-4.f,15.f+3.f*(t-3.f)),head-y 1.82f+V(0.f,0.f,4.f*lean),41.f
            elif t<9.f then V(11.f-6.f*(t-6.f),32.f-4.f*(t-6.f),37.f-1.6f*(t-6.f)),y 25.f,38.f
            elif t<10.9f then head+V(-12.f,-4.f,14.f),head-y 1.9f+V(-2.f,0.f,0.f),40.f
            elif t<12.32f then V(-6.f+6.f*(12.34f-t),23.f,36.f-4.3f*ramp 11.f 12.33f),blend (y 25.f) palm (0.34f*ramp 11.f 12.33f),39.f
            elif t<15.f then V(4.f,20.f,32.f+6.f*ramp 12.3f 13.6f),y 25.f,40.f
            elif t<16.5f then face+V(13.f,-2.f,6.f),face-y 1.2f,33.f
            elif t<18.f then head+V(-9.f,-4.f,21.f),blend head shield 0.49f,43.f
            elif t<21.32f then V(-14.f+6.f*(t-18.f),33.f-3.f*(t-18.f),28.f),y 25.5f,46.f
            elif t<24.f then V(-8.f,22.f,36.f),y 25.f,43.f
            elif t<25.5f then face+V(12.f,1.f,6.f),face-y 0.4f,26.f
            elif t<27.f then head+V(-12.f,-1.f,8.f),head+y 0.6f,33.f
            elif t<31.82f then V(9.f*cos(1.1f*t),30.f+6.f*sin(t),35.f-4.f*ramp 27.f 31.8f),y 25.f,42.f
            elif t<34.5f then V(0.f,23.f,31.f+11.f*ramp 32.f 34.5f),y 25.f,41.f
            elif t<36.f then V(0.f,37.f,38.f),blend (y 25.f) (if guard then y 26.f else y 6.f) (ramp 34.5f 36.f),47.f
            elif not guard && t<39.7f then V(21.f,36.f,35.f+5.f*(t-36.f)),y 5.f,52.f
            elif guard && t<38.1f then
                // Over the shoulder of the victor: the statue leaves, turning, until it is a star.
                m+V(9.5f-1.5f*(t-36.f),10.5f,13.f),blend (V(-14.f,28.f,-3.f)) (b+y 6.f) (ramp 36.f 37.4f),46.f
            elif guard then head+V(-15.f+3.f*(t-36.f),-9.f,21.f+1.8f*(t-36.f)),head-y 3.f,40.f
            else face+V(9.f,-3.f,20.f),face-y 3.f,38.f

        let kickback=[|6.f;12.65f;21.65f;32.15f;35.96f|] |> Array.sumBy(fun v->if t<v then 0.f else exp(-4.4f*(t-v)))
        let cam=Camera3D(pos+V(sin(139.f*t),sin(74.f*t),0.f)*kickback*0.64f,look,V.UnitY,fov,CameraProjection.Perspective)
        let light=window 26.f 30.f 35.9f 38.f
        R.ClearBackground(rgb 0xffaa72)
        R.DrawRectangleGradientV(0,0,w,h*4/5,rgb 0x211347,rgb 0xf88164)
        R.DrawCircleGradient(w*4/5,h/3,float32 h*0.49f,alpha 0xffaf61 0.75f,alpha gold 0.f)
        for i=0 to 87 do
            let k=float32 i
            let z=sin(k*3.729f)*0.5f+0.5f
            let size=float32 w*(0.018f+0.19f*z)
            let x=((k*0.1269f+t*0.004f)%1.4f-0.32f)*float32 w
            let cy=float32 h*(0.24f+0.25f*sin(3.11f*k))
            R.DrawEllipse(int x,int cy,size,1.f+3.f*z,alpha 0xffcd93 (0.02f+0.09f*z))
        R.BeginMode3D cam
        city (if guard || t<36.f then -1.f else t-36.f)
        R.EndMode3D()
        R.DrawRectangleGradientV(0,0,w,h,alpha 0x140c38 (0.04f+0.42f*light),alpha 0x211232 (0.10f+0.42f*light))
        R.BeginMode3D cam
        if t>=36.f && not guard then strike.DuelBlast(cam,t-36.f)
        let charge=window 8.f 12.f 13.f 15.f+window 15.f 18.f 21.5f 23.f+window 24.f 27.f 35.f 36.f
        strike.DuelBody(cam,b,ba,2.18f,charge*1.67f) |> ignore
        // The fist meets the palm on the beat, strains against it, and is thrown back.
        let strain=if t>12.f && t<12.65f then 1.f else 0.f
        let punch=(let k=ramp 11.02f 12.f in k*k)*(1.f-ramp 12.65f 13.55f)-strain*0.022f*(0.5f+0.5f*sin(t*88.f))
        let raise=0.23f+0.37f*window 9.f 10.95f 14.f 15.f+0.74f*ramp 36.f 38.5f
        let socket,fist=fourth.Combat(cam,t,m,1.42f,yaw,lean,raise,0.5f+0.5f*(1.f-ramp 3.f 6.f),1.f,punch,palm+V(1.f,0.f,0.f))
        let cutter=window 15.7f 17.65f 21.87f 23.8f
        // The disc leaves the arm, grows to its full size on the way, and folds back onto it.
        let shield=blend socket shield (ease 0.f 0.75f cutter)
        let open'=0.22f+0.78f*ease 0.15f 1.f cutter
        if cutter>0.01f then fourth.Shield(t,1.44f*open',shield,-1.12f)
        let axis=orient V.UnitZ ba
        let halo=b+y 8.3f-axis*3.1f
        let core=m+orient (V.Transform(V(0.f,6.45f,2.34f),Quaternion.CreateFromAxisAngle(V.UnitX,lean))*1.42f) (yaw*360.f/tau)
        let lights=ResizeArray<V*float32*int>()
        let flare p size tint=lights.Add(p,size,tint)
        additive(fun ()->
            disk halo axis (t*0.26f) (8.3f+charge) 0.055f (alpha 0xff9221 0.96f)
            ring b 6.f 0.12f (rgb gold)
            for i in 0..3 do
                let v=(t*1.32f+float32 i*0.25f)%1.f
                ring (b-y(v*4.f)) (5.f+v*2.f) 0.065f (alpha gold (1.f-v))
            if charge>0.01f then
                disk palm axis (t*2.f) (2.45f*charge) 0.04f (rgb gold)
                flare palm (99.f*charge) gold
            if punch>0.01f then
                beam socket fist (0.55f*punch) blue
                flare fist (89.f*sat(punch*3.f)) blue
                disk fist V.UnitX t (punch*2.3f) 0.085f (rgb blue)
            if cutter>0.01f then
                disk shield (orient V.UnitZ -64.f) (-t*2.f) (5.73f*open') 0.089f (rgb blue)
                let k=window 18.f 18.28f 21.32f 21.9f
                if k>0.f then
                    beam palm (blend palm shield (ramp 18.f 18.29f)) (k*0.92f) gold
                    flare shield 145.f blue
                    for i=0 to 9 do
                        let a=t*9.f+float32 i
                        let v=V(-5.f,cos a*8.f,sin a*8.f)
                        ray shield (shield+v*k) 0.04f (alpha 0xb0eeff 0.79f)
            for j=0 to 2 do
                let at=if j=0 then palm elif j=1 then shield else cross
                burst at (hit j) (if defended j then blue else gold) 1.f
                if abs(hit j)<0.47f then flare at (218.f*(1.f-abs(hit j)/0.47f)) 0xffcd96
            if t>=24.f && t<34.55f then
                let u=window 24.f 28.f 34.f 34.53f
                disk core (orient V.UnitZ -64.f) (-t*3.1f) (u*3.73f) 0.08f (rgb blue)
                flare core (u*141.f) blue
                let endpt=blend (blend core cross (ramp 27.f 28.72f)) (if guard then palm else core) (ramp 33.53f 34.48f)
                let a=ramp 27.f 28.72f
                let c=ramp 28.5f 28.72f
                beam palm (blend palm endpt a) (a*(0.82f+light*0.51f)) gold
                beam core (blend core endpt c) (c*(0.85f+light*0.51f)) blue
                if c>0.2f then
                    let size=1.4f+0.32f*sin(t*34.f)+ramp 30.f 31.9f
                    sphere endpt size (rgb 0xffedb1)
                    flare endpt (size*68.f) 0xffb550
                    disk endpt V.UnitX (t*3.f) (size*1.56f) 0.13f (rgb 0xffbe73)
            if t>=34.5f then
                let src=if guard then core else palm
                // It ends on the chest of the loser for as long as it burns.
                let chest=if guard then b+y 8.6f+axis*1.4f else core
                let dest=blend (if guard then palm else core) chest (ramp 34.5f 34.9f)
                let struck=if guard then V(-13.4f,26.6f,1.4f) else core
                let col=if guard then blue else gold
                let k=window 34.28f 34.51f 35.9f 36.06f
                beam src dest (k*1.68f) col
                burst struck (t-35.96f) col 1.82f
                if t<36.f then burst dest (max 0.05f ((t*2.3f)%0.5f)) 0xffd9a0 (0.42f*pressed guard)
                if guard then
                    for i=0 to 6 do
                        let v=(t*0.78f+float32 i/7.f)%1.f
                        ring (y (17.f*(1.f-v))) (7.f+22.f*v) 0.085f (alpha blue ((1.f-v)*ramp 35.f 36.f))
                if t<36.06f then flare dest (220.f*k) col)
        // Smoke and torn plates trail behind whatever has been thrown away.
        if t>=35.96f && t<39.6f then
            let since=t-35.96f
            let away s=
                let k=(let k=ease 35.95f 38.6f s in k*k*0.5f+k*0.5f)
                if guard then V(-10.f-150.f*k,18.f+74.f*k,-50.f*k)+y 7.f else V(10.f+53.f*k,18.f-21.f*k,0.f)+y 7.f
            for i in 0..26 do
                let v=float32 i
                let dir=V(sin(v*2.4f),0.35f+0.65f*abs(sin(v*1.7f)),cos(v*2.4f))
                let q=away 35.95f+dir*(9.f+5.f*sin(v))*since-y(5.5f*since*since)
                let e=V(sin(v+t*9.f),cos(v*3.f+t*11.f),sin(v*2.f+t*7.f))*(0.30f+0.22f*sin(v*5.f))
                R.DrawCylinderEx(q-e,q+e,0.24f,0.10f,4,rgb (if guard then (if i%3=0 then 0xc99a4a else 0x7a5a30) else (if i%3=0 then 0xd8452e else 0x4b5d6d)))
            veil(fun ()->
                for i in 0..43 do
                    let s=35.96f+float32 i*0.055f
                    if s<t then
                        let old=t-s
                        puff cam (away s+V(sin(float32 i*2.1f),cos(float32 i*3.3f),0.f)*0.8f) (3.f+4.6f*old) (float32 i*63.f+old*30.f) (alpha 0x75696b (0.62f*exp(-0.9f*old))))
        if guard && t>37.35f && t<38.1f then
            let k=sat(1.f-abs(t-37.72f)/0.36f)
            lights.Add(b+y 6.f,90.f*k,0xfff0c8)
        fourth.EndCombat cam
        additive(fun ()->
            for p,r,c in lights do
                if r>0.f && V.Dot(p-pos,look-pos)>0.f then
                    let pt=R.GetWorldToScreen(p,cam)
                    let x,y=int pt.X,int pt.Y
                    let rad=r*float32 h/720.f
                    R.DrawCircleGradient(x,y,rad,alpha c 0.86f,alpha c 0.f)
                    R.DrawCircleGradient(x,y,rad*0.34f,alpha 0xffefcb 0.8f,alpha c 0.f)
                    R.DrawEllipse(x,y,rad*1.32f,1.8f,alpha c 0.72f)
            for i=0 to 78 do
                let k=float32 i
                let x=int(float32 w*((k*0.0618f+0.022f*t)%1.f))
                let z=int(float32 h*(1.f-(k*0.173f+t*(0.03f+0.02f*sin k))%1.f))
                R.DrawCircle(x,z,1.7f+sin k,alpha (if x<w/2 then gold else blue) 0.7f))
        let blind=[|12.65f;21.65f;32.15f;35.96f|] |> Array.sumBy(fun v->if t<v then sat(1.f-(v-t)*28.f) else exp(-14.f*(t-v)))
        if blind>0.004f then R.DrawRectangle(0,0,w,h,alpha 0xffecd2 (0.46f*min 1.f blind))