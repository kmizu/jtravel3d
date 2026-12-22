module Rail3D.Fourth

open System
open System.IO
open System.Numerics
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Scene
open Rail3D.Spectacle

let origin=tsukuba 325. 324.
let duration=37.f
let depth=36.f
let private y (n:float32)=V.UnitY*n
let private pos (r:float32) (a:float32) (h:float32)=V(r*sin a,h,r*cos a)
let private shader()=R.LoadShaderFromMemory("""#version 330
in vec3 vertexPosition;
in vec3 vertexNormal;
in vec4 vertexColor;
uniform mat4 mvp;
uniform mat4 matModel;
out vec3 normal;
out vec3 world;
out vec4 paint;
void main(){
 gl_Position=mvp*vec4(vertexPosition,1.);
 normal=mat3(matModel)*vertexNormal;
 world=(matModel*vec4(vertexPosition,1.)).xyz;
 paint=vertexColor;
}""","""#version 330
in vec3 normal;
in vec3 world;
in vec4 paint;
uniform vec3 eye;
uniform vec4 state;
out vec4 finalColor;
void main(){
 vec3 N=normalize(normal),V=normalize(eye-world);
 vec3 L=normalize(vec3(-.54,.82,.63));
 float night=state.x, lit=state.y, t=state.z;
 float dist=length(eye-world);
 float sheen=pow(1.-abs(clamp(dot(V,N),-1.,1.)),2.7);
 vec3 col=paint.rgb*(vec3(.66,.69,.73)+.54*max(dot(L,N),0.)+.13*N.y);
 float spec=pow(max(dot(normalize(V+L),N),0.),41.);
 col+=spec*vec3(1.,.94,.78)*(.19+paint.a);
 col+=sheen*vec3(.28,.51,.68)*.54;
 if(night>0.) {
    vec3 R=normalize(vec3(-.5,.39,-.62));
    float edge=pow(max(dot(R,N),0.),3.);
    float alarm=pow(.5+.5*sin(5.7*t+world.x*.6+world.z*.11),4.);
    float red=alarm*max(0.,dot(N,normalize(vec3(.91,.5,-.24))));
    col=col*mix(vec3(1.),vec3(.52,.67,.87),night)
        +night*(vec3(.12,.64,.94)*(edge+.24*sheen)+vec3(.96,.24,.05)*red*.68);
    col+=night*vec3(.14,.41,.68)*exp(-.35*abs(world.y-2.5))*max(-N.y,0.);
 }
 if(paint.a>.9) col=paint.rgb*(.125+lit*1.24)+.04;
 float fog=smoothstep(7.,68.,dist)*night;
 col=mix(col,vec3(.054,.128,.217),fog*.9);
 finalColor=vec4(col,1.);
}""")
type System4(strike:Strike)=
    let metal=shader()
    let eLoc=R.GetShaderLocation(metal,"eye")
    let sLoc=R.GetShaderLocation(metal,"state")
    let load name=
        use br=new BinaryReader(File.OpenRead("maps/"+name+".mesh"))
        [|for _ in 1..br.ReadInt32() do
            let part=br.ReadString()
            let model=readSolid br
            attach model metal
            yield part,model|]
    let units=lazy (Array.append (load "Chikurei") (load "UnderTsukuba") |> Map.ofArray)
    let mutable age=0.f
    let mutable active=false
    let mutable tour= -1
    let mutable bearing=0.f
    let mutable targetBearing=0.f
    let mutable targetZoom=1.f
    let mutable zoom=1.f
    let mutable dest="京都"
    let mutable source=project 139.765 35.68
    let mutable goal=project 135.758 34.985
    let mutable cam=Camera3D()
    let mutable night=1.f
    let mutable opening=0.f
    let mutable demand=1.f
    let projectors=ResizeArray<V*float32*int*float32>()
    let glow p r c power=projectors.Add(p,r,c,power)
    let lights strength=
        R.SetShaderValue<Vector4>(metal,sLoc,Vector4(night,strength,age,0.f),ShaderUniformDataType.Vec4)
    let camera eye look fov nightLevel=
        night<-nightLevel
        cam<-Camera3D(eye,look,V.UnitY,fov,CameraProjection.Perspective)
        R.BeginMode3D(cam)
        R.SetShaderValue<V>(metal,eLoc,eye,ShaderUniformDataType.Vec3)
        lights 1.f
    let finish()=
        R.EndMode3D()
        let h=float32(R.GetScreenHeight())
        let w=float32(R.GetScreenWidth())
        R.BeginBlendMode(BlendMode.Additive)
        for p,r,c,a in projectors do
            let q=R.GetWorldToScreen(p,cam)
            if q.X> -r && q.X<w+r && q.Y> -r && q.Y<h+r && V.Dot(p-cam.Position,cam.Target-cam.Position)>0.f then
                let k=r*h/720.f
                R.DrawCircleGradient(int q.X,int q.Y,k,alpha c a,alpha c 0.f)
                R.DrawCircleGradient(int q.X,int q.Y,k*0.29f,alpha 0xd0ffff (a*0.64f),alpha c 0.f)
        R.EndBlendMode()
        projectors.Clear()
    let unitPart name (matrix:Matrix4x4)=
        let mutable m=units.Value[name]
        m.Transform<-Matrix4x4.Transpose matrix
        R.DrawModel(m,V.Zero,1.f,white)
    let tr (pt:V)=Matrix4x4.CreateTranslation pt
    let turn at axis angle=Matrix4x4.CreateFromAxisAngle(axis,angle) |> fun rot->tr(-at)*rot*tr at
    let item name p=unitPart name (tr p)
    let mutable punch=0.f
    let mutable destination=V.Zero
    let mutable knuckle=V.Zero
    let mutable socket=V.Zero
    let machine (p:V) (scale:float32) yaw lean salute flight ignition=
        let body=Matrix4x4.CreateRotationX(lean)*Matrix4x4.CreateRotationY(yaw)*Matrix4x4.CreateScale(float32 scale)*tr p
        let point (v:V)=V.Transform(v,body)
        lights ignition
        unitPart "core" body
        let wound=if tour>=0 then age*0.7f else tau*3.f*ease 5.1f 7.64f age+max 0.f (age-7.64f)*1.82f
        unitPart "key" (turn (V(0.f,7.16f,-2.78f)) V.UnitZ (-wound)*body)
        // Wheel locks tick in quarter-turns before the regulator opens.
        let steam=if tour>=0 then 0.17f else max (1.f-ease 8.4f 9.9f age) (ease 19.9f 20.65f age*(1.f-ease 22.9f 24.f age))
        if ignition>0.1f && steam>0.f then
            for s in [-1.f;1.f] do
                for i in 0..17 do
                    let k=(age*1.36f+float32 i/18.f)%1.f
                    let q=point(V(s*(1.65f+k*1.07f)+0.12f*sin(17.f*k+age*6.f),8.52f+4.1f*k,-1.13f-k*k*2.17f))
                    sphere q ((0.13f+k*0.67f)*scale) (alpha 0xeaf9ff ((1.f-k)*steam*ignition*0.44f))
        let head=turn (y 7.74f) V.UnitX (0.23f*(1.f-ignition)-0.13f*salute-0.48f*flight)*turn (y 7.7f) V.UnitY (salute*0.22f)*body
        unitPart "head" head
        for s,tag in [|-1.f,"L";1.f,"R"|] do
            let raised=if s<0.f then salute else flight*0.57f
            let shoulder=V(s*2.56f,6.92f,0.f)
            let arm=turn shoulder V.UnitZ (s*(0.22f*salute+0.35f*flight))*turn shoulder V.UnitX (-1.98f*raised+0.16f*salute)*body
            unitPart ("arm"+tag) arm
            let fore=turn (V(s*2.56f,5.16f,0.f)) V.UnitX (-0.84f*raised-0.29f*ignition)*arm
            if s>0.f then unitPart ("fist"+tag) fore
            else
                let origin=V.Transform(V(s*2.56f,3.25f,0.f),fore)
                socket<-V.Transform(V(s*2.56f,5.16f,0.f),fore)
                knuckle<-blend origin destination punch
                unitPart ("fist"+tag) (fore*tr(knuckle-origin))
            let knee=turn (V(s*0.906f,4.27f,0.f)) V.UnitX ((-0.34f-0.41f*s)*flight)*body
            let shin=turn (V(s*0.906f,2.6f,0.f)) V.UnitX ((0.48f+0.27f*s)*flight)*knee
            unitPart ("leg"+tag) knee
            unitPart ("shin"+tag) shin
            unitPart ("foot"+tag) (turn (V(s*0.906f,0.71f,0.f)) V.UnitX (0.36f*flight)*shin)
            if flight>0.02f then
                let nozzle=point(V(s*0.79f,5.05f,-1.57f))
                let jet=point(V(s*1.37f,4.9f-6.f*flight,-1.56f-3.f*flight))
                R.DrawCylinderEx(nozzle,jet,0.49f*scale,0.015f,14,rgb 0xc1ffff)
                additive(fun ()->R.DrawCylinderEx(nozzle,jet,0.82f*scale,0.08f,14,alpha 0x179aff 0.56f))
                glow jet 60.f 0x2ba5ff 0.57f
        lights 1.f
        if ignition>0.f then
            let core=point(V(0.f,6.45f,2.34f))
            glow core (64.f+15.f*sin(age*7.f)) 0x12dcff (ignition*0.53f)
            for s in [-1.f;1.f] do glow (V.Transform(V(s*0.53f,8.724f,1.68f),head)) 41.f 0xffb527 (ignition*0.6f)
    let city t=
        item "city" V.Zero
        item "district" V.Zero
        item "well" V.Zero
        item "shaft" V.Zero
        for s in [-1.f;1.f] do
            let x=((t*6.8f*demand+49.f+s*5.f)%94.f-47.f)*s
            let train=V(x,(if s>0.f then 1.55f else 4.33f),(if s>0.f then 11.f else -10.f))
            item "train" train
            glow (train+V(7.4f*s,0.43f,0.f)) 24.f 0x9eefff 0.4f
            for i=0 to 4 do
                let z=((t*3.89f+float32 i*18.f)%90.f-45.f)*s
                item "truck" (V(17.f*s,6.95f,z))
    let lift t amount=
        let p=y amount
        item "platform" p
        for s,tag in [|-1.f,"L";1.f,"R"|] do
            for j in 0..2 do
                let a=9.f+float32(2-j)*0.85f+(if s>0.f then 0.22f else 0.f)
                let f=ease a (a+0.8f) t
                item ("lock"+string j+tag) (V(s*f*(if j=0 then 2.82f else 1.63f),0.f,0.f))
                if f>0.f && f<1.f then
                    let source=V(s*(if j=0 then 1.93f else 3.73f),[|0.84f;4.2f;7.16f|][j],1.33f)
                    glow source 65.f 0xff8020 (sin(f*3.14f))
                    additive(fun ()->
                        for k=0 to 34 do
                            let u=(f+0.018f*float32 k)%1.f
                            let a=float32 k*1.832f
                            let q=source+V(s*u*(0.8f+cos a),u*sin a*1.6f-u*u*1.6f,u*(1.f+sin a))
                            ray q (q+V(0.08f*s,0.08f*sin a-0.17f*u,0.03f)) 0.018f (alpha 0xffbd50 (1.f-u)))
            for k in 0..3 do
                let f=ease 10.6f 12.53f t
                let a=V(6.61f*s,7.4f-float32 k*0.46f,-0.8f)
                let b=V((1.21f+4.93f*f)*s,6.6f-float32 k*0.37f-1.84f*f,-1.f)
                let cable v=blend a b v-y((1.46f+f*0.36f)*sin(v*3.14159f))+V.UnitZ*(sin(v*3.14159f)*sin(age*5.f+float32 k)*0.33f*f)
                for j=0 to 11 do ray (cable(float32 j/12.f)) (cable(float32(j+1)/12.f)) 0.063f (rgb (if k=1 then 0xf9982a else 0x192434))
        machine p 1.f 0.f 0.f 0.f 0.f (ease 7.53f 8.09f t)
    let gates offset=
        for s,tag in [|-1.f,"L";1.f,"R"|] do item ("gate"+tag) (offset+V(s*opening*9.1f,0.f,0.f))
    let underground t=
        R.ClearBackground(rgb 0x081425)
        let cut=if tour>=0 then tour elif t<4.61f then 5 elif t<6.f then 0 elif t<7.24f then 7 elif t<9.f then 1 elif t<11.9f then 2 else 3
        let u=ease 4.61f 6.f t
        let liftY=depth*ease 14.f 20.5f t
        let look,eye,fov=
            match cut with
            | 0->V(0.f,4.6f,1.f),V(12.f-17.4f*u,12.5f-5.3f*u,21.f-7.5f*u),54.f
            | 1->V(0.f,8.13f,0.95f),V(2.3f-1.8f*ease 7.f 8.9f t,7.16f,8.46f-0.88f*ease 7.f 8.99f t),41.f
            | 2->V(0.f,4.72f,0.f),V(-5.4f+6.f*ease 9.f 11.9f t,4.15f,12.97f),47.f
            | 4->V(0.f,3.f,0.f),V(0.f,3.41f,19.75f),46.f
            | 5->
                let a=if tour<0 then ease 3.f 4.61f t else 0.41f
                V(0.f,2.4f,-23.f),V(-7.f+10.f*a,11.2f-a*2.4f,-8.78f-a*1.37f),59.f
            | 7->V(0.f,7.18f,-2.5f),V(2.5f-4.5f*ease 6.f 7.24f t,8.41f,-9.53f),51.f
            | 6->
                let trainX=(age*6.8f*demand+54.f)%94.f-47.f
                V(trainX+3.f,2.36f,11.f),V(trainX-7.8f,3.53f,11.34f),54.f
            | _->V(0.f,6.f+liftY,0.f),V(3.f,11.6f+liftY,5.1f),68.f
        let v=if tour>=0 then look+orient ((eye-look)*zoom) bearing else eye
        camera v look fov 1.f
        city age
        gates (y depth)
        lift (if tour>=0 then 0.f else t) liftY
        if cut=0 || cut=2 || cut=4 then
            additive(fun ()->
                for j in 0..7 do
                    let a=tau*float32 j/8.f+0.4f
                    let b=pos 9.37f a 12.32f
                    let target=pos 5.2f (a+sin(age*1.37f)*0.46f) 0.f
                    R.DrawCylinderEx(b,target,0.11f,1.83f,12,alpha 0x58cdff 0.063f)
                    glow b 44.f 0x6bcfff 0.32f)
        finish()
    let launch t (surface:unit->unit)=
        let u=ease 0.f 3.f t
        let emerge=ease 17.45f 21.73f t
        let fist=ease 20.61f 21.55f t
        let blast=ease 22.6f 24.9f t
        let liftY=depth*ease 14.f 20.5f t
        let eye,look,fov=
            if t<3.f then V(17.f-8.f*u,36.f-13.f*u,31.f-17.f*u),V.Zero,46.f
            elif t<16.f then
                let k=ease 12.f 16.f t
                pos (16.f-10.f*k) (0.6f-1.1f*k) (31.f-15.f*k),V.Zero,49.f
            elif t<20.7f then
                pos (20.f-4.f*emerge) (1.05f-0.92f*emerge) (13.f-9.84f*emerge),y (4.7f*emerge),43.f
            else
                let a=ease 20.7f 24.6f t
                pos (13.8f+10.f*a) (-0.05f+0.70f*a) (4.53f+3.6f*a),y (5.5f+25.f*blast),49.f
        let shake=0.104f*(sin(opening*3.14159f)+sin(blast*3.14159f))
        camera (eye+V(sin(116.f*t),cos(t*103.f),0.f)*shake) look fov 0.06f
        surface()
        let road v=orient v 29.35f
        if t<3.f then
            for i=0 to 8 do
                let a=float32 i*2.4f
                let path k=pos (k*(42.f+float32 i*4.f)) a (0.82f+18.f*sin(3.14159f*k))
                for j in 1..40 do
                    let r=float32 j/40.f
                    ray (path r) (path(r-0.025f)) 0.036f (alpha 0x18adfc 0.77f)
                let k=1.f-((t*0.82f+a)%1.f)
                sphere (path k) 0.29f (rgb 0xffffff)
                glow (path k) 38.f 0x26bdff 0.92f
        for s in [-1.f;1.f] do
            for i in -7..7 do
                let q=road (V(s*(3.73f+opening*8.8f),0.11f,float32 i*1.33f))
                let b=q+y 1.01f
                ray q b 0.049f (rgb 0x273448)
                let armed=t>1.34f+float32 i*0.067f
                sphere b 0.118f (rgb (if armed then 0x16dbff else 0xffcc77))
                if armed then glow b 23.f 0x049cff 0.8f
        if opening>0.f then
            item "shaft" (y -depth)
            item "well" (y -depth)
            R.DrawCylinder(y -35.92f,8.55f,8.55f,0.01f,48,rgb 0x09172b)
            gates V.Zero
            let off=y(liftY-depth)
            item "platform" off
            let p=off+y(0.15f+29.f*blast)
            machine p 1.f 0.f (-0.11f*sin(fist*3.14f)) fist (ease 22.16f 23.9f t) 1.f
            additive(fun ()->
                for i=0 to 65 do
                    let a=float32 i*2.47f
                    let k=(t*0.78f+a)%1.f
                    let b=pos (7.84f+k*1.9f) a (0.12f+k*3.3f)
                    if t<20.8f then sphere b (0.51f+k*0.73f) (alpha 0x88bccc ((1.f-k)*0.19f))
                if t>22.f then
                    for i=0 to 5 do
                        let k=(t*1.08f+float32 i/6.f)%1.f
                        ring (y(0.31f+k*0.5f)) (2.f+16.f*k) 0.099f (alpha 0x80f5ff ((1.f-k)*ease 22.f 22.5f t)))
        finish()
    let flight t=
        let f=ease 24.5f 28.5f t
        let x,z=origin
        let dx,dz=float32(fst goal-x),float32(snd goal-z)
        let v=V(dx,0.f,dz)
        let scale=min 0.47f (46.f/max 1.f (v.Length()))
        let coord=Vector4((float32 x-55040.f+dx*f)/4864.f,(float32 z-23296.f+dz*f)/5120.f,1.f/(4864.f*scale),1.f/(5120.f*scale))
        let yaw=atan2 dx dz
        let here=V.UnitY*(6.7f+3.f*sin(f*3.14f))
        camera (here+pos 18.f (yaw+2.4f-f*1.31f) 13.f) (here+y 2.6f) 50.f 0.03f
        strike.Atlas coord
        for i=0 to 55 do
            let k=float32 i/56.f
            let p=v*((k-f)*scale)+y 2.6f
            if k<f || i%2=0 then ray p (p+v*(scale/56.f)) 0.13f (rgb (if k<f then 0xffbd32 else 0xf6ffff))
        let tip=v*((1.f-f)*scale)
        for i=0 to 2 do ring (tip+y 2.86f) (1.f+((t+0.34f*float32 i)%1.f)*3.66f) 0.11f (rgb 0xff8323)
        machine here 1.f yaw 0.92f 0.64f 1.f 1.f
        additive(fun ()->
            for i=0 to 84 do
                let a=float32 i*1.79f
                let k=(t*1.16f+a)%1.f
                let p=here+pos (-k*23.f) yaw (4.2f+3.3f*sin a)+pos (4.f*cos a) (yaw+1.57f) 0.f
                ray p (p+pos 2.5f yaw 0.f) 0.041f (alpha 0x81eaff (1.f-k)))
        finish()
    // The travelling camera follows a compressed profile of the same track
    // from either direction. Each cross section covers a separate terrain sample.
    let heights=lazy(File.ReadAllBytes "maps/fourth-height.bin")
    let mutable route=None
    let profile=Array2D.zeroCreate<float32> 101 13
    let sample a b=
        if route<>Some(a,b) then
            route<-Some(a,b)
            let dx,dz=fst b-fst a,snd b-snd a
            for i in 0..100 do
                for j in 0..12 do
                    let v,w=float i/100.,float (j-6)*0.021
                    let x=int((fst a+dx*v-dz*w-55040.)*0.5)
                    let z=int((snd a+dz*v+dx*w-23296.)*0.5)
                    let h=if x>=0 && z>=0 && x<2432 && z<2560 then heights.Value[z*2432+x] else 0uy
                    profile[i,j]<-if h=0uy then -1.4f else 0.28f+sqrt(float32 h-1.f)*0.85f
    let corridor a b build progress running=
        sample a b
        let front=build*100.f
        let x=(progress-0.5f)*(if build<1.f then 150.f else 135.f)
        let p=V(x,1.68f,0.f)
        let work=build<1.f
        let eye,look=
            if work then V(14.3f,11.f,16.5f),V(0.f,3.3f,0.f)
            elif running then V(-13.6f,6.2f,9.1f),V(2.f,1.4f,0.f)
            else V(14.f-13.f*progress,7.f,14.f),V(0.f,1.7f,0.f)
        camera (p+eye) (p+look) 46.f 0.05f
        Rlgl.DisableBackfaceCulling()
        let point i j=
            let raw=profile[i,j]
            let h0=if raw<0.f then raw else 0.5f*raw+0.25f*(profile[max 0 (i-1),j]+profile[min 100 (i+1),j])
            let h=if j=6 && work && float32 i>front then min 3.23f h0 elif j>7 then min h0 (0.8f+0.22f*float32(j-8)) elif j=7 then min h0 1.48f else h0
            let donePart=ease (float32 i-1.f) (float32 i+1.f) front
            let k=if abs(j-6)<=1 then min 1.29f h else h
            let z=if abs(j-6)<2 then float32(j-6)*1.67f else float32(j-6)*4.5f
            V(float32(i-50)*1.5f,h+(k-h)*donePart,z)
        R.DrawPlane(V(0.f,-0.4f,0.f),Vector2(390.f),rgb 0x187caa)
        let quad a b c d color=R.DrawTriangle3D(c,b,a,color);R.DrawTriangle3D(a,d,c,color)
        for i=0 to 99 do
            let xx=float32(i-50)*1.5f
            if abs(xx-x)<51.f then
                for j=0 to 11 do
                    let a,b,c,d=point i j,point (i+1) j,point (i+1) (j+1),point i (j+1)
                    let slope=abs(a.Y-d.Y)+abs(b.Y-c.Y)
                    let peak=max a.Y c.Y
                    let seed=(i*191+j*137+i*j*2017)%157
                    let hillside=i<int front && j=4 && peak>2.6f
                    let shade=if hillside then 0x846d58 elif peak>6.f then 0x316255 elif (i+j)%3=0 then 0x529167 else 0x4e885d
                    let light=0.87f+0.16f*cos(float32 seed)+0.06f*sin(float32(j*4))
                    let tint=Rail3D.Scene.shade (rgb shade) light
                    let mid=blend a c 0.5f
                    if not hillside then quad a b c d tint
                    if hillside then
                        let along k=blend a d k
                        let across k=blend b c k
                        for n=1 to 7 do
                            let u=float32 n/8.f
                            let v=along u
                            let w=across u
                            quad (along(u-0.125f)) (across(u-0.125f)) w v tint
                            if n=7 then quad v w c d tint
                            let lip=V(0.f,0.055f,0.036f)
                            quad (v+lip) (w+lip) (across(u+0.03f)+lip) (along(u+0.03f)+lip) (rgb 0xc2ac89)
                        for k in [0.04f;0.52f] do
                            let up=y 0.05f
                            quad (blend a b k+up) (blend a b (k+0.028f)+up) (blend d c (k+0.028f)+up) (blend d c k+up) (rgb 0x524940)
                    if j=8 && mid.Y>0.f then
                        let h=y 0.025f
                        let q=if i%8<3 then 0xc1b24a elif i%8<5 then 0x8dae47 else 0x789740
                        quad (blend a c 0.046f+h) (blend b d 0.046f+h) (blend c a 0.046f+h) (blend d b 0.046f+h) (rgb q)
                    if j=9 && mid.Y>0.f && i%9<4 then
                        let w=0.47f+float32(seed%6)*0.04f
                        let roof=mid+y 0.7f
                        R.DrawCube(mid+y 0.23f,1.09f,0.94f,0.99f,rgb 0xfcebc4)
                        R.DrawCube(roof,1.21f,0.11f,1.12f,rgb 0x42485a)
                        R.DrawCube(mid+y 0.35f,1.11f,0.253f,w,rgb 0x234b61)
                    if (j=3 || j=4 || j=2 || j=10) && mid.Y>0.2f && abs(xx-x)<35.f then
                        for n=0 to (if j=4 then 4 else 2) do
                            let f=float32((seed+n*17)%37)/37.f
                            let g=0.09f+0.49f*float32((seed*7+n*29)%61)/61.f
                            let q=blend (blend a b f) (blend d c f) g
                            let z=0.43f+float32((seed+n)%5)*0.149f
                            let leaf=if n%2=0 then 0x206346 else 0x347c4d
                            R.DrawCylinder(q-y 0.17f,0.015f,z*0.52f,z*1.94f,5,rgb leaf)
                            R.DrawCylinder(q+y(z*0.61f),0.f,z*0.39f,z*1.57f,5,rgb 0x498651)
                    if mid.Y<0.f && seed%3=0 then
                        R.DrawCube(V(mid.X,-0.375f,mid.Z),0.82f,0.021f,0.093f,rgb 0x57c8da)
                if float32 i<front then
                    let sea=profile[i,6]<=0.f
                    let block up h w shade=R.DrawCube(V(xx+0.75f,up,0.f),1.51f,h,w,rgb shade)
                    block 1.37f 0.32f 2.4f (if sea then 0xb84023 else 0x3d4652)
                    block 1.55f 0.07f 2.12f 0x514c4c
                    for n in 0..3 do R.DrawCube(V(xx+0.375f*float32 n,1.594f,0.f),0.13f,0.085f,1.22f,rgb 0x826557)
                    R.DrawCube(V(xx+0.75f,1.55f,1.13f),1.5f,0.14f,0.132f,rgb 0xa8aeac)
                    for s in [-1.f;1.f] do
                        R.DrawCube(V(xx+0.75f,1.63f,s*0.348f),1.51f,0.084f,0.083f,rgb 0xdfecf4)
                        if sea then
                            R.DrawCube(V(xx+0.75f,1.76f,s*1.11f),1.51f,0.31f,0.095f,rgb 0xf98335)
                            if i%4=0 then
                                let q=V(xx,0.3f,s*0.78f)
                                R.DrawCube(q,0.75f,2.17f,0.55f,rgb 0xc7c3b5)
                    if not sea then
                        let bottom=1.2f-min 1.19f profile[i,6]
                        block (1.21f-bottom*0.5f) (bottom+0.03f) 1.94f 0x897665
                        if i%3=0 then
                            let v=V(xx,1.42f,-1.01f)
                            ray v (v+y 2.06f) 0.048f (rgb 0x526780)
                            if float32(i+3)<front then
                                ray (v+y 1.98f+V.UnitZ) (v+y 1.98f+V.UnitZ+V.UnitX*4.5f) 0.024f (rgb 0x445568)
                            ray (v+y 2.04f) (v+y 2.04f+V.UnitZ*1.5f) 0.041f (rgb 0x526780)
                    if sea && i%10=4 && float32(i+5)<front then
                        for s in [-1.f;1.f] do
                            let v=V(xx,6.75f,s*1.28f)
                            ray v (V(xx,1.38f,s*1.28f)) 0.154f (rgb 0xf4e0c6)
                            for k in [-5;-3;3;5] do ray v (V(xx+1.5f*float32 k,1.69f,s*1.18f)) 0.038f (rgb 0xf1f2ea)
        Rlgl.DrawRenderBatchActive()
        Rlgl.EnableBackfaceCulling()
        if work then
            let rig=p+V(-4.5f,1.68f,-0.9f)
            machine rig 0.85f 1.17f 0.18f 0.25f 0.24f 1.f
            let tip=p+y 1.99f
            for s in [-1.f;1.f] do
                let b=tip+V(-1.4f,0.f,s*0.63f)
                ray (rig+V(0.74f,2.7f,s*2.02f)) b 0.41f (rgb 0x374762)
                ray b tip 0.35f (rgb 0xffb42c)
            unitPart "cutter" (Matrix4x4.CreateScale(0.77f)*Matrix4x4.CreateRotationZ(11.f*age)*Matrix4x4.CreateRotationY(1.24f)*tr tip)
            glow (tip+V(1.f,0.f,1.67f)) 97.f 0xff7208 0.85f
            for i=1 to 88 do
                let k=float32 i*2.34f
                let u=(age*1.67f+k)%1.f
                let q=tip+V(-u*5.f,1.7f+4.f*u-7.f*u*u,cos k*(2.1f+u*4.f))
                ray q (q+V(-0.47f,-u*0.44f,0.07f)) 0.044f (alpha 0xffb337 (1.f-u))
        else item "train" p
        finish()
    member _.Ride(a,b,t)=
        R.ClearBackground(rgb 0x96ccf0)
        R.DrawRectangleGradientV(0,0,R.GetScreenWidth(),R.GetScreenHeight()/2,rgb 0x377ecc,rgb 0xc0edff)
        corridor a b 1.f t true
    member _.Combat(camera:Camera3D,t,p,scale,yaw,lean,salute,flight,ignition,k,goal)=
        cam<-camera;age<-t;night<-0.11f
        R.SetShaderValue<V>(metal,eLoc,camera.Position,ShaderUniformDataType.Vec3)
        punch<-k;destination<-goal
        machine p scale yaw lean salute flight ignition
        punch<-0.f
        socket,knuckle
    member _.Shield(t,scale:float32,p:V,yaw:float32)=
        unitPart "cutter" (Matrix4x4.CreateScale(scale)*Matrix4x4.CreateRotationZ(11.f*t)*Matrix4x4.CreateRotationY(yaw)*tr p)
    member _.EndCombat(camera:Camera3D)=cam<-camera;finish()
    member _.Opening=opening
    member _.Active=active
    member _.Age=age
    member _.Tour=tour
    member _.NextCamera()=tour<-(tour+1)%8;zoom<-1.f;bearing<-0.f;targetBearing<-0.f;targetZoom<-1.f
    member _.Target=dest
    member _.Warm()=units.Force() |> ignore
    member _.Begin(a,b,name,loadFactor)=
        age<-0.f;active<-true;tour<- -1
        source<-a;goal<-b;dest<-name;opening<-0.f;demand<-loadFactor
    member _.Explore(loadFactor)=
        active<-true;tour<-0;age<-0.f;bearing<-0.f;zoom<-1.f;targetBearing<-0.f;targetZoom<-1.f;opening<-0.f;demand<-loadFactor
    member _.Stop()=active<-false;opening<-0.f;tour<- -1
    member this.Tick(dt:float)=
        age<-age+float32 dt
        if tour>=0 then
            if CBool.op_Implicit(R.IsMouseButtonDown(MouseButton.Right)) then
                let limit=[|34.f;49.f;24.f;180.f;21.f;26.f;2.f;24.f|][tour]
                targetBearing<-Math.Clamp(targetBearing-R.GetMouseDelta().X*0.31f,-limit,limit)
            targetZoom<-Math.Clamp(targetZoom-R.GetMouseWheelMove()*0.09f,0.63f,1.09f)
            let k=1.f-exp(-15.f*float32 dt)
            bearing<-bearing+(targetBearing-bearing)*k
            zoom<-zoom+(targetZoom-zoom)*k
        elif age>=duration then this.Stop()
    member _.Draw surface=
        let t=age
        opening<-if tour>=0 then 0.f else ease 12.f 15.34f t
        R.ClearBackground(rgb 0x91c8ee)
        R.DrawRectangleGradientV(0,0,R.GetScreenWidth(),R.GetScreenHeight()/2,rgb 0x2863b2,rgb 0xcdebf5)
        if tour>=0 || (t>=3.f && t<12.f) || (t>=16.f && t<17.65f) then underground t
        elif t<24.5f then launch t surface
        elif t<28.5f then flight t
        elif t<33.f then
            let k=(t-28.5f)/4.5f
            corridor source goal k k false
        else corridor source goal 1.f (ease 33.f 37.f t*0.88f+0.06f) false
        let flash v=sat(1.f-abs(t-v)*6.2f)
        if tour<0 then
            let k=max (flash 8.f) (max (flash 17.65f) (max (flash 24.5f) (flash 33.f)))
            if k>0.f then R.DrawRectangle(0,0,R.GetScreenWidth(),R.GetScreenHeight(),alpha 0xc3faff (0.78f*k))
    interface IDisposable with
        member _.Dispose()=
            if units.IsValueCreated then for KeyValue(_,m) in units.Value do R.UnloadModel m
            R.UnloadShader metal