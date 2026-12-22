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
uniform vec4 sun;          // direction, dusk
out vec4 finalColor;
void main(){
 vec3 N=normalize(normal),V=normalize(eye-world);
 float night=state.x, lit=state.y, t=state.z;
 bool outside=sun.w>=0. && night<.5;
 vec3 L=outside?sun.xyz:normalize(vec3(-.54,.82,.63));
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
 if(outside){
  // Lacquered tin under the open sky.
  float dusk=sun.w;
  vec3 lin=pow(clamp(paint.rgb,0.,1.),vec3(1.9));
  vec3 key=mix(vec3(1.10,1.02,.88),vec3(1.30,.74,.42),dusk);
  vec3 amb=mix(mix(vec3(.30,.27,.23),vec3(.50,.58,.68),N.y*.5+.5),mix(vec3(.24,.16,.17),vec3(.42,.33,.46),N.y*.5+.5),dusk);
  vec3 up=mix(vec3(.52,.68,.86),vec3(.50,.34,.46),dusk),low=mix(vec3(.30,.28,.24),vec3(.20,.13,.15),dusk);
  vec3 rimc=mix(vec3(.80,.88,.94),vec3(1.05,.56,.34),dusk);
  vec3 R=reflect(-V,N);
  vec3 env=mix(low,up,smoothstep(-.2,.45,R.y))+rimc*.5*exp(-pow(R.y*5.,2.));
  float fr=pow(1.-clamp(dot(N,V),0.,1.),4.);
  float metal=smoothstep(.12,.5,paint.a);
  vec3 c=lin*(amb*1.05+key*max(dot(N,L),0.)*1.25);
  c+=env*mix(vec3(.055),lin*.6+.05,metal)*(1.+fr*7.);
  float h=max(dot(normalize(V+L),N),0.);
  c+=key*(pow(h,90.)*(.55+metal*.8)+pow(h,14.)*.05);
  if(paint.a>.9) c=lin*(.10+lit*1.7)+.02;
  col=pow(c,vec3(1./2.2));
 }
 float fog=smoothstep(7.,68.,dist)*night*(outside?0.:1.);
 col=mix(col,vec3(.054,.128,.217),fog*.9);
 finalColor=vec4(col,1.);
}""")
type System4(strike:Strike,painter:Rail3D.Paint.Painter)=
    let metal=shader()
    let eLoc=R.GetShaderLocation(metal,"eye")
    let sLoc=R.GetShaderLocation(metal,"state")
    let sunLoc=R.GetShaderLocation(metal,"sun")
    let country=new Rail3D.Ridge.Country(painter)
    let mutable dusk=0.f
    // While recording, parts are listed as shadow casters instead of being drawn.
    let mutable recording=false
    let casts=ResizeArray<Rail3D.Gpu.Batch*Matrix4x4>()
    let mutable sightlines:struct(Vector4*Vector4)[]=[||]
    let load name=
        use br=new BinaryReader(File.OpenRead("maps/"+name+".mesh"))
        [|for _ in 1..br.ReadInt32() do
            let part=br.ReadString()
            // Six straight ribs sank into the round shoulders and toe caps until only splinters showed.
            let rib (p:V) colour=
                (part.StartsWith "arm" && colour=0x3a252580u && p.Y>7.f) || (part.StartsWith "foot" && colour=0x3a2251f5u)
            let model=readSmooth rib br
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
    let mutable glare=1.f
    let glow p r c power=if glare>0.02f then projectors.Add(p,r,c,power*glare)
    let lights strength=
        R.SetShaderValue<Vector4>(metal,sLoc,Vector4(night,strength,age,0.f),ShaderUniformDataType.Vec4)
        let air=if dusk>0.f then Rail3D.Light.dusk else Rail3D.Light.day
        R.SetShaderValue<Vector4>(metal,sunLoc,Vector4(air.Sun,dusk),ShaderUniformDataType.Vec4)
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
        if recording then (for b in batchesOf m do casts.Add(b,matrix)) else
        m.Transform<-Matrix4x4.Transpose matrix
        R.DrawModel(m,V.Zero,1.f,white)
    let tr (pt:V)=Matrix4x4.CreateTranslation pt
    let turn at axis angle=Matrix4x4.CreateFromAxisAngle(axis,angle) |> fun rot->tr(-at)*rot*tr at
    let item name p=unitPart name (tr p)
    let mutable punch=0.f
    let mutable destination=V.Zero
    let mutable knuckle=V.Zero
    let mutable socket=V.Zero
    let mutable crouch=0.f
    let mutable stroke=0.f
    let machine (p:V) (scale:float32) yaw lean salute flight ignition=
        // Knees bend over standing feet.
        let thigh,calf=0.62f*crouch,0.55f*crouch
        let low=1.67f*(1.f-cos thigh)+1.89f*(1.f-cos calf)
        let set=V(0.f,0.f,1.67f*sin thigh-1.89f*sin calf)
        let body=Matrix4x4.CreateTranslation(-set)*Matrix4x4.CreateRotationX(lean)*Matrix4x4.CreateRotationY(yaw)*Matrix4x4.CreateScale(float32 scale)*tr (p-y(low*scale))
        let point (v:V)=V.Transform(v,body)
        lights ignition
        unitPart "core" body
        let wound=if tour>=0 then age*0.7f else tau*1.5f*ease 5.1f 7.64f age+max 0.f (age-7.64f)*1.1f
        unitPart "key" (turn (V(0.f,7.16f,-2.78f)) V.UnitZ (-wound)*body)
        // Wheel locks tick in quarter-turns before the regulator opens.
        let steam=if tour>=0 then 0.17f else max (1.f-ease 8.4f 9.9f age) (ease 19.9f 20.65f age*(1.f-ease 22.9f 24.f age))
        if ignition>0.1f && steam>0.f && not recording then
          veil(fun ()->
            for s in [-1.f;1.f] do
                for i in 0..17 do
                    let k=(age*1.36f+float32 i/18.f)%1.f
                    let q=point(V(s*(1.65f+k*1.07f)+0.12f*sin(17.f*k+age*6.f),8.52f+4.1f*k,-1.13f-k*k*2.17f))
                    puff cam q ((0.42f+k*2.1f)*scale) (k*80.f+float32 i*47.f) (alpha 0xf4fafc ((1.f-k)*steam*ignition*0.55f)))
        let head=turn (y 7.74f) V.UnitX (0.23f*(1.f-ignition)-0.13f*salute-0.48f*flight)*turn (y 7.7f) V.UnitY (salute*0.22f)*body
        unitPart "head" head
        for s,tag in [|-1.f,"L";1.f,"R"|] do
            let raised=(if s<0.f then salute else flight*0.57f)+0.13f*stroke*sin(age*13.f+s*1.2f)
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
            let knee=turn (V(s*0.906f,4.27f,0.f)) V.UnitX ((-0.34f-0.41f*s)*flight-thigh)*body
            let shin=turn (V(s*0.906f,2.6f,0.f)) V.UnitX ((0.48f+0.27f*s)*flight+thigh+calf)*knee
            unitPart ("leg"+tag) knee
            unitPart ("shin"+tag) shin
            unitPart ("foot"+tag) (turn (V(s*0.906f,0.71f,0.f)) V.UnitX (0.36f*flight-calf)*shin)
            if flight>0.02f && not recording then
                let nozzle=point(V(s*0.79f,5.05f,-1.57f))
                let jet=point(V(s*1.37f,4.9f-6.f*flight,-1.56f-3.f*flight))
                R.DrawCylinderEx(nozzle,jet,0.49f*scale,0.015f,14,rgb 0xc1ffff)
                additive(fun ()->R.DrawCylinderEx(nozzle,jet,0.82f*scale,0.08f,14,alpha 0x179aff 0.56f))
                glow jet 60.f 0x2ba5ff 0.57f
        lights 1.f
        if ignition>0.f && not recording then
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
    let rake=lazy(Array.init 3 Rail3D.Craft.express)
    /// Five cars, pantographs on the second and the fourth, a cab at each end.
    let carriages (p:V)=
        [for i in 0..4 do
            let kind,back=match i with 0->0,false | 4->0,true | 1->1,false | 3->1,true | _->2,false
            yield rake.Value[kind],Matrix4x4.CreateRotationY(if back then MathF.PI else 0.f)*tr(p+V((2.f-float32 i)*2.95f,0.f,0.f))]
    let shadowOf f=
        casts.Clear()
        recording<-true
        f()
        recording<-false
    let gates offset turn=
        for s,tag in [|-1.f,"L";1.f,"R"|] do
            unitPart ("gate"+tag) (tr(V(s*opening*9.1f,0.f,0.f))*Matrix4x4.CreateRotationY(turn*MathF.PI/180.f)*tr offset)
    let underground t=
        R.ClearBackground(rgb 0x081425)
        let cut=if tour>=0 then tour elif t<4.61f then 5 elif t<6.f then 0 elif t<7.24f then 7 elif t<9.f then 1 elif t<12.f then 2 else 3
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
        gates (y depth) 0.f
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
    let launchView t=
        let u=ease 0.f 3.f t
        let emerge=ease 17.45f 21.73f t
        let blast=ease 22.6f 24.9f t
        if t<3.f then struct(V(17.f-8.f*u,36.f-13.f*u,31.f-17.f*u),V.Zero,46.f)
        elif t<16.f then
            let k=ease 12.f 16.f t
            struct(pos (16.f-10.f*k) (0.6f-1.1f*k) (31.f-15.f*k),V.Zero,49.f)
        elif t<20.7f then
            struct(pos (20.f-4.f*emerge) (1.05f-0.92f*emerge) (13.f-9.84f*emerge),y (4.7f*emerge),43.f)
        else
            let a=ease 20.7f 24.6f t
            struct(pos (13.8f+10.f*a) (-0.05f+0.70f*a) (4.53f+3.6f*a),y (5.5f+25.f*blast),49.f)
    let launch t (surface:unit->unit)=
        let blast=ease 22.6f 24.9f t
        let fist=ease 20.61f 21.55f t
        let liftY=depth*ease 14.f 20.5f t
        let struct(eye,look,fov)=launchView t
        let off=y(liftY-depth)
        let body=off+y(0.15f+29.f*blast)
        let stand()=
            // It gathers itself before it leaves the ground.
            crouch<-ease 21.62f 22.35f t*(1.f-ease 22.60f 22.92f t)
            machine body 1.f 0.f (-0.11f*sin(fist*3.14f)+0.16f*crouch) fist (ease 22.42f 23.9f t) 1.f
            crouch<-0.f
        shadowOf(fun ()->if t>17.f then stand())
        // The whole cut keeps one arrangement of lowered buildings.
        let struct(from,till)=if t<3.f then struct(0.f,3.f) elif t<16.f then struct(12.f,16.f) elif t<20.7f then struct(17.65f,20.7f) else struct(20.7f,24.5f)
        sightlines<-
            [|for i in 0..5 do
                let at=from+(till-from)*float32 i/5.f
                let struct(eye,_,_)=launchView at
                let height=if at<16.f then 0.f else depth*ease 14.f 20.5f at-depth+29.f*ease 22.6f 24.9f at
                yield struct(Vector4(eye,2.2f),Vector4(0.f,max 0.f (height+4.5f)+4.f,0.f,5.5f))
              yield struct(Vector4(0.f,2.f,0.f,9.5f),Vector4(0.1f,2.f,0.f,9.5f))|]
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
            gates V.Zero 29.35f
            item "platform" off
            // From above, the closed gates also cover the light below them.
            glare<-if t<16.f then 0.42f*ease 0.35f 0.75f opening else 1.f
            stand()
            glare<-1.f
            additive(fun ()->
                for i=0 to 65 do
                    let a=float32 i*2.47f
                    let k=(t*0.78f+a)%1.f
                    let b=pos (7.84f+k*1.9f) a (0.12f+k*3.3f)
                    if t<20.8f then puff cam b (1.6f+k*3.2f) (a*57.f) (alpha 0x88bccc ((1.f-k)*0.20f))
                if t>22.f then
                    for i=0 to 5 do
                        let k=(t*1.08f+float32 i/6.f)%1.f
                        ring (y(0.31f+k*0.5f)) (2.f+16.f*k) 0.099f (alpha 0x80f5ff ((1.f-k)*ease 22.f 22.5f t)))
            let since=t-22.5f
            if since>0.f then
                veil(fun ()->
                    for i=0 to 129 do
                        let a=float32 i*2.4f
                        let v=0.5f+0.5f*sin(float32 i*7.31f)
                        let s=since-0.35f*(0.5f+0.5f*sin(float32 i*3.7f))
                        if s>0.f then
                            let out=9.4f+(9.f+15.f*v)*(1.f-exp(-1.9f*s))
                            let k=sat(1.f-s/2.4f)
                            puff cam (pos out a (0.5f+(0.8f+2.2f*v)*s)) (2.f+4.5f*(1.f-exp(-2.f*s))) (a*57.f+s*24.f) (alpha (if i%3=0 then 0xcabfae else 0xa89c8c) (0.42f*k*sat(s*8.f)))
                    // The column of exhaust in the shaft.
                    for i=0 to 41 do
                        let k=(since*1.5f+float32 i/42.f)%1.f
                        let q=body+y(1.5f-k*min 26.f (since*22.f))+pos (0.4f+2.7f*k) (float32 i*2.4f) 0.f
                        if q.Y>0.2f then puff cam q (1.6f+4.6f*k) (float32 i*41.f) (alpha 0xf1f3f2 (0.46f*(1.f-k)*sat(since*3.f))))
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
    let corridor a b build progress running=
        let x=(progress-0.5f)*(if build<1.f then 150.f else 135.f)
        let p=V(x,Rail3D.Ridge.rail,0.f)
        let work=build<1.f
        let front=if work then x else 1000.f
        let sway=sin(progress*17.f)
        let eye,look=
            if work && progress<0.36f then V(13.2f,6.4f+0.4f*sway,14.0f),V(-1.f,3.4f,0.f)
            elif work && progress<0.66f then
                let k=(progress-0.36f)/0.30f
                V(11.5f-2.f*k,3.6f,7.4f),V(-2.4f,3.9f,-0.4f)
            elif work then
                let k=(progress-0.66f)/0.34f
                V(-23.f-5.f*k,10.5f+2.5f*k,13.5f+1.5f*k),V(-7.f,2.2f,0.f)
            elif running then V(-15.5f,5.4f+0.9f*sway,11.4f),V(3.f,1.5f,-1.2f)
            else V(14.f-13.f*progress,6.4f,15.f),V(0.f,1.9f,0.f)
        camera (p+eye) (p+look) 46.f 0.05f
        let tip=p+y 1.99f
        let rig=p+V(-4.5f,-0.02f,-0.9f)
        let actors()=
            if work then
                stroke<-1.f
                machine (rig+y(0.10f*abs(sin(age*13.f)))) 0.85f 1.17f (0.18f+0.05f*sin(age*13.f)) 0.25f 0.24f 1.f
                stroke<-0.f
                unitPart "cutter" (Matrix4x4.CreateScale(0.77f)*Matrix4x4.CreateRotationZ(11.f*age)*Matrix4x4.CreateRotationY(1.24f)*tr tip)
        shadowOf actors
        country.Draw(a,b,front,p,p+eye,float32(R.GetTime()%3600.),List.ofSeq casts,(if work then [] else carriages p))
        if work then
            Rlgl.DisableBackfaceCulling()
            country.Face(front,fun a b c tint->R.DrawTriangle3D(a,b,c,tint))
            Rlgl.DrawRenderBatchActive()
            Rlgl.EnableBackfaceCulling()
        actors()
        if work then
            for s in [-1.f;1.f] do
                let b=tip+V(-1.4f,0.f,s*0.63f)
                ray (rig+V(0.74f,2.7f,s*2.02f)) b 0.41f (rgb 0x374762)
                ray b tip 0.35f (rgb 0xffb42c)
            veil(fun ()->
                for i in 0..29 do
                    let k=float32 i*2.34f
                    let u=(age*0.9f+k)%1.f
                    let q=tip+V(-u*6.f+0.6f,-1.2f+2.6f*u,cos k*(1.6f+u*3.f))
                    puff cam q (1.1f+3.4f*u) (k*60.f+u*40.f) (alpha 0xb09a80 (0.42f*(1.f-u))))
            // Soil thrown up and back by the cutter.
            for i in 0..139 do
                let k=float32 i*1.71f
                let u=(age*1.35f+k)%1.f
                let w=0.5f+0.5f*sin(float32 i*5.3f)
                let q=tip+V(-1.f-u*(9.f+9.f*w),0.6f+u*(9.f+5.f*w)-14.f*u*u,cos(k*3.f)*(0.8f+u*4.6f))
                if q.Y>1.f then
                    // Clods tumble; every one is a lump with corners, lit from above.
                    let r=0.045f+0.095f*w*w
                    let turn=Quaternion.CreateFromYawPitchRoll(age*(5.f+6.f*w)+k,k*2.3f+age*4.f*(w-0.3f),k*4.1f)
                    let tip' (v:V)=V.Transform(v*r,turn)
                    let x0,x1,y0,y1,z0,z1=tip'(V(-1.2f,0.1f,0.f)),tip'(V(0.9f,-0.2f,0.2f)),tip'(V(0.2f,-0.8f,0.f)),tip'(V(-0.1f,0.7f,-0.1f)),tip'(V(0.f,0.2f,-1.f)),tip'(V(0.1f,-0.1f,0.8f))
                    let tint=rgb (if i%3=0 then 0x6d5740 elif i%3=1 then 0x54432f else 0x86725a)
                    let face a b c=
                        let n=V.Normalize(V.Cross(b-a,c-a))
                        let n=if V.Dot(n,a)<0.f then -n else n
                        R.DrawTriangle3D(q+a,q+b,q+c,Rail3D.Flora.dim tint (0.50f+0.62f*max 0.f (V.Dot(n,V(0.42f,0.80f,0.43f)))))
                    for a in [x0;x1] do for b in [y0;y1] do for c in [z0;z1] do (face a b c;face a c b)
            glow (tip+V(1.f,0.f,1.67f)) 74.f 0xff7208 0.62f
            for i=1 to 88 do
                let k=float32 i*2.34f
                let u=(age*1.67f+k)%1.f
                let q=tip+V(-u*5.f,1.7f+4.f*u-7.f*u*u,cos k*(2.1f+u*4.f))
                ray q (q+V(-0.47f,-u*0.44f,0.07f)) 0.044f (alpha 0xffb337 (1.f-u))
        finish()
    member _.Ride(a,b,t)=
        R.ClearBackground(rgb 0x96ccf0)
        R.DrawRectangleGradientV(0,0,R.GetScreenWidth(),R.GetScreenHeight()/2,rgb 0x377ecc,rgb 0xc0edff)
        corridor a b 1.f t true
    member _.Combat(camera:Camera3D,t,p,scale,yaw,lean,salute,flight,ignition,k,goal)=
        cam<-camera;age<-t;night<-0.11f;dusk<-1.f
        R.SetShaderValue<V>(metal,eLoc,camera.Position,ShaderUniformDataType.Vec3)
        punch<-k;destination<-goal
        machine p scale yaw lean salute flight ignition
        punch<-0.f
        dusk<-0.f
        socket,knuckle
    member _.Shield(t,scale:float32,p:V,yaw:float32)=
        unitPart "cutter" (Matrix4x4.CreateScale(scale)*Matrix4x4.CreateRotationZ(11.f*t)*Matrix4x4.CreateRotationY(yaw)*tr p)
    member _.EndCombat(camera:Camera3D)=cam<-camera;finish()
    member _.Casters=List.ofSeq casts
    member _.Lines=sightlines
    /// Surveys the country of a new line ahead of the scene that needs it.
    member _.Prepare(a:float*float,b:float*float)=country.Prepare(a,b)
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
        country.Prepare(a,b)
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
        // Quick to come, slow to go, like a real flash.
        let flash v=if t<v then sat(1.f-(v-t)*28.f) else exp(-13.f*(t-v))
        if tour<0 then
            let k=max (flash 8.f) (0.4f*max (flash 22.6f) (flash 24.5f))
            if k>0.004f then R.DrawRectangle(0,0,R.GetScreenWidth(),R.GetScreenHeight(),alpha 0xc3faff (0.70f*k))
    interface IDisposable with
        member _.Dispose()=
            (country:>IDisposable).Dispose()
            if units.IsValueCreated then for KeyValue(_,m) in units.Value do R.UnloadModel m
            R.UnloadShader metal