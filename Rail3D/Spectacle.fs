module Rail3D.Spectacle

open System
open System.IO
open System.Numerics
open Microsoft.FSharp.NativeInterop
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Scene
open Rail3D.Transit

let sat (x:float32)=Math.Clamp(x,0.f,1.f)
let ease a b v=let k=sat((v-a)/(b-a)) in k*k*(3.f-2.f*k)
let blend (a:V) (b:V) (t:float32)=Vector3.Lerp(a,b,t)
let alpha c k=R.Fade(rgb c,sat k)
let duration=20.5f
let impact=13.75f
let tau=2.f*MathF.PI
let attach (m:Model) (s:Shader)=
    let mutable mat=NativePtr.read m.Materials
    mat.Shader<-s
    NativePtr.write m.Materials mat
let readSolid (r:BinaryReader)=
    let n=r.ReadInt32()
    let a=r.ReadBytes(n*28)
    if n<3 || n%3<>0 || a.Length<>28*n then failwith "Invalid Guardian mesh"
    let mutable m=Mesh()
    m.VertexCount<-n
    m.TriangleCount<-n/3
    m.Vertices<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(12*n)))
    m.Normals<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(12*n)))
    m.Colors<-NativePtr.ofVoidPtr<byte>(R.MemAlloc(uint32(4*n)))
    m.TexCoords<-NativePtr.ofVoidPtr<float32>(R.MemAlloc(uint32(8*n)))
    Span<float32>(NativePtr.toVoidPtr m.TexCoords,2*n).Clear()
    let points=Span<V>(NativePtr.toVoidPtr m.Vertices,n)
    let normals=Span<V>(NativePtr.toVoidPtr m.Normals,n)
    let colors=Span<uint32>(NativePtr.toVoidPtr m.Colors,n)
    let vec i=V(BitConverter.ToSingle(a,i),BitConverter.ToSingle(a,i+4),BitConverter.ToSingle(a,i+8))
    for k in 0..n-1 do
        points[k]<-vec(28*k)
        normals[k]<-vec(28*k+12)
        colors[k]<-BitConverter.ToUInt32(a,28*k+24)
    R.UploadMesh(&m,false)
    R.LoadModelFromMesh(m)
let bronze()=
    use r=new BinaryReader(File.OpenRead("maps/Guardian.mesh"))
    readSolid r
let private bronzeShader()=R.LoadShaderFromMemory("""#version 330
in vec3 vertexPosition;
in vec3 vertexNormal;
in vec4 vertexColor;
uniform mat4 mvp;
uniform mat4 matModel;
out vec3 world;
out vec3 normal;
out vec4 base;
void main(){
  world=(matModel*vec4(vertexPosition,1.)).xyz;
  normal=mat3(matModel)*vertexNormal;
  base=vertexColor;
  gl_Position=mvp*vec4(vertexPosition,1.);
}""","""#version 330
in vec3 world;
in vec3 normal;
in vec4 base;
uniform vec3 eye;
uniform vec4 lamp;
out vec4 finalColor;
void main(){
 vec3 N=normalize(normal), V=normalize(eye-world), L=normalize(vec3(-.54,.78,.63));
 float f=pow(1.-clamp(abs(dot(V,N)),0.,1.),2.7);
 vec3 col=base.rgb*(.56+.63*max(0.,dot(N,L))+.13*N.y);
 float spec=pow(max(0.,dot(N,normalize(V+L))),30.);
 col+=vec3(1.,.87,.45)*spec*(.2+base.a);
 col+=vec3(1.,.69,.25)*(max(0.,dot(N,normalize(vec3(.4,.45,-.88))))*.5+f*.45);
 col+=base.a*base.a*vec3(.24,.123,.013);
 col+=lamp.w*vec3(1.,.6,.14)*exp(-length(lamp.xyz-world)*.51);
 finalColor=vec4(col,1.);
}""")
let private atlasShader()=R.LoadShaderFromMemory("""#version 330
in vec3 vertexPosition;
uniform mat4 mvp;
uniform vec4 geo;
uniform sampler2D texture0;
out vec2 uv;
void main(){
 vec3 p=vertexPosition;
 if(geo.z<0.) {
   p.xz*=4.;
   uv=geo.xy+p.xz*abs(geo.zw);
   float dz=textureLod(texture0,uv,0.).a-textureLod(texture0,geo.xy,0.).a;
   p.y=-.42+clamp(dz*272.,-10.,75.)*smoothstep(144.,324.,length(p.xz));
 }else{
   uv=geo.xy+p.xz*geo.zw;
   p.y=textureLod(texture0,uv,0.).a*4.65;
 }
 gl_Position=mvp*vec4(p,1.);
}""","""#version 330
in vec2 uv;
uniform vec4 geo;
uniform sampler2D texture0;
out vec4 finalColor;
void main(){
 vec3 c=texture(texture0,uv).rgb;
 if(min(uv.x,uv.y)<0. || max(uv.x,uv.y)>1.) c=vec3(.08,.53,.74);
 float sea=smoothstep(.08,.31,c.b-c.r);
 vec3 land=mix(c*vec3(.67,.82,.95),vec3(.92,.92,.82),.09);
 vec3 color=mix(land,c*vec3(.61,.81,.98),sea);
 if(geo.z<0.) {
   float dist=length((uv-geo.xy)/geo.zw);
   color=mix(color,vec3(.737,.82,.86),.73+smoothstep(135.,510.,dist)*.27);
 }
 finalColor=vec4(color,1.);
}""")
let ring (p:V) r thick col =
    let pos i=let a=tau*float32 i/72.f in p+V(sin a,0.f,cos a)*r
    for i in 0..71 do R.DrawCylinderEx(pos i,pos(i+1),thick,thick,5,col)
let sphere (p:V) r c=R.DrawSphereEx(p,r,7,12,c)
let ray (a:V) (b:V) r c=if V.DistanceSquared(a,b)>0.00001f then R.DrawCylinderEx(a,b,r,r,9,c)
let arc (p:V) a len=p+V(cos a,0.f,sin a)*len
let additive f=
    R.BeginBlendMode(BlendMode.Additive)
    Rlgl.DisableDepthMask()
    f()
    Rlgl.EnableDepthMask()
    R.EndBlendMode()
let orient (v:V) angle=Vector3.Transform(v,Quaternion.CreateFromAxisAngle(V.UnitY,angle*MathF.PI/180.f))
let private originPt (_:Network)=
    let _,_,(x,y),_,_=landmarks[2]
    x,y+0.139

type Strike(net:Network)=
    let mutable active=false
    let mutable time=0.f
    let start=originPt net
    let mutable target=start
    let mutable station=""
    let mutable routeKm=0.
    let mutable cam=Camera3D()
    let figure=bronze()
    let shader=bronzeShader()
    let cameraLoc=R.GetShaderLocation(shader,"eye")
    let lampLoc=R.GetShaderLocation(shader,"lamp")
    // raylib plane indices are uint16, including the far edges.
    let atlas=R.LoadModelFromMesh(R.GenMeshPlane(420.f,420.f,210,210))
    let mapShader=atlasShader()
    let geoLoc=R.GetShaderLocation(mapShader,"geo")
    let texture=R.LoadTexture("maps/islands.png")
    let rng=Random(73)
    let shards=Array.init 560 (fun _->rng.NextSingle()*tau,rng.NextSingle(),rng.NextSingle(),rng.NextSingle())
    do
        attach figure shader
        attach atlas mapShader
        R.SetTextureFilter(texture,TextureFilter.Bilinear)
        let mutable mat=NativePtr.read atlas.Materials
        R.SetMaterialTexture(&mat,MaterialMapIndex.Albedo,texture)
        NativePtr.write atlas.Materials mat
    let camera pos look fov=
        cam<-Camera3D(pos,look,V.UnitY,fov,CameraProjection.Perspective)
        R.BeginMode3D(cam)
    let guardian p angle scale glow=
        let hand=p+orient (V(-1.56f,3.475f,1.26f)*scale) angle
        R.SetShaderValue<V>(shader,cameraLoc,cam.Position,ShaderUniformDataType.Vec3)
        R.SetShaderValue<Vector4>(shader,lampLoc,Vector4(hand,glow),ShaderUniformDataType.Vec4)
        draw figure p angle scale
        hand
    let flare p radius power =
        let q=R.GetWorldToScreen(p,cam)
        let k=radius*float32(R.GetScreenHeight())/720.f
        let x,y=int q.X,int q.Y
        R.BeginBlendMode(BlendMode.Additive)
        R.DrawCircleGradient(x,y,k,alpha 0xff751b (0.92f*power),alpha 0xff7733 0.f)
        R.DrawCircleGradient(x,y,k*0.38f,alpha 0xffffbe power,alpha 0xffdd66 0.f)
        R.DrawLineEx(q-Vector2(k,0.f),q+Vector2(k,0.f),power*2.f,alpha 0xffca62 (0.7f*power))
        R.EndBlendMode()
    let ignite p power =
        additive(fun ()->
            for i in 0..3 do
                let t=(time*1.9f+float32 i*0.25f)%1.f
                ring (p-V.UnitY*(t*power*4.f)) (3.5f+2.f*t) (0.036f+0.17f*(1.f-t)) (alpha 0xffb42a (power*(1.f-t)))
            for i=0 to 139 do
                let a,k,u,w=shards[i]
                let d=(time*1.4f+u)%1.f
                let q=arc p a (k*4.3f)-V.UnitY*(d*(1.4f+6.f*w))
                ray q (q-V.UnitY*(0.23f+0.75f*k)) 0.032f (alpha 0xffc939 ((1.f-d)*power)))
    let takeoff terrain =
        let k=ease 0.f 3.6f time
        let lift=ease 1.7f 4.4f time
        let pos=V(0.f,0.3f+lift*16.f,0.f)
        let a=0.47f-0.95f*k
        let eye=pos+V(sin a,0.f,cos a)*(12.8f+24.f*k)+V.UnitY*(11.f+8.f*k-5.f*lift)
        camera eye (pos+V.UnitY*(10.3f-4.f*k)) 39.f
        terrain start -1.f
        let power=ease 0.45f 2.3f time
        let palm=guardian pos (8.f*k) 2.22f power
        ignite pos power
        additive(fun ()->
            for i in 1..3 do
                let f=(time*0.65f+float32 i/3.f)%1.f
                ring (V.UnitY*0.45f) (2.f+24.f*f) 0.13f (alpha 0xffbd51 ((1.f-f)*power)))
        R.EndMode3D()
        flare palm 86.f power
    let flight()=
        let t=ease 4.16667f 10.f time
        let sx,sy=start
        let dx,dy=float32(fst target-sx),float32(snd target-sy)
        let d=V(dx,0.f,dy)
        let len=max 1.f (d.Length())
        let scale=min 0.21f (48.f/len)
        let delta=d*scale
        let u=(float32 sx-215.f*256.f+dx*t)/4864.f
        let v=(float32 sy-91.f*256.f+dy*t)/5120.f
        let geo=Vector4(u,v,1.f/(4864.f*scale),1.f/(5120.f*scale))
        let path k=delta*(k-t)+V.UnitY*(0.86f+sin(k*MathF.PI)*8.5f)
        let pos=path t+V.UnitY*2.56f
        let angle=atan2 dx dy*180.f/MathF.PI
        let dir=orient V.UnitZ angle
        let viewAngle=angle+106.f-56.f*t
        let look=V.Lerp(V.Zero,pos,0.7f)+V.UnitY*3.f
        let eye=look+orient (V(0.f,25.f+12.f*sin(t*MathF.PI),28.f)) viewAngle
        camera eye look 49.f
        R.SetShaderValue<Vector4>(mapShader,geoLoc,geo,ShaderUniformDataType.Vec4)
        Rlgl.DisableBackfaceCulling()
        draw atlas V.Zero 0.f 1.f
        Rlgl.EnableBackfaceCulling()
        for j=0 to 99 do
            let k=float32 j/100.f
            if k<t || j%3<>0 then ray (path k) (path(k+0.01f)) (if k<t then 0.16f else 0.074f) (rgb (if k<t then 0xff9723 else 0xffefae))
        for k in [0.f;1.f] do
            let bottom=path k
            ray bottom (bottom+V.UnitY*4.f) 0.091f (rgb 0xffeaac)
            sphere (bottom+V.UnitY*4.f) 0.42f (rgb (if k=0.f then 0xffcf3c else 0xdf3429))
            for i=1 to 2 do
                let a=(time*0.9f+float32 i/2.f)%1.f
                ring (bottom+V.UnitY) (1.f+a*2.95f) 0.082f (alpha 0xfff99a (1.f-a))
        let hand=guardian pos angle 1.53f 0.35f
        ignite pos 0.77f
        additive(fun ()->
            for i=0 to 104 do
                let a,k,r,w=shards[i]
                let f=(w+time*(0.68f+0.36f*k))%1.f
                let q=arc pos a (3.f*r)+V.UnitY*(k*5.f)-dir*(f*19.f+1.f)
                ray q (q-dir*(1.6f+k*3.f)) (0.015f+0.044f*w) (alpha 0xffc551 (1.f-f)))
        R.EndMode3D()
        flare hand 36.f 0.48f

    let aftermath t =
        if t>0.f then
            let wave=sat(t/1.62f)
            let r=31.f*wave
            let ground=V.UnitY*0.24f
            R.DrawCylinder(ground,r*0.61f,r*0.63f,0.05f,88,alpha 0x291e25 0.93f)
            for j in 0..71 do
                let a,k,h,v=shards[j]
                let q=arc ground a (r*(0.37f+0.27f*k))
                let b=arc ground (a+0.033f) (r*(0.5f+0.36f*h))
                let c=arc ground (a-0.026f) (r*(0.68f+0.44f*v))
                ray q b 0.12f (rgb 0x372737)
                ray b c 0.073f (rgb 0x372737)
            for j in 0..300 do
                let a,k,h,v=shards[j]
                let age=max 0.f (t-k*0.87f)
                let speed=5.f+18.f*h
                let life=speed/11.f
                let p=arc ground a (k*14.f+(5.f+10.f*v)*min life age)
                let y=max 0.f (age*(speed-11.f*age))
                if age>0.f then
                    let c=if y>1.f && j%6=0 then 0xff8d28 elif j%3=0 then 0x53424a elif j%3=1 then 0x967361 else 0x352e37
                    let size=0.09f+0.46f*v
                    let center=p+V.UnitY*(y+size*0.28f)
                    R.DrawCubeV(center,V(size*1.7f,size,size*1.3f),rgb c)
                    if y>0.7f && j%5=0 then ray center (center-V.UnitY*0.71f) size (alpha 0xff4812 0.73f)
            for j=0 to 59 do
                let a,k,h,v=shards[j]
                let p=arc ground a (r*(0.2f+0.71f*k))
                let dt=(t*0.35f+h)%1.f
                let f=ease 0.3f 2.f t
                let color=if j%2=0 then 0x473e44 else 0x756461
                if f>0.f then
                    let d=p+V(-dt*3.f,dt*(3.f+9.f*v),0.f)
                    sphere d ((0.84f+1.4f*h)*f*(0.5f+dt)) (alpha color (f*(1.f-dt)*0.79f))
            additive(fun ()->
                if wave<1.f then
                    for i=0 to 3 do ring (ground+V.UnitY*(float32 i*0.45f)) (r+float32 i*0.41f) (0.58f-0.29f*wave) (alpha 0xffc256 (1.f-wave))
                let burn=1.f-ease 0.8f 3.1f t
                for i=0 to 159 do
                    let a,k,h,v=shards[i]
                    let f=(v+time*0.91f)%1.f
                    let q=arc ground a (r*(0.02f+0.68f*h))
                    let c=if i%3=0 then 0xffcc43 else 0xff4715
                    let str=(1.f-f)*(1.f+2.f*k+burn*2.f)
                    let peak=q+V(-0.53f*f,f*(1.6f+6.f*burn+1.5f*k),0.f)
                    R.DrawCylinderEx(q,peak+V.UnitY*0.1f,0.52f*str,0.024f,6,alpha c (0.73f*str))
                    if i%2=0 then ray peak (peak+V.UnitY*(f*2.3f)) 0.052f (alpha 0xffd475 (1.f-f)))
    let attack terrain =
        let t=time-impact
        let move=ease 10.f 13.49f time
        let recoil=ease 13.33f 13.83f time
        let endMove=ease 15.5f duration time
        let blast=ease 13.14f 13.46f time*(1.f-ease 15.4f 15.96f time)
        let shake=if t<0.f then 0.f else exp(-1.5f*t)*1.1f
        let center=V(-13.f,13.f+0.7f*sin(time*2.4f)+recoil+endMove*28.f,-8.f)
        let angle=52.f
        let targetEye=V(12.f-32.f*ease 12.2f 18.9f time,28.f+endMove*15.f,53.f-endMove*12.f)
        let startEye=center+V(20.f,12.5f,12.f)
        let eye=blend startEye targetEye move+V(sin(time*83.f),cos(time*122.f),sin(time*61.f))*shake
        let aim=blend (center+V(0.f,8.43f,0.f)) (V(-5.f,12.23f,-2.f)) move
        camera eye (blend aim V.Zero endMove) 44.f
        terrain target t
        aftermath t
        let charge=ease 10.9f 13.33f time*(1.f-ease 15.36f 16.f time)
        let palm=guardian center angle 2.15f (charge*2.f)
        let hit=arc (V.UnitY*0.41f) (t*5.5f) (ease 0.15f 1.65f t*7.7f)
        let dst=blend palm hit (ease 13.35f impact time)
        if charge>0.f then
            sphere palm (charge*0.84f) (rgb 0xffffe9)
            if blast>0.02f then ray palm dst (blast*0.37f) (rgb 0xffffec)
            additive(fun ()->
                for i=0 to 127 do
                    let a,k,h,u=shards[i]
                    let f=(time*0.95f+u)%1.f
                    let pos q=arc palm (a+q*2.f) ((1.f-q)*7.f)+V.UnitY*((h-0.5f)*11.f*(1.f-q))
                    ray (pos f) (pos(f+0.076f)) (0.021f+0.048f*k) (alpha 0xffce58 (charge*f))
                if blast>0.01f then
                    for j=1 to 5 do
                        let f=float32 j/5.f
                        ray palm dst (blast*(0.38f+1.86f*f)) (alpha (if j=1 then 0xffba19 else 0xff3906) (blast*0.38f*(1.15f-f)))
                    let axis=V.Normalize(hit-palm)
                    let nx=V.Normalize(V.Cross(axis,V.UnitY))
                    let ny=V.Cross(nx,axis)
                    for strand=0 to 2 do
                        let pos k=
                            let a=11.f*k-time*10.f+float32 strand*tau/3.f
                            blend palm dst k+(nx*sin a+ny*cos a)*(0.58f+0.77f*k)*blast
                        for i=0 to 48 do ray (pos(float32 i/49.f)) (pos(float32(i+1)/49.f)) 0.061f (alpha 0xffc745 blast)
                    if t>=0.f then sphere hit (2.f+blast*4.f) (alpha 0xff9a24 (blast*0.64f)))
        R.EndMode3D()
        if charge>0.f then flare palm (38.f+83.f*charge) (charge*0.77f)
        if t>=0.f && t<2.71f then flare hit 210.f (blast*0.83f)
    member _.DuelBody(camera:Camera3D,p,angle,scale,glow)=cam<-camera;guardian p angle scale glow
    member _.DuelBlast(camera:Camera3D,t:float32)=cam<-camera;time<-impact+t;aftermath t
    member _.Atlas(geo:Vector4)=
        R.SetShaderValue<Vector4>(mapShader,geoLoc,geo,ShaderUniformDataType.Vec4)
        Rlgl.DisableBackfaceCulling()
        draw atlas V.Zero 0.f 1.f
        Rlgl.EnableBackfaceCulling()
    member _.Horizon(xy:float*float,center:V)=
        let u=(float32(fst xy)-215.f*256.f)/4864.f
        let v=(float32(snd xy)-91.f*256.f)/5120.f
        R.SetShaderValue<Vector4>(mapShader,geoLoc,Vector4(u,v,-1.f/(64.f*4864.f),1.f/(64.f*5120.f)),ShaderUniformDataType.Vec4)
        Rlgl.DisableBackfaceCulling()
        draw atlas center 0.f 1.f
        Rlgl.EnableBackfaceCulling()
    member _.Active=active
    member _.Age=time
    member _.Source=start
    member _.Target=target
    member _.Name=station
    member _.Km=routeKm
    member _.Begin(name,xy)=
        time<-0.f
        active<-true
        station<-name
        target<-xy
        routeKm<-distance start target/1000.
    member _.Stop()=active<-false
    member _.Tick(dt:float)=
        time<-time+float32 dt
        if time>=duration then active<-false
    member _.Render(terrain)=
        R.ClearBackground(rgb 0x74b9e5)
        let h=R.GetScreenHeight()
        R.DrawRectangleGradientV(0,0,R.GetScreenWidth(),h/3,rgb 0x3475bb,rgb 0xc5d9e5)
        if time<4.16667f then takeoff terrain
        elif time<10.f then flight()
        else attack terrain
        let pulse center width=1.f-sat(abs(time-center)/width)
        let light=max (pulse 4.16667f 0.36f) (max (pulse 10.f 0.32f) (pulse impact 0.289f))
        if light>0.f then R.DrawRectangle(0,0,R.GetScreenWidth(),R.GetScreenHeight(),alpha 0xffedb5 (light*0.94f))
    interface IDisposable with
        member _.Dispose()=
            R.UnloadModel figure
            R.UnloadModel atlas
            R.UnloadTexture texture
            R.UnloadShader mapShader
            R.UnloadShader shader
