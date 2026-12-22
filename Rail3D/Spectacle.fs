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
let private solid (a:byte[])=
    let n=a.Length/28
    let vec i=V(BitConverter.ToSingle(a,i),BitConverter.ToSingle(a,i+4),BitConverter.ToSingle(a,i+8))
    uploadStatic (Array.init n (fun k->vec(28*k))) (Array.init n (fun k->vec(28*k+12))) (Array.init n (fun k->BitConverter.ToUInt32(a,28*k+24)))
let private corners (r:BinaryReader)=
    let n=r.ReadInt32()
    let a=r.ReadBytes(n*28)
    if n<3 || n%3<>0 || a.Length<>28*n then failwith "Invalid Guardian mesh"
    a
let readSolid (r:BinaryReader)=solid(corners r)
/// Turned and pressed parts were authored in flat facets. Normals are shared where the
/// faces meet at less than 35 degrees, so barrels and domes shine like real tin.
let readSmooth (loose:V->uint32->bool) (r:BinaryReader)=
    let a=
        let a=corners r
        [|for t in 0..a.Length/84-1 do
            let o=84*t
            let p=V(BitConverter.ToSingle(a,o),BitConverter.ToSingle(a,o+4),BitConverter.ToSingle(a,o+8))
            if not(loose p (BitConverter.ToUInt32(a,o+24))) then yield a[o..o+83]|]
        |> Array.concat
    let n=a.Length/28
    let vec i=V(BitConverter.ToSingle(a,i),BitConverter.ToSingle(a,i+4),BitConverter.ToSingle(a,i+8))
    let points=Array.init n (fun k->vec(28*k))
    let given=Array.init n (fun k->vec(28*k+12))
    let faces=Array.init (n/3) (fun t->V.Cross(points[3*t+1]-points[3*t],points[3*t+2]-points[3*t]))
    let cell (p:V)=struct(int(MathF.Round(p.X*4000.f)),int(MathF.Round(p.Y*4000.f)),int(MathF.Round(p.Z*4000.f)))
    let table=System.Collections.Generic.Dictionary<struct(int*int*int),ResizeArray<int>>()
    for k in 0..n-1 do
        let c=cell points[k]
        match table.TryGetValue c with
        | true,l->l.Add(k/3)
        | _->table[c]<-ResizeArray [k/3]
    for k in 0..n-1 do
        let f=faces[k/3]
        let size=f.Length()
        if size>1e-9f then
            let u=f/size
            // Keep the side the author gave it.
            let side=if V.Dot(u,given[k])<0.f then -1.f else 1.f
            let mutable sum=V.Zero
            for t in table[cell points[k]] do
                let g=faces[t]
                let l=g.Length()
                if l>1e-9f && V.Dot(g/l,u)>0.819f then sum<-sum+g
            let m=V.Normalize(if sum=V.Zero then u else sum)*side
            BitConverter.TryWriteBytes(Span<byte>(a,28*k+12,4),m.X) |> ignore
            BitConverter.TryWriteBytes(Span<byte>(a,28*k+16,4),m.Y) |> ignore
            BitConverter.TryWriteBytes(Span<byte>(a,28*k+20,4),m.Z) |> ignore
    solid a

/// The curls of the statue. In the sculpture most of them sank into the back and the sides
/// of the head, so they are taken off and set again along its surface, each one a small
/// snail shell winding to the right.
let private curls (a:byte[])=
    let head,knot=V(0.f,5.311f,-0.036f),V(0.f,5.863f,-0.036f)
    let old=
        [|for j in 0..8 do
            let e=float32 j*0.171f
            let r=0.768f*cos e
            let num=int(MathF.Round(34.f*cos e))
            for k in 0..num-1 do
                let t=tau*(float32 k+float32 j*0.5f)/float32 num
                let p=V(r*sin t,5.343f+0.58f*sin e-(0.39f-0.39f*cos t)*(1.f-sin e),r*cos t-0.025f)
                yield struct(p,0.118f)
                yield struct(V(p.X*1.055f,p.Y+0.061f,(p.Z+0.025f)*1.055f-0.025f),0.060f)
          for j,num in List.indexed [17;15;11;6;1] do
            for k in 0..num-1 do
                let t=tau*(float32 k+0.5f*float32 j)/float32 num
                let e=float32 j*0.37f
                yield struct(V(0.397f*cos e*sin t,5.876f+0.293f*sin e,-0.397f*cos e*cos t),0.100f)
                yield struct(V(0.397f*cos e*sin t,5.876f+0.293f*sin e,0.397f*cos e*cos t),0.100f)|]
    let vec i=V(BitConverter.ToSingle(a,i),BitConverter.ToSingle(a,i+4),BitConverter.ToSingle(a,i+8))
    let isHair (i:int)=
        let c=(int a[i+24]<<<16)|||(int a[i+25]<<<8)|||int a[i+26]
        if c<>0x25464a && c<>0x233b3b && c<>0x204945 then false else
        let p=vec i
        if p.Y<4.4f then false else
        let on (c:V) (r:V)=c<>V.Zero && abs(((p-c)/r).Length()-1.f)<0.012f
        on head (V(0.801f,0.632f,0.777f)) || on knot (V(0.432f,0.318f,0.419f)) || old |> Array.exists(fun (struct(q,r))->V.DistanceSquared(p,q)<r*r)
    use out=new MemoryStream(a.Length)
    use w=new BinaryWriter(out)
    for t in 0..84..a.Length-84 do
        if not(isHair t && isHair(t+28) && isHair(t+56)) then out.Write(a,t,84)
    let put (p:V) (n:V) (dark:float32)=
        for v in [|p.X;p.Y;p.Z;n.X;n.Y;n.Z|] do w.Write v
        let mix (x:int) (y:int)=byte(float32 x+(float32 y-float32 x)*dark)
        w.Write(mix 0x2b 0x17);w.Write(mix 0x50 0x2c);w.Write(mix 0x53 0x30);w.Write 60uy
    let surface nu nv (f:float32->float32->struct(V*float32)) (inside:V)=
        let g=Array2D.init (nu+1) (nv+1) (fun i j->f (float32 i/float32 nu) (float32 j/float32 nv))
        let at i j=let struct(p,_)=g[i,j] in p
        let normal i j=
            let u=at (if i=nu then 1 else i+1) j-at (if i=0 then nu-1 else i-1) j
            let v=at i (min nv (j+1))-at i (max 0 (j-1))
            let n=V.Cross(u,v)
            let out=at i j-inside
            let n=if n.LengthSquared()<1e-12f then out else n
            V.Normalize(if V.Dot(n,out)<0.f then -n else n)
        let flip=V.Dot(V.Cross(at 1 0-at 0 0,at 0 1-at 0 0),at 0 0-inside)<0.f
        for i in 0..nu-1 do
            for j in 0..nv-1 do
                let q=[|i,j;i+1,j;i+1,j+1;i,j;i+1,j+1;i,j+1|]
                for k in (if flip then [|0;2;1;3;5;4|] else [|0;1;2;3;4;5|]) do
                    let x,y=q[k]
                    let struct(p,dark)=g[x,y]
                    put p (normal x y) dark
    let cap (c:V) (r:V) low=
        surface 56 20 (fun u v->
            let t=u*tau
            let e=low+(MathF.PI*0.5f-low)*v
            struct(c+r*V(cos e*sin t,sin e,cos e*cos t),0.85f)) c
    cap head (V(0.808f,0.655f,0.788f)) -0.62f
    cap knot (V(0.432f,0.318f,0.419f)) -0.7f
    let shell (p:V) (n:V) size=
        let side=V.Normalize(V.Cross(V.UnitY+V(0.f,0.f,0.01f),n))
        let up=V.Cross(n,side)
        surface 15 15 (fun u v->
            let t=u*tau
            // A dome with a groove that winds three times from the rim to the tip.
            let e=v*MathF.PI*0.5f
            let wave=cos(tau*(3.1f*v+u))
            let r=size*(MathF.Pow(max 0.f (cos e),0.80f)*0.98f+0.075f*wave*MathF.Sqrt(max 0.f (1.f-v))*min 1.f (6.f*(1.f-v)))
            let h=size*(1.22f*sin e-0.30f+0.05f*wave*(1.f-v))
            struct(p+side*(r*sin t)+up*(r*cos t)+n*h,Math.Clamp(0.42f-0.55f*wave,0.f,1.f))) (p-n*size*0.3f)
    let radii=V(0.808f,0.655f,0.788f)
    for j in 0..8 do
        let e=float32 j*0.171f
        let level t=5.343f+0.58f*sin e-0.39f*(1.f-cos t)*(1.f-sin e)
        let ring t=let k=max 0.f ((level t-head.Y)/radii.Y) in sqrt(max 0.02f (1.f-k*k))
        // Equal steps along the ring, which is wider behind than in front.
        let steps=360
        let length=Array.zeroCreate<float32>(steps+1)
        let place t=let s=ring t in V(head.X+radii.X*s*sin t,level t,head.Z+radii.Z*s*cos t)
        for i in 1..steps do length[i]<-length[i-1]+V.Distance(place(float32(i-1)*tau/360.f),place(float32 i*tau/360.f))
        let num=max 6 (int(MathF.Round(length[steps]/0.152f)))
        for k in 0..num-1 do
            let want=length[steps]*(float32 k+(if j%2=1 then 0.5f else 0.f))/float32 num
            let i=max 1 (Array.FindIndex(length,fun v->v>=want))
            let t=(float32(i-1)+(want-length[i-1])/max 1e-5f (length[i]-length[i-1]))*tau/360.f
            let p=place t
            let q=p-head
            let n=V.Normalize(V(q.X/(radii.X*radii.X),max 0.f (q.Y/(radii.Y*radii.Y)),q.Z/(radii.Z*radii.Z)))
            if ((p-knot)/V(0.40f,0.30f,0.39f)).Length()>1.f then shell p n 0.094f
    for j,num in List.indexed [17;15;11;6;1] do
        for k in 0..num-1 do
            let t=tau*(float32 k+0.5f*float32 j)/float32 num
            let e=float32 j*0.37f
            let n=V(cos e*sin t,sin e,cos e*cos t)
            shell (knot+n*V(0.425f,0.312f,0.412f)) (V.Normalize(n/V(0.432f,0.318f,0.419f))) 0.092f
    out.ToArray()
/// The sculpture sleeps, with the curl of white hair up at its hairline. A Buddha looks down
/// through half-open lids, and the curl sits just above the brows.
let private gaze (a:byte[])=
    let read i=BitConverter.ToSingle(a,i)
    let write (i:int) (v:float32)=BitConverter.TryWriteBytes(Span<byte>(a,i,4),v) |> ignore
    let open' (x:float32)=let t=(abs x-0.325f)/0.205f in 0.033f*max 0.f (1.f-t*t)
    // Lower edge and depth of the lashes, every 0.04 from 0.12 outwards.
    let edge=[|4.845f;4.822f;4.805f;4.796f;4.791f;4.789f;4.792f;4.798f;4.809f;4.826f;4.847f|]
    let deep=[|0.718f;0.733f;0.735f;0.733f;0.722f;0.711f;0.697f;0.669f;0.645f;0.612f;0.577f|]
    let table (t:float32[]) x=
        let k=Math.Clamp((abs x-0.12f)/0.04f,0.f,9.999f)
        t[int k]+(t[int k+1]-t[int k])*(k-floor k)
    for i in 0..28..a.Length-28 do
        let c=(int a[i+24]<<<16)|||(int a[i+25]<<<8)|||int a[i+26]
        let x,y,z=read i,read(i+4),read(i+8)
        if c=0x142d34 && y>4.75f && y<4.90f && z>0.5f then write (i+4) (y+open' x)
        elif c=0x71a08c && y>4.80f && y<4.95f && z>0.5f then
            // The lid folds up under its upper crease.
            write (i+4) (y+open' x*Math.Clamp((4.925f-y)/0.10f,0.f,1.f))
        elif (c=0xeca84b || c=0xfffae2) && y>5.0f && y<5.3f && z>0.6f && abs x<0.1f then
            write i (x*0.82f)
            write (i+4) (5.066f+(y-5.142f)*0.82f)
            write (i+8) (0.735f+(z-0.721f)*0.82f)
    use out=new MemoryStream(a.Length)
    use w=new BinaryWriter(out)
    out.Write(a,0,a.Length)
    let nu,nv=56,8
    for s in [-1.f;1.f] do
        let point i j=
            let x=0.128f+0.394f*float32 i/float32 nu
            let v=float32 j/float32 nv
            let tall=open' x+0.014f
            let y=table edge x-0.004f+tall*v
            // White of the eye, with the pupil half under the lid.
            let r=MathF.Sqrt(MathF.Pow((x-0.322f)/0.056f,2.f)+MathF.Pow((y-table edge x-0.030f)/0.046f,2.f))
            let dark=1.f-ease 0.78f 1.02f r
            V(s*x,y,table deep x-0.017f+0.012f*sin(v*MathF.PI*0.5f)),dark*0.9f+0.30f*v*(1.f-dark)
        for i in 0..nu-1 do
            for j in 0..nv-1 do
                let q=[|i,j;i+1,j;i+1,j+1;i,j;i+1,j+1;i,j+1|]
                for k in (if s>0.f then [|0;1;2;3;4;5|] else [|0;2;1;3;5;4|]) do
                    let p,dark=point (fst q[k]) (snd q[k])
                    let n=V.Normalize(V(p.X*0.7f,0.10f,p.Z))
                    for v in [|p.X;p.Y;p.Z;n.X;n.Y;n.Z|] do w.Write v
                    let mix (x:int) (y:int)=byte(float32 x+(float32 y-float32 x)*sat dark)
                    w.Write(mix 0xb4 0x14);w.Write(mix 0xc8 0x28);w.Write(mix 0xae 0x2c);w.Write 60uy
    out.ToArray()
let bronze()=
    use r=new BinaryReader(File.OpenRead("maps/Guardian.mesh"))
    solid(curls(gaze(corners r)))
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
uniform vec4 sun;          // direction, dusk
out vec4 finalColor;
void main(){
 vec3 N=normalize(normal), V=normalize(eye-world), L=sun.xyz;
 float dusk=sun.w;
 float nv=clamp(abs(dot(V,N)),0.,1.);
 float f=pow(1.-nv,3.4);
 vec3 R=reflect(-V,N);
 // Sky above, town below: enough of an environment for polished bronze and gilding.
 vec3 up=mix(vec3(.52,.68,.86),vec3(.50,.34,.46),dusk),low=mix(vec3(.30,.28,.24),vec3(.20,.13,.15),dusk);
 vec3 rim=mix(vec3(.80,.88,.94),vec3(1.05,.56,.34),dusk);
 vec3 env=mix(low,up,smoothstep(-.25,.55,R.y))+rim*.45*exp(-pow(R.y*5.,2.));
 vec3 key=mix(vec3(1.10,1.02,.88),vec3(1.30,.74,.42),dusk);
 vec3 amb=mix(mix(vec3(.30,.27,.23),vec3(.50,.58,.68),N.y*.5+.5),mix(vec3(.24,.16,.17),vec3(.42,.33,.46),N.y*.5+.5),dusk);
 float gilt=smoothstep(.15,.6,base.a);
 float d=max(0.,dot(N,L));
 vec3 lin=pow(clamp(base.rgb,0.,1.),vec3(2.2));      // edges of slivers may lie outside the triangle
 lin*=mix(mix(vec3(.80,.74,.70),vec3(1.),dusk),vec3(1.),smoothstep(.15,.6,base.a));
 vec3 col=lin*(amb*1.05+key*d*1.25);
 // Old verdigris: paler where it faces up, darker in the folds.
 float patina=(1.-gilt)*smoothstep(-.1,.9,N.y);
 col=mix(col,col*1.12+vec3(.012,.030,.024),patina);
 col+=env*mix(vec3(.07),lin*.75+.05,gilt)*(.55+f*1.6);
 float h=max(0.,dot(N,normalize(V+L)));
 col+=key*mix(vec3(.22),vec3(1.,.78,.36),gilt)*(pow(h,34.)*(.22+gilt*.9)+pow(h,220.)*gilt*1.6);
 col+=lamp.w*vec3(1.,.55,.12)*exp(-length(lamp.xyz-world)*.51)*(.35+lin*1.6);
 finalColor=vec4(pow(max(col,0.),vec3(1./2.2)),1.);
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
uniform float tick;
uniform sampler2D texture0;
out vec4 finalColor;
float dice(vec2 p){return fract(sin(dot(p,vec2(127.1,311.7)))*43758.5453);}
float fuzz(vec2 p){
 vec2 i=floor(p),f=p-i;
 f=f*f*(3.-2.*f);
 return mix(mix(dice(i),dice(i+vec2(1,0)),f.x),mix(dice(i+vec2(0,1)),dice(i+vec2(1)),f.x),f.y);
}
float cloud(vec2 p){
 float n=0.,a=.5;
 for(int i=0;i<6;i++){n+=fuzz(p)*a;p=mat2(1.6,1.2,-1.2,1.6)*p+7.3;a*=.52;}
 return n;
}
void main(){
 vec4 t=texture(texture0,uv);
 bool off=min(uv.x,uv.y)<0. || max(uv.x,uv.y)>1.;
 float sea=off?1.:smoothstep(.45,.65,t.r*2.-1.00392);
 vec2 px=1./vec2(textureSize(texture0,0));
 // Relief from the height channel, lit like the towns.
 float e=1.25;
 float hx=texture(texture0,uv+vec2(px.x*e,0.)).a-texture(texture0,uv-vec2(px.x*e,0.)).a;
 float hy=texture(texture0,uv+vec2(0.,px.y*e)).a-texture(texture0,uv-vec2(0.,px.y*e)).a;
 vec3 n=normalize(vec3(-hx*9.,1.,-hy*9.));
 float d=max(dot(n,normalize(vec3(.60,.72,.42))),0.);
 vec2 w=uv/px;
 float grain=fuzz(w*.9)*.5+fuzz(w*2.3)*.3+fuzz(w*5.1)*.2;
 float high=t.a;
 vec3 plain=mix(vec3(.33,.40,.21),vec3(.46,.45,.31),smoothstep(.35,.7,fuzz(w*.23)));
 plain=mix(plain,vec3(.52,.51,.47),smoothstep(.62,.80,fuzz(w*.31+9.))*(1.-smoothstep(.01,.05,high)));
 vec3 wood=mix(vec3(.13,.23,.13),vec3(.20,.29,.15),grain);
 vec3 land=mix(plain,wood,smoothstep(.015,.10,high));
 land=mix(land,vec3(.44,.40,.35),smoothstep(.45,.80,high+(grain-.5)*.2));
 land=mix(land,vec3(.93,.95,.97),smoothstep(.74,.90,high+(grain-.5)*.12));
 land*=(.42+.78*d)*(.90+.2*grain);
 // Shallows along the coast, deep water further out.
 float shelf=0.;
 for(int i=0;i<12;i++){
  float a=float(i)*2.399963;
  shelf+=1.-smoothstep(.45,.65,texture(texture0,uv+vec2(cos(a),sin(a))*px*(3.+float(i)*2.4)).r*2.-1.00392);
 }
 shelf=off?0.:shelf/12.;
 vec3 water=mix(vec3(.075,.235,.345),vec3(.19,.46,.50),smoothstep(0.,.75,shelf));
 water+=(fuzz(w*.8+vec2(tick*.7,tick*.3))-.5)*.030+(fuzz(w*3.1-vec2(tick*.9,0.))-.5)*.022;
 water+=vec3(.16,.19,.18)*smoothstep(.55,.95,shelf)*smoothstep(.5,.8,fuzz(w*2.2+tick*.5));
 vec3 color=mix(land,water,sea);
 // Fair-weather clouds and the shade below them.
 vec2 q=w*.0125+vec2(tick*.010,0.);
 q+=vec2(fuzz(q*1.7+3.),fuzz(q*1.7+11.))*.55;
 float cl=cloud(q),sh=cloud(q+vec2(.05,.07));
 color*=1.-.24*smoothstep(.55,.72,sh);
 color=mix(color,mix(vec3(.80,.85,.90),vec3(.96,.97,.98),smoothstep(.60,.80,cl)),.86*smoothstep(.575,.76,cl));
 float dist=length((uv-geo.xy)/geo.zw);
 color=mix(color,vec3(.72,.81,.87),smoothstep(55.,215.,dist)*.85);
 finalColor=vec4(color,1.);
}""")
let ring (p:V) r thick col =
    let pos i=let a=tau*float32 i/72.f in p+V(sin a,0.f,cos a)*r
    for i in 0..71 do R.DrawCylinderEx(pos i,pos(i+1),thick,thick,5,col)
let sphere (p:V) r c=R.DrawSphereEx(p,r,7,12,c)
let ray (a:V) (b:V) r c=if V.DistanceSquared(a,b)>0.00001f then R.DrawCylinderEx(a,b,r,r,9,c)
let arc (p:V) a len=p+V(cos a,0.f,sin a)*len
/// Soft smoke and fire: one noisy disc, lit from above, drawn towards the camera.
let private puffTexture=lazy(
    let n=192
    let lattice=Random(9)
    let g=Array.init 4096 (fun _->lattice.NextSingle())
    let at x y=g[((x&&&63)*64+(y&&&63))]
    let noise (x:float32) (y:float32)=
        let i,j=int(floor x),int(floor y)
        let u,v=x-floor x,y-floor y
        let u,v=u*u*(3.f-2.f*u),v*v*(3.f-2.f*v)
        (at i j*(1.f-u)+at (i+1) j*u)*(1.f-v)+(at i (j+1)*(1.f-u)+at (i+1) (j+1)*u)*v
    let thick (x:float32) (y:float32)=
        let r=sqrt(x*x+y*y)
        let f=noise (x*3.f+20.f) (y*3.f+20.f)*0.5f+noise (x*7.f+40.f) (y*7.f+9.f)*0.3f+noise (x*15.f+50.f) (y*15.f+50.f)*0.2f
        sat((1.f-r)*1.9f+(f-0.62f)*1.7f)*sat((1.f-r)*5.f)
    let mutable image=R.GenImageColor(n,n,Color(255,255,255,0))
    for y in 0..n-1 do
        for x in 0..n-1 do
            let u,v=(float32 x+0.5f)/float32 n*2.f-1.f,(float32 y+0.5f)/float32 n*2.f-1.f
            let a=thick u v
            let shade=sat(0.70f+(a-thick (u+0.10f) (v-0.15f))*0.95f-v*0.16f)
            let k=byte(255.f*shade)
            R.ImageDrawPixel(&image,x,y,Color(k,k,k,byte(255.f*a*a*(3.f-2.f*a))))
    let t=R.LoadTextureFromImage image
    R.UnloadImage image
    let mutable t=t
    R.GenTextureMipmaps(&t)
    R.SetTextureFilter(t,TextureFilter.Trilinear)
    t)
let puff (cam:Camera3D) (p:V) (size:float32) (spin:float32) (c:Color)=
    let t=puffTexture.Value
    // Nearer to the eye and smaller by as much, so that the ground does not cut it in half.
    let e=cam.Position-p
    let far=max 0.1f (e.Length())
    let near=min (size*0.62f) (far*0.35f)
    let p=p+e*(near/far)
    let s=Vector2(size*(far-near)/far)
    R.DrawBillboardPro(cam,t,Rectangle(0.f,0.f,float32 t.Width,float32 t.Height),p,V.UnitY,s,s*0.5f,spin,c)
/// Translucent things neither hide each other nor write depth.
let veil f=
    Rlgl.DrawRenderBatchActive()
    Rlgl.DisableDepthMask()
    f()
    Rlgl.DrawRenderBatchActive()
    Rlgl.EnableDepthMask()
let batchesOf (m:Model):Rail3D.Gpu.Batch list=
    [for i in 0..m.MeshCount-1 ->
        let mesh=NativePtr.get m.Meshes i
        {Vao=mesh.VaoId;Vbo=0u;Ebo=0u;Kind=0x1403u;Count=mesh.TriangleCount*3}]
let additive f=
    // The batch has to go out while the depth mask is off, or every flame punches a hole
    // into the flames and the smoke behind it.
    R.BeginBlendMode(BlendMode.Additive)
    Rlgl.DrawRenderBatchActive()
    Rlgl.DisableDepthMask()
    f()
    Rlgl.DrawRenderBatchActive()
    Rlgl.EnableDepthMask()
    R.EndBlendMode()
let orient (v:V) angle=Vector3.Transform(v,Quaternion.CreateFromAxisAngle(V.UnitY,angle*MathF.PI/180.f))
let private originPt (_:Network)=
    let _,_,(x,y),_,_=landmarks[2]
    x,y+0.139

type Strike(net:Network,texture:Texture2D)=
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
    let sunLoc=R.GetShaderLocation(shader,"sun")
    let mutable dusk=0.f
    let mutable casters:(Rail3D.Gpu.Batch*Matrix4x4) list=[]
    let mutable sightlines:struct(Vector4*Vector4)[]=[||]
    // raylib plane indices are uint16, including the far edges.
    let atlas=R.LoadModelFromMesh(R.GenMeshPlane(420.f,420.f,210,210))
    let mapShader=atlasShader()
    let geoLoc=R.GetShaderLocation(mapShader,"geo")
    let tickLoc=R.GetShaderLocation(mapShader,"tick")
    let rng=Random(73)
    let shards=Array.init 560 (fun _->rng.NextSingle()*tau,rng.NextSingle(),rng.NextSingle(),rng.NextSingle())
    do
        attach figure shader
        attach atlas mapShader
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
        let air=if dusk>0.f then Rail3D.Light.dusk else Rail3D.Light.day
        R.SetShaderValue<Vector4>(shader,sunLoc,Vector4(air.Sun,dusk),ShaderUniformDataType.Vec4)
        draw figure p angle scale
        hand
    let cast p angle scale=casters<-(let m=Rail3D.Paint.pose p angle scale in batchesOf figure |> List.map(fun b->b,m))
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
        cast pos (8.f*k) 2.22f
        sightlines<-[||]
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
        R.SetShaderValue<float32>(mapShader,tickLoc,time,ShaderUniformDataType.Float)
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
            let seat i=let a,d=[|0.6f,3.f;2.1f,11.f;3.5f,15.f;4.7f,9.f;5.8f,17.f|][i] in arc ground a d
            // The rubble itself is thrown by the city renderer. These are the sparks among it.
            additive(fun ()->
                for j in 0..159 do
                    let a,k,h,v=shards[j]
                    let age=t-k*0.6f
                    let speed=5.f+15.f*h
                    if age>0.f && age<speed/8.f then
                        let at (s:float32)=arc ground a (k*9.f+(6.f+13.f*v)*s)+V.UnitY*(s*(speed-9.f*s))
                        let fade=1.f-age*8.f/speed
                        ray (at age) (at (max 0.f (age-0.07f))) (0.05f+0.10f*v) (alpha (if j%3=0 then 0xffd27a else 0xff7a24) (0.95f*fade)))
            let flicker j=0.82f+0.18f*sin(time*(17.f+float32(j%7))+float32 j)
            additive(fun ()->
                if wave<1.f then
                    for i=0 to 2 do ring (ground+V.UnitY*(float32 i*0.45f)) (r+float32 i*0.41f) (0.42f-0.22f*wave) (alpha 0xffc256 (0.7f*(1.f-wave)))
                let burn=1.f-ease 0.8f 3.6f t
                // The fires light up the ground around them.
                for i in 0..4 do
                    for n in 0..2 do
                        puff cam (seat i+V.UnitY*0.6f) ((13.f+7.f*float32 n)*(0.8f+0.5f*burn)) (float32(i*70+n*40)) (alpha 0xff5a12 (sat(t*1.4f)*(0.13f+0.10f*burn)*flicker (i*3+n)))
                for i=0 to 139 do
                    let a,k,h,v=shards[i]
                    // Five large fires, and a few small ones between them.
                    let great=i<112
                    let hearth=if great then seat (i%5)+arc V.Zero a (3.1f*k*h) else arc ground a (r*(0.10f+0.66f*h))
                    let size=(if great then (2.3f+2.9f*k)*(1.25f-0.7f*k*h) else 0.8f+0.7f*k)*(0.85f+0.95f*burn)*sat(t*1.4f)
                    for n in 0..2 do
                        let f=(v+time*(0.62f+0.3f*k)+float32 n/3.f)%1.f
                        let q=hearth+V((0.5f-k)*f*0.9f-1.3f*f*f,f*((if great then 3.2f+3.4f*v else 1.3f+1.4f*k)+2.6f*burn),(h-0.5f)*f)
                        let c=if f<0.26f then 0xffb048 elif f<0.60f then 0xff6a1a else 0xb82c0a
                        puff cam q (size*(0.95f-0.62f*f)) (k*360.f+f*70.f) (alpha c (sin(f*MathF.PI)*(if great then 0.25f+0.34f*burn else 0.40f)*flicker i))
                    if i%3=0 then
                        let f=(v*1.7f+time*0.33f)%1.f
                        let q=hearth+V(-3.f*f+sin(f*9.f+a)*0.8f,f*(7.f+9.f*k),cos(f*7.f+a)*0.8f)
                        sphere q (0.055f*(1.f-f)) (alpha 0xffb45a (1.f-f)))
            veil(fun ()->
                // Columns lean with the wind; far puffs first.
                let columns=[|for j in 0..33 do
                                let a,k,h,v=shards[j]
                                let great=j<26
                                let foot=if great then seat (j%5)+arc V.Zero a (2.6f*k) else arc ground a (r*(0.2f+0.6f*k))
                                for n in 0..5 do
                                    let f=(h+t*(0.085f+0.05f*v)+float32 n/6.f)%1.f
                                    let grown=ease 0.15f 1.9f (t-f*1.6f)
                                    if grown>0.f then
                                        let up=(if great then 19.f+7.f*v else 8.f+6.f*v)*f
                                        let q=foot+V(-0.036f*up*up-0.10f*up,0.8f+up,-0.012f*up*up+sin(f*5.f+a)*0.8f)
                                        yield struct(q,(if great then 2.6f+9.f*f*(0.6f+0.6f*v) else 1.6f+4.f*f)*(0.45f+0.55f*grown),k*360.f+f*50.f*(v-0.5f),
                                                     (if f<0.16f then 0x5a3f33 elif j%3=0 then 0x453f3e else 0x5c5553),grown*(if great then 0.78f else 0.45f)*(ease 0.f 0.10f f)*(1.f-f)**1.35f)|]
                for struct(q,size,spin,c,k) in columns |> Array.sortBy(fun struct(q,_,_,_,_)-> -V.DistanceSquared(q,cam.Position)) do
                    puff cam q size spin (alpha c k))
            // Skirts of dust where the blocks go down.
            let skirt=ease 0.35f 1.2f t*(1.f-ease 2.6f 5.4f t)
            if skirt>0.f then
                veil(fun ()->
                    for j in 0..119 do
                        let a,k,h,v=shards[j+100]
                        let q=arc ground a (r*(0.10f+0.80f*sqrt k))+V(-t*0.8f*v,0.5f+(1.0f+2.6f*h)*sat(t*0.45f),0.f)
                        puff cam q ((2.6f+3.8f*v)*(0.5f+0.5f*sat(t*0.5f))) (h*360.f+t*9.f) (alpha (if j%3=0 then 0xb5a897 else 0x978a7b) (skirt*0.46f)))
            // Dust rolling outwards on the ground.
            let roll=ease 0.05f 0.5f t*(1.f-ease 1.6f 4.4f t)
            if roll>0.f then
                veil(fun ()->
                    for j in 0..89 do
                        let a,k,h,v=shards[j]
                        let out=r*(0.82f+0.30f*k)+min 6.f (t*1.8f)
                        puff cam (arc ground a out+V.UnitY*(0.7f+1.7f*h*sat(t*0.7f))) (3.2f+4.6f*v) (h*360.f+t*14.f) (alpha 0xa39482 (roll*0.42f)))
    let attackView time=
        let t=time-impact
        let move=ease 10.f 13.49f time
        let recoil=ease 13.33f 13.83f time
        let endMove=ease 15.5f duration time
        let shake=if t<0.f then 0.f else exp(-1.5f*t)*1.1f
        let center=V(-13.f,13.f+0.7f*sin(time*2.4f)+recoil+endMove*28.f,-8.f)
        let targetEye=V(12.f-32.f*ease 12.2f 18.9f time,28.f+endMove*15.f,53.f-endMove*12.f)
        let startEye=center+V(20.f,12.5f,12.f)
        let eye=blend startEye targetEye move+V(sin(time*83.f),cos(time*122.f),sin(time*61.f))*shake
        let aim=blend (center+V(0.f,8.43f,0.f)) (V(-5.f,12.23f,-2.f)) move
        struct(center,eye,blend aim V.Zero endMove)
    // Buildings between the camera and the subjects of this cut are lowered for all of it.
    let attackLines=lazy(
        [|for i in 0..8 do
            let time=10.1f+float32 i*1.16f
            let struct(center,eye,_)=attackView time
            if i<6 then yield struct(Vector4(eye,2.5f),Vector4(center+V.UnitY*3.f,6.5f))
            if i>2 then yield struct(Vector4(eye,2.5f),Vector4(blend eye (V.UnitY*1.f) 0.86f,6.f))|])
    let attack terrain =
        let t=time-impact
        let angle=52.f
        let struct(center,eye,look)=attackView time
        let blast=ease 13.14f 13.46f time*(1.f-ease 15.4f 15.96f time)
        camera eye look 44.f
        cast center angle 2.15f
        sightlines<-attackLines.Value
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
                    if t>=0.f && blast>0.01f then
                        // A ball of fire is many billows, brightest where they overlap.
                        for i=0 to 21 do
                            let a,k,h,u=shards[i*5]
                            let f=(time*0.9f+u)%1.f
                            let r=(1.f+3.6f*blast)*(0.25f+0.85f*f)
                            let q=hit+V(cos(a*3.f)*r,(0.15f+h*1.1f)*r,sin(a*3.f)*r)
                            puff cam q ((3.2f+3.4f*k)*(0.55f+0.45f*blast)*(0.7f+0.6f*f)) (a*57.f+time*40.f) (alpha (if i%3=0 then 0xffd070 elif i%3=1 then 0xff9a2c else 0xff6a18) (blast*0.75f*sin(f*MathF.PI))))
        R.EndMode3D()
        if charge>0.f then flare palm (38.f+83.f*charge) (charge*0.77f)
        if t>=0.f && t<2.71f then flare hit 210.f (blast*0.83f)
    member _.Casters=casters
    member _.Lines=sightlines
    member _.DuelBody(camera:Camera3D,p,angle,scale,glow)=
        cam<-camera
        dusk<-1.f
        let hand=guardian p angle scale glow
        dusk<-0.f
        hand
    member _.DuelBlast(camera:Camera3D,t:float32)=cam<-camera;time<-impact+t;aftermath t
    member _.Atlas(geo:Vector4)=
        R.SetShaderValue<Vector4>(mapShader,geoLoc,geo,ShaderUniformDataType.Vec4)
        R.SetShaderValue<float32>(mapShader,tickLoc,float32(R.GetTime()%600.),ShaderUniformDataType.Float)
        Rlgl.DisableBackfaceCulling()
        draw atlas V.Zero 0.f 1.f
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
        // Only the strike itself blinds: up within a frame, gone after five.
        let blind=if time<impact then sat(1.f-(impact-time)*28.f) else exp(-13.f*(time-impact))
        let light=max (blind*0.86f) (0.30f*max (pulse 4.16667f 0.10f) (pulse 10.f 0.10f))
        if light>0.004f then R.DrawRectangle(0,0,R.GetScreenWidth(),R.GetScreenHeight(),alpha 0xffedb5 light)
    interface IDisposable with
        member _.Dispose()=
            R.UnloadModel figure
            R.UnloadModel atlas
            R.UnloadShader mapShader
            R.UnloadShader shader