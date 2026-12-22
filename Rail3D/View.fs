module Rail3D.View

open System
open System.IO
open Microsoft.FSharp.NativeInterop
open System.Numerics
open System.Runtime.InteropServices
open System.Collections.Generic
open System.Diagnostics
open Raylib_cs
open Rail3D.Transit
open Rail3D.Atlas
open Rail3D.Scene
open Rail3D.Journey
open Rail3D.Spectacle

[<DllImport("opengl32.dll")>]
extern void glFinish()

let ink=rgb 0x172f42
let cream=rgb 0xfffbee
let muted=rgb 0x496575
let teal=rgb 0x008575
let orange=rgb 0xe75020
let gold=rgb 0xffcb48
let theme=[|rgb 0xea6026;rgb 0x067687;rgb 0x308448;rgb 0x167aca;rgb 0x7754b2;muted|]
let music=[|"白樺の朝";"みちのく小唄";"光の環状線";"雲の上の駅";"夕暮れの小径";"瀬戸のさざ波";"清流を越えて";"火の国囃子";"珊瑚の休日"|]
let rect (x:float32) (y:float32) w h=Rectangle(x,y,float32 w,float32 h)
let v2 a b=Vector2(float32 a,float32 b)
let clip maxChars (s:string)=if s.Length>maxChars then s[..maxChars-2]+"…" else s
let textLabel (net:Network) i =
    let p=net.Places[i]
    let city=net.Towns[p.Town]
    city.Pref+" "+city.Name

type Hud()=
    let chars=Glyphs.manifest() |> Array.except [0x3000]
    let font=R.LoadFontEx("maps/rounded.ttf",36,chars,chars.Length)
    // Raylib drops missing glyphs. Rasterize only the missing Japanese characters
    // with the OS font into a single texture, never copying the system font to disk.
    let missing=chars |> Array.filter(fun cp->
        let glyph=R.GetGlyphInfo(font,cp)
        glyph.Value<>cp || (glyph.AdvanceX=0 && glyph.Image.Width=0))
    let fallback=Dictionary<char,int>()
    let extra=
        let rows=max 1 ((missing.Length+31)/32)
        use bitmap=new Drawing.Bitmap(1280,40*rows)
        use graphics=Drawing.Graphics.FromImage bitmap
        graphics.TextRenderingHint<-Drawing.Text.TextRenderingHint.AntiAliasGridFit
        use face=new Drawing.Font("Meiryo",27.f,Drawing.FontStyle.Bold,Drawing.GraphicsUnit.Pixel)
        use layout=new Drawing.StringFormat(Alignment=Drawing.StringAlignment.Center,LineAlignment=Drawing.StringAlignment.Center)
        for i,cp in Array.indexed missing do
            if cp>65535 then failwithf "Unsupported supplementary character %X" cp
            fallback.Add(char cp,i)
            let bounds=Drawing.RectangleF(float32(i%32*40),float32(i/32*40),40.f,40.f)
            graphics.DrawString(string(char cp),face,Drawing.Brushes.White,bounds,layout)
        use bytes=new MemoryStream()
        bitmap.Save(bytes,Drawing.Imaging.ImageFormat.Png)
        let image=R.LoadImageFromMemory(".png",bytes.ToArray())
        let texture=R.LoadTextureFromImage image
        R.UnloadImage image
        R.SetTextureFilter(texture,TextureFilter.Bilinear)
        printfn "Font: %d primary + %d system + ideographic space" (chars.Length-missing.Length) missing.Length
        texture
    let layoutText draw (s:string) x y (size:float32) color=
        let mutable start=0
        let mutable cursor=x
        let flush stop=
            if start<stop then
                let run=if start=0 && stop=s.Length then s else s[start..stop-1]
                if draw then R.DrawTextEx(font,run,Vector2(cursor,y),size,1.f,color)
                if not draw || stop<s.Length then cursor<-cursor+R.MeasureTextEx(font,run,size,1.f).X+1.f
        for i=0 to s.Length-1 do
            let c=s[i]
            if c='　' || fallback.ContainsKey c then
                flush i
                if draw && c<>'　' then
                    let j=fallback[c]
                    R.DrawTexturePro(extra,rect (float32(j%32*40)) (float32(j/32*40)) 40 40,Rectangle(cursor,y,size,size),Vector2.Zero,0.f,color)
                cursor<-cursor+size+1.f
                start<-i+1
        flush s.Length
        max 0.f (cursor-x-1.f)
    let mutable intent:string option=None
    let sprites=Dictionary<string,Texture2D>()
    let mutable action:unit->unit=ignore
    let mutable accept=true
    let mutable hover=false
    let mutable clicked=false
    let mutable mouse=Vector2.Zero
    do R.SetTextureFilter(font.Texture,TextureFilter.Bilinear)
    let mutable tap:Vector2 option=None
    member _.TestButton name=intent<-Some name
    member _.TestClick(x,y)=tap<-Some(Vector2(x,y))
    member _.Begin()=
        action<-ignore
        accept<-true
        hover<-false
        mouse<-R.GetMousePosition()
        clicked<-R.IsMouseButtonReleased(MouseButton.Left)
        match tap with
        | Some pos->mouse<-pos;clicked<-true;tap<-None
        | None->()
    member _.Accept b=accept<-b
    member _.Hot=hover
    member _.Finish()=
        R.SetMouseCursor(if hover then MouseCursor.PointingHand else MouseCursor.Default)
        if intent.IsSome then failwithf "Button unavailable: %A" intent
        action()
    member _.Panel(x,y,w,h,col,r)=
        R.DrawRectangleRounded(rect x y w h,r,7,col)
    member this.Card(x,y,w,h)=
        this.Panel(x,y+4.f,w,h,Color(10,38,48,80),0.39f)
        this.Panel(x,y,w,h,cream,0.39f)
    member _.Text(s:string,x:float32,y:float32,size:float32,col:Color)=
        layoutText true s x y size col |> ignore
    member _.Measure(s:string,size)=layoutText false s 0.f 0.f size white
    member this.Fit(s:string,size,width)=
        if this.Measure(s,size)<=width then s else
        let mutable n=s.Length-1
        while n>0 && this.Measure(s.Substring(0,n)+"…",size)>width do n<-n-1
        s.Substring(0,n)+"…"
    member this.Center(s,x,y,size,col)=this.Text(s,x-this.Measure(s,size)*0.5f,y-size*0.5f,size,col)
    member _.Hit(x,y,w,h,callback)=
        let hot=accept && R.CheckCollisionPointRec(mouse,rect x y w h)
        if hot then
            hover<-true
            if clicked then action<-callback
        hot
    member this.Button(s,x,y,w,h,color,fg,f)=
        let hot=this.Hit(x,y,w,h,f)
        if accept && intent=Some s then intent<-None;action<-f
        this.Panel(x,y+3.f,w,h,Color(18,36,52,80),0.7f)
        this.Panel(x,y,w,h,(if hot then shade color 0.89f else color),0.7f)
        let size=min (float32 h*0.49f) (min 24.f (22.f*(float32 w-12.f)/max 1.f (this.Measure(s,22.f))))
        this.Center(s,x+float32 w*0.5f,y+float32 h*0.49f,size,fg)
    member private _.Texture(name)=
        if not(sprites.ContainsKey name) then
            let tex=R.LoadTexture("maps/"+name+".png")
            R.SetTextureFilter(tex,TextureFilter.Bilinear)
            sprites[name]<-tex
        sprites[name]
    member this.ImageFit(name,x,y,w:int,h:int)=
        let t=this.Texture name
        let scale=min (float32 w/float32 t.Width) (float32 h/float32 t.Height)
        let tw,th=int(float32 t.Width*scale),int(float32 t.Height*scale)
        this.Image(name,x+float32(w-tw)/2.f,y+float32(h-th)/2.f,tw,th)
    member this.Image(name,x,y,w,h)=
        let t=this.Texture name
        R.DrawTexturePro(t,rect 0.f 0.f t.Width t.Height,rect x y w h,Vector2.Zero,0.f,white)
    member this.Marker(name,point:Vector2,col,callback)=
        let s=clip 12 name
        let w=int(this.Measure(s,17.f))+22
        let x=point.X-float32 w*0.5f
        let y=point.Y-42.f
        let hot=this.Hit(x,y,w,42,callback)
        R.DrawLineEx(point,point-Vector2(0.f,19.f),3.f,col)
        R.DrawCircleV(point,6.f,white)
        R.DrawCircleV(point,4.f,col)
        this.Panel(x,y+2.f,w,27,Color(17,27,44,110),0.6f)
        this.Panel(x,y,w,27,(if hot then gold else col),0.6f)
        this.Center(s,point.X,y+13.f,17.f,(if hot then ink else white))
    interface IDisposable with
        member _.Dispose()=
            R.UnloadFont font
            R.UnloadTexture extra
            for t in sprites.Values do R.UnloadTexture t

type View(net:Network,trip:Trip,archive:Archive)=
    let cache=new Cache(archive)
    let models=fleet "maps/fleet.mesh"
    let strike=new Strike(net)
    let fourth=new Fourth.System4(strike)
    let duel=Duel.Encounter(strike,fourth)
    // Slice both halves from the actual forum model in its street coordinate system.
    let slide=R.LoadShaderFromMemory("""#version 330
in vec3 vertexPosition;
in vec4 vertexColor;
uniform mat4 mvp;
uniform float side;
out vec4 shade;
out float edge;
void main(){
  edge=side*dot(vertexPosition.xz,vec2(.87165,-.49013));
  shade=vertexColor;
  gl_Position=mvp*vec4(vertexPosition,1.);
}""","""#version 330
in vec4 shade;
in float edge;
out vec4 finalColor;
void main(){if(edge<0.)discard;finalColor=shade;}""")
    let sideLoc=R.GetShaderLocation(slide,"side")
    let mutable ruins:(float*float)[]=[||]
    let shader=R.LoadShaderFromMemory("""#version 330
in vec3 vertexPosition;
in vec2 vertexTexCoord;
in vec4 vertexColor;
uniform mat4 mvp;
uniform vec3 focus;
uniform vec4 blast;
out vec4 tint;
out vec3 point;
out vec3 scorch;
flat out vec4 aperture;
flat out float code;
out float haze;
void main() {
  vec3 p=vertexPosition;
  // Project the subject through the same model transform as this tile.
  // Only nearer building fragments in the sight line may be cut away.
  vec4 subject=mvp*vec4(focus.x,focus.y<.1?2.:.72,focus.z,1.);
  aperture=vec4(subject.xy/max(.001,subject.w),subject.w,vertexTexCoord.x>-1000.?1.:0.);
  tint=vec4(vertexColor.rgb,1.);
  code=round(vertexColor.a*255.);
  point=vertexPosition;
  scorch=vec3(vertexPosition.xz-blast.xy,blast.w>0.?blast.z:-1.);
  if(blast.w>0. && vertexTexCoord.x>-1000.){
    float rng=fract(sin(dot(vertexTexCoord,vec2(53.21,84.94)))*4985.3);
    vec2 delta=vertexTexCoord-blast.xy;
    float dist=length(delta);
    float dt=blast.z-dist*.043;
    float collapse=smoothstep(0.,.56+rng*.54,dt);
    float f=collapse*(1.-smoothstep(blast.w-3.,blast.w,dist));
    float b=sin(collapse*3.14159)*f*1.47;
    p.xz+=delta/(dist+.01)*((rng+.3)*p.y*b+f*.52);
    p.y=p.y*(1.-f*(.93-rng*.085))+b*(.5+rng*4.3);
    tint.rgb=mix(tint.rgb,vec3(.20,.155,.16)*(.8+rng*.9),f)+vec3(1.2,.41,.02)*b;
  }
  gl_Position=mvp*vec4(p,1.0);
  haze=smoothstep(43.,127.,gl_Position.w);
}""","""#version 330
in vec4 tint;
in vec3 point;
in vec3 scorch;
flat in vec4 aperture;
uniform vec2 viewport;
flat in float code;
in float haze;
uniform float seconds;
uniform vec3 hatch;
out vec4 finalColor;
float hash(vec2 p){return fract(sin(dot(p,vec2(41.23,123.78)))*7791.32);}
float noise(vec2 p){
 vec2 i=floor(p), q=fract(p);
 q=q*q*(3.-2.*q);
 return mix(mix(hash(i),hash(i+vec2(1,0)),q.x),mix(hash(i+vec2(0,1)),hash(i+vec2(1)),q.x),q.y);
}
float fbm(vec2 p){
 float n=0.,a=.53;
 for(int i=0;i<4;i++){n+=noise(p)*a;p=mat2(1.6,1.23,-1.23,1.6)*p+4.72;a*=.5;}
 return n;
}
void main(){
 if(aperture.w>.5 && 1./gl_FragCoord.w<aperture.z+1.25){
    vec2 offset=(gl_FragCoord.xy-(aperture.xy*.5+.5)*viewport)/viewport.y;
    float edge=length(offset*vec2(.78,1.));
    if(edge<.096 && smoothstep(.058,.096,edge)<hash(floor(gl_FragCoord.xy))) discard;
 }
 if(hatch.z>0. && distance(point.xz,hatch.xy)<8.53) discard;
 vec3 C=tint.rgb;
 float grit=hash(floor(point.xz*31.));
 if(code==199.){
    float w=sin(dot(point.xz,vec2(1.9,8.9))+seconds*1.54+sin(point.x*2.14-seconds));
    float tw=sin(dot(point.xz,vec2(-3.,10.3))-seconds+cos(point.x*3.14));
    float ripple=noise(point.xz*vec2(.83,3.1)+seconds*vec2(.21,-.31));
    float swell=noise(point.zx*.48+seconds*.12);
    C+=vec3(.13,.16,.17)*(.25+.26*w+.14*tw+.31*ripple+.36*swell)+vec3(.41,.39,.34)*smoothstep(2.1,2.85,tw+w+ripple);
 }else if(code==197.){
    C+=.029*(grit-.5)+.086*(noise(point.xz*.35)-.5)+vec3(.1,.024,-.03)*(noise(point.zx*.09)-.5);
 }else if(code==196.) C+=.039*(grit-.5);
 else if(code>=210. && code<=217.){
    vec3 normal=normalize(cross(dFdx(point),dFdy(point)));
    float x=abs(dot(normal.xz,point.zx*vec2(-1.,1.)));
    bool house=code>=216.;
    vec2 panel=vec2(x*(house?2.9:2.72),point.y*(house?2.53:2.1));
    vec2 st=fract(panel);
    float cell=hash(floor(panel));
    float border=code==211.? .044 : (house?.17:.119);
    float glass=step(border,st.x)*step(st.x,1.-border)*step(.31,st.y)*step(st.y,.83);
    if(code==212.) glass=step(.043,st.x)*step(st.x,.957)*step(.107,st.y)*step(st.y,.91);
    vec3 window=mix(vec3(.16,.274,.33),vec3(.52,.68,.76),st.y*.62+cell*.45);
    if(cell>.964) window=vec3(.91,.717,.445);
    if(house && st.x>.465 && st.x<.51)window*=.42;
    if(st.y>.77) window*=.65;
    if(st.y<.11)C*=.85;
    C=mix(C,window,glass);
    C*=.81+.19*smoothstep(.0,1.2,point.y);
 }else if(code==202.) {
    C*=.965+.055*cos(point.x*27.)+.033*cos(point.z*41.);
 }else if(code==203.){
    C*=.947+.051*grit+.021*mod(floor(point.x*1.5)+floor(point.z*1.5),2.);
 }else if(code==209. && fract((abs(point.x)+abs(point.z))*6.)<.51)C=mix(C,vec3(1.),.47);
 if(scorch.z>=0.) {
    float r=length(scorch.xy);
    float d=scorch.z-.043*r;
    float weight=(1.-smoothstep(25.,33.,r))*smoothstep(0.,.57,d);
    vec2 v=scorch.xy;
    float n=fbm(v*.63+fbm(v*.28));
    float heat=(1.-smoothstep(.008,.051,abs(n-.48)))*(1.-smoothstep(.25,5.,d));
    vec3 burnt=vec3(.184,.126,.141)*(.35+grit*.46+n)+vec3(1.,.27,.01)*heat;
    C=mix(C,burnt,weight*.84);
    C+=vec3(1.,.35,.041)*(1.-smoothstep(.08,.84,abs(d)))*(1.-smoothstep(28.,36.,r));
 }
 C=mix(C,vec3(.745,.819,.84),haze*.88);
 finalColor=vec4(C,1.);
}""")
    let hatchLoc=R.GetShaderLocation(shader,"hatch")
    let secondsLoc=R.GetShaderLocation(shader,"seconds")
    let blastLoc=R.GetShaderLocation(shader,"blast")
    let viewportLoc=R.GetShaderLocation(shader,"viewport")
    let focusLoc=R.GetShaderLocation(shader,"focus")
    let mutable yaw=0.32f
    let mutable pitch=0.86f
    let mutable zoom=37.f
    let mutable pan=V.Zero
    let mutable following=false
    let mutable sight = -1
    let mutable cam=Camera3D()
    let mutable origin=0,0
    let mutable tris,buildings,roads,water=0,0,0,0
    let mutable previous = -1
    let mutable near=[||]
    let mutable tileCount=0
    member _.Strike=strike
    member _.Fourth=fourth
    member _.Duel=duel
    member _.SetRuins points=ruins<-points
    member _.Numbers=tris,buildings,roads,water,tileCount
    member _.Timings=cache.Timings
    member _.Uploads=cache.Uploads
    member _.Angle=yaw
    member _.Following=following
    member _.Sight=sight
    member _.Follow()=
        following<-not following
        pan<-V.Zero
        sight<- -1
        zoom<-if following then 16.5f else 37.f
        pitch<-if following then 0.49f else 0.86f
    member _.Visit(i)=
        let _,idx,xy,_,_=landmarks[i]
        let stop=net.Near(xy,4200.) |> Array.find(fun k->net.Places[k].Kind<2)
        trip.Position(stop)
        previous<- -1
        following<-false
        sight<-i
        let px,pz=trip.XY
        pan<-V(float32(fst xy-px)*64.f,(if idx=9 then 15.5f elif idx=10 then 7.2f elif idx=12 then 1.7f else 3.f),float32(snd xy-pz)*64.f)
        yaw<-if idx=12 then 0.74f else 0.46f
        pitch<-if idx=12 then 0.86f elif idx=11 then 0.39f else 0.47f
        zoom<-if idx=9 then 65.f elif idx=10 then 33.f elif idx=8 then 25.f elif idx=11 then 22.f elif idx=12 then 23.f else 21.f
    member _.Zoom=zoom
    member _.Rotate f=yaw<-yaw+f
    member _.Scale f=zoom<-Math.Clamp(zoom*f,10.f,70.f)
    member _.Home()=following<-false;sight<- -1;pan<-V.Zero;yaw<-0.32f;zoom<-37.f;pitch<-0.86f
    member _.Input()=
        let delta=R.GetMouseDelta()
        if CBool.op_Implicit(R.IsMouseButtonDown MouseButton.Right) then
            following<-false
            yaw<-yaw-delta.X*0.006f
            pitch<-Math.Clamp(pitch+delta.Y*0.005f,0.32f,1.44f)
        let held k:bool=CBool.op_Implicit(R.IsKeyDown k)
        let axis pos neg=(if held pos then 1.f else 0.f)-(if held neg then 1.f else 0.f)
        let dt=min 0.1f (R.GetFrameTime())
        let turn=axis KeyboardKey.Right KeyboardKey.Left
        if turn<>0.f then following<-false;yaw<-yaw+turn*dt*1.85f
        let keys=Vector2(axis KeyboardKey.A KeyboardKey.D,axis KeyboardKey.W KeyboardKey.S)*dt*450.f
        let drag=CBool.op_Implicit(R.IsMouseButtonDown MouseButton.Middle) || (held KeyboardKey.LeftShift && CBool.op_Implicit(R.IsMouseButtonDown MouseButton.Left))
        if drag || keys<>Vector2.Zero then
            let delta=if drag then delta else keys
            following<-false
            let x,y=cos yaw,sin yaw
            pan<-pan-V(x*delta.X+y*delta.Y,0.f,x*delta.Y-y*delta.X)*zoom*0.0013f
        zoom<-Math.Clamp(zoom*exp(-0.15f*R.GetMouseWheelMove()),10.f,70.f)
    member _.Nearby=near
    member private _.City(origin:int*int,center:V,p:V,z:float32,radius:int,blocking:bool,cut:bool,shock:float32)=
        let tiles=cache.Pump(origin,radius,blocking)
        tileCount<-tiles.Length
        Rlgl.DisableBackfaceCulling()
        tris<-0;buildings<-0;roads<-0;water<-0
        R.SetShaderValue<float32>(shader,secondsLoc,(if strike.Active then strike.Age else float32(R.GetTime())),ShaderUniformDataType.Float)
        R.SetShaderValue<Vector2>(shader,viewportLoc,v2 (R.GetRenderWidth()) (R.GetRenderHeight()),ShaderUniformDataType.Vec2)
        let scars=ruins |> Array.map (local origin)
        for (u,v),t in tiles do
            let off=V(float32(u-fst origin)*unit,0.f,float32(v-snd origin)*unit)
            let tileCenter=off+V(32.f,0.f,32.f)
            if V.Distance(tileCenter,center)<z*1.35f+46.f then
                t.Model |> Option.iter(fun m->
                    attach m shader
                    let spot=p-off
                    let focus=if sight>=0 && cut then center-off else V(spot.X,(if cut then 1.f else 0.f),spot.Z)
                    let hatch=if fourth.Active && fourth.Opening>0.f then V(spot.X,spot.Z,1.f) else V.Zero
                    R.SetShaderValue<V>(shader,hatchLoc,hatch,ShaderUniformDataType.Vec3)
                    let mutable blast=Vector4.Zero
                    if shock>=0.f then blast<-Vector4(spot.X,spot.Z,shock,33.f)
                    elif cut then
                        for ruin in scars do
                            if V.Distance(ruin,tileCenter)<80.f then
                                let q=ruin-off
                                blast<-Vector4(q.X,q.Z,10.f,33.f)
                    R.SetShaderValue<Vector4>(shader,blastLoc,blast,ShaderUniformDataType.Vec4)
                    R.SetShaderValue<V>(shader,focusLoc,focus,ShaderUniformDataType.Vec3)
                    draw m (if cut then off else off-p) 0.f 1.f)
                tris<-tris+t.Triangles;buildings<-buildings+t.Buildings;roads<-roads+t.Roads;water<-water+t.Water
        Rlgl.DrawRenderBatchActive()
        for _,id,xy,scale,angle in landmarks do
            let position=local origin xy
            let distance=V.Distance(position,p)
            let fallen=if shock>0.f && distance<33.f then ease 0.f 0.8f (shock-distance*0.043f) elif cut && Array.exists(fun q->V.Distance(position,q)<33.f) scars then 1.f else 0.f
            if V.Distance(center,position)<105.f && fallen<1.f then
                let basePos=if cut then position else position-p
                if id=12 && fourth.Active && fourth.Opening>0.f then
                    let original=(NativePtr.read models[id].Materials).Shader
                    attach models[id] slide
                    for s in [-1.f;1.f] do
                        R.SetShaderValue<float32>(slide,sideLoc,s,ShaderUniformDataType.Float)
                        draw models[id] (basePos+orient V.UnitX 29.35f*(s*fourth.Opening*8.78f)) angle scale
                    attach models[id] original
                else draw models[id] basePos angle (scale*(1.f-fallen))
        Rlgl.EnableBackfaceCulling()
    member _.WarmStrike()=
        if fourth.Active || duel.Active then fourth.Warm()
        let a,b=if duel.Active then duel.Target elif fourth.Active then Fourth.origin else strike.Source
        let timeout=Stopwatch.StartNew()
        let mutable n=0
        while n<9 && timeout.ElapsedMilliseconds<1250L do
            n<-cache.Pump((int a,int b),1,false).Length
            if n<9 then System.Threading.Thread.Sleep 2
    member this.Render(blocking)=
        cache.ResetStats()
        if duel.Active then
            duel.Draw(fun shock->
                let xy=duel.Target
                let tile=int(fst xy),int(snd xy)
                let p=local tile xy
                strike.Horizon(xy,V.Zero)
                this.City(tile,p,p,76.f,2,blocking,false,shock))
        elif fourth.Active then
            fourth.Draw(fun ()->
                let xy=Fourth.origin
                let tile=int(fst xy),int(snd xy)
                let p=local tile xy
                this.City(tile,p,p,72.f,2,blocking,false,-1.f))
        elif strike.Active then
            if strike.Age>=4.16667f && strike.Age<10.f then
                let a,b=strike.Target
                cache.Pump((int a,int b),2,false) |> ignore
            strike.Render(fun (a,b) shock->
                let tile=int a,int b
                let p=local tile (a,b)
                strike.Horizon((a,b),V.Zero)
                this.City(tile,p,p,76.f,2,blocking,false,shock))
        elif trip.Active && express trip.Path[trip.Index].Track then
            let leg=trip.Path[trip.Index]
            fourth.Ride(net.Places[leg.Src].XY,net.Places[leg.Dest].XY,float32 trip.Progress)
        else this.Travel(blocking)
    member private this.Travel(blocking)=
        if previous<>trip.Here then
            previous<-trip.Here
            near<-net.Near(net.Places[previous].XY,1250.)
            if sight<0 then pan<-V.Zero
        if trip.Active && sight>=0 then this.Home()
        if following then
            let desired= -MathF.PI/2.f+trip.Heading*MathF.PI/180.f
            yaw<-yaw+atan2 (sin(desired-yaw)) (cos(desired-yaw))*(1.f-exp(-6.45f*min 0.1f (R.GetFrameTime())))
        let px,py=trip.XY
        let x,z=int(px+float pan.X/64.),int(py+float pan.Z/64.)
        origin<-x,z
        let p=local origin trip.XY
        let eye=V(sin yaw*cos pitch,sin pitch,cos yaw*cos pitch)
        let center=p+pan+(if following then V.UnitY*1.18f-eye*1.67f else V.Zero)
        cam<-Camera3D(center+eye*zoom,center,V.UnitY,44.f,CameraProjection.Perspective)
        R.ClearBackground(rgb 0x57c7d6)
        if pitch<0.78f then R.DrawRectangleGradientV(0,0,R.GetScreenWidth(),R.GetScreenHeight()/2,rgb 0x61b1e2,rgb 0xf2faf1)
        R.BeginMode3D(cam)
        if pitch<0.78f || zoom>49.f then strike.Horizon(trip.XY,p)
        this.City(origin,center,p,zoom,(if zoom>46.f || pitch<0.61f then 2 else 1),blocking,true,-1.f)
        Rlgl.DisableBackfaceCulling()
        // Approaches to the new lines are visible from either endpoint.
        for e in net.Works do
            let a,b=local origin e.Curve[0],local origin e.Curve[1]
            let fromPoint,toPoint=if V.DistanceSquared(a,p)<V.DistanceSquared(b,p) then a,b else b,a
            if V.DistanceSquared(fromPoint,p)<6400.f then
                let dir=V.Normalize(toPoint-fromPoint)
                let across=V(dir.Z,0.f,-dir.X)
                let far=fromPoint+dir*(min 75.f (V.Distance(a,b)))
                for s in [-1.f;1.f] do
                    let v=across*0.28f*s+V.UnitY*0.24f
                    ray (fromPoint+v) (far+v) 0.064f (rgb 0xfac95c)
                for k in 0..min 82 (int(V.Distance(fromPoint,far)/0.89f)) do
                    let q=fromPoint+dir*(float32 k*0.89f)+V.UnitY*0.17f
                    ray (q-across*0.45f) (q+across*0.45f) 0.064f (rgb 0x353447)
        // Streets and tracks follow the ground, with a cutaway at the active stop.
        Rlgl.DrawRenderBatchActive()
        if trip.Ready then
            for ix in trip.Index..min (trip.Index+18) (trip.Path.Length-1) do
                let e=trip.Path[ix].Track
                let path=e.Curve
                for i in 1..path.Length-1 do
                    let a,b=local origin path[i-1],local origin path[i]
                    if V.Distance(a,p)<100.f || V.Distance(b,p)<100.f then
                        let v=b-a
                        if v.LengthSquared()>0.000001f then
                            let n=V.Normalize(V(v.Z,0.f,-v.X))*zoom*0.0043f
                            let up=V.UnitY*0.17f
                            R.DrawTriangle3D(a-n+up,a+n+up,b+n+up,orange)
                            R.DrawTriangle3D(b+n+up,b-n+up,a-n+up,orange)
                            let m=n*0.53f
                            let d=up+V.UnitY*0.02f
                            R.DrawTriangle3D(a-m+d,a+m+d,b+m+d,gold)
                            R.DrawTriangle3D(b+m+d,b-m+d,a-m+d,gold)
        Rlgl.DrawRenderBatchActive()
        let scale=Math.Clamp(zoom*(if trip.Model=1 then 0.033f else 0.036f),0.4f,0.83f)
        let shadow=orient V.UnitX trip.Heading*scale*(if trip.Model=1 then 1.95f else 1.47f)
        let basePos=p+V(-0.19f,0.214f,0.23f)
        if sight>=0 then ()
        elif trip.Model<2 then R.DrawCapsule(basePos-shadow,basePos+shadow,0.57f*scale,12,6,Color(19,34,49,104))
        else R.DrawCylinder(basePos,0.82f*scale,0.82f*scale,0.04f,32,Color(44,64,66,120))
        Rlgl.DrawRenderBatchActive()
        Rlgl.EnableBackfaceCulling()
        if sight<0 then draw models[trip.Model] (p+V.UnitY*0.27f) trip.Heading scale
        R.EndMode3D()
    member _.Labels(hud:Hud,choose:int->unit)=
        let w,h=float32(R.GetScreenWidth()),float32(R.GetScreenHeight())
        if zoom>40.f then
            let pos=R.GetWorldToScreen(local origin trip.XY+V.UnitY*1.8f,cam)
            R.DrawCircleV(pos,8.f,white)
            R.DrawCircleV(pos,5.f,orange)
        let labels=ResizeArray<Vector2>()
        let place i col =
            let screen=R.GetWorldToScreen(local origin net.Places[i].XY+V.UnitY*0.5f,cam)
            if screen.X>120.f && screen.X<w-188.f && screen.Y>(if screen.X<485.f then 207.f else 135.f) && screen.Y<h-182.f &&
               (abs(screen.X-w*0.5f)>80.f || abs(screen.Y-h*0.5f)>72.f) &&
               not(labels |> Seq.exists(fun v -> abs(screen.X-v.X)<224.f && abs(screen.Y-v.Y)<54.f)) then
                labels.Add screen
                hud.Marker(net.Places[i].Name,screen,col,fun ()->choose i)
        if trip.Ready then
            for i in trip.Index..min (trip.Index+4) (trip.Path.Length-1) do
                place trip.Path[i].Dest (if i=trip.Index then orange else ink)
        for i in near do
            if labels.Count<7 && i<>trip.Here then
                let k=net.Places[i].Kind
                place i (if k=0 then teal elif k=1 then ink else rgb 0x408349)
    interface IDisposable with
        member _.Dispose()=
            (fourth:>IDisposable).Dispose()
            R.UnloadShader slide
            (strike:>IDisposable).Dispose()
            (cache:>IDisposable).Dispose()
            for m in models do R.UnloadModel m
            R.UnloadShader shader