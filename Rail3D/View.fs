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
open Rail3D.Paint
open Rail3D.Traffic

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
    let font=
        let mutable f=R.LoadFontEx("maps/rounded.ttf",36,chars,chars.Length)
        if f.Texture.Format=PixelFormat.UncompressedGrayAlpha then
            let image=R.LoadImageFromTexture f.Texture
            let p=NativeInterop.NativePtr.ofVoidPtr<byte> image.Data
            let id=Rail3D.Gpu.letterTexture image.Width image.Height (Array.Parallel.init (image.Width*image.Height) (fun i->NativeInterop.NativePtr.get p (2*i+1)))
            R.UnloadImage image
            R.UnloadTexture f.Texture
            f.Texture.Id<-id
            f.Texture.Format<-PixelFormat.UncompressedGrayscale
        f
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
    let seen=Dictionary<string,float>()
    let mutable swept=0.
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
    /// Corners are a share of the shorter side, but never rounder than a card.
    member _.Panel(x,y,w,h,col,r:float32)=
        let short=float32(min w h)
        R.DrawRectangleRounded(rect x y w h,min r (56.f/max 1.f short),9,col)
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
        // A cream button on a cream card keeps an outline.
        if color=cream then this.Panel(x-1.5f,y-1.5f,w+3,h+3,Color(20,48,66,56),0.7f)
        this.Panel(x,y,w,h,(if hot then shade color 0.89f else color),0.7f)
        let size=min (float32 h*0.49f) (min 24.f (22.f*(float32 w-12.f)/max 1.f (this.Measure(s,22.f))))
        this.Center(s,x+float32 w*0.5f,y+float32 h*0.49f,size,fg)
    member private _.Texture(name)=
        // Large pictures that have not been on the screen for a minute give their memory back.
        let now=R.GetTime()
        seen[name]<-now
        if now-swept>5. then
            swept<-now
            for old in sprites.Keys |> Seq.toArray do
                let t=sprites[old]
                if t.Width*t.Height>400000 && now-seen[old]>60. then
                    R.UnloadTexture t
                    sprites.Remove old |> ignore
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
    let painter=
        let wires=Rail3D.Lines.Wires net
        electric<-fun tile p->wires.Electric tile p
        new Painter(archive)
    let models,groves=
        let parts=fleet "maps/fleet.mesh" (fun index d->if index=1 then Craft.underframe d)
        parts |> Array.map(fun struct(m,_)->m),
        parts |> Array.map(fun struct(_,trees)->
            // Leafy street trees; the model is in metres.
            trees |> Array.mapi(fun i struct(p,r)->
                let k=float32((i*37)%23)/23.f
                Rail3D.Gpu.Spot(V(p.X,0.f,p.Z),r*(1.9f+0.5f*k),k*6.f,k,Rail3D.Flora.dim (rgb 0x3f4a2b) (0.86f+0.3f*k)))
            |> Rail3D.Gpu.crowd painter.Stock.Woods[1].Near)
    do
        models[6]<-Heritage.matsue()
        models[7]<-Heritage.osaka()
        models[8]<-Heritage.hall()
        models[9]<-Heritage.tokyo()
        models[10]<-Heritage.kyoto()
    let station=lazy(Heritage.marunouchi())
    let ferry=lazy(Craft.ferry())
    let spans=Rail3D.Spans.Fleet()
    let airliner=lazy(Craft.airliner())
    let monorail=lazy(Craft.monorail())
    /// The cars of a train: four alike, or in Okinawa two that stand back to back.
    let beamway()=snd trip.XY>float southernmost
    let cars()=if beamway() then 2 else 4
    let coach car=if beamway() then monorail.Value else models[1]
    let about car=if car=1 && beamway() then 180.f else 0.f
    let mutable rear=V.Zero
    let mutable jolt=V.Zero
    let mutable moving=false
    let mutable beat=0.f
    let mutable stand=V.Zero
    let mutable face=0.f
    let elapsed()=if beat>0.f then beat else min 0.1f (R.GetFrameTime())
    /// The train at the present stop: place, tiles loaded, scale, tile, carriages.
    let mutable waiting=struct(-1,0,0.f,(0,0),Array.empty<struct(V*float32)>)
    let strike=new Strike(net,painter.Islands)
    let fourth=new Fourth.System4(strike,painter)
    let duel=Duel.Encounter(strike,fourth)
    let voyage=new Voyage.Voyage(painter)
    let viaduct=lazy(Course.viaduct())
    let mutable abroad=false      // on the relief map
    let mutable ruins:(float*float)[]=[||]
    let crumbs=ResizeArray<struct(float*float)>()
    let mutable aside=V.Zero
    let streets=new Streets(painter)
    let walkers=Walkers(painter)
    let course=new Course.Course(painter,streets)
    let screens=Screens(painter)
    let mutable yaw=0.32f
    let mutable pitch=0.86f
    let mutable zoom=37.f
    let mutable pan=V.Zero
    let mutable following=false
    // What the camera shows; it follows the values above after a change of view.
    let mutable zoomNow,pitchNow,yawNow,behindNow=37.f,0.86f,0.32f,0.f
    let mutable heave=0.f
    let mutable panNow=V.Zero
    let mutable glide=1.f
    let mutable shown'=struct(37.f,0.86f,0.32f,V.Zero,0.f)
    let mutable sight = -1
    let mutable cam=Camera3D()
    let mutable origin=0,0
    let mutable previous = -1
    let mutable near=[||]
    member _.Strike=strike
    /// A fixed frame time for recordings; zero follows the clock.
    member _.Beat with set v=beat<-v
    /// Where the vehicle was last drawn, in the space of its tile, and its heading.
    member _.Stand=origin,stand,face,yaw
    member _.Fourth=fourth
    member _.Duel=duel
    member _.SetRuins points=ruins<-points
    member _.Numbers=painter.Numbers
    member _.Timings=painter.Cache.Timings
    member _.Uploads=painter.Cache.Uploads
    /// Changes of the view are travelled, not cut.
    member private _.Glide()=
        shown'<-struct(zoomNow,pitchNow,yawNow,panNow,behindNow)
        glide<-0.f
    member private _.Ease(blocking)=
        glide<-if blocking then 1.f else min 1.f (glide+elapsed()/0.85f)
        let k=glide*glide*glide*(glide*(glide*6.f-15.f)+10.f)
        let struct(z,p,y,q,b)=shown'
        zoomNow<-exp(log z+(log zoom-log z)*k)
        pitchNow<-p+(pitch-p)*k
        yawNow<-if k>=1.f then yaw else y+atan2 (sin(yaw-y)) (cos(yaw-y))*k
        panNow<-V.Lerp(q,pan,k)
        behindNow<-b+((if following then 1.f else 0.f)-b)*k
    member _.Angle=yaw
    member _.Following=following
    member _.Sight=sight
    member this.Follow()=
        this.Glide()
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
    /// Aim the free camera at any point of the country.
    member _.Look(xy:float*float,turn,tip,range)=
        let stop=net.Near(xy,6000.) |> Seq.minBy(fun k->distance net.Places[k].XY xy)
        trip.Position stop
        previous<- -1
        following<-false
        sight<- -1
        let px,pz=trip.XY
        previous<-trip.Here
        near<-net.Near(net.Places[previous].XY,1250.)
        pan<-V(float32(fst xy-px)*64.f,0.f,float32(snd xy-pz)*64.f)
        yaw<-turn;pitch<-tip;zoom<-range
    member _.Ride(turn,tip,range)=pan<-V.Zero;yaw<-turn;pitch<-tip;zoom<-range
    member _.Drift(turn,dx,dz)=yaw<-yaw+turn;pan<-pan+V(dx,0.f,dz)
    member _.Zoom=zoom
    member _.Rotate f=yaw<-yaw+f
    member _.Scale f=zoom<-Math.Clamp(zoom*f,10.f,70.f)
    member this.Home()=this.Glide();following<-false;sight<- -1;pan<-V.Zero;yaw<-0.32f;zoom<-37.f;pitch<-0.86f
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
    /// Landmarks near the focus, given in the drawing space of the shot.
    member private _.Pieces(origin,shift:V,focus:V,shock:float32,impact:V,scars:V[],cinematic)=
        [for _,id,xy,scale,angle in landmarks do
            let position=local origin xy
            let q=position+shift
            let gap=V.Distance(position,impact)
            let fallen=
                if shock>0.f && gap<33.f then ease 0.f 0.8f (shock-gap*0.043f)
                elif not cinematic && Array.exists(fun q->V.Distance(position,q)<33.f) scars then 1.f
                else 0.f
            if V.Distance(focus,q)<125.f && fallen<1.f then
                if id=12 && fourth.Active && fourth.Opening>0.f then
                    // The plaza parts along its own street axis.
                    for s in [-1.f;1.f] do
                        yield {piece models[id] (pose (q+orient V.UnitX 29.35f*(s*fourth.Opening*8.78f)) angle scale) with Slice=Vector4(0.87165f*s,-0.49013f*s,0.f,1.f);Grove=groves[id]}
                else yield {piece models[id] (pose q angle (scale*(1.f-fallen))) with Grove=groves[id]}
         let q=local origin marunouchi+shift
         let gap=V.Distance(q-shift,impact)
         let fallen=
            if shock>0.f && gap<33.f then ease 0.f 0.8f (shock-gap*0.043f)
            elif not cinematic && Array.exists(fun s->V.Distance(q-shift,s)<33.f) scars then 1.f
            else 0.f
         if V.Distance(focus,q)<150.f && fallen<1.f then yield piece station.Value (pose q 256.35f (1.f-fallen))
         for struct(mesh,q) in spans.Around(origin,focus,shift) do yield {piece mesh (pose q 0.f 1.f) with Sheer=true}]
    /// The city around a cinematic focus, drawn with that focus at the origin.
    member private this.Stage(xy:float*float,reach,blocking,shock:float32,air:Light.Air)=
        let tile=int(fst xy),int(snd xy)
        let p=local tile xy
        let hatch=if fourth.Active && fourth.Opening>0.f then Vector4(p.X,p.Z,1.f,0.f) else Vector4.Zero
        let clock=if strike.Active then strike.Age elif duel.Active then duel.Age elif fourth.Active then fourth.Age else 0.f
        painter.SetTraffic(streets.Still(tile))
        painter.City(
            {Origin=tile;Shift= -p;Focus=V.Zero;Reach=reach;Shadow=72.f;Frame=struct(Vector4.Zero,Vector4.Zero);Thin=[||];Hatch=hatch
             Blast=(fun off->if shock>=0.f then Vector4(p.X-off.X,p.Z-off.Z,max 0.001f shock,33.f) else Vector4.Zero)
             Air=air;Clock=clock;Pieces=this.Pieces(tile,-p,V.Zero,shock,p,[||],true)
             Casters=(if strike.Active then strike.Casters elif fourth.Active then fourth.Casters else [])
             Lines=(if strike.Active then strike.Lines elif fourth.Active then fourth.Lines else [||])
             Bowl=(if duel.Active then Vector4(0.f,0.f,11.f,40.f) else Vector4.Zero)
             Cuts=[||];Diorama=None;Chart=None},2,blocking)
    member _.WarmStrike()=
        if fourth.Active || duel.Active then fourth.Warm()
        let a,b=if duel.Active then duel.Target elif fourth.Active then Fourth.origin else strike.Source
        let timeout=Stopwatch.StartNew()
        let mutable n=0
        while n<9 && timeout.ElapsedMilliseconds<1250L do
            n<-painter.Cache.Pump((int a,int b),1,false).Length
            if n<9 then System.Threading.Thread.Sleep 2
    member this.Render(blocking)=
        painter.Cache.ResetStats()
        Rlgl.SetClipPlanes(0.3,1400.)
        painter.Open()
        let mutable grade=struct(0.55f,0.20f,1.06f,0.f)
        if duel.Active then
            duel.Draw(fun shock->this.Stage(duel.Target,150.f,blocking,shock,Light.dusk))
            grade<-struct(0.7f,0.30f,1.08f,0.f)
        elif fourth.Active then
            fourth.Draw(fun ()->this.Stage(Fourth.origin,145.f,blocking,-1.f,Light.day))
        elif strike.Active then
            if strike.Age>=4.16667f && strike.Age<10.f then
                let a,b=strike.Target
                painter.Cache.Pump((int a,int b),2,false) |> ignore
            strike.Render(fun xy shock->this.Stage(xy,150.f,blocking,shock,Light.day))
        elif trip.Active && express trip.Path[trip.Index].Track then
            let leg=trip.Path[trip.Index]
            if not abroad then
                abroad<-true
                if not blocking then painter.Keep()
            fourth.Ride(net.Places[leg.Src].XY,net.Places[leg.Dest].XY,float32 trip.Progress)
        else
            let far=trip.Active && (let k=trip.Path[trip.Index].Track.Kind in k=3 || k=4)
            if far<>abroad then
                abroad<-far
                if not blocking then painter.Keep()
            if far then
                this.Voyage()
                grade<-struct(0.55f,0.24f,1.06f,0.f)
            else this.Travel(blocking)
        painter.Fade<-max 0.f (painter.Fade-elapsed()*1.5f)
        let struct(bloom,vignette,saturation,tilt)=grade
        painter.Close(bloom,vignette,saturation,tilt)
        Rlgl.SetClipPlanes(0.01,1000.)
    member private this.Travel(blocking)=
        if previous<>trip.Here then
            previous<-trip.Here
            near<-net.Near(net.Places[previous].XY,1250.)
            if sight<0 then pan<-V.Zero
        if trip.Active && sight>=0 then this.Home()
        // The course needs the tiles around the vehicle; until they exist the plain line has to do.
        if blocking then painter.Cache.Pump((let a,b=trip.XY in int a,int b),1,true) |> ignore
        course.Span<-float(float32(cars()-1)*5.16f*Math.Clamp(zoom*0.0180f,0.55f,1.0f))
        let laid=course.Update(trip,zoom,blocking)
        if following then
            let direction=if laid then (let struct(_,h,_)=course.Pose(origin,-1.5,1.f) in h) else trip.Heading
            let desired= -MathF.PI/2.f+direction*MathF.PI/180.f
            let turn=atan2 (sin(desired-yaw)) (cos(desired-yaw))*(1.f-exp(-5.f*elapsed()))
            yaw<-if blocking then desired else yaw+Math.Clamp(turn,-1.9f*elapsed(),1.9f*elapsed())
        this.Ease blocking
        let px,py=trip.XY
        let x,z=int(px+float pan.X/64.),int(py+float pan.Z/64.)
        origin<-x,z
        let p=if laid then (let struct(q,_,_)=course.Pose(origin,0.,1.f) in V(q.X,0.f,q.Z)) else local origin trip.XY
        if course.Jolt<>Vector2.Zero then
            jolt<-if blocking || course.Jolt.Length()>40.f then V.Zero else jolt+V(course.Jolt.X,0.f,course.Jolt.Y)
            course.Jolt<-Vector2.Zero
        jolt<-jolt*exp(-1.6f*elapsed())
        let zoom,pitch,yaw,pan=zoomNow,pitchNow,yawNow,panNow
        let eye=V(sin yaw*cos pitch,sin pitch,cos yaw*cos pitch)
        // On the great bridges the camera climbs with the vehicle.
        let climbed=if laid then (let struct(q,_,_)=course.Pose(origin,0.,1.f) in max 0.f (q.Y-1.25f)) else 0.f
        heave<-if blocking then climbed else heave+(climbed-heave)*(1.f-exp(-3.2f*elapsed()))
        let center=p+jolt+pan+(V.UnitY*1.18f-eye*1.67f)*behindNow+V.UnitY*heave
        cam<-Camera3D(center+eye*zoom,center,V.UnitY,44.f,CameraProjection.Perspective)
        Rlgl.SetClipPlanes(float(zoom*0.05f),1500.)
        let dt=elapsed()
        let scars=ruins |> Array.map(local origin)
        // Ships and aircraft have their own picture. In a town their passenger is on foot.
        let shape=match trip.Model with 4 | 5->2 | m->m
        let rail=shape=1
        // A train waits where there is track for it; at a station below ground the traveller is on foot.
        let parked=
            if not rail || trip.Active || laid || painter.Cache.Tiles.Count<9 then [||] else
            let k=Math.Clamp(zoom*0.0135f,0.52f,0.74f)
            let struct(place,tiles,size,_,_)=waiting
            if place<>trip.Here || tiles<>painter.Cache.Tiles.Count || abs(size-k)>0.03f then
                waiting<-struct(trip.Here,painter.Cache.Tiles.Count,k,origin,streets.Park(origin,p,trip.Heading,5.16f*k,cars()))
            let struct(_,_,_,o,cars)=waiting
            let shift=V(float32(fst o-fst origin)*unit,0.f,float32(snd o-snd origin)*unit)
            cars |> Array.map(fun struct(q,a)->struct(q+shift,a))
        let shape,rail=if rail && not trip.Active && not laid && parked.Length=0 then 2,false else shape,rail
        // Vehicles keep to the drawn track or lane when one runs alongside.
        let heading=trip.Heading
        let snap=if laid || shape=2 || parked.Length>0 then V.Zero else streets.Snap(origin,p,heading,rail,(if rail then 1.3f else 0.85f))
        // Away from the road the traveller is on foot.
        let shape=if shape=0 && not trip.Active && not laid && snap=V.Zero && painter.Cache.Tiles.Count>8 then 2 else shape
        aside<-if blocking then snap else V.Lerp(aside,snap,1.f-exp(-9.f*dt))
        let scale=
            match shape with
            | 0->Math.Clamp(zoom*0.0120f,0.40f,0.62f)   // from life size to half as large again
            | 1->Math.Clamp(zoom*0.0135f,0.52f,0.74f)
            | 2->Math.Clamp(zoom*0.0110f,0.26f,0.50f)
            | _->Math.Clamp(zoom*0.0240f,0.5f,1.0f)
        let base'=
            if laid then (let struct(q,_,_)=course.Pose(origin,0.,scale) in q)
            elif parked.Length>0 then (let struct(q,_)=parked[0] in q)
            else p+aside+V.UnitY*(if aside.Y=0.f then 0.05f else 0.f)
        rear<-base'
        let vehicle=
            if sight>=0 then []
            elif laid then
                crumbs.Clear()
                [for car in 0..(if course.Rail then cars()-1 else 0) do
                    let struct(q,angle,m)=course.Pose(origin,float(float32 car*5.16f*scale),scale)
                    if car=0 then stand<-q;face<-angle
                    yield if course.Rail then piece (coach car) (Matrix4x4.CreateRotationY(about car*MathF.PI/180.f)*m) else piece models[0] m]
            elif parked.Length>0 then
                [for car,struct(q,angle) in Array.indexed parked do
                    if rear=base' then
                        stand<-q;face<-angle
                    rear<-q
                    yield piece (coach car) (pose (q+V.UnitY*0.02f) (angle+about car) scale)]
            elif rail then
                let px,py=trip.XY
                let jump=crumbs.Count>0 && (let struct(x,y)=crumbs[crumbs.Count-1] in abs(x-px)+abs(y-py)>0.12)
                if crumbs.Count=0 || jump || moving<>trip.Active then
                    crumbs.Clear()
                    for struct(x,y) in streets.Trace(origin,p+V(snap.X,0.f,snap.Z),heading,26.f) do
                        crumbs.Add(struct(x-float snap.X/64.,y-float snap.Z/64.))
                    moving<-trip.Active
                if crumbs.Count=0 || (let struct(x,y)=crumbs[crumbs.Count-1] in abs(x-px)+abs(y-py)>0.0008) then crumbs.Add(struct(px,py))
                if crumbs.Count>4000 then crumbs.RemoveRange(0,2000)
                let length=5.16f*scale
                // Each carriage finds the rail nearest to where the one in front leads it.
                let mutable carry=aside
                [for car in 0..cars()-1 do
                    let centre,angle=streets.Behind(origin,crumbs,p,heading,float32 car*length)
                    let guess=centre+V(carry.X,0.f,carry.Z)
                    let fix=streets.Snap(origin,guess,angle,true,0.34f)
                    if car>0 then carry<-V(carry.X+fix.X,(if fix.Y=0.f then carry.Y else fix.Y),carry.Z+fix.Z)
                    let q=centre+carry
                    if car=0 then stand<-q;face<-angle
                    rear<-q
                    yield piece (coach car) (pose (q+V.UnitY*0.02f) (angle+about car) scale)]
            else
                stand<-base';face<-trip.Heading
                [piece models[shape] (pose (base'+V.UnitY*0.02f) trip.Heading scale)]
        if not rail then crumbs.Clear()
        // A waiting train is not seen through the roof of its platform; a moving one is never lost.
        let vehicle=vehicle |> List.map(fun p->{p with Ghost=(parked.Length=0)})
        let vehicle=if laid && sight<0 then vehicle@course.Pieces origin else vehicle
        let cuts=if laid && sight<0 then course.Cuts origin else [||]
        // Points on the vehicle that should stay in sight.
        let spots=
            if sight>=0 || vehicle.IsEmpty then [||] else
            let up=V.UnitY*0.24f*scale
            match shape with
            | 1->[|for i in 0..8 do
                    let q=
                        if laid then (let struct(q,_,_)=course.Pose(origin,float(float32 i*2.4f*scale-1.9f*scale),scale) in q)
                        elif parked.Length>0 then (let struct(q,_)=parked[i*parked.Length/9] in q)
                        else V.Lerp(base',rear,float32 i/8.f)
                    // Below the ground only the way in from above matters.
                    yield V(q.X,max 0.f q.Y,q.Z)+up|]
            | 0->[|for s in [-0.8f;0.f;0.8f] do
                    let q=if laid then (let struct(q,_,_)=course.Pose(origin,float(s*scale),scale) in q) else base'
                    yield q+up|]
            | _->[|base'+up|]
        // Approaches to the new lines are visible from either endpoint.
        let works=
            [for e in net.Works do
                let a,b=local origin e.Curve[0],local origin e.Curve[1]
                for start,finish in [a,b;b,a] do
                    if V.DistanceSquared(start,p)<40000.f then
                        let dir=finish-start
                        yield piece viaduct.Value (Matrix4x4.CreateRotationY(MathF.Atan2(-dir.Z,dir.X))*Matrix4x4.CreateTranslation start)]
        R.BeginMode3D(cam)
        let wide=zoom>46.f || pitch<0.61f
        painter.SetTraffic(Array.append (streets.Drive(origin,p+pan,dt,(if zoom<50.f then 62.f else 90.f),(if laid then course.Lane origin else [||]))) (if zoom<62.f then walkers.Walk(origin,p+pan,dt,min 52.f (24.f+zoom*0.8f)) else [||]))
        painter.City(
            {Origin=origin;Shift=V.Zero;Focus=V(center.X,0.f,center.Z);Reach=(if wide then 190.f else 105.f)
             Shadow=Math.Clamp(zoom*1.32f+10.f+(0.9f-min 0.9f pitch)*34.f,26.f,96.f)
             Frame=(if spots.Length=0 then struct(Vector4.Zero,Vector4.Zero)
                    else struct(Vector4(spots[0],0.35f*scale),Vector4(spots[spots.Length-1],0.f)))
             Thin=screens.Find(origin,spots,cam.Position,0.42f*scale,(if blocking then 9.f else dt))
             Hatch=Vector4.Zero
             Blast=(fun off->
                let c=off+V(32.f,0.f,32.f)
                match scars |> Array.tryFind(fun q->V.Distance(q,c)<80.f) with
                | Some q->Vector4(q.X-off.X,q.Z-off.Z,10.f,33.f)
                | None->Vector4.Zero)
             Air=Light.day;Clock=float32(R.GetTime());Pieces=vehicle@works@this.Pieces(origin,V.Zero,center,-1.f,V.Zero,scars,false)
             Casters=[];Lines=[||];Bowl=Vector4.Zero;Cuts=cuts;Diorama=None;Chart=None},(if wide then 2 else 1),blocking)
        Rlgl.DisableBackfaceCulling()
        // Streets and tracks follow the ground, with a cutaway at the active stop.
        Rlgl.DrawRenderBatchActive()
        if trip.Ready then
            seq{trip.Index..trip.Path.Length-1} |> Seq.tryFind(fun i->let k=trip.Path[i].Track.Kind in k=3 || k=4) |> Option.iter(fun i->
                let leg=trip.Path[i]
                voyage.Prepare(net.Places[leg.Src].XY,net.Places[leg.Dest].XY,(leg.Track.Kind=4)))
            trip.Path |> Array.tryFind(fun leg->express leg.Track) |> Option.iter(fun leg->fourth.Prepare(net.Places[leg.Src].XY,net.Places[leg.Dest].XY))
            if not laid then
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
        Rlgl.EnableBackfaceCulling()
        R.EndMode3D()
    /// Over the sea or through the air, on the relief map of the country.
    member this.Voyage()=
        if trip.Active && sight>=0 then this.Home()
        let leg=trip.Path[trip.Index]
        let air=leg.Track.Kind=4
        let struct(y,turn,slope,k)=voyage.Course(net.Places[leg.Src].XY,net.Places[leg.Dest].XY,air,float32 trip.Progress)
        if following then
            let desired=turn-MathF.PI/2.f
            yaw<-yaw+atan2 (sin(desired-yaw)) (cos(desired-yaw))*(1.f-exp(-3.f*elapsed()))
        this.Ease false
        let zoom,pitch,yaw=zoomNow,pitchNow,yawNow
        let px,py=trip.XY
        origin<-int px,int py
        stand<-V((float32(px-floor px))*64.f,y,(float32(py-floor py))*64.f)
        face<-turn*180.f/MathF.PI
        pan<-V.Zero
        // Have the town at the other end ready for the landing.
        if trip.Progress>0.35 then painter.Cache.Pump((let a,b=net.Places[leg.Dest].XY in int a,int b),1,false) |> ignore
        let tilt=Math.Clamp(pitch,0.16f,1.2f)
        let eye=V(sin yaw*cos tilt,sin tilt,cos yaw*cos tilt)
        let center=V(0.f,y+0.5f,0.f)
        cam<-Camera3D(center+eye*Math.Clamp(6.f+zoom*0.36f,8.f,60.f),center,V.UnitY,44.f,CameraProjection.Perspective)
        Rlgl.SetClipPlanes(0.2,1600.)
        R.BeginMode3D(cam)
        voyage.Draw(cam,(if air then airliner else ferry).Value,y,turn,slope,k,float32(R.GetTime()%3600.))
        R.EndMode3D()
    member _.Labels(hud:Hud,choose:int->unit)=
        let w,h=float32(R.GetScreenWidth()),float32(R.GetScreenHeight())
        if abroad && trip.Active then
            let leg=trip.Path[trip.Index]
            for i,col in [leg.Dest,orange;leg.Src,teal] do
                let q=voyage.Where net.Places[i].XY
                let s=R.GetWorldToScreen(q,cam)
                // Right under the craft a label would only cover it.
                if q.X*q.X+q.Z*q.Z>26.f && V.Dot(q-cam.Position,cam.Target-cam.Position)>0.f && s.X>150.f && s.X<w-190.f && s.Y>125.f && s.Y<h-190.f then
                    hud.Marker(net.City(i).Name,s,col,ignore)
        else
        if zoom>30.f then
            let pos=R.GetWorldToScreen((if course.Live then stand else local origin trip.XY)+V.UnitY*1.8f,cam)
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
            (strike:>IDisposable).Dispose()
            (course:>IDisposable).Dispose()
            (voyage:>IDisposable).Dispose()
            (streets:>IDisposable).Dispose()
            (painter:>IDisposable).Dispose()
            if viaduct.IsValueCreated then Gpu.free viaduct.Value
            for m in models do Gpu.free m
            spans.Close()
            for m in [ferry;airliner] do if m.IsValueCreated then Gpu.free m.Value