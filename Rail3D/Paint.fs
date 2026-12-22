module Rail3D.Paint

open System
open System.Numerics
open System.Collections.Generic
open Microsoft.FSharp.NativeInterop
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Gpu
open Rail3D.Light
open Rail3D.Scene

/// Slice keeps the side of a vertical plane that xy points to, when w is set.
type Piece={Mesh:Batch;Pose:Matrix4x4;Ghost:bool;Slice:Vector4;Casts:bool;Sheer:bool;Grove:Crowd}
let piece mesh pose={Mesh=mesh;Pose=pose;Ghost=false;Slice=Vector4.Zero;Casts=true;Sheer=false;Grove=noCrowd}
let pose (p:V) (degrees:float32) (scale:float32)=
    Matrix4x4.CreateScale scale*Matrix4x4.CreateRotationY(degrees*MathF.PI/180.f)*Matrix4x4.CreateTranslation p

/// A scene that is not on the map: its own sea, woods and vehicles.
type Diorama={Sheet:Batch;Cover:uint32;CoverMap:Vector3;Metre:float32;Trees:(Crowd*int)[];Shade:(Crowd*int)[];Things:(Crowd*int)[]}

/// The relief map of the whole country, scrolled below a ship or an aircraft.
type Chart={Geo:Vector4;Relief:Vector4;Wake:Vector4}

/// One view of the map. Positions are in the drawing space of the caller.
type Shot={
    Origin:int*int
    Shift:V                   // added to tile offsets
    Focus:V                   // what the camera looks at, on the ground
    Reach:float32             // radius kept around the focus
    Shadow:float32            // radius of the sun shadow
    Frame:struct(Vector4*Vector4)             // front and end of the vehicle, radius to keep clear around it
    Thin:struct(int*int*Vector2*float32)[]    // buildings in the line of sight: tile, centre, share that is kept
    Hatch:Vector4
    Blast:V->Vector4          // tile offset -> impact in tile coordinates
    Air:Air
    Clock:float32
    Pieces:Piece list
    Casters:(Batch*Matrix4x4) list            // drawn elsewhere, but they throw a shadow
    Lines:struct(Vector4*Vector4)[]           // eye and subject with the radius to keep clear
    Bowl:Vector4                              // arena: xz, height, radius
    Cuts:Vector4[]                            // stretches where the ground is open: from xz, to xz
    Diorama:Diorama option
    Chart:Chart option }
let maxCuts=48
let nothing={Origin=(0,0);Shift=V.Zero;Focus=V.Zero;Reach=0.f;Shadow=60.f;Frame=struct(Vector4.Zero,Vector4.Zero);Thin=[||];Hatch=Vector4.Zero
             Blast=(fun _->Vector4.Zero);Air=day;Clock=0.f;Pieces=[];Casters=[];Lines=[||];Bowl=Vector4.Zero;Cuts=[||];Diorama=None;Chart=None}
let private cutNames=Array.init maxCuts (sprintf "cuts[%d]")
let private thinNames=Array.init 24 (sprintf "thinned[%d]")
let private lineNames=Array.init 16 (fun i->struct(sprintf "lineA[%d]" i,sprintf "lineB[%d]" i))

let private identity=Matrix4x4.Identity
let private fits (m:Matrix4x4) (lo:V) (hi:V)=
    // Clip-space rejection of a box against the four sides and the near plane.
    let mutable all=0b11111
    for i in 0..7 do
        let p=Vector4.Transform(Vector4((if i&&&1=0 then lo.X else hi.X),(if i&&&2=0 then lo.Y else hi.Y),(if i&&&4=0 then lo.Z else hi.Z),1.f),m)
        let mutable out=0
        if p.X< -p.W then out<-out|||1
        if p.X>p.W then out<-out|||2
        if p.Y< -p.W then out<-out|||4
        if p.Y>p.W then out<-out|||8
        if p.W<0.05f then out<-out|||16
        all<-all&&&out
    all=0

/// Draws the runs of a tile that a view can see, joining those that follow each other.
let private visible (m:Matrix4x4) (o:V) (parts:Part[]) draw=
    let low,high=o+V(-0.6f,-2.4f,-0.6f),o+V(0.6f,3.2f,0.6f)
    let mutable first,count=0,0
    for p in parts do
        if fits m (p.Lo+low) (p.Hi+high) then
            if count>0 && p.First<>first+count then
                draw first count
                count<-0
            if count=0 then first<-p.First
            count<-count+p.Number
        elif count>0 then
            draw first count
            count<-0
    if count>0 then draw first count

type Painter(archive:Archive)=
    // Unpacking the maps of the whole country takes a while: it goes on beside the shaders.
    let pictures=System.Threading.Tasks.Task.Run(fun ()->
        let img=R.LoadImage "maps/islands.png"
        // A few single texels of the relief stand up like needles.
        let w,h=img.Width,img.Height
        if img.Format=PixelFormat.UncompressedR8G8B8A8 then
            let p=NativePtr.ofVoidPtr<byte> img.Data
            let high x y=int(NativePtr.get p (4*(y*w+x)+3))
            let wrong=System.Collections.Concurrent.ConcurrentBag<struct(int*int)>()
            System.Threading.Tasks.Parallel.For(1,h-1,fun y->
                for x in 1..w-2 do
                    let own=high x y
                    if own>24 then
                        let mutable most=0
                        for dy in -1..1 do
                            for dx in -1..1 do
                                if dx<>0 || dy<>0 then most<-max most (high (x+dx) (y+dy))
                        if own>most+most/3+12 then wrong.Add(struct(4*(y*w+x)+3,most))) |> ignore
            for struct(i,v) in wrong do NativePtr.set p i (byte v)
        // Only the height and the difference of blue and red, which tells sea from land, are ever read.
        let p=NativePtr.ofVoidPtr<byte> img.Data
        let slim=Array.zeroCreate<byte>(w*h*2)
        System.Threading.Tasks.Parallel.For(0,h,fun y->
            for i in y*w..y*w+w-1 do
                slim[2*i]<-byte((int(NativePtr.get p (4*i+2))-int(NativePtr.get p (4*i))+256)/2)
                slim[2*i+1]<-NativePtr.get p (4*i+3)) |> ignore
        let relief=Array.Parallel.init (w*h) (fun i->NativePtr.get p (4*i+3))
        R.UnloadImage img
        struct(w,h,slim,relief))
    let shares=System.Threading.Tasks.Task.Run(fun ()->
        let mutable img=R.LoadImage "maps/cover.png"
        if img.Width<1 then failwith "maps/cover.png"
        R.ImageFormat(&img,PixelFormat.UncompressedR8G8B8)
        let data=Array.zeroCreate<byte>(img.Width*img.Height*3)
        System.Runtime.InteropServices.Marshal.Copy(NativePtr.toNativeInt(NativePtr.ofVoidPtr<byte> img.Data),data,0,data.Length)
        let struct(levels,error)=packPicture img.Width img.Height data
        R.UnloadImage img
        printfn "Cover map: %d MiB packed, error %.2f of 255" ((levels |> Array.sumBy(fun (struct(_,_,b))->b.Length))>>>20) error
        levels)
    let stock=new Stock()
    let cache=new Cache(archive,stock)
    let solid=new Shader("solid",solidVertex,solidFragment)
    let ground=new Shader("ground",groundVertex,groundFragment)
    let water=new Shader("water",groundVertex,waterFragment)
    let tree=new Shader("tree",treeVertex,treeFragment)
    let solidCover=new Shader("solid cover",solidVertex,solidCoverFragment)
    let treeCover=new Shader("tree cover",treeVertex,treeCoverFragment)
    let prop=new Shader("prop",propVertex,propFragment)
    let heaven=new Shader("sky",screenVertex,skyFragment)
    let far=new Shader("far",farVertex,farFragment)
    let home=new Shader("home",homeVertex,homeFragment)
    let copse=new Shader("copse",copseVertex,copseFragment)
    let depth=new Shader("depth",depthVertex,thinFragment)
    let chart=new Shader("chart",chartVertex,chartFragment)
    let cutDepth=new Shader("cut depth",cutVertex,cutFragment)
    let treeDepth=new Shader("tree depth",treeVertex,treeDepthFragment)
    let propDepth=new Shader("prop depth",propVertex,depthFragment)
    let bright=new Shader("bright",screenVertex,brightFragment)
    let finish=new Shader("finish",screenVertex,finishFragment)
    let shadow=new ShadowMap(4096)
    let puddle=new Glimpse()
    let islands,relief=
        let struct(w,h,slim,relief)=pictures.Result
        let mutable t=Texture2D()
        t.Id<-slimTexture 2 w h slim
        t.Width<-w
        t.Height<-h
        t.Mipmaps<-13
        t.Format<-PixelFormat.UncompressedGrayAlpha
        t,relief
    let census=packedTexture shares.Result
    /// Metres above the sea on the rough map of the whole country, at a place given in tiles.
    let altitude (x:float) (z:float)=
        let w,h=islands.Width,islands.Height
        if relief.Length<w*h then 0.f else
        let x,z=Math.Clamp(x-55040.5,0.,float w-1.01),Math.Clamp(z-23296.5,0.,float h-1.01)
        let i,j=int x,int z
        let u,v=float32(x-float i),float32(z-float j)
        let at a b=float32 relief[(j+b)*w+i+a]
        ((at 0 0*(1.f-u)+at 1 0*u)*(1.f-v)+(at 0 1*(1.f-u)+at 1 1*u)*v)*14.863f
    let country=new Rail3D.Realm.Realm(archive,altitude)
    let sheet=lazy(
        // Rings around the traveller; the height of a vertex holds the spacing of the mesh there.
        let d=Flora.Draft()
        let radii=Array.append [|0.f|] (Array.init 207 (fun i->0.9f*MathF.Pow(1.0345f,float32 i)))
        let at i j=
            let a=float32 j*2.f*MathF.PI/240.f
            V(cos a*radii[i],max 0.1f (radii[i]*0.03f),sin a*radii[i])
        for i in 1..radii.Length-1 do
            for j in 0..239 do d.Quad(at (i-1) j,at (i-1) (j+1),at i (j+1),at i j,0,white)
        upload d.Data)
    let haveNames=Array.init 49 (sprintf "have[%d]")
    let mutable mirror:Target option=None
    let mutable glows:Target[]=[||]
    let mutable size=0,0
    let mutable kept:Target option=None
    let mutable fade=0.f
    let mutable tris,buildings,roads,waters,shown=0,0,0,0,0
    let mutable pixel=0.001f
    let mutable lens=Matrix4x4.Identity
    let mutable eye=V.Zero
    let mutable air=day
    let resize w h=
        if size<>(w,h) then
            mirror |> Option.iter(fun c->(c:>IDisposable).Dispose())
            for g in glows do (g:>IDisposable).Dispose()
            kept |> Option.iter(fun c->(c:>IDisposable).Dispose())
            kept<-None
            fade<-0.f
            size<-w,h
            mirror<-Some(new Target(max 1 (w/2),max 1 (h/2),true))
            glows<-[|for k in [4;4;8;8;16;16] -> new Target(max 1 (w/k),max 1 (h/k),false)|]
    let target()=
        let c=Frame.current()
        bindFramebuffer c.Id
        Rlgl.Viewport(0,0,c.Width,c.Height)
    let common (s:Shader) (view:Matrix4x4) (from:V) (shot:Shot) (sun:Matrix4x4) texel=
        s.Use()
        s.Set("viewProj",view)
        s.Set("eye",from)
        s.Set("sunDir",shot.Air.Sun)
        s.Set("beam",shot.Air.Beam)
        s.Set("zenith",shot.Air.Zenith)
        s.Set("horizon",shot.Air.Horizon)
        s.Set("bounce",shot.Air.Bounce)
        s.Set("air",Vector4(shot.Air.Haze,38.f,shot.Clock,shot.Air.Lamps))
        s.Set("shadowMat",sun)
        s.Set("shadowInfo",Vector4(texel,1.f/float32 shadow.Size,1.f,0.f))
        s.Set("clipBelow",-100.f)
        s.Set("frameA",Vector4.Zero)
        s.Set("slice",Vector4.Zero)
        s.Sampler("shadowMap",7,shadow.Depth)
    let tileUniforms (s:Shader) (shot:Shot) (key:int*int) (off:V)=
        s.Set("model",Matrix4x4.CreateTranslation(off+shot.Shift))
        s.Set("grid",Vector2(float32(fst key&&&127)*64.f,float32(snd key&&&127)*64.f))
        s.Set("blast",shot.Blast off)
        let mutable n=0
        for struct(x,z,c,share) in shot.Thin do
            if x=fst key && z=snd key && n<24 then
                s.Set(thinNames[n],Vector4(c.X,c.Y,share,0.f))
                n<-n+1
        s.Set("thinCount",float32 n)
        s.Set("hatch",Vector4(shot.Hatch.X-off.X,shot.Hatch.Y-off.Z,shot.Hatch.Z,0.f))
        let o=off+shot.Shift
        s.Set("cutCount",float32 (min maxCuts shot.Cuts.Length))
        for i in 0..min maxCuts shot.Cuts.Length-1 do s.Set(cutNames[i],shot.Cuts[i])
        s.Set("bowl",Vector4(shot.Bowl.X-o.X,shot.Bowl.Y-o.Z,shot.Bowl.Z,shot.Bowl.W))
        let n=min 16 shot.Lines.Length
        s.Set("lines",float32 n)
        let shift=Vector4(o.X,o.Y,o.Z,0.f)
        for i in 0..n-1 do
            let struct(a,b)=shot.Lines[i]
            let struct(na,nb)=lineNames[i]
            s.Set(na,a-shift)
            s.Set(nb,b-shift)
    let still (s:Shader)=
        s.Set("cutCount",0.f)
        s.Set("blast",Vector4.Zero)
        s.Set("thinCount",0.f)
        s.Set("hatch",Vector4.Zero)
        s.Set("bowl",Vector4.Zero)
        s.Set("lines",0.f)
        s.Set("grid",Vector2.Zero)
        s.Set("metre",7.7f)
        s.Set("reliefOn",Vector2.Zero)
    let sunView (shot:Shot)=
        let z=shot.Air.Sun
        let x=V.Normalize(V.Cross(V.UnitY,z))
        let y=V.Cross(z,x)
        let r=shot.Shadow
        let texel=2.f*r/float32 shadow.Size
        // Snap to whole texels, or edges crawl while the camera moves.
        let snap v=MathF.Round(v/texel)*texel
        let c=shot.Focus
        let cx,cy,cz=snap(V.Dot(c,x)),snap(V.Dot(c,y)),V.Dot(c,z)
        let d=130.f
        let m=Matrix4x4(x.X/r,y.X/r,-z.X/d,0.f, x.Y/r,y.Y/r,-z.Y/d,0.f, x.Z/r,y.Z/r,-z.Z/d,0.f, -cx/r,-cy/r,cz/d,1.f)
        m,texel
    let mutable traffic:(Crowd*int)[]=[||]
    // One field of debris, moved to wherever a strike has landed.
    let wreck=
        let r=Random 41
        let tints=[|0x6e6962;0x59534d;0x47413d;0x7c756b;0x3a3431;0x66544a|]
        let meshes=Rail3D.Flora.rubble()
        let spots=Array.init 4 (fun _->ResizeArray<Spot>())
        for i in 0..1500 do
            let a=r.NextSingle()*6.2832f
            let far=2.6f+26.f*sqrt(r.NextSingle())
            let big=r.NextSingle()
            let size=0.25f+0.95f*big*big*(0.55f+0.45f*min 1.f (far/12.f))
            spots[i%4].Add(Spot(V(cos a*far,-0.02f,sin a*far),size,r.NextSingle()*6.28f,r.NextSingle(),rgb tints[r.Next tints.Length]))
        let fields=Array.map2 (fun mesh (s:ResizeArray<Spot>)->crowd mesh (s.ToArray())) meshes spots
        meshes,fields
    /// Traffic and debris do not belong to one tile.
    let strays (s:Shader) (shot:Shot)=
        s.Set("model",Matrix4x4.CreateTranslation shot.Shift)
        let blast=shot.Blast V.Zero
        s.Set("blast",blast)
        s.Set("cutCount",float32 (min maxCuts shot.Cuts.Length))
        for c,n in traffic do drawCrowd c n
        s.Set("cutCount",0.f)
        if blast.W>0.f && shot.Diorama.IsNone then
            s.Set("debris",1.f)
            s.Set("model",Matrix4x4.CreateTranslation(shot.Shift+V(blast.X,0.f,blast.Y)))
            s.Set("blast",Vector4(0.f,0.f,blast.Z,blast.W))
            for c in snd wreck do drawCrowd c c.Number
            s.Set("debris",0.f)
        s.Set("blast",Vector4.Zero)
    member _.Cache=cache
    member _.Stock=stock
    member _.Islands=islands
    member _.Numbers=tris,buildings,roads,waters,shown
    member _.Air with get()=air and set v=air<-v
    member _.SetTraffic(t:(Crowd*int)[])=traffic<-t
    /// Everything until Close is drawn at the window's real resolution.
    member _.Open()=
        let c=Frame.current()
        resize c.Width c.Height
        let mutable t=c.Texture
        t.Texture.Width<-R.GetScreenWidth()
        t.Texture.Height<-R.GetScreenHeight()
        R.BeginTextureMode t
        Rlgl.Viewport(0,0,c.Width,c.Height)
        R.ClearBackground(rgb 0x9fb6c6)
    /// Remember the previous picture, to dissolve out of it. Call between Open and Close.
    member _.Keep()=
        let c=Frame.current()
        Rlgl.DrawRenderBatchActive()
        if kept.IsNone then kept<-Some(new Target(c.Width,c.Height,false))
        c.Keep kept.Value
        Rlgl.Viewport(0,0,c.Width,c.Height)
        fade<-1.f
    member _.Fade with get()=fade and set v=fade<-v
    member _.Close(bloom,vignette,saturation,tilt)=
        Rlgl.DrawRenderBatchActive()
        R.EndTextureMode()
        let c=Frame.current()
        if fade<=0.f && kept.IsSome then
            (kept.Value:>IDisposable).Dispose()
            kept<-None
        Clock.mark "overlay"
        c.Resolve()
        let source=c.Resolved.Colour
        Rlgl.DisableDepthTest()
        Rlgl.DisableDepthMask()
        Rlgl.DisableBackfaceCulling()
        Rlgl.DisableColorBlend()
        let pass (t:Target) (image:uint32) (w:int) (h:int) reach threshold=
            bindFramebuffer t.Id
            Rlgl.Viewport(0,0,t.Width,t.Height)
            bright.Use()
            bright.Set("step_",V(reach/float32 w,reach/float32 h,threshold))
            bright.Sampler("image",0,image)
            fullscreen()
        let w,h=c.Width,c.Height
        pass glows[0] source w h 2.f 1.f
        pass glows[1] glows[0].Colour glows[0].Width glows[0].Height 1.f 0.f
        pass glows[2] glows[1].Colour glows[1].Width glows[1].Height 1.f 0.f
        pass glows[3] glows[2].Colour glows[2].Width glows[2].Height 1.5f 0.f
        pass glows[4] glows[3].Colour glows[3].Width glows[3].Height 1.f 0.f
        pass glows[5] glows[4].Colour glows[4].Width glows[4].Height 1.5f 0.f
        Clock.mark "bloom"
        // Back into the samples, where the signs and buttons follow.
        bindFramebuffer c.Id
        Rlgl.Viewport(0,0,c.Width,c.Height)
        finish.Use()
        finish.Set("look",Vector4(bloom,vignette,saturation,tilt))
        finish.Set("pixel",Vector2(1.f/float32 w,1.f/float32 h))
        finish.Sampler("image",0,source)
        finish.Sampler("glowA",1,glows[1].Colour)
        finish.Sampler("glowB",2,glows[3].Colour)
        finish.Sampler("glowC",3,glows[5].Colour)
        let f=if kept.IsSome then fade else 0.f
        finish.Set("fade",f*f*(3.f-2.f*f))
        finish.Sampler("before",4,(match kept with Some t->t.Colour | None->source))
        fullscreen()
        Clock.mark "finish"
        Rlgl.EnableDepthMask()
        glClear 0x100u
        for slot in 0..4 do bindTexture slot 0u
        Rlgl.DisableShader()
        Rlgl.EnableColorBlend()
        Rlgl.EnableBackfaceCulling()
        Rlgl.EnableDepthMask()
    /// Call inside BeginMode3D. Raylib's camera matrices are reused.
    /// How built up the wider region is, from the density of its stations.
    member this.City(shot:Shot,radius:int,blocking:bool)=
        Rlgl.DrawRenderBatchActive()
        let dt=min 0.1f (R.GetFrameTime())
        air<-shot.Air
        let tiles=if shot.Diorama.IsSome || shot.Chart.IsSome then [||] else cache.Pump(shot.Origin,radius,blocking)
        shown<-tiles.Length
        tris<-0;buildings<-0;roads<-0;waters<-0
        let view=fromGl(Rlgl.GetMatrixModelview())
        let projection=fromGl(Rlgl.GetMatrixProjection())
        lens<-view*projection
        pixel<-2.f/(float32(max 1 (snd size))*max 0.1f projection.M22)
        let _,inverse=Matrix4x4.Invert view
        eye<-V(inverse.M41,inverse.M42,inverse.M43)
        let ox,oz=shot.Origin
        // Near Osaka castle the water that matters is in the moats.
        let mirrorY=
            let fx,fz=float ox+float(shot.Focus.X-shot.Shift.X)/64.,float oz+float(shot.Focus.Z-shot.Shift.Z)/64.
            if abs(fx-fst Scene.castle)<1.1 && fz>snd Scene.castle-0.8 && fz<snd Scene.castle+1.6 then Scene.moat else -0.23f
        let offset (u,v)=V(float32(u-ox)*unit,0.f,float32(v-oz)*unit)
        let sun,texel=sunView shot
        let box (key,t:Tile)=
            let p=offset key+shot.Shift
            p+V(0.f,-2.4f,0.f),p+V(unit,t.Plot.Solid.Top+3.2f,unit)
        let inReach (key,t:Tile)=
            let p=offset key+shot.Shift+V(32.f,0.f,32.f)
            let d=p-shot.Focus
            sqrt(d.X*d.X+d.Z*d.Z)<shot.Reach+46.f
        let near=tiles |> Array.filter inReach
        // Nearest first: what stands behind is then thrown away before it is shaded.
        let seen=
            near |> Array.filter(fun t->let a,b=box t in fits lens a b)
            |> Array.sortBy(fun (key,_)->V.DistanceSquared(offset key+shot.Shift+V(32.f,0.f,32.f),eye))
        for _,t in seen do
            tris<-tris+t.Triangles;buildings<-buildings+t.Plot.Buildings;roads<-roads+t.Plot.Roads;waters<-waters+t.Plot.Waters
        Rlgl.EnableDepthTest()
        Rlgl.EnableDepthMask()
        Rlgl.DisableColorBlend()
        Rlgl.DisableBackfaceCulling()
        Clock.mark "start"
        // Sun depth ------------------------------------------------------------
        bindFramebuffer shadow.Id
        Rlgl.Viewport(0,0,shadow.Size,shadow.Size)
        glClear 0x100u
        glEnable 0x8037u
        glPolygonOffset(1.1f,2.f)
        let lit=near |> Array.filter(fun t->let a,b=box t in fits sun a b)
        common depth sun eye shot sun texel
        for key,t in lit do
            tileUniforms depth shot key (offset key)
            visible sun (offset key+shot.Shift) t.Built (drawRange t.Mass)
        still depth
        for p in shot.Pieces do
            if p.Casts && p.Slice.W<0.5f then
                depth.Set("model",p.Pose)
                drawBatch p.Mesh
        for mesh,m in shot.Casters do
            depth.Set("model",m)
            drawBatch mesh
        if shot.Pieces |> List.exists(fun p->p.Casts && p.Slice.W>0.5f) then
            common cutDepth sun eye shot sun texel
            for p in shot.Pieces do
                if p.Casts && p.Slice.W>0.5f then
                    cutDepth.Set("model",p.Pose)
                    cutDepth.Set("slice",p.Slice)
                    drawBatch p.Mesh
        common treeDepth sun eye shot sun texel
        for key,t in lit do
            tileUniforms treeDepth shot key (offset key)
            for i in 0..t.Far.Length-1 do visible sun (offset key+shot.Shift) t.Grown[i] (drawCrowdRange t.Far[i])
        let loose (s:Shader) (things:(Crowd*int)[])=
            still s
            s.Set("model",identity)
            for c,n in things do drawCrowd c n
        shot.Diorama |> Option.iter(fun d->loose treeDepth d.Shade)
        let groves (s:Shader)=
            still s
            for p in shot.Pieces do
                if p.Grove.Number>0 then
                    s.Set("model",p.Pose)
                    s.Set("slice",p.Slice)
                    drawCrowd p.Grove p.Grove.Number
            s.Set("slice",Vector4.Zero)
        groves treeDepth
        common propDepth sun eye shot sun texel
        for key,t in lit do
            tileUniforms propDepth shot key (offset key)
            for c in t.Things do drawCrowd c c.Number
        still propDepth
        strays propDepth shot
        shot.Diorama |> Option.iter(fun d->loose propDepth d.Things)
        glDisable 0x8037u
        Clock.mark "shadow"
        // The vehicle stays legible behind whatever cannot give way: some samples of each pixel show it regardless.
        let haunt()=
            let some=shot.Pieces |> List.filter(fun p->p.Ghost)
            if not some.IsEmpty then
                let draw()=
                    for p in some do
                        solid.Set("model",p.Pose)
                        drawBatch p.Mesh
                onlySamples 0b0010u
                glColorMask(0uy,0uy,0uy,0uy)
                glDepthRange(1.,1.)
                glDepthFunc 0x0207u
                draw()
                glDepthRange(0.,1.)
                glDepthFunc 0x0203u
                glColorMask(1uy,1uy,1uy,1uy)
                draw()
                onlySamples 0u
        // Main and mirrored passes ----------------------------------------------
        let scene (m:Matrix4x4) (from:V) (tiles:((int*int)*Tile)[]) mirrored=
            let clip=if mirrored then mirrorY+0.02f else -100.f
            // Surfaces that are only partly kept cover some of the samples.
            let sheer on=if not mirrored then (if on then glEnable 0x809Eu else glDisable 0x809Eu)
            // Things overlap many times over. The first pass settles which one is seen in every
            // sample, so that the second paints each of them only once.
            let twice cover paint=
                glColorMask(0uy,0uy,0uy,0uy)
                cover()
                glColorMask(1uy,1uy,1uy,1uy)
                sheer false
                Rlgl.DisableDepthMask()
                glDepthFunc 0x0202u
                paint()
                glDepthFunc 0x0203u
                Rlgl.EnableDepthMask()
                sheer true
            sheer true
            common solid m from shot sun texel
            solid.Set("clipBelow",clip)
            solid.Set("reliefOn",Vector2.One)
            solid.Sampler("signs",2,stock.Signs)
            solid.Set("pixel",pixel)
            solid.Set("slice",Vector4.Zero)
            let struct(front,rear)=shot.Frame
            let frame (s:Shader)=if not mirrored then s.Set("frameA",front);s.Set("frameB",rear)
            solid.Set("frameA",Vector4.Zero)
            let town (solid:Shader)=
                frame solid
                for key,t in tiles do
                    tileUniforms solid shot key (offset key)
                    solid.Set("metre",t.Plot.Metre)
                    solid.Sampler("relief",0,t.Relief)
                    visible m (offset key+shot.Shift) t.Built (drawRange t.Mass)
            if mirrored then town solid
            else
                common solidCover m from shot sun texel
                solidCover.Set("clipBelow",clip)
                solidCover.Set("reliefOn",Vector2.One)
                solidCover.Set("pixel",pixel)
                twice (fun ()->town solidCover) (fun ()->
                    solid.Use()
                    town solid)
            // The ground comes after the town that hides much of it.
            if not mirrored then
                common ground m from shot sun texel
                ground.Set("metre",7.7f)
                for key,t in tiles do
                    tileUniforms ground shot key (offset key)
                    ground.Set("metre",t.Plot.Metre)
                    ground.Set("axis",t.Plot.Axis)
                    ground.Sampler("relief",0,t.Relief)
                    ground.Sampler("cover",1,t.Cover)
                    ground.Sampler("lots",2,t.Lots)
                    drawBatch t.Land
                Clock.mark "ground"
            solid.Use()
            still solid
            // The upper deck and the members of a bridge open where they hide the train.
            for p in shot.Pieces do
                if p.Sheer then
                    solid.Set("model",p.Pose)
                    solid.Set("slice",p.Slice)
                    drawBatch p.Mesh
            solid.Set("frameA",Vector4.Zero)
            sheer false
            if not mirrored then haunt()
            shot.Diorama |> Option.iter(fun d->solid.Set("metre",d.Metre))
            for p in shot.Pieces do
              if not p.Sheer then
                solid.Set("model",p.Pose)
                solid.Set("slice",p.Slice)
                drawBatch p.Mesh
            if not mirrored then Clock.mark "solid"
            common prop m from shot sun texel
            prop.Set("clipBelow",clip)
            prop.Set("reliefOn",Vector2.One)
            frame prop
            sheer true
            for key,t in tiles do
                tileUniforms prop shot key (offset key)
                prop.Sampler("relief",0,t.Relief)
                for c in t.Things do drawCrowd c c.Number
            still prop
            prop.Set("frameA",Vector4.Zero)
            prop.Set("hatch",shot.Hatch)
            strays prop shot
            prop.Set("hatch",Vector4.Zero)
            shot.Diorama |> Option.iter(fun d->loose prop d.Things)
            if not mirrored then Clock.mark "props"
            let plant (tree:Shader)=
                common tree m from shot sun texel
                tree.Set("clipBelow",clip)
                tree.Sampler("leaves",1,stock.Leaves)
                frame tree
                for key,t in tiles do
                    tileUniforms tree shot key (offset key)
                    let o=offset key+shot.Shift
                    for i in 0..t.Near.Length-1 do
                        // Every leaf cluster for the trees at hand, fewer and larger ones further
                        // away, and whole crowns towards the horizon and on the water.
                        if t.Grown[i].Length>0 then
                            if mirrored then visible m o t.Grown[i] (drawCrowdRange t.Far[i])
                            else
                                let pick low high (c:Crowd)=
                                    visible m o (t.Grown[i] |> Array.filter(fun p->let d=V.Distance((p.Lo+p.Hi)*0.5f+o,from) in d>=low && d<high)) (drawCrowdRange c)
                                pick 0.f 46.f t.Near[i]
                                pick 46.f 140.f t.Middle[i]
                                pick 140.f 1e9f t.Far[i]
                groves tree
                shot.Diorama |> Option.iter(fun d->loose tree (if mirrored then d.Shade else d.Trees))
            if mirrored then plant tree else twice (fun ()->plant treeCover) (fun ()->plant tree)
            if not mirrored then Clock.mark "trees"
            sheer false
        let wet=shot.Diorama.IsSome || seen |> Array.exists(fun (_,t)->t.Sheet.Count>0)
        // The reflection is a whole town drawn once more: only when some water was to be seen.
        if wet && (blocking || shot.Diorama.IsSome || puddle.Any) then
            let flip=Matrix4x4(1.f,0.f,0.f,0.f, 0.f,-1.f,0.f,0.f, 0.f,0.f,1.f,0.f, 0.f,2.f*mirrorY,0.f,1.f)
            let m=flip*lens
            let from=V(eye.X,2.f*mirrorY-eye.Y,eye.Z)
            let t=mirror.Value
            bindFramebuffer t.Id
            Rlgl.Viewport(0,0,t.Width,t.Height)
            glClearColor(0.f,0.f,0.f,0.f)
            glClear 0x4100u
            scene m from (near |> Array.filter(fun t->let a,b=box t in fits m a b)) true
        Clock.mark "mirror"
        target()
        // Sky ---------------------------------------------------------------------
        Rlgl.DisableDepthTest()
        Rlgl.DisableDepthMask()
        common heaven lens eye shot sun texel
        let _,back=Matrix4x4.Invert lens
        heaven.Set("unproject",back)
        heaven.Set("cloud",Vector4(3.1f,1.7f,0.50f,0.f))
        fullscreen()
        Rlgl.EnableDepthTest()
        Rlgl.EnableDepthMask()
        Clock.mark "sky"
        // Country beyond the tiles --------------------------------------------------
        let fx=float32((float ox+float(shot.Focus.X-shot.Shift.X)/64.-215.*256.)/4864.)
        let fz=float32((float oz+float(shot.Focus.Z-shot.Shift.Z)/64.-91.*256.)/5120.)
        match shot.Chart with
        | Some c->
            common chart lens eye shot sun texel
            chart.Set("geo",c.Geo)
            chart.Set("chart",c.Relief)
            chart.Set("wake",c.Wake)
            chart.Sampler("islands",0,islands.Id)
            chart.Sampler("cover",4,census)
            drawBatch sheet.Value
        | None->
            if shot.Diorama.IsNone then
                country.Tend(float ox+float(shot.Focus.X-shot.Shift.X)/64.,float oz+float(shot.Focus.Z-shot.Shift.Z)/64.,dt,blocking)
                let cx,cz=country.Corner
                let place (s:Shader)=
                    s.Set("realm",Vector4(float32(cx-ox)*64.f+shot.Shift.X,float32(cz-oz)*64.f+shot.Shift.Z,1.f/Rail3D.Realm.span,country.Strength))
                    s.Set("middle_",Vector4(shot.Focus.X,shot.Focus.Z,country.Level,float32(radius+1)*64.f))
                    s.Set("climb",1.12f/Survey.metreAt oz)
                    s.Sampler("heights",4,country.Ground)
                    s.Sampler("covers",5,country.Cover)
                common far lens eye shot sun texel
                place far
                far.Set("model",Matrix4x4.CreateTranslation(V(shot.Focus.X,0.f,shot.Focus.Z)))
                far.Set("geo",Vector4(fx,fz,1.f/(64.f*4864.f),1.f/(64.f*5120.f)))
                far.Sampler("islands",0,islands.Id)
                far.Sampler("census",6,census)
                far.Set("middle",Vector4(shot.Focus.X,shot.Focus.Z,float32(ox&&&255)*64.f-shot.Shift.X,float32(oz&&&255)*64.f-shot.Shift.Z))
                far.Set("grid",Vector2(float32(ox&&&127)*64.f-shot.Shift.X,float32(oz&&&127)*64.f-shot.Shift.Z))
                let side=2*min 3 radius+1
                far.Set("plots",Vector4(shot.Shift.X-float32(side/2)*64.f,shot.Shift.Z-float32(side/2)*64.f,float32 side,0.f))
                for i in 0..side*side-1 do
                    let key=ox+i%side-side/2,oz+i/side-side/2
                    far.Set(haveNames[i],if tiles |> Array.exists(fun (k,_)->k=key) then 1.f else 0.f)
                numbered(farRings*farSides*6)
                Clock.mark "far"
                // Real houses and woods between the detailed towns and the horizon.
                let ready=HashSet(tiles |> Seq.map fst)
                let around=
                    [|for KeyValue(key,struct(c,g)) in country.Houses do
                        if not(ready.Contains key) then
                            let p=offset key+shot.Shift
                            let up=140.f
                            if fits lens (p+V(0.f,-8.f,0.f)) (p+V(unit,up,unit)) then
                                let d=V.Distance(p+V(32.f,0.f,32.f),V(shot.Focus.X,0.f,shot.Focus.Z))
                                yield struct(p,c,g,d)|]
                common home lens eye shot sun texel
                place home
                home.Set("skip",Vector4.Zero)
                for struct(p,c,g,_) in around do
                    home.Set("model",Matrix4x4.CreateTranslation p)
                    home.Set("grown",g*g*(3.f-2.f*g))
                    drawCrowd c c.Number
                if country.Strength>0.f then
                    // Only towers rise above the haze further out.
                    let inner=float32 Rail3D.Realm.ring*64.f
                    let t=offset(ox,oz)+shot.Shift+V(32.f,0.f,32.f)
                    home.Set("skip",Vector4(t.X-inner,t.Z-inner,t.X+inner,t.Z+inner))
                    home.Set("model",Matrix4x4.CreateTranslation(V(float32(cx-ox)*64.f,0.f,float32(cz-oz)*64.f)+shot.Shift))
                    home.Set("grown",country.Strength)
                    drawCrowd country.Spires country.Spires.Number
                    common copse lens eye shot sun texel
                    place copse
                    copse.Set("grown",country.Strength)
                    for struct(p,_,_,d) in around do
                        copse.Set("model",Matrix4x4.CreateTranslation p)
                        let part=Math.Clamp(1.35f-d/520.f,0.35f,1.f)
                        drawCrowd country.Copse (int(float32 country.Copse.Number*part))
        Clock.mark "homes"
        scene lens eye seen false
        if wet then
            common water lens eye shot sun texel
            water.Set("mirrorInfo",Vector4(1.f/float32(fst size),1.f/float32(snd size),1.f,0.f))
            water.Set("seas",Vector4.Zero)
            water.Sampler("mirror",3,mirror.Value.Colour)
            if shot.Cuts.Length>0 then glEnable 0x809Eu
            puddle.Start()
            for key,t in seen do
                if t.Sheet.Count>0 then
                    tileUniforms water shot key (offset key)
                    // A river mouth turns into the sea without an edge at the border of the tile.
                    let own=t.Plot.Sea
                    let sea x z=match cache.Tiles.TryGetValue((fst key+x,snd key+z)) with | true,n when n.Sheet.Count>0->n.Plot.Sea | _->own
                    let corner x z=(own+sea x 0+sea 0 z+sea x z)*0.25f
                    water.Set("seas",Vector4(corner -1 -1,corner 1 -1,corner -1 1,corner 1 1))
                    water.Sampler("cover",1,t.Cover)
                    drawBatch t.Sheet
            puddle.Stop()
            glDisable 0x809Eu
            match shot.Diorama with
            | Some d->
                still water
                water.Set("model",identity)
                water.Set("coverMap",d.CoverMap)
                water.Set("mirrorInfo",Vector4(1.f/float32(fst size),1.f/float32(snd size),1.f,1.f))
                water.Set("seas",Vector4.One)
                water.Sampler("cover",1,d.Cover)
                drawBatch d.Sheet
                water.Set("coverMap",V.Zero)
            | None->()
        Clock.mark "water"
        for slot in 0..7 do bindTexture slot 0u
        Rlgl.DisableVertexArray()
        Rlgl.DisableShader()
        Rlgl.EnableColorBlend()
        Rlgl.EnableBackfaceCulling()
    interface IDisposable with
        member _.Dispose()=
            (cache:>IDisposable).Dispose()
            (stock:>IDisposable).Dispose()
            for s in [solid;solidCover;ground;water;tree;treeCover;prop;heaven;far;home;copse;depth;chart;cutDepth;treeDepth;propDepth;bright;finish] do (s:>IDisposable).Dispose()
            (shadow:>IDisposable).Dispose()
            (puddle:>IDisposable).Dispose()
            Frame.close()
            mirror |> Option.iter(fun c->(c:>IDisposable).Dispose())
            for g in glows do (g:>IDisposable).Dispose()
            (country:>IDisposable).Dispose()
            for c in snd wreck do disperse c
            for m in fst wreck do free m
            Rlgl.UnloadTexture islands.Id
            Rlgl.UnloadTexture census
            kept |> Option.iter(fun c->(c:>IDisposable).Dispose())
