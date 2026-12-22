module Rail3D.Gpu

open System
open System.Collections.Generic
open System.Numerics
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop
open Raylib_cs

// raylib covers most of what the map needs. The few GL entry points below add
// multisampled HDR targets, hardware depth comparison and occlusion silhouettes.
[<DllImport("opengl32.dll",CharSet=CharSet.Ansi,ExactSpelling=true)>]
extern nativeint private wglGetProcAddress(string proc)
[<DllImport("opengl32.dll")>]
extern void glEnable(uint32 cap)
[<DllImport("opengl32.dll")>]
extern void glDisable(uint32 cap)
[<DllImport("opengl32.dll")>]
extern void glDepthFunc(uint32 mode)
[<DllImport("opengl32.dll")>]
extern void glDepthRange(float near,float far)
[<DllImport("opengl32.dll")>]
extern void glColorMask(byte r,byte g,byte b,byte a)
[<DllImport("opengl32.dll")>]
extern void glPolygonOffset(float32 factor,float32 units)
[<DllImport("opengl32.dll")>]
extern void private glBindTexture(uint32 target,uint32 id)
[<DllImport("opengl32.dll")>]
extern void private glTexParameteri(uint32 target,uint32 name,int value)
[<DllImport("opengl32.dll")>]
extern void private glTexParameterf(uint32 target,uint32 name,float32 value)
[<DllImport("opengl32.dll")>]
extern void private glTexImage2D(uint32 target,int level,int inner,int w,int h,int border,uint32 format,uint32 kind,nativeint data)
[<DllImport("opengl32.dll")>]
extern void private glTexSubImage2D(uint32 target,int level,int x,int y,int w,int h,uint32 format,uint32 kind,nativeint data)
[<DllImport("opengl32.dll")>]
extern void private glGenTextures(int n,uint32& id)
[<DllImport("opengl32.dll")>]
extern byte private glIsTexture(uint32 id)
[<DllImport("opengl32.dll")>]
extern void private glGetTexLevelParameteriv(uint32 target,int level,uint32 name,int& value)
[<DllImport("opengl32.dll")>]
extern void private glDrawBuffer(uint32 mode)
[<DllImport("opengl32.dll")>]
extern void private glReadBuffer(uint32 mode)
[<DllImport("opengl32.dll")>]
extern void private glDrawElements(uint32 mode,int count,uint32 kind,nativeint offset)
[<DllImport("opengl32.dll")>]
extern void glClear(uint32 mask)
[<DllImport("opengl32.dll")>]
extern void glClearColor(float32 r,float32 g,float32 b,float32 a)

type private Gen=delegate of int * uint32 byref->unit
type private Bind=delegate of uint32 * uint32->unit
type private Storage=delegate of uint32 * int * uint32 * int * int->unit
type private Attach=delegate of uint32 * uint32 * uint32 * uint32->unit
type private AttachTex=delegate of uint32 * uint32 * uint32 * uint32 * int->unit
type private Blit=delegate of int * int * int * int * int * int * int * int * uint32 * uint32->unit
type private Status=delegate of uint32->uint32
type private Mip=delegate of uint32->unit
type private Packed=delegate of uint32 * int * uint32 * int * int * int * int * nativeint->unit
type private Many=delegate of uint32 * int * uint32 * nativeint * int->unit
type private Known=delegate of uint32->byte
type private Ask=delegate of uint32 * uint32 * int byref->unit
let private load<'a when 'a :> Delegate> name =
    let p=wglGetProcAddress name
    if p=0n then failwithf "OpenGL 3.3 の機能 %s がありません" name
    Marshal.GetDelegateForFunctionPointer<'a> p
let private once f=lazy(f())
let private genFb=once(fun()->load<Gen> "glGenFramebuffers")
let private delFb=once(fun()->load<Gen> "glDeleteFramebuffers")
let private bindFb=once(fun()->load<Bind> "glBindFramebuffer")
let private genRb=once(fun()->load<Gen> "glGenRenderbuffers")
let private delRb=once(fun()->load<Gen> "glDeleteRenderbuffers")
let private bindRb=once(fun()->load<Bind> "glBindRenderbuffer")
let private storeRb=once(fun()->load<Storage> "glRenderbufferStorageMultisample")
let private attachRb=once(fun()->load<Attach> "glFramebufferRenderbuffer")
let private attachTex=once(fun()->load<AttachTex> "glFramebufferTexture2D")
let private blitFb=once(fun()->load<Blit> "glBlitFramebuffer")
let private status=once(fun()->load<Status> "glCheckFramebufferStatus")
let private maskSamples=once(fun()->load<Bind> "glSampleMaski")
let private manyElements=once(fun()->load<Many> "glDrawElementsInstanced")
let private packedImage=once(fun()->load<Packed> "glCompressedTexImage2D")
let private mipmap=once(fun()->load<Mip> "glGenerateMipmap")

let [<Literal>] private FB=0x8D40u
let [<Literal>] private TEX=0x0DE1u
let bindFramebuffer id=bindFb.Value.Invoke(FB,id)
/// Draw into some of the samples of each pixel only; every sample when the mask is zero.
let onlySamples (mask:uint32)=
    if mask=0u then glDisable 0x8E51u
    else
        glEnable 0x8E51u
        maskSamples.Value.Invoke(0u,mask)
let private texture inner format kind w h (data:nativeint) linear clamp=
    let mutable id=0u
    glGenTextures(1,&id)
    glBindTexture(TEX,id)
    glTexImage2D(TEX,0,inner,w,h,0,format,kind,data)
    let filter=if linear then 0x2601 else 0x2600
    glTexParameteri(TEX,0x2801u,filter)
    glTexParameteri(TEX,0x2800u,filter)
    let wrap=if clamp then 0x812F else 0x2901
    glTexParameteri(TEX,0x2802u,wrap)
    glTexParameteri(TEX,0x2803u,wrap)
    glBindTexture(TEX,0u)
    id
let private check name=
    let s=status.Value.Invoke FB
    if s<>0x8CD5u then failwithf "Framebuffer %s: %X" name s
let private newFb()=
    let mutable id=0u
    genFb.Value.Invoke(1,&id)
    bindFramebuffer id
    id
let private dropFb id=
    let mutable v=id
    delFb.Value.Invoke(1,&v)

/// A byte texture whose texels come straight from a tile worker.
let dataTexture channels size (data:byte[])=
    use pin=fixed data
    let inner,format=match channels with 1->0x8229,0x1903u | 2->0x822B,0x8227u | 4->0x8058,0x1908u | _->failwith "channels"
    // raylib leaves the unpack alignment at one, so one-channel rows are tight.
    texture inner format 0x1401u size size (NativePtr.toNativeInt pin) true true
/// A texture to be filled in slices: four bytes a texel, or one float when channels is zero.
let emptyTexture channels size=
    let inner,format,kind=if channels=0 then 0x822E,0x1903u,0x1406u else 0x8058,0x1908u,0x1401u
    texture inner format kind size size 0n true true
let pourBytes id size row rows (data:byte[])=
    use pin=fixed &data[row*size*4]
    glBindTexture(TEX,id)
    glTexSubImage2D(TEX,0,0,row,size,rows,0x1908u,0x1401u,NativePtr.toNativeInt pin)
    glBindTexture(TEX,0u)
let pourFloats id size (data:float32[])=
    use pin=fixed data
    glBindTexture(TEX,id)
    glTexSubImage2D(TEX,0,0,0,size,size,0x1903u,0x1406u,NativePtr.toNativeInt pin)
    glBindTexture(TEX,0u)
let mipmaps id=
    glBindTexture(TEX,id)
    mipmap.Value.Invoke TEX
    glTexParameteri(TEX,0x2801u,0x2703)
    glTexParameterf(TEX,0x84FEu,8.f)
    glBindTexture(TEX,0u)
/// A picture of one channel, or of two that shaders read as red and alpha, with all of its smaller copies.
let slimTexture channels w h (data:byte[])=
    use pin=fixed data
    let inner,format=match channels with 1->0x8229,0x1903u | 2->0x822B,0x8227u | _->failwith "channels"
    let id=texture inner format 0x1401u w h (NativePtr.toNativeInt pin) true true
    glBindTexture(TEX,id)
    if channels=2 then glTexParameteri(TEX,0x8E45u,0x1904)
    mipmap.Value.Invoke TEX
    glTexParameteri(TEX,0x2801u,0x2703)
    glBindTexture(TEX,0u)
    id
/// White letters whose cover is the only thing stored: one byte a texel in place of raylib's two.
let letterTexture w h (data:byte[])=
    use pin=fixed data
    let id=texture 0x8229 0x1903u 0x1401u w h (NativePtr.toNativeInt pin) true true
    glBindTexture(TEX,id)
    for name,value in [0x8E42u,1;0x8E43u,1;0x8E44u,1;0x8E45u,0x1903] do glTexParameteri(TEX,name,value)
    glBindTexture(TEX,0u)
    id
/// Three-byte pixels in the common BC1 form: two colours and sixteen steps between them for
/// every four by four texels, an eighth of the plain size. Returns the squared error too.
let private squeeze w h (rgb:byte[])=
    let across,down=(w+3)/4,(h+3)/4
    let out=Array.zeroCreate<byte>(across*down*8)
    let errors=Array.zeroCreate<float> down
    System.Threading.Tasks.Parallel.For(0,down,fun by->
        let c=Array.zeroCreate<Vector3> 16
        let pick=Array.zeroCreate<int> 16
        let best=Array.zeroCreate<int> 16
        let palette=Array.zeroCreate<Vector3> 4
        let q5 (v:float32)=int(MathF.Round(Math.Clamp(v,0.f,255.f)*31.f/255.f))
        let q6 (v:float32)=int(MathF.Round(Math.Clamp(v,0.f,255.f)*63.f/255.f))
        let pack (v:Vector3)=(q5 v.X<<<11)|||(q6 v.Y<<<5)|||q5 v.Z
        let open_ (p:int)=
            let x,y,z=p>>>11,(p>>>5)&&&63,p&&&31
            Vector3(float32((x<<<3)|||(x>>>2)),float32((y<<<2)|||(y>>>4)),float32((z<<<3)|||(z>>>2)))
        let mutable total=0.
        for bx in 0..across-1 do
            let mutable mean=Vector3.Zero
            let mutable lo,hi=Vector3(255.f),Vector3.Zero
            for j in 0..3 do
                for i in 0..3 do
                    let o=3*(min (h-1) (4*by+j)*w+min (w-1) (4*bx+i))
                    let v=Vector3(float32 rgb[o],float32 rgb[o+1],float32 rgb[o+2])
                    c[4*j+i]<-v
                    mean<-mean+v
                    lo<-Vector3.Min(lo,v)
                    hi<-Vector3.Max(hi,v)
            mean<-mean/16.f
            let mutable axis=hi-lo
            if lo<>hi then
                // The long axis of the cloud of colours.
                let mutable a,b,d=Vector3.Zero,Vector3.Zero,Vector3.Zero
                for v in c do
                    let e=v-mean
                    a<-a+e*e.X;b<-b+e*e.Y;d<-d+e*e.Z
                axis<-(if a.LengthSquared()>=max (b.LengthSquared()) (d.LengthSquared()) then a elif b.LengthSquared()>=d.LengthSquared() then b else d)
                for _ in 1..5 do
                    let n=Vector3(Vector3.Dot(a,axis),Vector3.Dot(b,axis),Vector3.Dot(d,axis))
                    if n.LengthSquared()>1e-12f then axis<-Vector3.Normalize n
            let mutable near_,far_=Single.MaxValue,Single.MinValue
            for v in c do
                let t=Vector3.Dot(v-mean,axis)
                near_<-min near_ t
                far_<-max far_ t
            let mutable p,q=mean+axis*far_,mean+axis*near_
            if lo=hi then p<-mean;q<-mean
            let mutable least=Single.MaxValue
            let mutable first,second=0,0
            let mutable turn=0
            while turn<3 do
                let mutable x,y=pack p,pack q
                if x<y then
                    let t=x
                    x<-y;y<-t
                palette[0]<-open_ x
                palette[1]<-open_ y
                palette[2]<-(palette[0]*2.f+palette[1])/3.f
                palette[3]<-(palette[0]+palette[1]*2.f)/3.f
                let mutable sum=0.f
                for i in 0..15 do
                    let mutable k,m=0,Single.MaxValue
                    for n in 0..(if x=y then 0 else 3) do
                        let e=Vector3.DistanceSquared(c[i],palette[n])
                        if e<m then m<-e;k<-n
                    pick[i]<-k
                    sum<-sum+m
                if sum<least then
                    least<-sum
                    first<-x;second<-y
                    Array.blit pick 0 best 0 16
                    // The ends that suit this choice of steps best.
                    let mutable aa,bb,ab=0.f,0.f,0.f
                    let mutable ax,bx=Vector3.Zero,Vector3.Zero
                    for i in 0..15 do
                        let u=match pick[i] with 0->1.f | 1->0.f | 2->2.f/3.f | _->1.f/3.f
                        aa<-aa+u*u;bb<-bb+(1.f-u)*(1.f-u);ab<-ab+u*(1.f-u)
                        ax<-ax+c[i]*u;bx<-bx+c[i]*(1.f-u)
                    let det=aa*bb-ab*ab
                    if abs det>1e-4f && x<>y then
                        p<-(ax*bb-bx*ab)/det
                        q<-(bx*aa-ax*ab)/det
                        turn<-turn+1
                    else turn<-3
                else turn<-3
            total<-total+float least
            let o=8*(by*across+bx)
            out[o]<-byte first;out[o+1]<-byte(first>>>8)
            out[o+2]<-byte second;out[o+3]<-byte(second>>>8)
            for j in 0..3 do out[o+4+j]<-byte(best[4*j]|||(best[4*j+1]<<<2)|||(best[4*j+2]<<<4)|||(best[4*j+3]<<<6))
        errors[by]<-total) |> ignore
    struct(out,Array.sum errors)
/// Every level of a picture, packed on the processor so that any thread can do it.
let packPicture w h (rgb:byte[])=
    let levels=ResizeArray<struct(int*int*byte[])>()
    let mutable w,h,data=w,h,rgb
    let mutable error=0.
    let mutable go=true
    while go do
        let struct(blocks,e)=squeeze w h data
        if levels.Count=0 then error<-sqrt(e/float(w*h*3))
        levels.Add(struct(w,h,blocks))
        if w=1 && h=1 then go<-false
        else
            let nw,nh=max 1 (w/2),max 1 (h/2)
            let next=Array.zeroCreate<byte>(nw*nh*3)
            let from,fw,fh=data,w,h
            System.Threading.Tasks.Parallel.For(0,nh,fun y->
                for x in 0..nw-1 do
                    for k in 0..2 do
                        let at i j=int from[3*(min (fh-1) (2*y+j)*fw+min (fw-1) (2*x+i))+k]
                        next[3*(y*nw+x)+k]<-byte((at 0 0+at 1 0+at 0 1+at 1 1+2)/4)) |> ignore
            w<-nw;h<-nh;data<-next
    struct(levels.ToArray(),error)
let packedTexture (levels:struct(int*int*byte[])[])=
    let mutable id=0u
    glGenTextures(1,&id)
    glBindTexture(TEX,id)
    levels |> Array.iteri(fun i (struct(w,h,data))->
        use pin=fixed data
        packedImage.Value.Invoke(TEX,i,0x83F0u,w,h,0,data.Length,NativePtr.toNativeInt pin))
    glTexParameteri(TEX,0x2801u,0x2703)
    glTexParameteri(TEX,0x2800u,0x2601)
    glTexParameteri(TEX,0x2802u,0x812F)
    glTexParameteri(TEX,0x2803u,0x812F)
    glBindTexture(TEX,0u)
    id
let mipTexture size (data:byte[])=
    use pin=fixed data
    let id=texture 0x8058 0x1908u 0x1401u size size (NativePtr.toNativeInt pin) true false
    glBindTexture(TEX,id)
    mipmap.Value.Invoke TEX
    glTexParameteri(TEX,0x2801u,0x2703)
    glTexParameterf(TEX,0x84FEu,8.f)
    glBindTexture(TEX,0u)
    id
let bindTexture slot id=
    Rlgl.ActiveTextureSlot slot
    glBindTexture(TEX,id)
    Rlgl.ActiveTextureSlot 0

/// Off-screen colour (16-bit float) with an optional sampled depth buffer.
type Target(w:int,h:int,depth:bool)=
    let fb=newFb()
    let colour=texture 0x881A 0x1908u 0x140Bu w h 0n true true
    let z=if depth then texture 0x81A6 0x1902u 0x1405u w h 0n false true else 0u
    do
        attachTex.Value.Invoke(FB,0x8CE0u,TEX,colour,0)
        if depth then attachTex.Value.Invoke(FB,0x8D00u,TEX,z,0)
        check "target"
        bindFramebuffer 0u
    member _.Id=fb
    member _.Colour=colour
    member _.Depth=z
    member _.Width=w
    member _.Height=h
    interface IDisposable with
        member _.Dispose()=
            Rlgl.UnloadTexture colour
            if z<>0u then Rlgl.UnloadTexture z
            dropFb fb

/// The scene is drawn here with real multisampling and resolved afterwards.
type Canvas(w:int,h:int,samples:int)=
    let fb=newFb()
    let buffer kind point=
        let mutable id=0u
        genRb.Value.Invoke(1,&id)
        bindRb.Value.Invoke(0x8D41u,id)
        storeRb.Value.Invoke(0x8D41u,samples,kind,w,h)
        attachRb.Value.Invoke(FB,point,0x8D41u,id)
        id
    let colour=buffer 0x881Au 0x8CE0u
    let depth=buffer 0x81A6u 0x8D00u
    do check "canvas";bindFramebuffer 0u
    let resolved=new Target(w,h,false)
    member _.Id=fb
    member _.Width=w
    member _.Height=h
    member _.Resolved=resolved
    /// raylib only needs the id and size to route its own drawing in here.
    member _.Texture=
        let mutable t=RenderTexture2D()
        t.Id<-fb
        t.Texture.Id<-resolved.Colour
        t.Texture.Width<-w
        t.Texture.Height<-h
        t.Texture.Mipmaps<-1
        t.Texture.Format<-PixelFormat.UncompressedR16G16B16A16
        t
    member _.Resolve()=
        bindFb.Value.Invoke(0x8CA8u,fb)
        bindFb.Value.Invoke(0x8CA9u,resolved.Id)
        blitFb.Value.Invoke(0,0,w,h,0,0,w,h,0x4000u,0x2600u)
        bindFramebuffer 0u
    /// Hands the finished picture to the window, or to a target of the same size.
    member _.Show(id)=
        bindFb.Value.Invoke(0x8CA8u,fb)
        bindFb.Value.Invoke(0x8CA9u,id)
        blitFb.Value.Invoke(0,0,w,h,0,0,w,h,0x4000u,0x2600u)
        bindFramebuffer id
    /// A copy of the last finished picture, while this one is being drawn.
    member _.Keep(t:Target)=
        bindFb.Value.Invoke(0x8CA8u,resolved.Id)
        bindFb.Value.Invoke(0x8CA9u,t.Id)
        blitFb.Value.Invoke(0,0,w,h,0,0,t.Width,t.Height,0x4000u,0x2600u)
        bindFramebuffer fb
    interface IDisposable with
        member _.Dispose()=
            (resolved:>IDisposable).Dispose()
            dropFb fb
            for id in [colour;depth] do
                let mutable v=id
                delRb.Value.Invoke(1,&v)

/// Depth from the sun. The comparison sampler gives four filtered taps per read.
type ShadowMap(size:int)=
    let fb=newFb()
    // The sun looks through 260 units, so sixteen bits tell heights 3 cm apart.
    let z=texture 0x81A5 0x1902u 0x1405u size size 0n true true
    do
        glBindTexture(TEX,z)
        glTexParameteri(TEX,0x884Cu,0x884E)
        glTexParameteri(TEX,0x884Du,0x0203)
        glBindTexture(TEX,0u)
        attachTex.Value.Invoke(FB,0x8D00u,TEX,z,0)
        glDrawBuffer 0u
        glReadBuffer 0u
        check "shadow"
        bindFramebuffer 0u
    member _.Id=fb
    member _.Size=size
    member _.Depth=z
    interface IDisposable with
        member _.Dispose()=
            Rlgl.UnloadTexture z
            dropFb fb

/// The one multisampled picture of the program. The town, and after it the signs and buttons, are
/// drawn into the same samples; the window itself needs none of its own.
module Frame=
    let mutable private canvas:Canvas voption=ValueNone
    let mutable private copy:Target voption=ValueNone
    let mutable private inside=false
    let current()=
        let w,h=max 8 (Raylib.GetRenderWidth()),max 8 (Raylib.GetRenderHeight())
        match canvas with
        | ValueSome c when c.Width=w && c.Height=h->c
        | old->
            match old with ValueSome c->(c:>IDisposable).Dispose() | _->()
            let c=new Canvas(w,h,4)
            canvas<-ValueSome c
            if inside then bindFramebuffer c.Id
            c
    let start()=
        Raylib.BeginDrawing()
        let c=current()
        inside<-true
        bindFramebuffer c.Id
    let finish()=
        Rlgl.DrawRenderBatchActive()
        inside<-false
        current().Show 0u
        Raylib.EndDrawing()
    /// The picture as it stands, for tests and films.
    let picture()=
        Rlgl.DrawRenderBatchActive()
        let c=current()
        let t=
            match copy with
            | ValueSome t when t.Width=c.Width && t.Height=c.Height->t
            | _->
                match copy with ValueSome t->(t:>IDisposable).Dispose() | _->()
                let t=new Target(c.Width,c.Height,false)
                copy<-ValueSome t
                t
        c.Show t.Id
        let image=Raylib.LoadImageFromScreen()
        bindFramebuffer(if inside then c.Id else 0u)
        image
    let close()=
        match canvas with ValueSome c->(c:>IDisposable).Dispose() | _->()
        match copy with ValueSome t->(t:>IDisposable).Dispose() | _->()
        canvas<-ValueNone
        copy<-ValueNone

/// System.Numerics stores row vectors; the raylib structure is its transpose.
let toGl (m:Matrix4x4)=Matrix4x4.Transpose m
let fromGl (m:Matrix4x4)=Matrix4x4.Transpose m

type Shader(name:string,vertex:string,fragment:string)=
    let shader=Raylib.LoadShaderFromMemory(vertex,fragment)
    do if shader.Id=0u || shader.Id=Rlgl.GetShaderIdDefault() then failwithf "Shader %s" name
    let places=Dictionary<string,int>()
    let at key=
        match places.TryGetValue key with
        | true,v->v
        | _->
            let v=Raylib.GetShaderLocation(shader,key)
            places[key]<-v
            v
    member _.Raw=shader
    member _.Use()=Rlgl.EnableShader shader.Id
    member _.Set(key,v:float32)=
        let i=at key
        if i>=0 then
            let mutable x=v
            Rlgl.SetUniform(i,NativePtr.toVoidPtr &&x,0,1)
    member _.Set(key,v:Vector2)=
        let i=at key
        if i>=0 then
            let mutable x=v
            Rlgl.SetUniform(i,NativePtr.toVoidPtr &&x,1,1)
    member _.Set(key,v:Vector3)=
        let i=at key
        if i>=0 then
            let mutable x=v
            Rlgl.SetUniform(i,NativePtr.toVoidPtr &&x,2,1)
    member _.Set(key,v:Vector4)=
        let i=at key
        if i>=0 then
            let mutable x=v
            Rlgl.SetUniform(i,NativePtr.toVoidPtr &&x,3,1)
    member _.Set(key,v:Matrix4x4)=
        let i=at key
        if i>=0 then Rlgl.SetUniformMatrix(i,toGl v)
    member _.Sampler(key,slot:int,texture:uint32)=
        let i=at key
        if i>=0 then
            let mutable x=slot
            Rlgl.SetUniform(i,NativePtr.toVoidPtr &&x,4,1)
            bindTexture slot texture
    interface IDisposable with member _.Dispose()=Raylib.UnloadShader shader

/// One vertex of the city. The centre lets a whole building move as one body.
[<Struct;StructLayout(LayoutKind.Sequential,Pack=1)>]
type Vertex=
    val P:Vector3
    val N:uint32
    val C:Color
    val Centre:Vector2
    val UV:Vector2
    val A:Half
    val B:Half
    val D:Half
    val E:Half
    new(p,n,c,centre,uv,a:float32,b:float32,d:float32,e:float32)=
        {P=p;N=n;C=c;Centre=centre;UV=uv;A=Half.op_Explicit a;B=Half.op_Explicit b;D=Half.op_Explicit d;E=Half.op_Explicit e}
let vertexBytes=44
let packNormal (n:Vector3) (code:int)=
    let b (v:float32)=uint32(byte(sbyte(Math.Clamp(v,-1.f,1.f)*127.f)))
    b n.X ||| (b n.Y <<< 8) ||| (b n.Z <<< 16) ||| (uint32(byte code) <<< 24)

/// Kind is the type of the indices, or zero when the corners simply follow one another.
type Batch={Vao:uint32;Vbo:uint32;Ebo:uint32;Kind:uint32;Count:int}
let noBatch={Vao=0u;Vbo=0u;Ebo=0u;Kind=0u;Count=0}
/// Equal corners are stored once and named by number.
type Welded={Points:Vertex[];Short:uint16[];Long:uint32[]}
    with
    member m.Count=m.Short.Length+m.Long.Length
    member m.Kind=if m.Long.Length>0 then 0x1405u else 0x1403u
let weld (data:ResizeArray<Vertex>)=
    let n=data.Count
    if n=0 then {Points=[||];Short=[||];Long=[||]} else
    let words=MemoryMarshal.Cast<Vertex,uint32>(CollectionsMarshal.AsSpan data)
    let wide=vertexBytes/4
    let bits=max 4 (BitOperations.Log2(uint32 n)+2)
    let mask=(1<<<bits)-1
    let table=Buffers.ArrayPool<int>.Shared.Rent(mask+1)
    Array.Clear(table,0,mask+1)
    let first=Buffers.ArrayPool<int>.Shared.Rent n          // where each kept corner stands in the list
    let order=Array.zeroCreate<uint32> n
    let mutable count=0
    for i in 0..n-1 do
        let own=words.Slice(i*wide,wide)
        let mutable h=2166136261u
        for w in own do h<-BitOperations.RotateLeft((h^^^w)*0x9E3779B1u,13)
        let mutable slot=int((h^^^(h>>>15))*0x85EBCA77u>>>(32-bits)) &&& mask
        let mutable found= -1
        while found<0 do
            let k=table[slot]-1
            if k<0 then
                table[slot]<-count+1
                first[count]<-i
                found<-count
                count<-count+1
            elif own.SequenceEqual(words.Slice(first[k]*wide,wide)) then found<-k
            else slot<-(slot+1)&&&mask
        order[i]<-uint32 found
    let points=Array.zeroCreate<Vertex> count
    for k in 0..count-1 do points[k]<-data[first[k]]
    Buffers.ArrayPool<int>.Shared.Return table
    Buffers.ArrayPool<int>.Shared.Return first
    if count<=65536 then {Points=points;Short=Array.map uint16 order;Long=[||]} else {Points=points;Short=[||];Long=order}
/// A run of triangles, or of trees, that stands on one sixteenth of a tile, with the box around it.
[<Struct>]
type Part={First:int;Number:int;Lo:Vector3;Hi:Vector3}
/// Neighbouring cells follow each other, so that what is on the screen makes few runs.
let private cellOf (x:float32) (z:float32)=
    let i,j=Math.Clamp(int(x/16.f),0,3),Math.Clamp(int(z/16.f),0,3)
    (i&&&1)|||((j&&&1)<<<1)|||((i&&&2)<<<1)|||((j&&&2)<<<2)
let private runs (counts:int[]) (lo:Vector3[]) (hi:Vector3[])=
    let starts=Array.scan (+) 0 counts
    starts,[|for c in 0..15 do if counts[c]>0 then {First=starts[c];Number=counts[c];Lo=lo[c];Hi=hi[c]}|]
/// Sorts the triangles of a tile by place. A building stays together.
let sortMesh (m:Welded)=
    let n=m.Count/3
    if n=0 then struct(m,[||]) else
    let index i=if m.Long.Length>0 then int m.Long[i] else int m.Short[i]
    let cells=Array.zeroCreate<byte> n
    let counts=Array.zeroCreate<int> 16
    let lo,hi=Array.create 16 (Vector3(1e9f)),Array.create 16 (Vector3(-1e9f))
    for t in 0..n-1 do
        let a,b,c=m.Points[index(3*t)],m.Points[index(3*t+1)],m.Points[index(3*t+2)]
        let k=if a.Centre.X> -1000.f then cellOf a.Centre.X a.Centre.Y else cellOf ((a.P.X+b.P.X+c.P.X)/3.f) ((a.P.Z+b.P.Z+c.P.Z)/3.f)
        cells[t]<-byte k
        counts[k]<-counts[k]+3
        lo[k]<-Vector3.Min(lo[k],Vector3.Min(a.P,Vector3.Min(b.P,c.P)))
        hi[k]<-Vector3.Max(hi[k],Vector3.Max(a.P,Vector3.Max(b.P,c.P)))
    let starts,parts=runs counts lo hi
    let next=Array.copy starts
    let short,long=Array.zeroCreate<uint16> m.Short.Length,Array.zeroCreate<uint32> m.Long.Length
    for t in 0..n-1 do
        let k=int cells[t]
        let at=next[k]
        next[k]<-at+3
        for v in 0..2 do
            if long.Length>0 then long[at+v]<-m.Long[3*t+v] else short[at+v]<-m.Short[3*t+v]
    struct({m with Short=short;Long=long},parts)
let private attributes()=
    let set i n kind norm off=
        Rlgl.SetVertexAttribute(uint32 i,n,kind,CBool.op_Implicit (norm:bool),vertexBytes,off)
        Rlgl.EnableVertexAttribute(uint32 i)
    set 0 3 0x1406 false 0
    set 1 4 0x1400 false 12
    set 2 4 0x1401 true 16
    set 3 2 0x1406 false 20
    set 4 2 0x1406 false 28
    set 5 4 0x140B false 36
/// A mesh sent in slices, so that a heavy tile does not hold up the picture.
type Pouring(mesh:Welded)=
    let step=if mesh.Long.Length>0 then 4 else 2
    let batch=
        if mesh.Count=0 then noBatch else
        let vao=Rlgl.LoadVertexArray()
        Rlgl.EnableVertexArray vao |> ignore
        let nothing=NativePtr.toVoidPtr(NativePtr.nullPtr<byte>)
        // Buffers do not care what they are bound as while they are filled, and the array of
        // whoever was drawn last keeps its own numbers this way.
        let ebo=Rlgl.LoadVertexBuffer(nothing,mesh.Count*step,false)
        let vbo=Rlgl.LoadVertexBuffer(nothing,mesh.Points.Length*vertexBytes,false)
        attributes()
        Rlgl.EnableVertexBufferElement ebo
        Rlgl.DisableVertexArray()
        {Vao=vao;Vbo=vbo;Ebo=ebo;Kind=mesh.Kind;Count=mesh.Count}
    let mutable sent,named=0,0
    member _.Batch=batch
    member _.Done=sent>=mesh.Points.Length && named>=mesh.Count
    /// Sends at most so many vertices, or the numbers that go with them.
    member _.Pour most=
        let n=min most (mesh.Points.Length-sent)
        if n>0 then
            use pin=fixed &mesh.Points[sent]
            Rlgl.UpdateVertexBuffer(batch.Vbo,NativePtr.toVoidPtr pin,n*vertexBytes,sent*vertexBytes)
            sent<-sent+n
        else
            let n=int(min (int64 most*8L) (int64(mesh.Count-named)))
            if n>0 then
                if step=4 then
                    use pin=fixed &mesh.Long[named]
                    Rlgl.UpdateVertexBuffer(batch.Ebo,NativePtr.toVoidPtr pin,n*step,named*step)
                else
                    use pin=fixed &mesh.Short[named]
                    Rlgl.UpdateVertexBuffer(batch.Ebo,NativePtr.toVoidPtr pin,n*step,named*step)
                named<-named+n
    member p.Finish()=while not p.Done do p.Pour Int32.MaxValue
let upload (data:ResizeArray<Vertex>)=
    let p=Pouring(weld data)
    p.Finish()
    p.Batch
let free b=
    if b.Vao<>0u then
        Rlgl.UnloadVertexArray b.Vao
        Rlgl.UnloadVertexBuffer b.Vbo
        if b.Ebo<>0u then Rlgl.UnloadVertexBuffer b.Ebo
let drawBatch b=
    if b.Count>0 then
        Rlgl.EnableVertexArray b.Vao |> ignore
        if b.Kind=0u then Rlgl.DrawVertexArray(0,b.Count) else glDrawElements(4u,b.Count,b.Kind,0n)

let drawRange b first count=
    if count>0 then
        Rlgl.EnableVertexArray b.Vao |> ignore
        glDrawElements(4u,count,b.Kind,nativeint(first*(if b.Kind=0x1405u then 4 else 2)))

/// Trees, cars and poles share a mesh and keep their placement in a small buffer.
[<Struct;StructLayout(LayoutKind.Sequential,Pack=1)>]
type Spot=
    val P:Vector3
    val Scale:float32
    val Turn:float32
    val Seed:float32
    val Tint:Color
    new(p,s,t,k,c)={P=p;Scale=s;Turn=t;Seed=k;Tint=c}
let spotBytes=28
type Crowd={Array:uint32;Spots:uint32;Owner:bool;Vertices:int;Kind:uint32;Number:int}
let noCrowd={Array=0u;Spots=0u;Owner=false;Vertices=0;Kind=0u;Number=0}
let private placement first=
    let set i n kind norm off=Rlgl.SetVertexAttribute(uint32 i,n,kind,CBool.op_Implicit (norm:bool),spotBytes,first*spotBytes+off)
    set 6 4 0x1406 false 0
    set 7 2 0x1406 false 16
    set 8 4 0x1401 true 24
let sortSpots (spots:Spot[])=
    let counts=Array.zeroCreate<int> 16
    let lo,hi=Array.create 16 (Vector3(1e9f)),Array.create 16 (Vector3(-1e9f))
    for s in spots do
        let k=cellOf s.P.X s.P.Z
        counts[k]<-counts[k]+1
        lo[k]<-Vector3.Min(lo[k],s.P-Vector3(s.Scale*0.9f,0.2f,s.Scale*0.9f))
        hi[k]<-Vector3.Max(hi[k],s.P+Vector3(s.Scale*0.9f,s.Scale*1.7f,s.Scale*0.9f))
    let starts,parts=runs counts lo hi
    let next=Array.copy starts
    let sorted=Array.zeroCreate<Spot> spots.Length
    for s in spots do
        let k=cellOf s.P.X s.P.Z
        sorted[next[k]]<-s
        next[k]<-next[k]+1
    struct(sorted,parts)
let private gather (mesh:Batch) buffer number owner=
    let vao=Rlgl.LoadVertexArray()
    Rlgl.EnableVertexArray vao |> ignore
    Rlgl.EnableVertexBuffer mesh.Vbo
    attributes()
    if mesh.Ebo<>0u then Rlgl.EnableVertexBufferElement mesh.Ebo
    Rlgl.EnableVertexBuffer buffer
    placement 0
    for i in 6u..8u do
        Rlgl.EnableVertexAttribute i
        Rlgl.SetVertexAttributeDivisor(i,1)
    Rlgl.DisableVertexArray()
    {Array=vao;Spots=buffer;Owner=owner;Vertices=mesh.Count;Kind=mesh.Kind;Number=number}
let crowd (mesh:Batch) (spots:Spot[])=
    if spots.Length=0 then noCrowd else
    Rlgl.DisableVertexArray()
    use pin=fixed spots
    gather mesh (Rlgl.LoadVertexBuffer(NativePtr.toVoidPtr pin,spots.Length*spotBytes,true)) spots.Length true
/// Another mesh in the places of a crowd that is there already.
let double (mesh:Batch) (c:Crowd)=if c.Array=0u then noCrowd else gather mesh c.Spots c.Number false
let moveCrowd (c:Crowd) (spots:Spot[]) n=
    if n>0 then
        use pin=fixed spots
        Rlgl.UpdateVertexBuffer(c.Spots,NativePtr.toVoidPtr pin,n*spotBytes,0)
let disperse c=
    if c.Array<>0u then
        Rlgl.UnloadVertexArray c.Array
        if c.Owner then Rlgl.UnloadVertexBuffer c.Spots
let drawCrowd (c:Crowd) n=
    if n>0 && c.Array<>0u then
        Rlgl.EnableVertexArray c.Array |> ignore
        if c.Kind=0u then Rlgl.DrawVertexArrayInstanced(0,c.Vertices,n) else manyElements.Value.Invoke(4u,c.Vertices,c.Kind,0n,n)

/// Some of a crowd. Without base instances, which came after OpenGL 3.3, the placement is
/// pointed at the first one instead; whoever draws a crowd in ranges does so every time.
let drawCrowdRange (c:Crowd) first n=
    if n>0 && c.Array<>0u then
        Rlgl.EnableVertexArray c.Array |> ignore
        Rlgl.EnableVertexBuffer c.Spots
        placement first
        manyElements.Value.Invoke(4u,c.Vertices,c.Kind,0n,n)

/// Whether anything drawn between Start and Stop reached the screen, known a picture or two later.
type Glimpse()=
    let gen,start,stop,read,drop=load<Gen> "glGenQueries",load<Bind> "glBeginQuery",load<Mip> "glEndQuery",load<Ask> "glGetQueryObjectiv",load<Gen> "glDeleteQueries"
    let mutable id=0u
    let mutable waiting,running,any=false,false,true
    do gen.Invoke(1,&id)
    /// True until the graphics card has said otherwise.
    member _.Any=
        if waiting then
            let mutable v=0
            read.Invoke(id,0x8867u,&v)
            if v<>0 then
                read.Invoke(id,0x8866u,&v)
                any<-v<>0
                waiting<-false
        any
    member _.Start()=
        if not waiting then
            start.Invoke(0x8C2Fu,id)
            running<-true
    member _.Stop()=
        if running then
            stop.Invoke 0x8C2Fu
            running<-false
            waiting<-true
    member _.Forget()=any<-true
    interface IDisposable with member _.Dispose()=drop.Invoke(1,&id)

let private blank=lazy(Rlgl.LoadVertexArray())
/// The corner positions come from gl_VertexID.
let fullscreen()=
    Rlgl.EnableVertexArray blank.Value |> ignore
    Rlgl.DrawVertexArray(0,3)
    Rlgl.DisableVertexArray()
/// Vertices without any data: the shader places them by their number.
let numbered n=
    Rlgl.EnableVertexArray blank.Value |> ignore
    Rlgl.DrawVertexArray(0,n)
    Rlgl.DisableVertexArray()
let screenVertex="""#version 330
out vec2 uv;
void main(){
 vec2 p=vec2((gl_VertexID<<1)&2,gl_VertexID&2);
 uv=p;
 gl_Position=vec4(p*2.-1.,0.,1.);
}"""

/// Time stamps between the passes of a picture, for tests. The middle value of many pictures
/// stays steady even when another program shares the graphics card.
module Clock=
    type private Stamp=delegate of uint32 * uint32->unit
    type private Read=delegate of uint32 * uint32 * uint64 byref->unit
    let mutable On=false
    let private list=ResizeArray<struct(string*uint32)>()
    let private make=lazy(load<Gen> "glGenQueries",load<Stamp> "glQueryCounter",load<Read> "glGetQueryObjectui64v",load<Gen> "glDeleteQueries")
    let mark name=
        if On then
            let gen,stamp,_,_=make.Value
            let mutable id=0u
            gen.Invoke(1,&id)
            stamp.Invoke(id,0x8E28u)
            list.Add(struct(name,id))
    let report()=
        let _,_,read,drop=make.Value
        let times=Dictionary<string,ResizeArray<float>>()
        let mutable last=0UL
        for struct(name,id) in list do
            let mutable t=0UL
            read.Invoke(id,0x8866u,&t)
            if name<>"start" then
                if not(times.ContainsKey name) then times[name]<-ResizeArray()
                times[name].Add(float(t-last)/1e6)
            last<-t
            let mutable v=id
            drop.Invoke(1,&v)
        list.Clear()
        let middle=[|for KeyValue(name,v) in times -> name,(let a=v.ToArray() |> Array.sort in a[a.Length/2])|]
        sprintf "%.2f ms: %s" (Array.sumBy snd middle) (middle |> Array.map(fun (n,t)->sprintf "%s %.2f" n t) |> String.concat ", ")

/// Everything the driver holds for this program, asked from OpenGL itself: raylib's share included.
let inventory()=
    let mib (n:int64)=float n/1048576.
    let isBuffer,askBuffer,bindBuffer=load<Known> "glIsBuffer",load<Ask> "glGetBufferParameteriv",load<Bind> "glBindBuffer"
    let isRb,askRb=load<Known> "glIsRenderbuffer",load<Ask> "glGetRenderbufferParameteriv"
    let found=ResizeArray<struct(string*int64)>()
    for id in 1u..4000u do
        if glIsTexture id<>0uy then
            glBindTexture(TEX,id)
            let ask level name=
                let mutable v=0
                glGetTexLevelParameteriv(TEX,level,name,&v)
                v
            let w,h=ask 0 0x1000u,ask 0 0x1001u
            if w>0 then
                let packed=ask 0 0x86A1u<>0
                let bits=[0x805Cu;0x805Du;0x805Eu;0x805Fu;0x884Au;0x88F1u] |> List.sumBy(ask 0)
                // Three-byte formats are stored in four, as every driver does.
                let texel=match (bits+7)/8 with 3->4 | n->n
                let mutable total=0L
                let mutable level=0
                while level<16 && ask level 0x1000u>0 do
                    total<-total+(if packed then int64(ask level 0x86A0u) else int64(ask level 0x1000u)*int64(ask level 0x1001u)*int64 texel)
                    level<-level+1
                found.Add(struct(sprintf "texture %dx%d %s levels %d" w h (if packed then "compressed" else string texel+" B") level,total))
    glBindTexture(TEX,0u)
    let mutable buffers,number=0L,0
    let big=ResizeArray<int64>()
    for id in 1u..60000u do
        if isBuffer.Invoke id<>0uy then
            bindBuffer.Invoke(0x8892u,id)
            let mutable v=0
            askBuffer.Invoke(0x8892u,0x8764u,&v)
            buffers<-buffers+int64 v;number<-number+1;big.Add(int64 v)
    bindBuffer.Invoke(0x8892u,0u)
    found.Add(struct(sprintf "vertex buffers, %d (largest %s MiB)" number (big |> Seq.sortDescending |> Seq.truncate 6 |> Seq.map(fun b->sprintf "%.1f" (mib b)) |> String.concat " "),buffers))
    for id in 1u..200u do
        if isRb.Invoke id<>0uy then
            bindRb.Value.Invoke(0x8D41u,id)
            let ask name=
                let mutable v=0
                askRb.Invoke(0x8D41u,name,&v)
                v
            let bits=[0x8D50u;0x8D51u;0x8D52u;0x8D53u;0x8D54u;0x8D55u] |> List.sumBy ask
            let texel=match (bits+7)/8 with 3->4 | n->n
            let w,h,n=ask 0x8D42u,ask 0x8D43u,max 1 (ask 0x8CABu)
            found.Add(struct(sprintf "renderbuffer %dx%d %d B x%d samples" w h texel n,int64 w*int64 h*int64 texel*int64 n))
    bindRb.Value.Invoke(0x8D41u,0u)
    let groups=found |> Seq.groupBy(fun (struct(name,_))->name) |> Seq.map(fun (name,all)->name,Seq.length all,Seq.sumBy(fun (struct(_,b))->b) all) |> Seq.sortByDescending(fun (_,_,b)->b) |> Seq.toArray
    [|yield sprintf "TEST video memory %.1f MiB in OpenGL objects" (mib(groups |> Array.sumBy(fun (_,_,b)->b)))
      for name,n,b in groups do if b>524288L then yield sprintf "  %7.1f MiB  %d x %s" (mib b) n name|]
