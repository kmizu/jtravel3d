module Rail3D.Timing
open System
open System.Runtime.InteropServices
open Raylib_cs

// GL_TIME_ELAPSED includes graphics work for the map, models, labels and HUD.
// Read after finishing the frame. The measurement does not span SwapBuffers.
[<DllImport("opengl32.dll",CharSet=CharSet.Ansi,ExactSpelling=true)>]
extern nativeint wglGetProcAddress(string proc)
type Gen=delegate of int * uint32 byref ->unit
type Begin=delegate of uint32 * uint32 ->unit
type End=delegate of uint32 ->unit
type Read=delegate of uint32 * uint32 * uint64 byref->unit

let private load<'a when 'a :> Delegate> name =
    let p=wglGetProcAddress(name)
    if p=0n then failwith ("OpenGL timer unavailable "+name)
    Marshal.GetDelegateForFunctionPointer<'a>(p)
type GpuTimer()=
    let gen=load<Gen> "glGenQueries"
    let start=load<Begin> "glBeginQuery"
    let finish=load<End> "glEndQuery"
    let query=load<Read> "glGetQueryObjectui64v"
    let free=load<Gen> "glDeleteQueries"
    let mutable id=0u
    do gen.Invoke(1,&id)
    member _.Start()=start.Invoke(0x88BFu,id)
    member _.Stop()=
        Rlgl.DrawRenderBatchActive()
        finish.Invoke(0x88BFu)
    member _.Result()=
        let mutable ns=0UL
        query.Invoke(id,0x8866u,&ns)
        float ns/1e6
    interface IDisposable with member _.Dispose()=free.Invoke(1,&id)

