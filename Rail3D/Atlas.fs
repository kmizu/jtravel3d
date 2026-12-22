module Rail3D.Atlas

open System
open System.IO
open System.IO.Compression
open System.Text
open System.Collections.Concurrent
open System.Numerics

let project (lon:float) (lat:float) =
    (lon+180.)/360.*65536.,(1.-Math.Asinh(tan(lat*Math.PI/180.))/Math.PI)*32768.
let unit = 64.f
let local (ox:int,oz:int) (x,y) = Vector3(float32(x-float ox)*unit,0.f,float32(y-float oz)*unit)

type Cursor(buf:byte[],first:int,limit:int) =
    let mutable i=first
    new(buf:byte[])=Cursor(buf,0,buf.Length)
    member _.More=i<limit
    member _.Pos=i
    member _.Data=buf
    member _.Var() =
        let mutable n=0L
        let mutable s=0
        let mutable go=true
        while go do
            let b=buf[i]
            i<-i+1
            n<-n ||| ((int64 b &&& 127L) <<< s)
            go<-b>=128uy
            s<-s+7
        n
    member this.Int()=int(this.Var())
    member this.Signed()=
        let n=this.Int()
        (n >>> 1) ^^^ -(n &&& 1)
    member this.Part()=
        let n=this.Int()
        let p=i
        i<-i+n
        Cursor(buf,p,i)
    member _.Single()=
        let v=BitConverter.ToSingle(buf,i)
        i<-i+4
        v
    member _.Double()=
        let v=BitConverter.ToDouble(buf,i)
        i<-i+8
        v
    member this.Text()=
        let n=this.Int()
        i<-i+n
        Encoding.UTF8.GetString(buf,i-n,n)
    member this.Skip tag=
        match tag &&& 7 with
        | 0 -> this.Var() |> ignore
        | 1 -> i<-i+8
        | 2 -> let n=this.Int() in i<-i+n
        | 5 -> i<-i+4
        | _ -> failwith "Invalid vector tile"

let hilbert z x y =
    let mutable a,b=x,y
    let mutable s=1 <<< (z-1)
    let mutable id=((1L <<< (z*2))-1L)/3L
    while s>0 do
        let rx=if a &&& s = 0 then 0 else 1
        let ry=if b &&& s = 0 then 0 else 1
        id<-id+int64 s*int64 s*int64 ((rx*3) ^^^ ry)
        if ry=0 then
            if rx=1 then
                a<-s-1-a
                b<-s-1-b
            let t=a
            a<-b
            b<-t
        s<-s/2
    id

type Entry={ Id:int64; Count:int; Bytes:int; Offset:int64 }
let directory bytes =
    let r=Cursor(bytes)
    let n=r.Int()
    let mutable id=0L
    let ids=Array.init n (fun _ -> id<-id+r.Var();id)
    let counts=Array.init n (fun _ -> r.Int())
    let sizes=Array.init n (fun _ -> r.Int())
    let mutable off=0L
    Array.init n (fun i ->
        let v=r.Var()
        off<-if v=0L && i>0 then off+int64 sizes[i-1] else v-1L
        {Id=ids[i];Count=counts[i];Bytes=sizes[i];Offset=off})
let checkMap path =
    use input=File.OpenRead(path)
    let h=Array.zeroCreate<byte> 127
    input.ReadExactly h
    let offset=BitConverter.ToUInt64(h,56)
    let size=BitConverter.ToUInt64(h,64)
    if Encoding.ASCII.GetString(h,0,7)<>"PMTiles" || h[7]<>3uy || offset<127UL || offset>=uint64 input.Length || size<>uint64 input.Length-offset then
        invalidOp (Path.GetFileName(path)+" の形式またはサイズが不正です。")

type Archive(path:string,?urban:Archive)=
    let file=File.OpenHandle(path,FileMode.Open,FileAccess.Read,FileShare.ReadWrite)
    let read offset len =
        let a=Array.zeroCreate<byte> len
        let mutable i=0
        while i<len do
            let count=RandomAccess.Read(file,a.AsSpan(i),offset+int64 i)
            if count=0 then failwith "地図ファイルが未完成です"
            i<-i+count
        a
    let header=read 0L 127
    do if Encoding.ASCII.GetString(header,0,7)<>"PMTiles" || header[7]<>3uy then failwith "Invalid PMTiles v3"
    let u i=BitConverter.ToInt64(header,i)
    let inflate offset n =
        use gz=new GZipStream(new MemoryStream(read offset n),CompressionMode.Decompress)
        use buf=new MemoryStream()
        gz.CopyTo(buf)
        buf.ToArray()
    let root=directory (inflate (u 8) (int (u 16)))
    let leaves=ConcurrentDictionary<int64,Entry[]>()
    member _.HasUrban=urban.IsSome
    member _.UrbanTile(x,y) =
        match urban with
        | Some s->s.Tile(16,x,y)
        | _->[||]
    member _.Tile(z,x,y)=
        let id=hilbert z x y
        let rec find (entries:Entry[])=
            let mutable lo,hi=0,entries.Length
            while lo<hi do
                let m=(lo+hi)/2
                if entries[m].Id<=id then lo<-m+1 else hi<-m
            if lo=0 then [||] else
            let e=entries[lo-1]
            if e.Count=0 then
                find(leaves.GetOrAdd(e.Offset,fun off->directory(inflate (u 40+off) e.Bytes)))
            elif id<e.Id+int64 e.Count then inflate (u 56+e.Offset) e.Bytes
            else [||]
        find root
    interface IDisposable with member _.Dispose()=file.Dispose()

type Feature={Layer:string; Kind:int; Code:int; Group:string; Size:string; Height:float32; Floors:int; Text:string; Level:int; Width:float32; Parts:Vector2[][]}

let value (r:Cursor)=
    match r.Int() with
    | 10 -> r.Text()
    | 21 -> string(r.Single())
    | 25 -> string(r.Double())
    | 32 | 40 -> string(r.Int())
    | 48 -> string(r.Signed())
    | _ -> ""

let parse (buf:byte[]) (yieldShape:Feature->unit)=
    let tile=Cursor(buf)
    while tile.More do
        let tag=tile.Int()
        if tag<>26 then tile.Skip tag else
        let layer=tile.Part()
        let mutable name=""
        let mutable extent=4096
        let keys,values=ResizeArray<string>(),ResizeArray<string>()
        let shapes=ResizeArray<Cursor>()
        while layer.More do
            match layer.Int() with
            | 10 -> name<-layer.Text()
            | 18 -> shapes.Add(layer.Part())
            | 26 -> keys.Add(layer.Text())
            | 34 -> values.Add(value(layer.Part()))
            | 40 -> extent<-layer.Int()
            | t -> layer.Skip t
        match name with
        | "PLATEAU_2023_LOD0" | "BldA" | "building" | "WA" | "WL" | "WRltLine" | "RdCL" | "RailCL" | "WStrA" | "AdmArea" | "RvrCL" | "Cstline" | "RailTrCL" | "Cntr" | "Anno" ->
          let k=unit/float32 extent
          for shape in shapes do
            let mutable code,kind,group,size=0,0,"",""
            let mutable measured,calculated,storeys=0.f,0.f,0
            let mutable text,level,width="",0,0.f
            let parts=ResizeArray<Vector2[]>()
            while shape.More do
                match shape.Int() with
                | 18 ->
                    let tags=shape.Part()
                    while tags.More do
                        let key=keys[tags.Int()]
                        let v=values[tags.Int()]
                        match key with
                        | "ftCode" | "vt_code" | "class_code" -> code<-snd(Int32.TryParse v)
                        | "vt_rdctg" | "vt_railstate" -> group<-v
                        | "vt_rnkwidth" -> size<-v
                        | "measured_height" -> measured<-snd(Single.TryParse v)
                        | "cal_height_m" -> calculated<-snd(Single.TryParse v)
                        | "storeys_above_ground" -> storeys<-snd(Int32.TryParse v)
                        | "usage" -> group<-v
                        | "vt_text" -> text<-v
                        | "vt_lvorder" -> level<-snd(Int32.TryParse v)
                        | "vt_alti" -> measured<-snd(Single.TryParse v)
                        | "vt_width" -> width<-snd(Single.TryParse v)
                        | _ -> ()
                | 24 -> kind<-shape.Int()
                | 34 ->
                    let g=shape.Part()
                    let mutable x,y=0,0
                    let path=ResizeArray<Vector2>()
                    let close()=
                        if path.Count>1 || (kind=1 && path.Count=1) then parts.Add(path.ToArray())
                        path.Clear()
                    while g.More do
                        let op=g.Int()
                        match op &&& 7 with
                        | 1 | 2 ->
                            if op &&& 7=1 then close()
                            for _ in 1..(op >>> 3) do
                                x<-x+g.Signed()
                                y<-y+g.Signed()
                                path.Add(Vector2(float32 x*k,float32 y*k))
                        | 7 -> close()
                        | _ -> failwith "Invalid MVT geometry"
                    close()
                | t -> shape.Skip t
            if parts.Count>0 then yieldShape {Layer=name;Kind=kind;Code=code;Group=group;Size=size;Height=(if measured>0.f then measured else calculated);Floors=storeys;Text=text;Level=level;Width=width;Parts=parts.ToArray()}
        | _ -> ()
