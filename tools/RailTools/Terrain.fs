module RailTools.Terrain

open System
open System.IO
open System.Net.Http
open System.Threading
open System.Threading.Tasks
open System.Text.Json
open System.Runtime.InteropServices
open SkiaSharp

let private width, height = 19*256, 20*256
let private tiles = [|for x in 215..233 do for y in 91..110 -> x,y|]
let private tileFile dir x y = Path.Combine(dir,$"{x}-{y}.raw")
let private tileSize = 256*256*3

// Island maps use the fourth channel as height. Premultiplication would erase sea RGB.
let private decode (bytes:byte[]) w h =
    use data = SKData.CreateCopy bytes
    use codec = SKCodec.Create data
    if isNull codec || codec.Info.Width <> w || codec.Info.Height <> h then failwithf "Expected %dx%d bitmap" w h
    use bitmap = new SKBitmap(w,h,SKColorType.Rgba8888,SKAlphaType.Unpremul)
    let result = codec.GetPixels(bitmap.Info,bitmap.GetPixels())
    if result <> SKCodecResult.Success then failwithf "Cannot decode PNG: %A" result
    bitmap.Bytes

let private encode maps file (bitmap:SKBitmap) =
    use data = bitmap.Encode(SKEncodedImageFormat.Png,100)
    use stream = File.Create(Path.Combine(maps,file))
    data.SaveTo stream

let private makeImage (rgba:byte[]) =
    let bitmap = new SKBitmap(width,height,SKColorType.Rgba8888,SKAlphaType.Unpremul)
    Marshal.Copy(rgba,0,bitmap.GetPixels(),rgba.Length)
    bitmap

let fetch dir =
    use client = new HttpClient(Timeout=TimeSpan.FromSeconds 25.)
    let get url file validate =
        let rec retrieve attempt =
            try
                let bytes = client.GetByteArrayAsync(url:string).GetAwaiter().GetResult()
                validate bytes
                File.WriteAllBytes(file,bytes)
            with ex ->
                if attempt = 3 then failwithf "%s: %s" url ex.Message
                Thread.Sleep(500 * attempt)
                retrieve (attempt+1)
        if not (File.Exists file) then retrieve 1
    for name in ["admin_0_countries";"lakes"] do
        let url = $"https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_{name}.geojson"
        get url (Path.Combine(dir,name+".json")) (fun bytes ->
            use doc = JsonDocument.Parse(ReadOnlyMemory bytes)
            doc.RootElement.GetProperty("features") |> ignore)
    Parallel.ForEach(tiles, ParallelOptions(MaxDegreeOfParallelism = 4), fun (x,y) ->
        let path = tileFile dir x y
        if not (File.Exists path) || FileInfo(path).Length <> int64 tileSize then
            let png = path + ".png"
            let url = $"https://s3.amazonaws.com/elevation-tiles-prod/terrarium/8/{x}/{y}.png"
            get url png (fun bytes -> decode bytes 256 256 |> ignore)
            let rgba = decode (File.ReadAllBytes png) 256 256
            let rgb = Array.zeroCreate<byte> tileSize
            for i in 0 .. 65535 do
                Array.Copy(rgba,4*i,rgb,3*i,3)
            File.WriteAllBytes(path,rgb)
            Thread.Sleep 100) |> ignore
    printfn "%d Terrarium tiles ready" tiles.Length

let private elevation dir =
    let field = Array.zeroCreate<int16> (width*height)
    for x,y in tiles do
        let path = tileFile dir x y
        let tile = File.ReadAllBytes path
        if tile.Length <> tileSize then failwithf "Invalid terrain tile %s" path
        for j in 0..65535 do
            let i = ((y-91)*256 + j/256)*width + (x-215)*256 + j%256
            field[i] <- int16 (int tile[3*j] * 256 + int tile[3*j+1] - 32768)
    field

let islands dir source maps =
    let field = elevation dir
    let rgba = decode (File.ReadAllBytes source) width height
    for i in 0 .. field.Length-1 do
        rgba[i*4+3] <- byte (min 255 (max 0 ((int field[i]+7)/14)))
    use img = makeImage rgba
    encode maps "islands.png" img

let fourthHeight source maps =
    let rgba = decode (File.ReadAllBytes source) width height
    let bytes = Array.zeroCreate<byte> (width*height/4)
    for y in 0 .. height/2-1 do
        for x in 0 .. width/2-1 do
            let i = 8*(y*width+x)
            let z = int rgba[i+3]
            bytes[y*(width/2)+x] <-
                if int rgba[i+2] - int rgba[i] > 42 && z < 2 then 0uy else byte (min 255 (z+1))
    File.WriteAllBytes(Path.Combine(maps,"fourth-height.bin"),bytes)

let private project (p:JsonElement) =
    let lon,lat = p[0].GetDouble(), p[1].GetDouble()
    let x = ((lon+180.)/360.*256.-215.)*256.
    let y = ((1.-Math.Asinh(tan (lat*Math.PI/180.))/Math.PI)*128.-91.)*256.
    SKPoint(single x,single y)

let private maskLayers dir =
    use bitmap = new SKBitmap(width,height)
    use canvas = new SKCanvas(bitmap)
    canvas.Clear(SKColors.Black)
    let draw (color:SKColor) (geometry:JsonElement) =
        use paint = new SKPaint(Color=color,IsAntialias=true)
        use path = new SKPathBuilder()
        path.FillType <- SKPathFillType.EvenOdd
        let polygon (poly:JsonElement) =
            for ring in poly.EnumerateArray() do
                path.AddPoly(ring.EnumerateArray() |> Seq.map project |> Seq.toArray,true) |> ignore
        let coordinates = geometry.GetProperty("coordinates")
        match geometry.GetProperty("type").GetString() with
        | "MultiPolygon" -> for poly in coordinates.EnumerateArray() do polygon poly
        | "Polygon" -> polygon coordinates
        | ty -> failwithf "Unexpected geometry: %s" ty
        use shape = path.Detach()
        canvas.DrawPath(shape,paint)
    let feature file (key:string) value color =
        use stream = File.OpenRead(Path.Combine(dir,file+".json"))
        use doc = JsonDocument.Parse stream
        let entry =
            doc.RootElement.GetProperty("features").EnumerateArray()
            |> Seq.find (fun f -> f.GetProperty("properties").GetProperty(key).GetString() = value)
        draw color (entry.GetProperty("geometry"))
    feature "admin_0_countries" "ADM0_A3" "JPN" SKColors.White
    feature "lakes" "name" "Biwa Ko" SKColors.Black
    use local = File.OpenRead(Path.Combine(dir,"sanin-lakes.json"))
    use lakes = JsonDocument.Parse local
    for geom in lakes.RootElement.EnumerateArray() do draw SKColors.Black geom
    let plane (image:SKBitmap) =
        let pixels = image.Bytes
        Array.init (width*height) (fun i -> pixels[4*i])
    let blur sigma =
        use target = new SKBitmap(width,height)
        use output = new SKCanvas(target)
        use filter = SKImageFilter.CreateBlur(sigma,sigma,SKShaderTileMode.Clamp)
        use paint = new SKPaint(ImageFilter=filter)
        output.DrawBitmap(bitmap,0.f,0.f,SKSamplingOptions(),paint)
        plane target
    plane bitmap,blur 3.f,blur 13.f,blur 38.f

let private clamp x = max 0. (min 1. x)
let private mix a b k = a + (b-a)*k

let private shades =
    let gradient =
        [|0,183,219,106; 90,152,209,88; 400,97,183,93; 900,59,158,101
          1500,45,131,99; 2050,78,142,118; 2600,154,184,160; 3050,239,247,239|]
    Array.init 4096 (fun z ->
        let mutable i = 1
        while i < gradient.Length - 1 && z > (let h,_,_,_ = gradient[i] in h) do i <- i+1
        let a,r,g,b = gradient[i-1]
        let c,u,v,w = gradient[i]
        let t = clamp (float (z-a) / float (c-a))
        mix (float r) (float u) t, mix (float g) (float v) t, mix (float b) (float w) t)

let compile dir maps =
    let field = elevation dir
    let mask,near,coast,shelf = maskLayers dir
    let landHeight i = if i >= 0 && i < field.Length then max 0 (int field[i]) else 0
    let dif i dx = float (landHeight (i+dx) - landHeight (i-dx))
    let rgba = Array.zeroCreate<byte> (field.Length*4)
    let mutable seed = 24u
    for p in 0 .. field.Length-1 do
        let x,y = float (p%width), float (p/width)
        let z = int field[p]
        let land = float mask[p] / 255.
        let a,c = float near[p],float coast[p]
        let t = clamp ((0.6*a + 0.56*c + 0.28*float shelf[p])/128.)
        let sea = clamp (1. + float z/4500.)
        seed <- 1664525u * seed + 1013904223u
        let fleck = float seed / 4294967296. - 0.5
        let waves = 1.6*sin (y*0.3 + sin (x*0.055+y*0.03)) + fleck*3.
        let mutable r = 15. + 30.*t + sea*5. + waves
        let mutable g = 148. + 57.*t + sea*26. + waves
        let mutable b = 208. + 14.*t + sea*15. + waves
        if a > 4. || c > 5. then
            let edge =
                if a > 55. then 0.8 elif a > 22. then 0.42 elif abs(c-43.) < 3. then 0.4
                elif abs(c-17.) < 1.5 then 0.25 else 0.
            r <- mix r 231. edge
            g <- mix g 255. edge
            b <- mix b 251. edge
            if land = 0. && p >= width*3 && mask[p-width*3] > 150uy then
                r <- 189.
                g <- 150.
                b <- 84.
        if land > 0. then
            let hr,hg,hb = shades[min 4095 (max 0 z)]
            let shade =
                0.27*tanh ((dif p 1 + dif p width)*0.0025)
                + 0.2*tanh ((dif p 4 + dif p (width*4))*0.0018) + fleck*0.044
            let beach = clamp ((211.-a)*0.024)
            let sand = 1.-0.16*beach
            r <- mix r (mix (hr*(1.+shade)) 255. beach * sand) land
            g <- mix g (mix (hg*(1.+shade*0.82)) 236. beach * sand) land
            b <- mix b (mix (hb*(1.+shade*0.46)) 169. beach * sand) land
        rgba[p*4] <- byte (min 255. r)
        rgba[p*4+1] <- byte (min 255. g)
        rgba[p*4+2] <- byte (min 255. b)
        rgba[p*4+3] <- 255uy
    use img = makeImage rgba
    encode maps "japan.png" img
    use atlas = img.Resize(SKImageInfo(1140,1200),SKSamplingOptions(SKCubicResampler.Mitchell))
    encode maps "atlas.png" atlas
