// Survey all town representative tiles at the zoom used in Scene.fs.
// No network access or PLATEAU fallback. Count each distinct z16 tile once per region.
#load "../../Rail3D/Atlas.fs"

open System
open System.IO
open System.IO.Compression
open System.Text.Json
open Rail3D.Atlas

let maps = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__,"../../maps"))
let labels = [|"北海道"; "東北"; "関東"; "中部"; "近畿"; "中国"; "四国"; "九州"; "沖縄"|]

let declaredLayers path =
    use stream = File.OpenRead path
    use reader = new BinaryReader(stream)
    stream.Position <- 24L
    let offset = reader.ReadInt64()
    let size = reader.ReadInt64()
    stream.Position <- offset
    use packed = new MemoryStream(reader.ReadBytes(int size))
    use decoded = new GZipStream(packed,CompressionMode.Decompress)
    use metadata = JsonDocument.Parse decoded
    metadata.RootElement.GetProperty("vector_layers").EnumerateArray()
    |> Seq.map (fun layer -> layer.GetProperty("id").GetString())
    |> Seq.toArray

let survey () =
    use input = File.OpenRead(Path.Combine(maps,"towns-meta.json"))
    use towns = JsonDocument.Parse input
    let path = Path.Combine(maps,"japan.pmtiles")
    checkMap path
    let layers = declaredLayers path
    printfn "%d declared layers: %s" layers.Length (String.concat ", " layers)
    use archive = new Archive(path)
    let observations =
        towns.RootElement.EnumerateArray()
        |> Seq.map (fun t ->
            let x,y = project (t.GetProperty("Lon").GetDouble()) (t.GetProperty("Lat").GetDouble())
            t.GetProperty("Region").GetInt32(), (int x,int y))
        |> Seq.toArray
    let counts = Collections.Generic.Dictionary<string,int>()
    let codes = Collections.Generic.Dictionary<int*int,int>()
    let increment (dict: Collections.Generic.Dictionary<'k,int>) key =
        dict[key] <- match dict.TryGetValue key with true,n -> n + 1 | _ -> 1
    let results =
        observations
        |> Array.map snd
        |> Array.distinct
        |> Array.sortBy (fun (x,y) -> hilbert 16 x y)
        |> Array.map (fun (x,y) ->
            let bytes = archive.Tile(16,x,y)
            let mutable features,polygons = 0,0
            parse bytes (fun f ->
                increment counts f.Layer
                if f.Layer = "LndUse" then
                    increment codes (f.Code,f.Kind)
                    features <- features + 1
                    if f.Kind = 3 then polygons <- polygons + 1)
            (x,y),(bytes.Length > 0,features,polygons))
        |> Map.ofArray
    let report label rows =
        let sample = rows |> Array.map snd |> Array.distinct |> Array.map (fun p -> results[p])
        let count predicate = Array.sumBy (fun row -> if predicate row then 1 else 0) sample
        let available = count (fun (present,_,_) -> present)
        let used = count (fun (_,n,_) -> n > 0)
        let areas = count (fun (_,_,n) -> n > 0)
        printfn "%s,%d,%d,%d,%d,%.2f,%d" label rows.Length sample.Length available used (100. * float used / float sample.Length) areas
    printfn "地域,自治体,重複除外タイル,データ有,LndUse有,収録率%%,LndUse面有"
    for i,label in Array.indexed labels do
        observations |> Array.filter (fun (region,_) -> region = i) |> report label
    report "全国" observations
    printfn "features by layer: %A" (counts |> Seq.map (fun kv -> kv.Key,kv.Value) |> Seq.toArray)
    printfn "LndUse by (code, geometry): %A" (codes |> Seq.map (fun kv -> kv.Key,kv.Value) |> Seq.toArray)

survey()
