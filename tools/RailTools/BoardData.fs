module RailTools.BoardData

open System
open System.IO
open System.Text.Json

type Shop = { Index:int; Name:string; Price:int; Profit:int; Rate:int }
type Photo = { Title:string; Year:string; Source:string; Author:string; Link:string; License:string }
type Node =
    { Id:string; Name:string; Code:string; Type:string; Links:string[]
      Area:int; Lon:float; Lat:float; Shops:Shop[]; Photo:string; Credit:string; PhotoMeta:Photo }
type Segment = { Key:string; Pts:float[][]; Ferry:bool }
type Geo = { Areas:string[]; Districts:string[][]; Segments:Segment[] }
type Town =
    { Code:string; Name:string; Pref:string; Hub:string; Region:int
      Kana:string; Line:string; Station:string; Lon:float; Lat:float }

let private require condition message =
    if not condition then failwith message

let private read<'T> root file =
    use stream = File.OpenRead(Path.Combine(root,"maps",file))
    JsonSerializer.Deserialize<'T>(stream,JsonSerializerOptions(RespectRequiredConstructorParameters=true))

let private filled = not << String.IsNullOrWhiteSpace
let private validPosition x y = x >= 120. && x <= 155. && y >= 20. && y <= 47.
let private canonical a b = if a < b then a,b else b,a

let validate root =
    let nodes = read<Node[]> root "board.json"
    let geo = read<Geo> root "board-geo.json"
    let towns = read<Town[]> root "towns-meta.json"
    let souvenirs = read<string[]> root "souvenirs.json"
    let ids = nodes |> Array.map (fun n -> n.Id) |> Set.ofArray
    require (nodes.Length = 93 && ids.Count = 93) "Expected 93 unique stations"
    require ((nodes |> Array.distinctBy (fun n -> n.Code)).Length = 93) "Duplicate station code"
    require (geo.Areas.Length = 9 && geo.Districts.Length = 9 && Array.forall filled geo.Areas) "Expected nine board districts"
    let districts = Array.concat geo.Districts
    require (districts.Length = 93 && Set.ofArray districts = ids) "Invalid district membership"
    let byId = nodes |> Array.map (fun n -> n.Id,n) |> Map.ofArray
    let mutable edges = Set.empty
    for n in nodes do
        require (filled n.Id && filled n.Name && filled n.Code && validPosition n.Lon n.Lat) $"Invalid station {n.Id}"
        require (List.contains n.Type ["red";"blue";"white";"yellow"]) $"Invalid type at {n.Id}"
        require (n.Area >= 0 && n.Area < 9 && Array.contains n.Id geo.Districts[n.Area]) $"Wrong district at {n.Id}"
        require (Array.distinct n.Links = n.Links) $"Duplicate link at {n.Id}"
        for dst in n.Links do
            require (n.Id <> dst && ids.Contains dst && Array.contains n.Id byId[dst].Links) $"Invalid link {n.Id} → {dst}"
            edges <- Set.add (canonical n.Id dst) edges
        if n.Photo = "" then
            require (isNull (box n.PhotoMeta) && n.Credit = "") $"Photo missing at {n.Id}"
        else
            let m = n.PhotoMeta
            require (filled n.Photo && Path.GetFileName(n.Photo) = n.Photo && File.Exists(Path.Combine(root,"maps",n.Photo+".png"))) $"Missing PNG at {n.Id}"
            require (not (isNull (box m)) && List.forall filled [m.Title;m.Year;m.Author;m.Source;m.Link;m.License]) $"Incomplete photo metadata at {n.Id}"
            require (n.Credit = m.Author + " / " + m.License) $"Photo credit mismatch at {n.Id}"
        for shop in n.Shops do
            require (filled shop.Name && shop.Price > 0 && shop.Rate > 0 && int64 shop.Price * int64 shop.Rate = int64 shop.Profit * 100L)
                $"Invalid shop {shop.Index} at {n.Id}"
    let shops = nodes |> Array.collect (fun n -> n.Shops) |> Array.map (fun s -> s.Index)
    require (Array.sort shops = [|0..95|]) "Expected 96 indexed shops"
    require ((nodes |> Array.filter (fun n -> n.Photo <> "")).Length = 32) "Expected 32 photos"
    let rec visit visited id =
        if Set.contains id visited then visited
        else Array.fold visit (Set.add id visited) byId[id].Links
    require (visit Set.empty nodes[0].Id = ids) "Disconnected board"
    let segmentKeys =
        geo.Segments |> Array.map (fun seg ->
            require (seg.Ferry = (seg.Key = "松山:広島")) $"Wrong ferry flag on {seg.Key}"
            for pt in seg.Pts do
                require (pt.Length = 2 && validPosition pt[0] pt[1]) $"Bad geometry on {seg.Key}"
            match seg.Key.Split(':') with
            | [|a;b|] -> canonical a b
            | _ -> failwithf "Invalid segment %s" seg.Key)
    require (segmentKeys.Length = 109 && edges.Count = 109 && Set.ofArray segmentKeys = edges) "Segment/link mismatch"
    require (towns.Length = 1892 && (Array.distinctBy (fun t -> t.Code) towns).Length = 1892) "Expected 1,892 unique municipalities"
    let hubs = towns |> Array.map (fun t -> t.Hub) |> Array.filter filled
    require (hubs.Length = ids.Count && Set.ofArray hubs = ids) "Municipality hub mismatch"
    require (souvenirs.Length = 47 && Array.forall filled souvenirs) "Expected 47 regional souvenirs"
    for t in towns do
        let pref = int (t.Code.Substring(0,2))
        let region = [|1;7;14;23;30;35;39;46;47|] |> Array.findIndex (fun last -> pref <= last)
        require (pref > 0 && t.Code.Length = 5 && t.Region = region && filled t.Pref && filled t.Name && validPosition t.Lon t.Lat)
            $"Invalid municipality {t.Code}"
    printfn "OK: 93 stations, 109 segments, 96 shops, 32 photos, 1892 municipalities, 47 souvenirs"
