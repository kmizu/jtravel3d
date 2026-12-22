open System
open System.IO
open RailTools

let usage = "RailTools <fetch|compile|islands|fourth-height|icons|model-sanitize [--dry-run]|board-check|sounds> [--root REPO] [--out DIR] [--data TERRAIN_CACHE]"

[<EntryPoint>]
let main args =
    try
        let command = Array.tryHead args
        let rec run root output data dryRun = function
            | "--root" :: path :: rest -> run (Path.GetFullPath path) output data dryRun rest
            | "--out" :: path :: rest -> run root (Some (Path.GetFullPath path)) data dryRun rest
            | "--data" :: path :: rest -> run root output (Path.GetFullPath path) dryRun rest
            | "--dry-run" :: rest when command = Some "model-sanitize" || command = Some "public-models" ->
                run root output data true rest
            | [] ->
                let dest = defaultArg output root
                let maps = Path.Combine(dest,"maps")
                let ensure path = Directory.CreateDirectory(path).FullName
                let input name =
                    let file = Path.Combine(maps,name)
                    if File.Exists file then file else Path.Combine(root,"maps",name)
                match command with
                | Some "icons" -> Icons.build root dest
                | Some "public-models" | Some "model-sanitize" -> ModelSanitize.build root dest dryRun
                | Some "fetch" -> Terrain.fetch (ensure data)
                | Some "compile" -> Terrain.compile data (ensure maps)
                | Some "islands" -> Terrain.islands data (input "japan.png") (ensure maps)
                | Some "fourth-height" -> Terrain.fourthHeight (input "islands.png") (ensure maps)
                | Some "board" | Some "board-check" -> BoardData.validate root
                | Some "sounds" -> Sounds.build (ensure maps)
                | Some "--help" | None -> printfn "%s" usage
                | _ -> invalidArg "command" usage
            | _ -> invalidArg "options" usage
        let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__,"../.."))
        let options = match Array.toList args with [] -> [] | _ :: rest -> rest
        run root None Environment.CurrentDirectory false options
        0
    with ex ->
        eprintfn "%s" ex.Message
        1
