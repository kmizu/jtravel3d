module RailTools.ModelSanitize

open System
open System.IO
open System.Text
open System.Text.RegularExpressions
open ZstdSharp

// Use a stream so concatenated frames and unknown content sizes work with Blender files.
let private expand (stream:Stream) =
    use decoder = new DecompressionStream(stream)
    use buffer = new MemoryStream()
    decoder.CopyTo buffer
    buffer.ToArray()

let private sanitize (bytes:byte[]) =
    if bytes.Length < 12 || Encoding.ASCII.GetString(bytes,0,7) <> "BLENDER" then
        failwith "Not a Blender file"
    // Latin-1 keeps a 1:1 byte/index mapping, including multi-byte UTF-8 file names.
    let text = Encoding.Latin1.GetString bytes
    let local = Regex(@"(?:[a-z]:[\\/]Users[\\/]|/(?:home|Users)/)[^\x00\r\n]+(?=\x00)", RegexOptions.IgnoreCase ||| RegexOptions.CultureInvariant)
    let matches = local.Matches text
    for m in matches do
        let path = m.Value.Replace('\\','/')
        let rel =
            if path.Contains("/reports/", StringComparison.OrdinalIgnoreCase) then
                "//../reports/" + path.Substring(path.LastIndexOf('/') + 1)
            else "//"
        if rel.Length > m.Length then failwith "Replacement exceeds original slot"
        Array.Clear(bytes, m.Index, m.Length)
        Encoding.Latin1.GetBytes(rel,0,rel.Length,bytes,m.Index) |> ignore
    matches.Count

let build root output dryRun =
    let models = Path.Combine(output,"models")
    let files = Directory.GetFiles(Path.Combine(root,"maps"),"*.blend")
    if files.Length = 0 then failwith "No Blender sources in maps"
    use compressor = new Compressor()
    for file in files do
        use stream = File.OpenRead file
        let bytes = expand stream
        let count = sanitize bytes
        let packed = compressor.Wrap(bytes.AsSpan()).ToArray()
        use encoded = new MemoryStream(packed)
        if not (bytes.AsSpan().SequenceEqual((expand encoded).AsSpan())) then failwith "Zstd round trip failed"
        let name = Path.GetFileName file
        if not dryRun then
            Directory.CreateDirectory(models) |> ignore
            File.WriteAllBytes(Path.Combine(models,name),packed)
        printfn "%s: %d workstation paths removed%s" name count (if dryRun then " (dry run)" else "")
