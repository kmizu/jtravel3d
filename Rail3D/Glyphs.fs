module Rail3D.Glyphs
open System
open System.IO
open System.Text
open System.Collections.Generic

let collect()=
    let glyphs=SortedSet<int>()
    let add (s:string)=
        for rune in s.EnumerateRunes() do
            if rune.Value>=32 && rune.Value<>0xFEFF then glyphs.Add rune.Value |> ignore
    add "⇒⇔①②③④⑤⑥⑦⑧⑨⑩⑪⑫Ⅱ☆　"
    for i in 32..126 do glyphs.Add i |> ignore
    for path in Directory.GetFiles("maps","*.json") do add(File.ReadAllText path)
    if Directory.Exists "Rail3D" then
        for path in Directory.GetFiles("Rail3D","*.fs") do add(File.ReadAllText path)
    let read name consume=
        use r=new BinaryReader(new BufferedStream(File.OpenRead("maps/"+name+".bin"),262144))
        consume r (fun ()->add(Encoding.UTF8.GetString(r.ReadBytes(int(r.ReadUInt16())))))
    read "lines" (fun r word->while r.BaseStream.Position<r.BaseStream.Length do word())
    read "places" (fun r word->
        for _ in 1..r.ReadInt32() do
            for _ in 1..4 do word()
            r.ReadInt64() |> ignore
        for _ in 1..r.ReadInt32() do
            r.ReadBytes(11) |> ignore
            word())
    glyphs
let manifest()=File.ReadAllText("maps/font.txt").EnumerateRunes() |> Seq.map _.Value |> Seq.toArray
let audit()=
    let actual=manifest()
    let missing=collect()
    missing.ExceptWith actual
    if missing.Count>0 || Array.distinct actual<>actual then failwithf "Rebuild font manifest: %A" missing
    printfn "PASS %d character manifest, lines, stops and labels" actual.Length