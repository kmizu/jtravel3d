#load "../Rail3D/Glyphs.fs"
open System
open System.IO
Directory.SetCurrentDirectory(Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__,"..")))
let glyphs=Rail3D.Glyphs.collect()
File.WriteAllText("maps/font.txt", String.Concat(glyphs |> Seq.map Char.ConvertFromUtf32))
Rail3D.Glyphs.audit()