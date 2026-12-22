module RailTools.Icons

open System.IO
open SkiaSharp
open Svg.Skia

// At 16 and 20 pixels the brow emblem and five teeth would merge.
let private compact tiny =
    let teeth =
        if tiny then "M5 12H6V14H5ZM7 12H9V14H7ZM10 12H11V14H10Z"
        else "M5.1 12H5.9V14H5.1ZM6.35 12H7.15V14H6.35ZM7.6 12H8.4V14H7.6ZM8.85 12H9.65V14H8.85ZM10.1 12H10.9V14H10.1Z"
    let emblem = if tiny then "" else """<path stroke="#fff1a1" fill="none" stroke-width=".35" d="M6.9 1.7H9.1V3.3H6.9ZM7.7 1.8V2.4L7 2.9M8.4 1.8V2.7H9"/>"""
    $"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" width="256" height="256">
  <path fill="#0a1727" d="M0 2Q0 0 2 0L3 1Q8 -1 13 1L14 0Q16 0 16 2L15 5V7L16 8V12L14 13L12 15H10L9 16H7L6 15H4L2 13L0 12V8L1 7V5Z"/>
  <path fill="#ff4927" d="M.6 1.9L1 0.6L2.4 1.1L2 2ZM15.4 1.9L15 .6L13.6 1.1L14 2ZM.4 8H1.6V12H.4ZM14.4 8H15.6V12H14.4Z"/>
  <path fill="#18b69f" d="M1 4Q2 1 8 .6Q14 1 15 4Z"/>
  <path fill="#ffc95b" d="M2 3.2H14V4H2Z"/>
  <circle cx="8" cy="2.5" r="2.1" fill="#ffcb43"/><circle cx="8" cy="2.5" r="1.65" fill="#e8361a"/>
  {emblem}
  <path fill="#ffe7ac" d="M2 9L4 11V14L2 12ZM14 9L12 11V14L14 12Z"/>
  <path fill="#ffae21" d="M2 5L7.6 6.7L7 7.9L2.7 6.4ZM14 5L8.4 6.7L9 7.9L13.3 6.4Z"/>
  <path fill="#fffcdc" d="M3.2 7.1L6.8 8.3A1.92 1.92 0 1 1 3.2 7.1M12.8 7.1L9.2 8.3A1.92 1.92 0 1 0 12.8 7.1"/>
  <circle cx="8" cy="10.2" r="1.08" fill="#ff4724"/>
  <path fill="#fff4c9" d="{teeth}"/>
  </svg>"""

let private draw (picture: SKPicture) size padding background =
    use image = new SKBitmap(size,size)
    use canvas = new SKCanvas(image)
    canvas.Clear(background:SKColor)
    let scale = float32 (size - padding * 2) / picture.CullRect.Width
    canvas.Translate(float32 padding, float32 padding)
    canvas.Scale(scale)
    canvas.DrawPicture picture
    use png = image.Encode(SKEncodedImageFormat.Png,100)
    png.ToArray()

let private ico path (entries: (int * byte[])[]) =
    use writer = new BinaryWriter(File.Create path)
    writer.Write(0s)
    writer.Write(1s)
    writer.Write(int16 entries.Length)
    let mutable offset = 6 + entries.Length * 16
    for size, png in entries do
        writer.Write(byte (size % 256))
        writer.Write(byte (size % 256))
        writer.Write(0s)
        writer.Write(1s)
        writer.Write(32s)
        writer.Write(png.Length)
        writer.Write(offset)
        offset <- offset + png.Length
    for _, png in entries do writer.Write(png)

let build root output =
    let assets = Directory.CreateDirectory(Path.Combine(output,"assets"))
    let write name (bytes:byte[]) = File.WriteAllBytes(Path.Combine(assets.FullName,name),bytes)
    use master = new SKSvg()
    use small = new SKSvg()
    use tiny = new SKSvg()
    let full = master.Load(Path.Combine(root,"assets","chikurei.svg"))
    let mid = small.FromSvg(compact false)
    let mini = tiny.FromSvg(compact true)
    [|16;20;24;32;40;48;64;128;256|]
    |> Array.map (fun size ->
        let source = if size < 24 then mini elif size <= 32 then mid else full
        let png = draw source size 0 SKColors.Transparent
        if List.contains size [16;32;48;256] then write $"chikurei-{size}.png" png
        size, png)
    |> ico (Path.Combine(output,"favicon.ico"))
    draw full 180 13 (SKColor(255uy,203uy,85uy)) |> write "apple-touch-icon.png"
