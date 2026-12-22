module RailTools.Sounds

open System
open System.IO
open System.Text

let private rate = 24000

// Synthesize in float32, accumulating the overtones of each voice in playback order.
let private render maps name duration (notes: seq<int * float * float * float * float>) =
    let pcm = Array.zeroCreate<single> (int (ceil (float rate * duration)))
    for pitch,time,len,volume,timbre in notes do
        let start = int (floor (float rate * time + 0.5))
        let count = min (float rate * len) (float (pcm.Length - start))
        let w = 2.0 * Math.PI * 440.0 * 2.0 ** (float (pitch - 69) / 12.0)
        for i in 0 .. int (ceil count) - 1 do
            let t = float i / float rate
            let a = t * w
            let env = min 1.0 (t / 0.008) * exp (-3.8 * t / len) * min 1.0 ((count - float i) / 240.0)
            let tone = sin a + timbre * sin (2.0*a) + 0.09 * sin (3.0*a)
            pcm[start+i] <- single (float pcm[start+i] + volume * env * tone)
    let peak = pcm |> Array.map abs |> Array.max
    if peak <= 0.0f || peak > 1.0f then failwithf "%s: invalid peak %g" name peak
    use writer = new BinaryWriter(File.Create(Path.Combine(maps, name + ".wav")))
    let tag (s:string) = writer.Write(Encoding.ASCII.GetBytes s)
    tag "RIFF"
    writer.Write(36 + pcm.Length * 2)
    tag "WAVEfmt "
    writer.Write(16)
    writer.Write(1s)
    writer.Write(1s)
    writer.Write(rate)
    writer.Write(rate * 2)
    writer.Write(2s)
    writer.Write(16s)
    tag "data"
    writer.Write(pcm.Length * 2)
    for v in pcm do writer.Write(int16 (float v * 32767.0))
    printfn "%s.wav %.3fs peak %.3f" name (float pcm.Length / float rate) peak

let private compose maps ending =
    let tune, roots, beat =
        if ending then
            [|76;0;74;72;67;0;64;0;69;72;76;79;77;0;0;0;76;0;72;69;67;0;64;67;74;0;71;67;69;71;72;74
              76;0;79;81;84;0;83;79;77;0;76;72;74;0;69;71;72;76;79;0;74;0;71;0;72;0;0;0;0;0;0;0|],
            [|48;41;45;43;48;41;43;48|], 0.25
        else
            [|67;72;76;79;84;0;79;76;77;81;79;77;76;0;72;0;69;72;77;81;84;81;79;77;76;74;71;67;74;0;79;0
              72;76;79;84;83;79;76;72;74;77;81;84;86;0;83;0;84;79;76;72;74;76;77;79;84;0;79;0;84;0;0;0|],
            [|48;48;41;43;48;50;43;48|], 0.132
    let notes = seq {
        for i,pitch in Array.indexed tune do
            let root = roots[i / 8]
            let t = beat * float i
            if pitch <> 0 then
                yield pitch,t,beat * (if ending then 4.8 else 2.6),0.22,(if ending then 0.13 else 0.36)
            if i % 2 = 0 then
                yield root + (if i % 4 = 0 then 0 else 7),t,beat * 3.0,0.16,0.32
            else
                let third = if root = 45 || root = 50 then 3 else 4
                yield root + 12 + (if i % 4 = 1 then third else 7),t,beat * 2.0,0.09,0.16
    }
    render maps (if ending then "ending" else "opening") (float tune.Length * beat + 0.5) notes

let build maps =
    let cues =
        [ "strike",[76;70;65;58]; "block",[60;72;79;84]; "success",[72;76;79;84;79;84]
          "tap",[76;81]; "move",[58;65]; "cash",[83;88;91]; "bad",[60;56;53;48]
          "card",[67;72;76;79]; "finish",[60;64;67;72;76;79;84;79;84] ]
    for name,pitches in cues do
        let step,len = if name = "move" then 0.053,0.14 else 0.10,0.39
        let notes = Seq.mapi (fun i p -> p,float i * step,len,0.34,0.24) pitches
        render maps name (float pitches.Length * step + len) notes
    for i in 0..7 do
        render maps $"diceTick{i}" 0.09 [70+i,0.0,0.09,0.25,0.35]
    compose maps false
    compose maps true
