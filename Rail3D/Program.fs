open System
open System.IO
open System.Diagnostics
open Raylib_cs
open Rail3D.Atlas
open Rail3D.Transit
open Rail3D.Scene
open Rail3D.Journey
open Rail3D.View
open Rail3D.Game

let stats label (times:float[])=
    let sorted=Array.sort times
    let pct q=sorted[min (sorted.Length-1) (int(ceil(q*float sorted.Length))-1)]
    printfn "TEST %s n=%d avg=%.3f p50=%.3f p95=%.3f p99=%.3f max=%.3f ms" label times.Length (Array.average times) (pct 0.5) (pct 0.95) (pct 0.99) (Array.last sorted)

[<System.Runtime.InteropServices.DllImport("opengl32.dll")>]
extern void glGetIntegerv(uint32 pname,int& value)

[<EntryPoint; STAThread>]
let main args =
    Console.OutputEncoding<-Text.Encoding.UTF8
    let cwd=Environment.CurrentDirectory
    let mutable root=DirectoryInfo(AppContext.BaseDirectory)
    while not(isNull root) && not(File.Exists(Path.Combine(root.FullName,"maps","japan.pmtiles"))) do root<-root.Parent
    if not(isNull root) then Environment.CurrentDirectory<-root.FullName
    let paced=Array.contains "--paced" args
    let film=Array.contains "--film" args
    let demo=Array.contains "--strike" args
    let record=Array.contains "--record" args
    let robot=Array.contains "--fourth" args
    let duel=Array.contains "--duel" args
    let test=duel || robot || demo || paced || film || Array.contains "--benchmark" args || Array.contains "--smoke" args
    let validation=Array.contains "--validate" args
    let quick=Array.contains "--smoke" args
    let folder=Path.Combine(cwd,"reports")
    if test then Directory.CreateDirectory folder |> ignore
    let full=Array.contains "--1080" args && not film && not quick
    let width,height=if full then 1920,1080 else 1280,720
    let clock=Stopwatch.StartNew()
    use urban=new Archive("maps/PLATEAU_2023_LOD0.pmtiles")
    if validation then
        use data=new Archive("maps/japan.pmtiles",urban)
        let net=Network("maps")
        Directory.CreateDirectory folder |> ignore
        Rail3D.PlaceSearch.audit net (net.Find("島根県","松江市","松江駅",1)) folder
        Rail3D.Verify.audit net data folder
        Rail3D.Board.Match(net,true).Audit()
        Environment.Exit(0)
    R.SetConfigFlags(ConfigFlags.Msaa4xHint ||| (if test then ConfigFlags.HiddenWindow ||| ConfigFlags.UndecoratedWindow ||| ConfigFlags.AlwaysRunWindow else ConfigFlags.ResizableWindow))
    R.InitWindow(width,height,"レール日和 3D  /  NIPPON RAIL")
    let icons=[|16;32;48;256|] |> Array.map(fun size->R.LoadImage(sprintf "assets/chikurei-%d.png" size))
    try
        if icons |> Array.forall (fun img->img.Width>0) then
            use ptr=fixed icons
            R.SetWindowIcons(ptr,icons.Length)
    finally
        for icon in icons do R.UnloadImage icon
    R.SetWindowMinSize(980,610)
    R.SetExitKey(KeyboardKey.Null)
    if not test || paced then R.SetTargetFPS(60)
    let run()=
        use archive=new Archive("maps/japan.pmtiles",urban)
        use hud=new Hud()
        use audio=new Audio(not test || quick || paced)
        if quick then audio.Check()
        let task=System.Threading.Tasks.Task.Run(fun ()->Network("maps"))
        let loading title =
            R.ClearBackground teal
            hud.Image("opening",0.f,0.f,R.GetScreenWidth(),R.GetScreenHeight())
            hud.Image("logo",float32(R.GetScreenWidth())/2.f-224.f,62.f,448,260)
            hud.Center(title,float32(R.GetScreenWidth())/2.f,395.f,26.f,ink)
        let mutable closed=false
        let closing()=
            closed<-closed || control(R.WindowShouldClose())
            closed
        if not test || paced then
            while not task.IsCompleted && not(closing()) do
                R.BeginDrawing()
                loading "全国の路線図を準備中…"
                R.EndDrawing()
        let net=task.Result
        let trip=Trip(net,test)
        use view=new View(net,trip,archive)
        let ui=Game(net,trip,view,hud,test)
        if paced then R.SetMasterVolume(0.f)
        let anthemClock=Stopwatch()
        let playFrame()=
            let fourth=view.Fourth.Active && view.Fourth.Tour<0
            let action=view.Strike.Active || fourth || view.Duel.Active
            if action && not anthemClock.IsRunning then
                view.WarmStrike()
                audio.Strike(true,not paced && trip.Sound,fourth,view.Duel.Active)
                anthemClock.Restart()
            let dt=if action then max 0. (anthemClock.Elapsed.TotalSeconds-float(if view.Duel.Active then view.Duel.Age elif fourth then view.Fourth.Age else view.Strike.Age)) else min 0.1 (float(R.GetFrameTime()))
            ui.Update(dt)
            if not view.Strike.Active && not view.Fourth.Active && not view.Duel.Active && anthemClock.IsRunning then
                audio.Strike(false,false,false,false)
                anthemClock.Reset()
            audio.Update(zone(net.City trip.Here),not paced && trip.Sound && not view.Strike.Active && not view.Duel.Active && not fourth)
            R.BeginDrawing()
            view.Render(false)
            ui.Draw()
            audio.Effects(trip,ui.Table)
            R.EndDrawing()
        if not test || paced then
            // Compile the city shader and upload the first neighbourhood behind the splash.
            let init=Stopwatch.StartNew()
            let mutable waiting=true
            while waiting && not(closing()) do
                audio.Update(zone(net.City trip.Here),not paced && trip.Sound)
                R.BeginDrawing()
                view.Render(false)
                let _,_,_,_,n=view.Numbers
                waiting<-n<9 && init.ElapsedMilliseconds<1600L
                loading "出発地の街並みを準備中…"
                R.EndDrawing()
            if paced then printfn "TEST loading %.1fms total, first neighbourhood %.1fms" clock.Elapsed.TotalMilliseconds init.Elapsed.TotalMilliseconds
        if duel then
            let f=view.Duel
            let saveFrame name=
                let img=R.LoadImageFromScreen()
                R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
                R.UnloadImage img
            let draw()=
                R.BeginDrawing()
                view.Render(false)
                ui.Draw()
                R.EndDrawing()
            let tap x y=
                hud.TestClick(x,y)
                draw()
                draw()
            draw()
            tap 256.f 288.f
            if f.Mode<>"drill" || not f.Active then failwith "Duel preview"
            for beat in Rail3D.Duel.beats do
                ui.Update(float(beat-f.Age))
                f.Hit 1
                f.Hit 1
                draw()
            if not f.Saved then failwith "Missed guard"
            ui.Update(12.)
            if f.Active then failwith "End of drill"
            tap 90.f 282.f
            if f.Mode<>"watch" || not f.Active then failwith "Watch preview"
            f.Preview("東京駅",Rail3D.Atlas.project 139.767 35.681,false)
            view.WarmStrike()
            draw()
            let cmd=ProcessStartInfo("ffmpeg.exe",sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/duel.wav -af volume=.74 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart reports/Encounter.mp4" width height)
            cmd.CreateNoWindow<-true
            cmd.UseShellExecute<-false
            cmd.RedirectStandardInput<-true
            use writer=new Process(StartInfo=cmd)
            let frames=[|15;48;74;104;117;121;125;137;158;174;197;215;226;248;262;283;306;319;337;352;365;392;412|] |> Array.map ((*)3)
            if record then writer.Start() |> ignore
            if paced then
                let elapsed=Stopwatch.StartNew()
                let gaps=ResizeArray<float>()
                let mutable last=0.
                while f.Active do
                    playFrame()
                    let now=elapsed.Elapsed.TotalMilliseconds
                    gaps.Add(now-last)
                    last<-now
                let times=gaps.ToArray()
                File.WriteAllLines(Path.Combine(folder,"duel-times.csv"),Array.append [|"frame,ms"|] (times |> Array.mapi(fun i v->sprintf "%d,%.4f" i v)))
                stats "Encounter real time" times[1..]
                printfn "TEST Encounter %.2f fps, first %.1f ms; >25 ms %d" (1000./Array.average times[1..]) times[0] (Array.filter(fun n->n>25.) times[1..] |> Array.length)
            else
                let mutable prev=0
                for i in (if record then [|0..1259|] else frames) do
                    ui.Update(float(i-prev)/30.)
                    prev<-i
                    draw()
                    if Array.contains i frames then saveFrame(sprintf "duel-%03d" (i/3))
                    if record then
                        let img=R.LoadImageFromScreen()
                        writer.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(img.Data,width*height*4))
                        R.UnloadImage img
                if record then
                    writer.StandardInput.Close()
                    writer.WaitForExit()
                    if writer.ExitCode<>0 then failwith "Encoding"
                ui.Update(3.)
            if f.Active then failwith "Return from encounter"
            f.Preview("東京駅",Rail3D.Atlas.project 139.767 35.681,true)
            ui.Update(11.92)
            draw()
            saveFrame "GuardInput"
            ui.Update(25.52)
            draw()
            saveFrame "LostStation"
            if f.Saved then failwith "Unanswered attack"
            printfn "PASS Encounter, 3 guard taps and missed defense, preview and exit"
        elif robot then
            let f=view.Fourth
            let saveFrame name=
                let img=R.LoadImageFromScreen()
                R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
                R.UnloadImage img
            let draw()=
                R.BeginDrawing()
                view.Render(true)
                ui.Draw()
                R.EndDrawing()
            let tap x y=
                hud.TestClick(x,y)
                draw()
                draw()
            let middle x y=tap (x+float32(width-1280)/2.f) (y+float32(height-720)/2.f)
            let cards()=tap (float32 width/2.f+77.f) (float32 height-73.f)
            draw()
            tap 240.f 230.f
            if f.Tour<>0 then failwith "Visit underground"
            for j in 0..7 do
                if f.Tour<>j then failwith "Tour camera"
                ui.Update(1.56)
                draw()
                saveFrame(sprintf "Facility%d" j)
                tap (float32 width-130.f) (float32 height-57.f)
            tap (float32 width-77.f) 42.f
            tap 93.f 121.f
            middle 888.f 546.f
            cards()
            saveFrame "FourthCard"
            middle 495.f 421.f
            saveFrame "FourthTargets"
            middle 347.f 244.f
            saveFrame "FourthConfirm"
            middle 896.f 546.f
            if not f.Active || ui.Table.Works.Length<>1 || not net.TxStopped || f.Target<>"京都" then failwith "Launch failed"
            let cmd=ProcessStartInfo("ffmpeg.exe",sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/fourth.wav -af volume=.74 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart reports/Fourth.mp4" width height)
            cmd.CreateNoWindow<-true
            cmd.UseShellExecute<-false
            cmd.RedirectStandardInput<-true
            use writer=new Process(StartInfo=cmd)
            let frames=[|16;41;53;67;83;95;113;133;149;164;175;186;194;208;218;229;235;243;263;296;321;347|] |> Array.map ((*)3)
            if record then writer.Start() |> ignore
            if paced then
                let elapsed=Stopwatch.StartNew()
                let gaps=ResizeArray<float>()
                let mutable last=0.
                while f.Active do
                    playFrame()
                    let now=elapsed.Elapsed.TotalMilliseconds
                    gaps.Add(now-last)
                    last<-now
                let times=gaps.ToArray()
                File.WriteAllLines(Path.Combine(folder,"fourth-times.csv"),Array.append [|"frame,ms"|] (times |> Array.mapi(fun i v->sprintf "%d,%.4f" i v)))
                stats "Fourth real time" times[1..]
                printfn "TEST Fourth %.2f fps, first %.1f ms; >25 ms %d" (1000./Array.average times[1..]) times[0] (Array.filter(fun n->n>25.) times[1..] |> Array.length)
            else
                let mutable prev=0
                for i in (if record then [|0..1109|] else frames) do
                    ui.Update(float(i-prev)/30.)
                    prev<-i
                    draw()
                    if Array.contains i frames then saveFrame(sprintf "fourth-%03d" (i/3))
                    if record then
                        let img=R.LoadImageFromScreen()
                        writer.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(img.Data,width*height*4))
                        R.UnloadImage img
                if record then
                    writer.StandardInput.Close()
                    writer.WaitForExit()
                    if writer.ExitCode<>0 then failwith "Encoding"
                ui.Update(3.)
            if f.Active || ui.Table.Stage<>"ready" then failwith "Return from fourth"
            draw()
            saveFrame "NewLine"
            tap (float32 width-102.f) 93.f
            saveFrame "Works"
            middle 396.f 550.f
            saveFrame "Orders"
            middle 883.f 550.f
            middle 883.f 550.f
            cards()
            middle 758.f 243.f
            middle 344.f 271.f
            ui.Update(1.)
            draw()
            saveFrame "OneStop"
            middle 425.f 216.f
            if not trip.Active || not(express trip.Path[0].Track) then failwith "New railway not chosen"
            for _ in 1..33 do ui.Update(0.1)
            draw()
            saveFrame "NewExpress"
            tap (float32 width/2.f+276.f) (float32 height-73.f)
            if ui.Table.Stage<>"landed" then failwith "No arrival"
            saveFrame "FirstArrival"
            tap (float32 width-96.f) 36.f
            if net.TxStopped || net.Works.Count<>0 then failwith "Route leak"
            printfn "PASS Fourth: inspection cameras, order, single-use construction, return, ledger, 1-stop ride, arrival, free travel"
        elif paced then
            let log=ResizeArray<string>()
            log.Add("scenario,frame,wall_ms,tiles,triangles")
            let ride label a b n wide =
                trip.Position(a)
                trip.Select(b)
                trip.Go()
                view.Home()
                if wide then view.Scale 2.f
                let clock=Stopwatch.StartNew()
                let mutable last=0.
                let gaps=ResizeArray<float>()
                for i=1 to n do
                    ui.Update(min 0.1 (float(R.GetFrameTime())))
                    audio.Update(zone(net.City trip.Here),false)
                    view.Rotate(0.0016f)
                    R.BeginDrawing()
                    view.Render(false)
                    ui.Draw()
                    audio.Effects(trip,ui.Table)
                    R.EndDrawing()
                    let now=clock.Elapsed.TotalMilliseconds
                    let triangles,_,_,_,tiles=view.Numbers
                    log.Add(sprintf "%s,%d,%.4f,%d,%d" label i (now-last) tiles triangles)
                    if i>1 then gaps.Add(now-last)
                    last<-now
                printfn "TEST %s %.2f fps; first %.1fms; >25ms = %d" label (1000./Seq.average gaps) (last-Seq.sum gaps) (Seq.filter(fun t->t>25.) gaps |> Seq.length)
                stats label (gaps.ToArray())
            ride "Matsue" (net.Find("島根県","松江市","松江駅",1)) (net.Find("島根県","松江市","国宝松江城大手前",1)) 1920 false
            ride "OsakaWide" (net.Find("大阪府","大阪市北区","大阪駅",0)) (net.Find("大阪府","大阪市北区","天満駅",0)) 480 true
            let tokyo=net.Find("東京都","千代田区","東京駅",0)
            view.Strike.Begin("東京駅",net.Places[tokyo].XY)
            let elapsed=Stopwatch.StartNew()
            let mutable last=0.
            let mutable n=0
            let gaps=ResizeArray<float>()
            while view.Strike.Active do
                playFrame()
                n<-n+1
                let now=elapsed.Elapsed.TotalMilliseconds
                let triangles,_,_,_,tiles=view.Numbers
                log.Add(sprintf "Guardian,%d,%.4f,%d,%d" n (now-last) tiles triangles)
                if n>1 then gaps.Add(now-last)
                last<-now
            printfn "TEST Guardian %.2f fps; first %.1fms; >25ms = %d" (1000./Seq.average gaps) (last-Seq.sum gaps) (Seq.filter(fun t->t>25.) gaps |> Seq.length)
            stats "Guardian" (gaps.ToArray())
            File.WriteAllLines(Path.Combine(folder,"paced.csv"),log)
        elif demo then
            let shot name=
                let img=R.LoadImageFromScreen()
                R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
                R.UnloadImage(img)
            let draw block=
                R.BeginDrawing()
                view.Render(block)
                ui.Draw()
                R.EndDrawing()
            let tap x y=
                hud.TestClick((if x=97.f then x else x+float32(width-1280)/2.f),(if y>610.f then y+float32(height-720) elif x=97.f then y else y+float32(height-720)/2.f))
                draw true
                draw true
            draw true
            tap 97.f 125.f
            tap 888.f 546.f
            tap 704.f 647.f
            tap 840.f 161.f
            shot "StrikeTargets"
            let tokyo=Array.contains "--tokyo" args
            let station=if tokyo then 8 else 16
            tap (if tokyo then 573.f else 931.f) 246.f
            shot "StrikeConfirm"
            tap 881.f 550.f
            if not view.Strike.Active || not(ui.Table.IsRuined station) then failwith "Launch failed"
            let cmd=ProcessStartInfo()
            cmd.FileName<-"ffmpeg.exe"
            cmd.Arguments<-sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/guardian.wav -af volume=.67 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart reports/Guardian.mp4" width height
            cmd.CreateNoWindow<-true
            cmd.UseShellExecute<-false
            cmd.RedirectStandardInput<-true
            use proc=new Process(StartInfo=cmd)
            if record then proc.Start() |> ignore
            use timer=new Rail3D.Timing.GpuTimer()
            let timings=ResizeArray<string>()
            timings.Add("frame,seconds,total_ms,gpu_ms")
            let frames=if record || Array.contains "--cost" args then [|0..614|] else [|0;51;96;160;210;257;317;366;402;429;457;490;553;596|]
            let mutable prev=0
            for i in frames do
                let sw=Stopwatch.StartNew()
                ui.Update(float(i-prev)/30.)
                prev<-i
                R.BeginDrawing()
                timer.Start()
                view.Render(true)
                ui.Draw()
                timer.Stop()
                R.EndDrawing()
                glFinish()
                timings.Add(sprintf "%d,%.4f,%.4f,%.4f" i view.Strike.Age sw.Elapsed.TotalMilliseconds (timer.Result()))
                if Array.contains i [|0;51;96;160;210;257;317;366;402;429;457;490;553;596|] then shot(sprintf "divine-%03d" i)
                if record then
                    let frame=R.LoadImageFromScreen()
                    proc.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(frame.Data,width*height*4))
                    R.UnloadImage frame
            if record then
                proc.StandardInput.Close()
                proc.WaitForExit()
                if proc.ExitCode<>0 then failwith "Movie encode failed"
            if frames.Length>100 then File.WriteAllLines(Path.Combine(folder,sprintf "strike-%d.csv" width),timings)
            ui.Update(1.)
            draw true
            if view.Strike.Active || ui.Table.Stage<>"ready" || not (ui.Table.IsRuined station) then failwith "Strike completion failed"
            tap 704.f 647.f
            shot "SpentHand"
            tap 873.f 548.f
            trip.Position(if tokyo then net.Find("東京都","千代田区","東京駅",0) else net.Find("大阪府","大阪市北区","大阪駅",0))
            draw true
            shot "AfterImpact"
            ui.Table.CloseYearForTest()
            draw true
            shot "YearStatement"
            tap 611.f 552.f
            shot "DisasterReport"
            printfn "TEST Nara -> %s, destruction and return PASS" view.Strike.Name
        elif film then
            trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
            let cmd=ProcessStartInfo("ffmpeg.exe","-loglevel error -y -f rawvideo -pix_fmt rgba -s 1280x720 -r 30 -i - -stream_loop -1 -i assets/bgm5.mp3 -af volume=.6,afade=t=out:st=33:d=1 -c:v libx264 -preset fast -crf 17 -pix_fmt yuv420p -c:a aac -b:a 160k -shortest -movflags +faststart reports/Matsue3D.mp4")
            cmd.CreateNoWindow<-true
            cmd.UseShellExecute<-false
            cmd.RedirectStandardInput<-true
            use proc=Process.Start(cmd)
            let mutable ending=0
            let mutable i=0
            while ending<72 do
                if i=55 then trip.Go()
                if i=200 || i=567 then view.Follow()
                ui.Update(1./30.)
                if not trip.Ready then ending<-ending+1
                view.Rotate(0.0008f)
                R.BeginDrawing()
                view.Render(true)
                ui.Draw()
                R.EndDrawing()
                let frame=R.LoadImageFromScreen()
                if i=410 || i=225 || i=800 then R.ExportImage(frame,Path.Combine(folder,sprintf "bus-%d.png" i)) |> ignore
                proc.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(frame.Data,width*height*4))
                R.UnloadImage frame
                i<-i+1
            proc.StandardInput.Close()
            proc.WaitForExit()
            printfn "MOVIE %d frames, result %d" i proc.ExitCode
        elif test then
            let mutable samples=0
            glGetIntegerv(0x80A9u,&samples)
            printfn "TEST startup %.1f ms, %dx%d MSAA %d" clock.Elapsed.TotalMilliseconds (R.GetRenderWidth()) (R.GetRenderHeight()) samples
            if R.GetRenderWidth()<>width || R.GetRenderHeight()<>height then failwith "Unexpected render size"
            use timer=new Rail3D.Timing.GpuTimer()
            let shot name=
                let img=R.LoadImageFromScreen()
                R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
                R.UnloadImage img
            let testCity label start dst=
                trip.Position(start)
                trip.Select(dst)
                trip.Go()
                view.Home()
                if label="OsakaWide" then view.Scale 2.f
                let draw block=
                    R.BeginDrawing()
                    timer.Start()
                    view.Render(block)
                    ui.Draw()
                    timer.Stop()
                    R.EndDrawing()
                let startClock=Stopwatch.StartNew()
                draw true
                glFinish()
                printfn "TEST %s cold %.2f ms" label startClock.Elapsed.TotalMilliseconds
                for _ in 1..5 do draw false
                if not quick then shot(label+"-start")
                let frames,cpu,gpu=ResizeArray<float>(),ResizeArray<float>(),ResizeArray<float>()
                let mutable minTriangles,maxTriangles=Int32.MaxValue,0
                let graphics=ResizeArray<float>()
                let count=if quick then 24 else 1200
                let sample=ResizeArray<string>()
                sample.Add("frame,frame_ms,submitAndSwap_ms,finishWait_ms,gpuQuery_ms,triangles,buildings,roadSegments,water,tiles")
                let sw=Stopwatch()
                let total=Stopwatch.StartNew()
                for i in 1..count do
                    sw.Restart()
                    ui.Update(if quick then 0.14 else 1./60.)
                    view.Rotate(0.0016f)
                    draw false
                    let submit=sw.Elapsed.TotalMilliseconds
                    glFinish()
                    let elapsed=sw.Elapsed.TotalMilliseconds
                    frames.Add elapsed;cpu.Add submit;gpu.Add(elapsed-submit)
                    let gpuMs=timer.Result()
                    graphics.Add gpuMs
                    let tri,b,r,wa,ti=view.Numbers
                    sample.Add(sprintf "%d,%.4f,%.4f,%.4f,%.4f,%d,%d,%d,%d,%d" i elapsed submit (elapsed-submit) gpuMs tri b r wa ti)
                    minTriangles<-min minTriangles tri
                    maxTriangles<-max maxTriangles tri
                    if not trip.Ready then trip.Position(start);trip.Select(dst);trip.Go()
                let seconds=total.Elapsed.TotalSeconds
                let _,b,r,a,n=view.Numbers
                printfn "TEST %s fps=%.1f triangles=%d..%d buildings=%d roads=%d water=%d tiles=%d" label (float count/seconds) minTriangles maxTriangles b r a n
                if not quick then File.WriteAllLines(Path.Combine(folder,sprintf "%s-%d.csv" label width),sample)
                stats (label+" GPU elapsed") (graphics.ToArray())
                stats (label+" frame") (frames.ToArray())
                stats (label+" submit+swap") (cpu.ToArray())
                stats (label+" finish-wait") (gpu.ToArray())
                if not quick then shot(label+"-ride")
            testCity "Matsue" (net.Find("島根県","松江市","松江駅",1)) (net.Find("島根県","松江市","国宝松江城大手前",1))
            testCity "Tokyo" (net.Find("東京都","千代田区","東京駅",0)) (net.Find("東京都","千代田区","神田駅",0))
            if not quick then testCity "Osaka" (net.Find("大阪府","大阪市北区","大阪駅",0)) (net.Find("大阪府","大阪市北区","天満駅",0))
            if not quick then testCity "OsakaWide" (net.Find("大阪府","大阪市北区","大阪駅",0)) (net.Find("大阪府","大阪市北区","天満駅",0))
            trip.Cancel()
            ui.Nearby();R.BeginDrawing();view.Render(false);ui.Draw();R.EndDrawing()
            shot "Stops"
            if quick then
                let redraw()=
                    R.BeginDrawing()
                    view.Render(true)
                    ui.Draw()
                    R.EndDrawing()
                let tap x y=
                    hud.TestClick(x,y)
                    redraw()
                    redraw()
                tap 903.f 115.f
                tap 92.f 124.f
                if ui.Table.Stage<>"setup" then failwith "Setup did not open"
                shot "BoardSetup"
                tap 888.f 546.f
                if ui.Table.Stage<>"ready" then failwith "Start failed"
                shot "BoardReady"
                tap 900.f 646.f
                ui.Update(1.)
                redraw()
                shot "BoardChoices"
                if ui.Table.Stage<>"choose" then failwith "Choose failed"
                tap 427.f 219.f
                if trip.Active then tap 910.f 644.f
                redraw()
                shot "BoardArrival"
                if ui.Table.Stage<>"landed" then failwith "Arrival failed"
                tap 900.f 551.f
                for i in 1..4 do ui.Update(2.);redraw()
                if ui.Table.Stage<>"ready" then failwith "CPU turn failed"
                tap 1150.f 44.f
                if ui.Table.Active then failwith "Leave board failed"
                printfn "TEST UI turn, CPU turns, return to tour PASS"
                trip.Position(net.Find("島根県","松江市","松江駅",1))
                redraw()
                shot "Start3D"
                tap 246.f 120.f
                if trip.Path.Length<>4 then failwith "Matsue shortcut"
                tap 1100.f 638.f
                if not trip.Active then failwith "Matsue departure"
                tap 914.f 627.f
                for _ in 1..80 do ui.Update(0.1)
                if trip.Ready || net.Places[trip.Here].Name<>"宍道湖遊覧船乗場" then failwith "Requested stop"
                printfn "TEST Matsue shortcut, depart and early stop PASS"
                tap 245.f 176.f
                shot "Landmarks"
                for j in 0..landmarks.Length-1 do
                    if j>0 then tap 245.f 176.f
                    tap 741.f (218.f+float32 j*53.f)
                    if view.Sight<>j then failwith "Landmark failed"
                    redraw()
                    shot(sprintf "Place%d" j)
                    if j>=5 then
                        ui.Photo()
                        view.Scale 0.84f
                        redraw()
                        shot(if j=5 then "TsukubaExpo" else "TsukubaForum")
                        ui.Photo()
                tap 78.f 178.f
                let _,_,forum,_,_=landmarks[view.Sight]
                if not view.Strike.Active || view.Strike.Target<>forum then failwith "Preview must target landmark"
                ui.Update(12.5)
                redraw()
                shot "TsukubaPreview"
                tap 1190.f 29.f
                if view.Strike.Active || view.Sight<>6 then failwith "Preview return to forum"
                tap 1235.f 402.f
                if view.Sight>=0 then failwith "Landmark return"
                tap 1233.f 454.f
                if not view.Following then failwith "Follow camera"
                trip.Position(net.Find("島根県","松江市","松江駅",1))
                trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
                trip.Go()
                for _ in 1..91 do ui.Update(0.09);redraw()
                shot "FollowBus"
                trip.Cancel()
                tap 78.f 178.f
                if not view.Strike.Active then failwith "Preview failed"
                ui.Update(1.)
                tap 1190.f 29.f
                if view.Strike.Active || ui.Table.Active then failwith "Preview exit"
                printfn "TEST %d landmarks, follow camera and non-destructive preview PASS" landmarks.Length
            let io,gen,upload=Array.unzip3(view.Timings.ToArray())
            stats "tile read+inflate" io
            stats "tile generation" gen
            stats "tile upload" upload
            printfn "TEST peak working set %.1f MiB" (float(Process.GetCurrentProcess().PeakWorkingSet64)/1048576.)
        else
            while not ui.Quit && not(closing()) do
                playFrame()
            trip.Save()
    try run() finally R.CloseWindow()
    0
