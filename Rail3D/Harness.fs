module Rail3D.Harness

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
open Rail3D.Audio

let stats label (times:float[])=
    let sorted=Array.sort times
    let pct q=sorted[min (sorted.Length-1) (int(ceil(q*float sorted.Length))-1)]
    printfn "TEST %s n=%d avg=%.3f p50=%.3f p95=%.3f p99=%.3f max=%.3f ms" label times.Length (Array.average times) (pct 0.5) (pct 0.95) (pct 0.99) (Array.last sorted)

[<System.Runtime.InteropServices.DllImport("opengl32.dll")>]
extern void glGetIntegerv(uint32 pname,int& value)

let run args folder (clock:Stopwatch) (net:Network) (trip:Trip) (view:View) (hud:Hud) (ui:Game) (audio:Audio) (playFrame:unit->unit)=
    let width,height=R.GetScreenWidth(),R.GetScreenHeight()
    let paced=Array.contains "--paced" args
    let film=Array.contains "--film" args
    let demo=Array.contains "--strike" args
    let record=Array.contains "--record" args
    let robot=Array.contains "--fourth" args
    let duel=Array.contains "--duel" args
    let showcase=Array.contains "--showcase" args
    let quick=Array.contains "--smoke" args
    let button draw name=hud.TestButton name;draw();draw()
    let theater draw title=button draw "シアター";button draw title
    let look=args |> Array.tryFindIndex((=) "--look")
    let mutable previousPause=GC.GetTotalPauseDuration()
    let costs()=
        let count,ms=view.Uploads
        let pause=GC.GetTotalPauseDuration()
        let delta=(pause-previousPause).TotalMilliseconds
        previousPause<-pause
        sprintf ",%d,%.4f,%.4f" count ms delta
    if look.IsSome then
        // --look "name:lon,lat,yaw,pitch,zoom[,frames,yaw,x,z per frame]" ... renders stills without the interface.
        for spec in args[look.Value+1..] |> Array.takeWhile(fun a->not(a.StartsWith "--")) do
            let name,rest=let k=spec.IndexOf ':' in spec[..k-1],spec[k+1..]
            let v=rest.Split ',' |> Array.map(fun s->Double.Parse(s,Globalization.CultureInfo.InvariantCulture))
            let clock=Stopwatch.StartNew()
            view.Look(project v[0] v[1],float32 v[2],float32 v[3],float32 v[4])
            if name.StartsWith "ride" then
                // Follow the stop's own vehicle instead of the free point.
                view.Ride(float32 v[2],float32 v[3],float32 v[4])
            let frames=if v.Length>5 then int v[5] else 0
            for i in 0..max 1 frames do
                // Optional drift per frame: yaw, x, z.
                if i>0 && v.Length>8 then view.Drift(float32 v[6],float32 v[7],float32 v[8])
                Rail3D.Gpu.Frame.start();view.Render(true)
                if i>0 || frames=0 then
                    let img=Rail3D.Gpu.Frame.picture()
                    if frames>0 || i=1 then R.ExportImage(img,Path.Combine(folder,(if frames>0 then sprintf "%s-%03d.png" name i else name+".png"))) |> ignore
                    R.UnloadImage img
                Rail3D.Gpu.Frame.finish()
            let t,b,r,w,n=view.Numbers
            printfn "LOOK %s %d triangles, %d buildings, %d roads, %d tiles, %.0f ms" name t b r n clock.Elapsed.TotalMilliseconds
            if Array.contains "--passes" args then
                Gpu.Clock.On<-true
                for _ in 1..90 do Gpu.Frame.start();view.Render(false);Gpu.Frame.finish()
                Gpu.Clock.On<-false
                printfn "PASS %s %s" name (Gpu.Clock.report())
            if Array.contains "--memory" args then
                for line in Gpu.inventory() do printfn "%s" line
        let io,cpu,gpu=Array.unzip3(view.Timings.ToArray())
        stats "tile build" cpu
        stats "tile upload" gpu
    elif showcase || quick then
        let draw()=
            Rail3D.Gpu.Frame.start()
            if not ui.Cinema.Active then view.Render(false)
            ui.Draw()
            Rail3D.Gpu.Frame.finish()
        let shot name=
            draw()
            let img=Rail3D.Gpu.Frame.picture()
            R.ExportImage(img,Path.Combine(folder,sprintf "%s-%d.png" name width)) |> ignore
            R.UnloadImage img
        let tap=button draw
        ui.Cinema.ShowTitle()
        shot "Title"
        tap "オープニング"
        ui.Update(4.2)
        shot "Intro"
        ui.Update(5.)
        tap "設定"
        shot "Settings"
        tap "ED再生"
        ui.Update(6.5)
        shot "Credits"
        ui.Update(11.)
        tap "駅の写真帳"
        tap "次の駅"
        shot "Station"
        tap "原典を開く"
        tap "ライセンスを開く"
        tap "閉じる"
        tap "全国自由旅行"
        Rail3D.Gpu.Frame.start();view.Render(true);Rail3D.Gpu.Frame.finish()
        shot "Travel"
        tap "全国地図"
        shot "Japan"
        tap "旅の手帳"
        shot "Book"
        tap "戻る"
        tap "シアター"
        shot "Theater"
        tap "閉じる"
        if ui.Cinema.Active || ui.Screen<>World || hud.Measure("　",20.f)<>20.f then failwith "Navigation or spacing"
        printfn "PASS Cinema, settings, attribution, album, map, theater and glyph spacing"
    if showcase || look.IsSome then ()
    elif duel then
        let f=view.Duel
        let saveFrame name=
            let img=Rail3D.Gpu.Frame.picture()
            R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
            R.UnloadImage img
        let draw()=
            Rail3D.Gpu.Frame.start()
            view.Render(false)
            ui.Draw()
            Rail3D.Gpu.Frame.finish()
        let tap x y=
            hud.TestClick(x,y)
            draw()
            draw()
        draw()
        theater draw "四号で迎撃する"
        if f.Mode<>"drill" || not f.Active then failwith "Duel preview"
        for beat in Rail3D.Duel.beats[..1] do
            ui.Update(float(beat-f.Age))
            f.Hit 1
            f.Hit 1
            draw()
        ui.Update(0.8)
        if not f.Saved || not f.Decided then failwith "Missed guard"
        ui.Update(12.)
        if f.Active then failwith "End of drill"
        theater draw "遭遇戦の試写"
        if f.Mode<>"watch" || not f.Active then failwith "Watch preview"
        f.Preview("東京駅",Rail3D.Atlas.project 139.767 35.681,false)
        view.WarmStrike()
        draw()
        let cmd=ProcessStartInfo("ffmpeg.exe",sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/duel.wav -af volume=.74 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart \"%s\"" width height (Path.Combine(folder,"Encounter.mp4")))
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
            let counters=ResizeArray<string>()
            while f.Active do
                playFrame()
                let now=elapsed.Elapsed.TotalMilliseconds
                gaps.Add(now-last)
                counters.Add(costs())
                last<-now
            let times=gaps.ToArray()
            File.WriteAllLines(Path.Combine(folder,"duel-times.csv"),Array.append [|"frame,ms,uploadedTiles,uploadMs,gcPauseMs"|] (times |> Array.mapi(fun i v->sprintf "%d,%.4f" i v+counters[i])))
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
                    let img=Rail3D.Gpu.Frame.picture()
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
        f.Start("東京駅",Rail3D.Atlas.project 139.767 35.681,"watch",[|62;0;74;0;85;0|],ignore)
        ui.Update(37.44)
        draw()
        saveFrame "LostStation"
        if f.Saved then failwith "Unanswered attack"
        printfn "PASS Encounter, 2-0 guard and missed defense, preview and exit"
    elif robot then
        let f=view.Fourth
        let saveFrame name=
            let img=Rail3D.Gpu.Frame.picture()
            R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
            R.UnloadImage img
        let draw()=
            Rail3D.Gpu.Frame.start()
            view.Render(true)
            ui.Draw()
            Rail3D.Gpu.Frame.finish()
        let tap x y=
            hud.TestClick(x,y)
            draw()
            draw()
        let middle x y=tap (x+float32(width-1280)/2.f) (y+float32(height-720)/2.f)
        let cards()=tap (float32 width/2.f+77.f) (float32 height-73.f)
        draw()
        theater draw "地下都市見学"
        if f.Tour<>0 then failwith "Visit underground"
        for j in 0..7 do
            if f.Tour<>j then failwith "Tour camera"
            ui.Update(1.56)
            draw()
            saveFrame(sprintf "Facility%d" j)
            tap (float32 width-130.f) (float32 height-57.f)
        tap (float32 width-77.f) 42.f
        button draw "3Dすごろく"
        button draw "新しく始める"
        cards()
        saveFrame "FourthCard"
        button draw "第四学群起動　１回限り"
        saveFrame "FourthTargets"
        middle 347.f 244.f
        saveFrame "FourthConfirm"
        button draw "地上展開を発令"
        if not f.Active || ui.Table.Works.Length<>1 || not net.TxStopped || f.Target<>"金沢" then failwith "Launch failed"
        let cmd=ProcessStartInfo("ffmpeg.exe",sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/fourth.wav -af volume=.74 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart \"%s\"" width height (Path.Combine(folder,"Fourth.mp4")))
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
            let counters=ResizeArray<string>()
            while f.Active do
                playFrame()
                let now=elapsed.Elapsed.TotalMilliseconds
                gaps.Add(now-last)
                counters.Add(costs())
                last<-now
            let times=gaps.ToArray()
            File.WriteAllLines(Path.Combine(folder,"fourth-times.csv"),Array.append [|"frame,ms,uploadedTiles,uploadMs,gcPauseMs"|] (times |> Array.mapi(fun i v->sprintf "%d,%.4f" i v+counters[i])))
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
                    let img=Rail3D.Gpu.Frame.picture()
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
        middle 758.f 275.f
        button draw "1"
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
        log.Add("scenario,frame,wall_ms,tiles,triangles,uploadedTiles,uploadMs,gcPauseMs")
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
                Rail3D.Gpu.Frame.start()
                view.Render(false)
                ui.Draw()
                audio.Effects(trip,ui.Table)
                Rail3D.Gpu.Frame.finish()
                let now=clock.Elapsed.TotalMilliseconds
                let triangles,_,_,_,tiles=view.Numbers
                log.Add(sprintf "%s,%d,%.4f,%d,%d" label i (now-last) tiles triangles+costs())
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
            log.Add(sprintf "Guardian,%d,%.4f,%d,%d" n (now-last) tiles triangles+costs())
            if n>1 then gaps.Add(now-last)
            last<-now
        printfn "TEST Guardian %.2f fps; first %.1fms; >25ms = %d" (1000./Seq.average gaps) (last-Seq.sum gaps) (Seq.filter(fun t->t>25.) gaps |> Seq.length)
        stats "Guardian" (gaps.ToArray())
        File.WriteAllLines(Path.Combine(folder,"paced.csv"),log)
        for line in Gpu.inventory() do printfn "%s" line
    elif demo then
        let shot name=
            let img=Rail3D.Gpu.Frame.picture()
            R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
            R.UnloadImage(img)
        let draw block=
            Rail3D.Gpu.Frame.start()
            view.Render(block)
            ui.Draw()
            Rail3D.Gpu.Frame.finish()
        let tap x y=
            hud.TestClick((if x=97.f then x else x+float32(width-1280)/2.f),(if y>610.f then y+float32(height-720) elif x=97.f then y else y+float32(height-720)/2.f))
            draw true
            draw true
        draw true
        let choose=button (fun ()->draw true)
        choose "3Dすごろく"
        choose "新しく始める"
        choose "カード"
        button (fun ()->draw true) "飛天大仏　１回限り"
        shot "StrikeTargets"
        let tokyo=Array.contains "--tokyo" args
        let station=if tokyo then 8 else 16
        choose (ui.Table.TargetCaption station)
        shot "StrikeConfirm"
        button (fun ()->draw true) "奈良から発進！"
        if not view.Strike.Active || not(ui.Table.IsRuined station) then failwith "Launch failed"
        let cmd=ProcessStartInfo()
        cmd.FileName<-"ffmpeg.exe"
        cmd.Arguments<-sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -i maps/guardian.wav -af volume=.67 -c:v libx264 -preset fast -crf 16 -pix_fmt yuv420p -c:a aac -b:a 192k -shortest -movflags +faststart \"%s\"" width height (Path.Combine(folder,"Guardian.mp4"))
        cmd.CreateNoWindow<-true
        cmd.UseShellExecute<-false
        cmd.RedirectStandardInput<-true
        use proc=new Process(StartInfo=cmd)
        if record then proc.Start() |> ignore
        use timer=new Rail3D.Timing.GpuTimer()
        let timings=ResizeArray<string>()
        timings.Add("frame,seconds,total_ms,gpu_ms,uploadedTiles,uploadMs,gcPauseMs")
        let frames=if record || Array.contains "--cost" args then [|0..614|] else [|0;51;96;160;210;257;317;366;402;429;457;490;553;596|]
        let mutable prev=0
        for i in frames do
            let sw=Stopwatch.StartNew()
            ui.Update(float(i-prev)/30.)
            prev<-i
            Rail3D.Gpu.Frame.start()
            timer.Start()
            view.Render(true)
            ui.Draw()
            timer.Stop()
            Rail3D.Gpu.Frame.finish()
            glFinish()
            timings.Add(sprintf "%d,%.4f,%.4f,%.4f" i view.Strike.Age sw.Elapsed.TotalMilliseconds (timer.Result())+costs())
            if Array.contains i [|0;51;96;160;210;257;317;366;402;429;457;490;553;596|] then shot(sprintf "divine-%03d" i)
            if record then
                let frame=Rail3D.Gpu.Frame.picture()
                proc.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(frame.Data,width*height*4))
                R.UnloadImage frame
        if record then
            proc.StandardInput.Close()
            proc.WaitForExit()
            if proc.ExitCode<>0 then failwith "Movie encode failed"
        if frames.Length>100 then File.WriteAllLines(Path.Combine(folder,sprintf "strike-%d.csv" width),timings)
        ui.Update(1.)
        draw true
        if view.Strike.Active || ui.Table.Stage<>"result" || not (ui.Table.IsRuined station) then failwith "Strike completion failed"
        shot "ImpactCosts"
        let click=button (fun ()->draw true)
        click "発進を再生"
        ui.Update(21.)
        draw true
        click "対戦に戻る"
        if ui.Table.Stage<>"ready" then failwith "Return from incident"
        click "カード"
        shot "SpentHand"
        click "戻る"
        trip.Position(if tokyo then net.Find("東京都","千代田区","東京駅",0) else net.Find("大阪府","大阪市北区","大阪駅",0))
        draw true
        shot "AfterImpact"
        ui.Table.CloseYearForTest()
        draw true
        shot "YearStatement"
        click "損害報告書"
        shot "DisasterReport"
        click "閉じる"
        click "エンディング"
        ui.Update(8.)
        draw false
        shot "Winner"
        ui.Update(10.)
        if ui.Cinema.Active || ui.Table.Stage<>"end" then failwith "ED return"
        printfn "TEST Nara -> %s, destruction and return PASS" view.Strike.Name
    elif Array.contains "--ride" args then
        // Real trips at thirty steps a second: a film and a table of positions for each.
        let film' name (frames:int) (each:int->unit)=
            let cmd=ProcessStartInfo("ffmpeg.exe",sprintf "-loglevel error -y -f rawvideo -pix_fmt rgba -s %dx%d -r 30 -i - -c:v libx264 -preset fast -crf 17 -pix_fmt yuv420p \"%s\"" width height (Path.Combine(folder,name+".mp4")))
            cmd.CreateNoWindow<-true
            cmd.UseShellExecute<-false
            cmd.RedirectStandardInput<-true
            use proc=Process.Start cmd
            let table=ResizeArray ["frame,x,y,z,heading,yaw,ms"]
            view.Beat<-1.f/30.f
            for i in 0..frames-1 do
                each i
                ui.Update(1./30.)
                let clock=Stopwatch.StartNew()
                Rail3D.Gpu.Frame.start()
                view.Render(false)
                ui.Draw()
                Rail3D.Gpu.Frame.finish()
                let struct(x,z,y,heading,yaw)=let (a,b),p,h,yaw=view.Stand in struct(float a*64.+float p.X,float b*64.+float p.Z,p.Y,h,yaw)
                table.Add(sprintf "%d,%.4f,%.4f,%.4f,%.3f,%.4f,%.2f" i x y z heading yaw clock.Elapsed.TotalMilliseconds)
                let frame=Rail3D.Gpu.Frame.picture()
                proc.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(frame.Data,width*height*4))
                R.UnloadImage frame
            proc.StandardInput.Close()
            proc.WaitForExit()
            view.Beat<-0.f
            File.WriteAllLines(Path.Combine(folder,name+".csv"),table)
            printfn "RIDE %s %d frames, encoder %d" name frames proc.ExitCode
        let settle()=for _ in 0..2 do Rail3D.Gpu.Frame.start();view.Render(true);Rail3D.Gpu.Frame.finish()
        // Further trips as "name:県,市[,駅,種別]>県,市[,駅,種別]:frames:frames to pass unseen first".
        let specs=args |> Array.skip(1+Array.IndexOf(args,"--ride")) |> Array.filter(fun a->a.Contains '>')
        for spec in specs do
            let parts=spec.Split ':'
            let place (text:string)=
                match text.Split ',' with
                | [|pref;city|]->net.Anchor(Array.FindIndex(net.Towns,fun t->t.Pref=pref && t.Name=city))
                | f->net.Find(f[0],f[1],f[2],int f[3])
            let ends=parts[1].Split '>'
            trip.Cancel()
            view.Home()
            trip.Position(place ends[0])
            trip.Select(place ends[1])
            for leg in trip.Path do printfn "RIDE %s kind %d %.0f m" parts[0] leg.Track.Kind leg.Track.Meters
            trip.Go()
            for _ in 1..int parts[3] do trip.Update(1./30.)
            settle()
            film' parts[0] (int parts[2]) (fun i->if i=60 then view.Follow())
        if specs.Length=0 then
            trip.Position(net.Find("島根県","松江市","松江駅",1))
            trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
            settle()
            film' "bus" 600 (fun i->if i=20 then trip.Go() elif i=90 || i=420 then view.Follow())
            trip.Cancel()
            view.Home()
            trip.Position(net.Find("東京都","千代田区","東京駅",0))
            trip.Select(net.Find("神奈川県","横浜市西区","横浜駅",0))
            settle()
            film' "train" 600 (fun i->if i=20 then trip.Go() elif i=100 || i=420 then view.Follow())
    elif film then
        trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
        let cmd=ProcessStartInfo("ffmpeg.exe","-loglevel error -y -f rawvideo -pix_fmt rgba -s 1280x720 -r 30 -i - -stream_loop -1 -i assets/bgm5.mp3 -af volume=.6,afade=t=out:st=33:d=1 -c:v libx264 -preset fast -crf 17 -pix_fmt yuv420p -c:a aac -b:a 160k -shortest -movflags +faststart \""+Path.Combine(folder,"Matsue3D.mp4")+"\"")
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
            Rail3D.Gpu.Frame.start()
            view.Render(true)
            ui.Draw()
            Rail3D.Gpu.Frame.finish()
            let frame=Rail3D.Gpu.Frame.picture()
            if i=410 || i=225 || i=800 then R.ExportImage(frame,Path.Combine(folder,sprintf "bus-%d.png" i)) |> ignore
            proc.StandardInput.BaseStream.Write(ReadOnlySpan<byte>(frame.Data,width*height*4))
            R.UnloadImage frame
            i<-i+1
        proc.StandardInput.Close()
        proc.WaitForExit()
        printfn "MOVIE %d frames, result %d" i proc.ExitCode
    else
        let mutable samples=0
        Rail3D.Gpu.bindFramebuffer(Rail3D.Gpu.Frame.current().Id)
        glGetIntegerv(0x80A9u,&samples)
        Rail3D.Gpu.bindFramebuffer 0u
        printfn "TEST startup %.1f ms, %dx%d MSAA %d" clock.Elapsed.TotalMilliseconds (R.GetRenderWidth()) (R.GetRenderHeight()) samples
        if R.GetRenderWidth()<>width || R.GetRenderHeight()<>height then failwith "Unexpected render size"
        use timer=new Rail3D.Timing.GpuTimer()
        let shot name=
            let img=Rail3D.Gpu.Frame.picture()
            R.ExportImage(img,Path.Combine(folder,name+".png")) |> ignore
            R.UnloadImage img
        let testCity label start dst=
            trip.Position(start)
            trip.Select(dst)
            trip.Go()
            view.Home()
            if label="OsakaWide" then view.Scale 2.f
            let draw block=
                Rail3D.Gpu.Frame.start()
                timer.Start()
                view.Render(block)
                ui.Draw()
                timer.Stop()
                Rail3D.Gpu.Frame.finish()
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
            sample.Add("frame,frame_ms,submitAndSwap_ms,finishWait_ms,gpuQuery_ms,triangles,buildings,roadSegments,water,tiles,uploadedTiles,uploadMs,gcPauseMs")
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
                sample.Add(sprintf "%d,%.4f,%.4f,%.4f,%.4f,%d,%d,%d,%d,%d" i elapsed submit (elapsed-submit) gpuMs tri b r wa ti+costs())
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
        ui.Nearby();Rail3D.Gpu.Frame.start();view.Render(false);ui.Draw();Rail3D.Gpu.Frame.finish()
        shot "Stops"
        if quick then
            let redraw()=
                Rail3D.Gpu.Frame.start()
                view.Render(true)
                ui.Draw()
                Rail3D.Gpu.Frame.finish()
            let tap x y=
                hud.TestClick(x,y)
                redraw()
                redraw()
            tap 903.f 115.f
            button redraw "3Dすごろく"
            if ui.Table.Stage<>"setup" then failwith "Setup did not open"
            shot "BoardSetup"
            button redraw "新しく始める"
            if ui.Table.Stage<>"ready" then failwith "Start failed"
            shot "BoardReady"
            button redraw "サイコロ"
            ui.Update(1.)
            redraw()
            shot "BoardChoices"
            if ui.Table.Stage<>"choose" then failwith "Choose failed"
            tap 427.f 219.f
            if trip.Active then tap 910.f 644.f
            redraw()
            shot "BoardArrival"
            if ui.Table.Stage<>"landed" then failwith "Arrival failed"
            tap 430.f 299.f
            if ui.Cinema.Active then
                shot "ArrivalPhoto"
                button redraw "閉じる"
                if ui.Table.Stage<>"landed" then failwith "Photo interrupted purchase"
            tap 900.f 551.f
            for i in 1..4 do ui.Update(2.);redraw()
            if ui.Table.Stage<>"ready" then failwith "CPU turn failed"
            button redraw "対戦を保存して戻る"
            if ui.Table.Active then failwith "Leave board failed"
            printfn "TEST UI turn, CPU turns, return to tour PASS"
            trip.Position(net.Find("島根県","松江市","松江駅",1))
            redraw()
            shot "Start3D"
            trip.Position(net.Find("島根県","松江市","松江駅",0))
            button redraw "松江城へバス旅"
            if trip.Path.Length<>4 then failwith "Matsue shortcut"
            tap 1100.f 638.f
            if not trip.Active then failwith "Matsue departure"
            tap 914.f 627.f
            for _ in 1..80 do ui.Update(0.1)
            if trip.Ready || net.Places[trip.Here].Name<>"宍道湖遊覧船乗場" then failwith "Requested stop"
            printfn "TEST Matsue shortcut, depart and early stop PASS"
            theater redraw "名所めぐり"
            shot "Landmarks"
            for j in 0..landmarks.Length-1 do
                if j>0 then theater redraw "名所めぐり"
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
            theater redraw "大仏の試写"
            let _,_,forum,_,_=landmarks[view.Sight]
            if not view.Strike.Active || view.Strike.Target<>forum then failwith "Preview must target landmark"
            ui.Update(12.5)
            redraw()
            shot "TsukubaPreview"
            tap 1190.f 29.f
            if view.Strike.Active || view.Sight<>6 then failwith "Preview return to forum"
            tap 1235.f 402.f
            if view.Sight>=0 then failwith "Landmark return"
            view.Follow()
            if not view.Following then failwith "Follow camera"
            trip.Position(net.Find("島根県","松江市","松江駅",1))
            trip.Select(net.Find("島根県","松江市","国宝松江城大手前",1))
            trip.Go()
            for _ in 1..91 do ui.Update(0.09);redraw()
            shot "FollowBus"
            trip.Cancel()
            theater redraw "大仏の試写"
            if not view.Strike.Active then failwith "Preview failed"
            ui.Update(1.)
            tap 1190.f 29.f
            if view.Strike.Active || ui.Table.Active then failwith "Preview exit"
            printfn "TEST %d landmarks, follow camera and non-destructive preview PASS" landmarks.Length
        let io,gen,upload=Array.unzip3(view.Timings.ToArray())
        stats "tile read+inflate" io
        stats "tile generation" gen
        stats "tile upload" upload
        let mib (v:int64)=float v/1048576.
        let own=Process.GetCurrentProcess()
        for line in Gpu.inventory() do printfn "%s" line
        printfn "TEST peak working set %.1f MiB, now %.1f, private %.1f" (mib own.PeakWorkingSet64) (mib own.WorkingSet64) (mib own.PrivateMemorySize64)
        let info=GC.GetGCMemoryInfo()
        printfn "TEST managed heap %.1f MiB committed, %.1f in use, %.1f reachable" (mib info.TotalCommittedBytes) (mib(GC.GetTotalMemory false)) (mib(GC.GetTotalMemory true))