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

let runGame args =
    Console.OutputEncoding<-Text.Encoding.UTF8
    let cwd=Environment.CurrentDirectory
    let mutable root=DirectoryInfo(AppContext.BaseDirectory)
    while not(isNull root) && not(File.Exists(Path.Combine(root.FullName,"maps","board.json"))) do root<-root.Parent
    if not(isNull root) then Environment.CurrentDirectory<-root.FullName
    let paced=Array.contains "--paced" args
    let film=Array.contains "--film" args
    let demo=Array.contains "--strike" args
    let robot=Array.contains "--fourth" args
    let duel=Array.contains "--duel" args
    let showcase=Array.contains "--showcase" args
    let test=showcase || duel || robot || demo || paced || film || Array.contains "--benchmark" args || Array.contains "--smoke" args || Array.contains "--look" args || Array.contains "--ride" args
    let validation=Array.contains "--validate" args
    let quick=Array.contains "--smoke" args
    let folder=Path.Combine(cwd,"reports")
    if test then Directory.CreateDirectory folder |> ignore
    let full=Array.contains "--1080" args && not film && not quick
    let width,height=if showcase && Array.contains "--compact" args then 980,610 elif full then 1920,1080 else 1280,720
    let clock=Stopwatch.StartNew()
    checkMap "maps/japan.pmtiles"
    let extra="maps/PLATEAU_2023_LOD0.pmtiles"
    let urban=
        if not(File.Exists extra) || Array.contains "--gsi" args then None else
        try checkMap extra; Some(new Archive(extra))
        with ex->printfn "WARNING PLATEAU disabled: %s" ex.Message;None
    use disposeUrban={new IDisposable with member _.Dispose()=urban |> Option.iter(fun a->(a:>IDisposable).Dispose())}
    if Array.contains "--census" args then
        use data=new Archive("maps/japan.pmtiles")
        Rail3D.Realm.census data "maps/cover.png"
        Environment.Exit(0)
    if validation then
        use data=new Archive("maps/japan.pmtiles",?urban=urban)
        let net=Network("maps")
        Directory.CreateDirectory folder |> ignore
        Rail3D.Glyphs.audit()
        Rail3D.Duel.audit()
        Rail3D.Cinema.audit()
        Rail3D.WorldMap.audit net
        Rail3D.PlaceSearch.audit net (net.Find("島根県","松江市","松江駅",1)) folder
        Rail3D.Verify.audit net data folder
        Rail3D.Rules.Match(net,true).Audit()
        Environment.Exit(0)
    R.SetConfigFlags(ConfigFlags.HighDpiWindow ||| (if test then ConfigFlags.HiddenWindow ||| ConfigFlags.UndecoratedWindow ||| ConfigFlags.AlwaysRunWindow else ConfigFlags.ResizableWindow))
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
        use archive=new Archive("maps/japan.pmtiles",?urban=urban)
        if test then printfn "START %-12s %.0f ms" "window" clock.Elapsed.TotalMilliseconds
        use hud=new Hud()
        if test then printfn "START %-12s %.0f ms" "letters" clock.Elapsed.TotalMilliseconds
        use audio=new Audio((not test || quick || paced || showcase),test)
        if test then printfn "START %-12s %.0f ms" "sound" clock.Elapsed.TotalMilliseconds
        if quick then audio.Check()
        let task=System.Threading.Tasks.Task.Run(fun ()->Network("maps"))
        let loading title =
            R.ClearBackground teal
            hud.Image("opening",0.f,0.f,R.GetScreenWidth(),R.GetScreenHeight())
            hud.Image("logo",float32(R.GetScreenWidth())/2.f-224.f,62.f,448,260)
            let cx,cy=R.GetScreenWidth()/2,R.GetScreenHeight()*3/4
            hud.Panel(float32 cx-228.f,float32 cy-29.f,456,58,ink,1.f)
            hud.Center(title,float32 cx+16.f,float32 cy,21.f,cream)
            for i in 0..7 do
                let a=float i*Math.PI/4.+R.GetTime()*4.
                R.DrawCircle(cx-189+int(cos a*15.),cy+int(sin a*15.),float32 i/2.f+1.5f,gold)
        let mutable closed=false
        let closing()=
            closed<-closed || control(R.WindowShouldClose())
            closed
        if not test || paced then
            while not task.IsCompleted && not(closing()) do
                Rail3D.Gpu.Frame.start()
                loading "全国の路線図を準備中…"
                Rail3D.Gpu.Frame.finish()
        let mark name=if test then printfn "START %-12s %.0f ms" name clock.Elapsed.TotalMilliseconds
        let net=task.Result
        mark "network"
        let trip=Trip(net,test)
        use view=new View(net,trip,archive)
        mark "view"
        let ui=Game(net,trip,view,hud,audio,test)
        if paced then R.SetMasterVolume(0.f)
        let anthemClock=Stopwatch()
        let playFrame()=
            let fourth=view.Fourth.Active && view.Fourth.Tour<0
            let action=view.Strike.Active || fourth || view.Duel.Active
            let short=view.Duel.Active && view.Duel.ShortIntro
            if action && not anthemClock.IsRunning then
                view.WarmStrike()
                audio.Strike(true,not paced && trip.Sound,fourth,view.Duel.Active,short)
                anthemClock.Restart()
            let dt=if action then max 0. (anthemClock.Elapsed.TotalSeconds+(if short then 9. else 0.)-float(if view.Duel.Active then view.Duel.Age elif fourth then view.Fourth.Age else view.Strike.Age)) else min 0.1 (float(R.GetFrameTime()))
            ui.Update(dt)
            if not view.Strike.Active && not view.Fourth.Active && not view.Duel.Active && anthemClock.IsRunning then
                audio.Strike(false,false,false,false,false)
                anthemClock.Reset()
            audio.Cinema(ui.Cinema.Music,not paced && trip.Sound)
            audio.Update(zone(net.City trip.Here),not paced && trip.Sound)
            Rail3D.Gpu.Frame.start()
            if not ui.Cinema.Active then view.Render(false)
            ui.Draw()
            audio.Effects(trip,ui.Table)
            Rail3D.Gpu.Frame.finish()
        if not test || paced then
            // Compile the city shader and upload the first neighbourhood behind the splash.
            let init=Stopwatch.StartNew()
            let mutable waiting=true
            while waiting && not(closing()) do
                Rail3D.Gpu.Frame.start()
                view.Render(false)
                let _,_,_,_,n=view.Numbers
                waiting<-n<9 && init.ElapsedMilliseconds<1600L
                loading "出発地の街並みを準備中…"
                Rail3D.Gpu.Frame.finish()
            if paced then printfn "TEST loading %.1fms total, first neighbourhood %.1fms" clock.Elapsed.TotalMilliseconds init.Elapsed.TotalMilliseconds
        if test then Rail3D.Harness.run args folder clock net trip view hud ui audio playFrame
        else
            while not ui.Quit && not(closing()) do
                playFrame()
            trip.Save()
    try run() finally R.CloseWindow()
    0

[<EntryPoint; STAThread>]
let main args =
    System.Windows.Forms.Application.SetHighDpiMode(System.Windows.Forms.HighDpiMode.PerMonitorV2) |> ignore
    try runGame args
    with
    | ex when args.Length>0 && (ex :? IOException || ex :? InvalidDataException || ex :? InvalidOperationException)->
        eprintfn "ERROR %s" ex.Message
        1
    | ex when args.Length=0 && (ex :? IOException || ex :? UnauthorizedAccessException || ex :? InvalidOperationException || ex :? InvalidDataException)->
        System.Windows.Forms.MessageBox.Show("データを読み込めませんでした。\n"+ex.Message+"\n\n全国地図は Start-Rail3D.cmd から取得できます。\n展開先に maps と assets があるかも確認してください。","レール日和 3D") |> ignore
        1