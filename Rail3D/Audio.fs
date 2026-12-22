module Rail3D.Audio

open System
open System.IO
open System.Text.Json
open Raylib_cs
open Rail3D.Scene
open Rail3D.View
open Rail3D.Journey

type Preferences={mutable Music:int;mutable Effects:int;mutable Track:int;mutable AutoIntro:bool;mutable Reduced:bool}
let titles=Array.concat [ [|"地域に合わせる";"シャッフル"|]; music; [|"鉄道の旅";"海辺の旅"|] ]
let path=Path.Combine(Path.GetDirectoryName savePath,"settings.json")
let defaults()={Music=70;Effects=80;Track=0;AutoIntro=true;Reduced=false}
let readPrefs test=
    try
        if test || not(File.Exists path) then defaults() else
        let p=JsonSerializer.Deserialize<Preferences>(File.ReadAllText path)
        if p.Track<0 || p.Track>=titles.Length || p.Music<0 || p.Music>100 || p.Effects<0 || p.Effects>100 then defaults() else p
    with _->defaults()
let files=[|for i in 0..8 -> sprintf "assets/bgm%d.mp3" i|] |> fun a->Array.append a [|"assets/rail.mp3";"assets/coast.mp3"|]
let cues=Array.append [|"press";"depart";"arrive";"roll";"coin";"opening";"ending";"strike";"block";"success";"tap";"move";"cash";"bad";"card";"finish";"guardian";"fourth";"duel"|] [|for i in 0..7 ->"diceTick"+string i|]

type Audio(enabled:bool,testing:bool)=
    let prefs=readPrefs testing
    do if enabled then R.InitAudioDevice()
    let ready=enabled && (CBool.op_Implicit(R.IsAudioDeviceReady()):bool)
    let sounds=
        if not ready then Map.empty else
        let mutable wave=R.LoadWave("maps/duel.wav")
        R.WaveCrop(&wave,int wave.SampleRate*9,int wave.SampleCount)
        let shortened=R.LoadSoundFromWave wave
        R.UnloadWave wave
        cues |> Array.map(fun key->key,R.LoadSound("maps/"+key+".wav")) |> Map.ofArray |> Map.add "duel-short" shortened
    let mutable current= -1
    let mutable pending= -1
    let mutable since=0.
    let mutable elapsed=0.
    let mutable mix=0
    let mutable choice= -1
    let mutable effect=""
    let mutable movie=""
    let mutable duck=1.f
    let mutable phase=""
    let mutable riding=false
    let mutable events=0
    let mutable purchases=0
    let mutable tick=0
    let mutable marker=""
    let mutable spent=false
    let mutable record=""
    let mutable problem=false
    let mutable streams:(int*Music*float32) list=[]
    let play key=
        if ready && prefs.Effects>0 then
            R.SetSoundVolume(sounds[key],float32 prefs.Effects*0.009f)
            R.PlaySound sounds[key]
    let setTheme old key sound=
        if ready then
            if key<>old && old<>"" then R.StopSound sounds[old]
            if key<>"" then
                R.SetSoundVolume(sounds[key],if sound then float32 prefs.Music*0.0075f else 0.f)
                if key<>old then R.PlaySound sounds[key]
    member _.Prefs=prefs
    member _.Failed=problem
    member _.Ready=ready
    member _.Store()=
        if not testing then
            try
                Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
                File.WriteAllText(path+".tmp",JsonSerializer.Serialize prefs)
                File.Move(path+".tmp",path,true)
                problem<-false
            with _->problem<-true
    member _.TryCue()=play "success"
    member _.Title=if current>=0 then titles[current+2] else titles[prefs.Track]
    member _.Strike(active,sound,fourth,duel,short)=
        let key=if not active then "" elif duel then (if short then "duel-short" else "duel") elif fourth then "fourth" else "guardian"
        setTheme effect key sound
        effect<-key
    member _.Cinema(key,sound)=
        setTheme movie key sound
        movie<-key
    member _.Effects(trip:Trip,table:Rail3D.Board.Table)=
        let stage=if table.Active then table.Stage else ""
        let owned=table.Purchases+table.Levels
        let card=if table.Active then table.Card else ""
        let news=if table.Active then table.Record else ""
        let shop=table.Active && table.Spent
        let step=int(R.GetTime()*14.)%8
        if ready && effect="" && movie="" && trip.Sound && R.GetMasterVolume()>0.f then
            if stage<>phase && stage="end" then play "finish"
            elif stage<>phase && stage="response" then play "block"
            elif stage<>phase && stage="result" then play "strike"
            elif stage<>phase && stage="accounts" then play "cash"
            elif trip.Events<>events || (stage<>phase && stage="landed") then play "arrive"
            elif stage<>phase && stage="choose" then play "roll"
            elif table.Rolling && step<>tick then play ("diceTick"+string step)
            elif stage="landed" && owned>purchases then play "coin"
            elif (not spent && shop) || (card<>"" && card<>marker) then play "card"
            elif news<>record && news.Contains "損失" then play "bad"
            elif trip.Active && not riding then play "depart"
            elif trip.Active && trip.Paused && (CBool.op_Implicit(R.IsMouseButtonReleased MouseButton.Left):bool) then play "move"
            elif (CBool.op_Implicit(R.IsMouseButtonReleased MouseButton.Left):bool) then play (if table.Active then "tap" else "press")
        tick<-step
        spent<-shop
        marker<-card
        record<-news
        riding<-trip.Active
        events<-trip.Events
        phase<-stage
        purchases<-owned
    member _.Check()=
        if ready then
            for file in files do
                let m=R.LoadMusicStream file
                if R.GetMusicTimeLength(m)<=0.f then failwith ("BGM decode failed: "+file)
                R.UnloadMusicStream m
            for KeyValue(name,cue) in sounds do
                if cue.FrameCount=0u then failwith ("SFX decode failed: "+name)
            for name,seconds in ["guardian",20.5;"fourth",37.;"duel",42.;"duel-short",33.;"opening",8.948;"ending",16.5] do
                let cue=sounds[name]
                let actual=float cue.FrameCount/float cue.Stream.SampleRate
                if cue.Stream.SampleRate=0u || abs(actual-seconds)>0.01 then failwithf "Invalid duration %s %.3f" name actual
            printfn "PASS audio device ready, 11 music streams and %d sounds" sounds.Count
        else printfn "WARNING no audio device"
    member _.Update(zone,sound)=
        if ready then
            let dt=min 0.1 (float(R.GetFrameTime()))
            elapsed<-elapsed+dt
            let manual=choice<>prefs.Track
            choice<-prefs.Track
            if choice=1 && (manual || elapsed>=48.) then
                mix<-(max 0 current+Random.Shared.Next(1,11))%11
                elapsed<-0.
            let wanted=if choice=0 then zone elif choice=1 then mix else choice-2
            if wanted<>pending then pending<-wanted;since<-0.
            since<-since+dt
            if current<>wanted && (manual || current<0 || since>0.55) then
                if not (streams |> List.exists(fun (k,_,_)->k=wanted)) then
                    let m=R.LoadMusicStream files[wanted]
                    R.SetMusicVolume(m,0.f)
                    R.PlayMusicStream m
                    streams<-(wanted,m,0.f)::streams
                current<-wanted
            let target=if effect<>"" || movie<>"" then 0.f elif phase="response" || phase="result" then 0.24f else 1.f
            duck<-duck+(target-duck)*min 1.f (float32 dt*12.f)
            streams<-streams |> List.choose(fun (k,m,level)->
                let gain=Math.Clamp(level+float32 dt/0.64f*(if k=current then 1.f else -1.f),0.f,1.f)
                if gain<=0.f && k<>current then R.UnloadMusicStream m;None else
                R.SetMusicVolume(m,if sound then gain*duck*float32 prefs.Music*0.009f else 0.f)
                R.UpdateMusicStream m
                Some(k,m,gain))
    interface IDisposable with
        member _.Dispose()=
            if ready then
                for _,m,_ in streams do R.UnloadMusicStream m
                for KeyValue(_,s) in sounds do R.UnloadSound s
                R.CloseAudioDevice()