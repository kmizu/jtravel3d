module Rail3D.Cinema

open System
open System.IO
open System.Text.Json
open System.Diagnostics
open Raylib_cs
open Rail3D.Scene
open Rail3D.View
open Rail3D.Audio
open Rail3D.Journey
open Rail3D.Rules

let photos()=
    JsonSerializer.Deserialize<Stop[]>(File.ReadAllText "maps/board.json")
    |> Array.indexed |> Array.filter(fun (_,s)->not(String.IsNullOrEmpty s.Photo))
let approved host (url:string)=
    match Uri.TryCreate(url,UriKind.Absolute) with
    | true,uri -> uri.Scheme="https" && uri.Host=host && uri.IsDefaultPort && uri.UserInfo=""
    | _ ->false
let audit()=
    let items=photos()
    if items.Length<>32 then failwith "Photo count"
    for _,stop in items do
        let m=stop.PhotoMeta
        if not (approved "commons.wikimedia.org" m.Source && approved "creativecommons.org" m.Link) then failwith stop.Name
        use img=Drawing.Image.FromFile("maps/"+stop.Photo+".png")
        if img.Width<200 || img.Height<100 then failwith stop.Name
    for f in files do if not(File.Exists f) then failwith f
    for c in cues do if not(File.Exists("maps/"+c+".wav")) then failwith c
    printfn "PASS 32 photos, sources, licences and music files"

type Stage=Title|Intro|Credits|Settings|Album|Off
type Player(hud:Hud,trip:Trip,audio:Audio,testing)=
    let prefs=audio.Prefs
    let gallery=photos()
    let mutable stage=if testing then Off elif prefs.AutoIntro then Intro else Title
    let mutable back=Title
    let mutable frame=0.
    let mutable winner=""
    let mutable journey:string[]=[||]
    let mutable index=0
    let mutable warning=""
    let mutable suppress=false
    let duration()=if prefs.Reduced then 3. elif stage=Intro then 8.948 else 16.5
    let change dest=stage<-dest;frame<-0.;warning<-""
    let close()=if stage<>Off && stage<>Title then change back
    let openLink host url=
        if approved host url && not testing then
            try Process.Start(ProcessStartInfo(url,UseShellExecute=true)) |> ignore
            with _->warning<-"既定のブラウザーで開けませんでした"
    let start dest=back<-stage;change dest
    let key k=CBool.op_Implicit(R.IsKeyPressed k):bool
    let next n=index<-(index+gallery.Length+n)%gallery.Length;warning<-""
    let tripPicture h w ending t=
        let aspect=1672.f/941.f
        let width=max w (h*aspect)
        let height=width/aspect
        let left=(w-width)/2.f
        let y=(h-height)/2.f
        hud.Image((if ending then "sunset" else "opening"),left,y,int width,int height)
        let size=width*0.26f
        let trainX=left-size+t*(width+size)
        let rail=y+height*(if ending then 0.724f else 0.726f)
        if not prefs.Reduced then
            for j=0 to 6 do
                let k=(float32 j+float32(frame*2.)%1.f)/7.f
                R.DrawCircle(int(trainX+size*(0.87f-k*0.41f)),int(rail-size*(0.28f+0.32f*k)),size*(0.023f+k*0.038f),Color(255,255,250,int(147.f*(1.f-k))))
        hud.Image("express",trainX,rail-size/3.f,int size,int(size/3.f))
    member _.Stage=stage
    member _.Active=stage<>Off
    member _.Music=match stage with Intro->"opening" | Credits->"ending" | _->""
    member _.ShowTitle()=change Title
    member _.Settings()=start Settings
    member _.Photo station=
        index<-gallery |> Array.tryFindIndex(fun (id,_)->id=station) |> Option.defaultValue 0
        start Album
    member _.End(name,path)=winner<-name;journey<-path;start Credits
    member _.Update dt=
        frame<-frame+dt
        if key KeyboardKey.Escape then close()
        elif stage=Album then
            if key KeyboardKey.Left then next -1
            if key KeyboardKey.Right then next 1
        elif stage=Intro || stage=Credits then
            let clicked=CBool.op_Implicit(R.IsMouseButtonPressed MouseButton.Left):bool
            if frame>=duration() || clicked || key KeyboardKey.Space || key KeyboardKey.Enter then
                suppress<-clicked
                close()
    member _.Draw(tour,board,quit)=
        hud.Begin()
        if suppress then
            hud.Accept false
            suppress<-CBool.op_Implicit(R.IsMouseButtonDown MouseButton.Left)
        let w,h=R.GetScreenWidth(),R.GetScreenHeight()
        let fw,fh=float32 w,float32 h
        let cx,cy=fw/2.f,fh/2.f
        let btn s x y width color fg cb=hud.Button(s,x,y,width,44,color,fg,cb)
        let sound()=btn (if trip.Sound then "音あり" else "消音中") (fw-123.f) 19.f 101 ink white trip.ToggleSound
        match stage with
        | Title | Intro | Credits ->
            let isTitle=stage=Title
            let ending=stage=Credits
            let p=float32(frame/duration())
            let t=if prefs.Reduced then 0.48f elif isTitle then (0.53f+float32 frame/23.f)%1.f else p
            tripPicture fh fw ending t
            if ending then
                R.DrawRectangleGradientV(0,0,w,int(cy*1.1f),Color(9,16,48,214),Color(9,16,48,0))
                hud.Center("最 終 列 車    /    旅 の 記 録",cx,fh*0.10f,20.f,gold)
                hud.Center((if winner="" then "ご乗車ありがとうございました" else "優勝　"+winner),cx,fh*0.20f,44.f,white)
                let row=if journey.Length=0 then "全国をめぐる鉄道の旅" else
                            let limit=min journey.Length (1+int(float32 journey.Length*min 1.f (p*1.6f)))
                            String.concat "  →  " journey[max 0 (limit-5)..limit-1]
                hud.Panel(cx-385.f,fh*0.29f,770,49,Color(9,25,52,191),0.8f)
                hud.Center(hud.Fit(row,20.f,734.f),cx,fh*0.29f+24.f,20.f,cream)
            else
                let width=min (fw*0.44f) (fh*0.79f)
                hud.Image("logo",cx-width/2.f,fh*0.046f,int width,int(width*0.512f))
                hud.Panel(cx-128.f,fh*0.467f,256,30,ink,1.f)
                hud.Center("3 D    /    全 国 鉄 道 の 旅",cx,fh*0.467f+15.f,16.f,white)
            R.DrawRectangleGradientV(0,int(fh*0.69f),w,int(fh*0.31f)+1,Color(3,25,46,0),Color(3,25,46,242))
            if isTitle then
                sound()
                let launch f=change Off;f()
                hud.Button("3Dすごろく",cx-290.f,fh-143.f,278,62,gold,ink,fun ()->launch board)
                hud.Button("全国自由旅行",cx+12.f,fh-143.f,278,62,teal,white,fun ()->launch tour)
                btn "駅の写真帳" (cx-290.f) (fh-65.f) 143 cream ink (fun ()->start Album)
                btn "オープニング" (cx-139.f) (fh-65.f) 175 cream ink (fun ()->start Intro)
                btn "設定" (cx+44.f) (fh-65.f) 117 cream ink (fun ()->start Settings)
                btn "終了" (cx+169.f) (fh-65.f) 121 ink white quit
            else
                let line=if not ending then "まもなく、出発します。" elif p<0.56f then "各駅の思い出を乗せて、列車は終点へ。" else "レール日和 3D　　また、次の旅で。"
                hud.Center(line,cx,fh-86.f,24.f,cream)
                hud.Center("クリック・Space・Enter でスキップ",cx,fh-32.f,16.f,white)
                R.DrawRectangle(0,h-5,int(fw*p),5,gold)
        | Album ->
            let _,s=gallery[index]
            let m=s.PhotoMeta
            R.ClearBackground ink
            let height=min (int(fw*0.58f)) (h-211)
            hud.ImageFit(s.Photo,18.f,59.f,w-36,height)
            hud.Center(sprintf "駅の写真帳　 %02d / %02d　　%s駅" (index+1) gallery.Length s.Name,cx,30.f,23.f,cream)
            btn "閉じる" (fw-132.f) 7.f 109 teal white close
            let title=if warning="" then m.Title else warning
            hud.Center(hud.Fit(title,18.f,fw-30.f),cx,fh-128.f,18.f,white)
            hud.Center(hud.Fit(sprintf "%s　%s　 /　%s　 /　掲載用に縮小・変換" m.Author m.Year m.License,17.f,fw-30.f),cx,fh-99.f,17.f,gold)
            btn "前の駅" (cx-387.f) (fh-67.f) 126 cream ink (fun ()->next -1)
            btn "原典を開く" (cx-249.f) (fh-67.f) 221 teal white (fun ()->openLink "commons.wikimedia.org" m.Source)
            btn "ライセンスを開く" (cx-16.f) (fh-67.f) 264 teal white (fun ()->openLink "creativecommons.org" m.Link)
            btn "次の駅" (cx+260.f) (fh-67.f) 126 cream ink (fun ()->next 1)
        | Settings ->
            R.ClearBackground ink
            hud.Image("sunset",0.f,0.f,w,h)
            R.DrawRectangle(0,0,w,h,Color(7,25,44,158))
            let x,y=cx-338.f,cy-274.f
            hud.Card(x,y,676,548)
            hud.Text("旅の設定",x+33.f,y+22.f,28.f,ink)
            btn "戻る" (x+538.f) (y+16.f) 105 ink white close
            let changePref f ()=f();audio.Store()
            let row n label value set=
                let yy=y+81.f+float32 n*62.f
                hud.Text(label,x+38.f,yy+12.f,19.f,muted)
                btn "−" (x+229.f) yy 53 ink white (changePref (fun ()->set -1))
                hud.Center(value,x+429.f,yy+22.f,20.f,ink)
                btn "＋" (x+576.f) yy 53 ink white (changePref (fun ()->set 1))
            row 0 "選曲" titles[prefs.Track] (fun n->prefs.Track<-(prefs.Track+n+titles.Length)%titles.Length)
            row 1 "音楽" (string prefs.Music+" %") (fun n->prefs.Music<-Math.Clamp(prefs.Music+n*10,0,100))
            row 2 "効果音" (string prefs.Effects+" %") (fun n->prefs.Effects<-Math.Clamp(prefs.Effects+n*10,0,100);if trip.Sound then audio.TryCue())
            let toggle n label value f=
                let yy=y+81.f+float32 n*62.f
                hud.Text(label,x+38.f,yy+12.f,19.f,muted)
                btn value (x+229.f) yy 400 teal white (changePref f)
            toggle 3 "移動速度" (string trip.Speed+" 倍") trip.ChangeSpeed
            toggle 4 "起動時の映像" (if prefs.AutoIntro then "再生" else "省略") (fun ()->prefs.AutoIntro<-not prefs.AutoIntro)
            toggle 5 "OP・EDの動き" (if prefs.Reduced then "動きを抑えて短縮" else "通常") (fun ()->prefs.Reduced<-not prefs.Reduced)
            btn (if trip.Sound then "消音する" else "音を出す") (x+35.f) (y+468.f) 173 ink white trip.ToggleSound
            btn "OP再生" (x+227.f) (y+468.f) 196 gold ink (fun ()->change Intro)
            btn "ED再生" (x+435.f) (y+468.f) 196 gold ink (fun ()->change Credits)
            if audio.Failed || not audio.Ready then hud.Center((if audio.Failed then "設定を保存できません" else "音声デバイス未接続"),cx,y+530.f,14.f,orange)
        | Off ->()
        hud.Finish()