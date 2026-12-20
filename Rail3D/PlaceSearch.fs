module Rail3D.PlaceSearch

open System
open System.Drawing
open System.Windows.Forms
open System.Threading.Tasks
open Rail3D.Transit

type Result = Cancel | Destination of int | All of string*int[]

type private QueryField() =
    inherit TextBox()
    let mutable composing=false
    member _.Composing=composing
    override this.WndProc(m:Message byref)=
        // Arrow keys and Return belong to the Japanese IME during conversion.
        if m.Msg=0x10D then composing<-true
        base.WndProc(&m)
        if m.Msg=0x10E then composing<-false
    override this.OnLostFocus e=
        composing<-false
        base.OnLostFocus e
    member this.TestImeMessage id=
        let mutable message=Message.Create(this.Handle,id,0n,0n)
        this.WndProc(&message)

type private ResultsPanel() =
    inherit Panel()
    do base.DoubleBuffered<-true

type private Finder(net:Network,origin:int) as this =
    inherit Form()
    let ink=Color.FromArgb(23,47,66)
    let teal=Color.FromArgb(0,111,110)
    let muted=Color.FromArgb(76,99,114)
    let paper=Color.FromArgb(245,248,248)
    let colors=[|teal;Color.FromArgb(29,89,152);Color.FromArgb(145,76,27);Color.FromArgb(98,67,143)|]
    let normal=new Font("Yu Gothic UI",14.f,GraphicsUnit.Pixel)
    let bold=new Font("Yu Gothic UI",17.f,FontStyle.Bold,GraphicsUnit.Pixel)
    let fieldFont=new Font("Yu Gothic UI",20.f,GraphicsUnit.Pixel)
    let field=new QueryField(Left=22,Top=20,Width=466,Font=fieldFont,PlaceholderText="駅名・バス停・町名・市区町村",TabIndex=0)
    let button=new Button(Left=500,Top=16,Width=100,Height=40,Font=bold,Text="検索",FlatStyle=FlatStyle.Flat,BackColor=teal,ForeColor=Color.White,TabIndex=1)
    let status=new Label(Left=21,Top=65,Width=584,Height=25,Font=normal,ForeColor=muted)
    let rows=new ResultsPanel(Left=20,Top=96,Width=580,Height=364,BackColor=paper,Cursor=Cursors.Default)
    let timer=new Timer(Interval=20)
    let mutable pending:Task<int[]> option=None
    let mutable issued=""
    let mutable due=0L
    let mutable results:int[]=[||]
    let mutable selected= -1
    let mutable hover= -1
    let mutable answer=Cancel
    let mutable allRequested=false
    let query()=field.Text.Trim()
    let count()=min 7 results.Length
    let finish response=
        answer<-response
        this.DialogResult<-DialogResult.OK
    let choose i=
        if i>=0 && i<count() && issued=query() && pending.IsNone then finish(Destination results[i])
    let render items=
        results<-items
        selected<- -1
        hover<- -1
        rows.Cursor<-Cursors.Default
        rows.Invalidate()
        let n=results.Length
        status.Text<-
            if query()="" then "地名を入力すると候補が表示されます。"
            elif n=0 then "候補がありません。短い地名や別の表記をお試しください。"
            else sprintf "候補 %d%s件　　クリックで選択　／　↑ ↓ と Enter で決定" n (if n=500 then "以上" else "")
    let update()=
        match pending with
        | Some work when work.IsCompleted->
            pending<-None
            if issued=query() then
                timer.Stop()
                if work.IsCompletedSuccessfully then
                    render work.Result
                    if allRequested then finish(All(issued,results))
                else
                    status.Text<-"検索できませんでした。もう一度お試しください。"
                    issued<-""
            elif query()="" then timer.Stop()
        | None when query()<>"" && Environment.TickCount64>=due->
            let text=query()
            issued<-text
            pending<-Some(Task.Run<int[]>(fun ()->net.Search(origin,text)))
        | _->()
    let showAll()=
        let q=query()
        if q<>"" && not field.Composing then
            if issued=q && not timer.Enabled && pending.IsNone then finish(All(q,results))
            else
                allRequested<-true
                due<-0L
                timer.Start()
    let move dir=
        if count()>0 then
            selected<-if selected<0 then (if dir=1 then 0 else count()-1) else (selected+dir+count())%count()
            hover<- -1
            rows.Invalidate()
    let command key=
        if field.Composing then false else
        match key with
        | Keys.Down->move 1;true
        | Keys.Up->move -1;true
        | Keys.Enter->
            if selected>=0 then choose selected else showAll()
            true
        | Keys.Escape->this.DialogResult<-DialogResult.Cancel;true
        | _->false
    let draw (e:PaintEventArgs)=
        let g=e.Graphics
        let text value font col x y width height align=
            let flags=TextFormatFlags.VerticalCenter ||| TextFormatFlags.EndEllipsis ||| TextFormatFlags.NoPrefix ||| TextFormatFlags.SingleLine ||| align
            TextRenderer.DrawText(g,(value:string),font,Rectangle(x,y,width,height),col,flags)
        use hoverBrush=new SolidBrush(Color.FromArgb(255,235,182))
        use selectionBrush=new SolidBrush(Color.FromArgb(211,241,235))
        for i=0 to count()-1 do
            let n=results[i]
            let p=net.Places[n]
            let city=net.City n
            let y=i*52
            let brush=if hover=i then hoverBrush :> Brush elif selected=i then selectionBrush else Brushes.White
            g.FillRectangle(brush,0,y,580,50)
            use tagBrush=new SolidBrush(colors[p.Kind])
            g.FillRectangle(tagBrush,10,y+11,76,28)
            text kinds[p.Kind] normal Color.White 10 (y+11) 76 28 TextFormatFlags.HorizontalCenter
            text p.Name bold ink 97 (y+1) 367 26 TextFormatFlags.Left
            text (city.Pref+"  "+city.Name) normal muted 97 (y+25) 367 22 TextFormatFlags.Left
            let label=if n=origin then "現在地" else km(distance net.Places[origin].XY p.XY)
            text label normal muted 465 y 104 50 TextFormatFlags.Right
    do
        this.Text<-"レール日和 3D　全国検索"
        this.Icon<-Icon.ExtractAssociatedIcon(Application.ExecutablePath)
        this.Font<-normal
        this.ClientSize<-Size(620,514)
        this.BackColor<-paper
        this.FormBorderStyle<-FormBorderStyle.FixedDialog
        this.StartPosition<-FormStartPosition.CenterScreen
        this.MaximizeBox<-false
        this.MinimizeBox<-false
        this.TopMost<-true
        this.AutoScaleMode<-AutoScaleMode.None
        button.FlatAppearance.BorderSize<-0
        button.Enabled<-false
        let footer=new Label(Left=21,Top=472,Width=582,Height=27,Font=normal,ForeColor=muted,Text="検索で一覧を表示（最大500件）　　Esc で閉じる")
        this.Controls.AddRange [|field :> Control;button;status;rows;footer|]
        this.ActiveControl<-field
        render [||]
        timer.Tick.Add(fun _->update())
        field.TextChanged.Add(fun _->
            allRequested<-false
            render [||]
            button.Enabled<-query()<>""
            if button.Enabled then
                status.Text<-"候補を検索中…"
                due<-Environment.TickCount64+95L
                timer.Start()
            elif pending.IsNone then timer.Stop())
        field.KeyDown.Add(fun e->
            if command e.KeyCode then e.SuppressKeyPress<-true)
        button.Click.Add(fun _->showAll())
        rows.Paint.Add draw
        rows.MouseMove.Add(fun e->
            let i=e.Y/52
            let next=if i<count() then i else -1
            if next<>hover then
                hover<-next
                rows.Cursor<-(if next<0 then Cursors.Default else Cursors.Hand)
                rows.Invalidate())
        rows.MouseLeave.Add(fun _->hover<- -1;rows.Invalidate())
        rows.MouseClick.Add(fun e->if e.Button=MouseButtons.Left then choose(e.Y/52))
    override _.ShowWithoutActivation=this.Opacity=0.
    override _.ProcessCmdKey(msg:Message byref,keyData:Keys)=
        if field.Focused && command keyData then true
        elif keyData=Keys.Escape && not field.Composing then this.DialogResult<-DialogResult.Cancel;true
        else base.ProcessCmdKey(&msg,keyData)
    member _.Answer=answer
    member _.Audit(folder:string)=
        this.Opacity<-0.
        this.TopMost<-false
        this.ShowInTaskbar<-false
        this.Show()
        let wait()=
            let sw=Diagnostics.Stopwatch.StartNew()
            while timer.Enabled && sw.ElapsedMilliseconds<4000L do
                update()
                Threading.Thread.Sleep 2
            if timer.Enabled then failwith "Suggestion timeout"
            printfn "TEST live search %s: %d results in %d ms including debounce" (query()) results.Length sw.ElapsedMilliseconds
        field.Text<-"駅"
        due<-0L
        update()
        field.Text<-"つく"
        field.Text<-"つくば"
        wait()
        if results.Length<7 || net.Places[results[0]].Name<>"つくば駅" then failwith "Stale suggestions"
        use bitmap=new Bitmap(this.Width,this.Height)
        // Render the actual controls without displaying the modal dialog during QA.
        this.DrawToBitmap(bitmap,Rectangle(Point.Empty,this.Size))
        bitmap.Save(IO.Path.Combine(folder,"PlaceSearch.png"),Imaging.ImageFormat.Png)
        field.Clear()
        if results.Length<>0 || button.Enabled then failwith "Clear"
        field.Text<-"該当する地名は存在しません"
        wait()
        if results.Length<>0 then failwith "No match"
        field.Text<-"松江市松江駅"
        wait()
        if not(Array.contains origin results) then failwith "Bus stop with same name"
        if net.Places[results[0]].Kind<>0 then failwith "Rail station ranking"
        field.TestImeMessage 0x10D
        if command Keys.Down || command Keys.Enter || answer<>Cancel then failwith "IME conversion"
        field.TestImeMessage 0x10E
        command Keys.Down |> ignore
        command Keys.Enter |> ignore
        if answer<>Destination(net.Find("島根県","松江市","松江駅",0)) then failwith "Suggestion navigation"
        field.Text<-"東京駅"
        showAll()
        wait()
        match answer with
        | All("東京駅",hits) when hits.Length>0 && net.Places[hits[0]].Name="東京駅"->()
        | _->failwith "Full list requested while waiting"
        printfn "PASS Live search, stale query, clear, empty, IME messages, keyboard and full list"
    override _.Dispose disposing=
        if disposing then
            timer.Dispose()
            if not(isNull this.Icon) then this.Icon.Dispose()
            normal.Dispose()
            bold.Dispose()
            fieldFont.Dispose()
        base.Dispose disposing

let find net origin=
    use form=new Finder(net,origin)
    form.ShowDialog() |> ignore
    form.Answer

let audit net origin folder=
    use form=new Finder(net,origin)
    form.Audit folder
