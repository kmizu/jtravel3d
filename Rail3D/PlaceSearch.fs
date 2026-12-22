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

type private Finder(net:Network,trip:Journey.Trip) as this =
    inherit Form()
    let origin=trip.Here
    let ink=Color.FromArgb(23,47,66)
    let teal=Color.FromArgb(0,122,106)
    let muted=Color.FromArgb(69,94,108)
    let paper=Color.FromArgb(255,251,238)
    let colors=[|teal;Color.FromArgb(29,89,152);Color.FromArgb(145,76,27);Color.FromArgb(98,67,143)|]
    let mutable normal=new Font("Meiryo UI",10.f)
    let mutable bold=new Font("Meiryo UI",12.f,FontStyle.Bold)
    let mutable fieldFont=new Font("Meiryo UI",14.f)
    let field=new QueryField(Left=19,Top=16,Width=455,Font=fieldFont,PlaceholderText="駅名・バス停・町丁目・市区町村のよみ",TabIndex=0)
    let button=new Button(Left=573,Top=12,Width=108,Height=35,Font=bold,Text="一覧へ",FlatStyle=FlatStyle.Flat,BackColor=teal,ForeColor=Color.White,TabIndex=1)
    let clear=new Button(Left=482,Top=12,Width=82,Height=35,Font=normal,Text="クリア",FlatStyle=FlatStyle.Flat,BackColor=Color.FromArgb(255,203,72),ForeColor=ink,TabIndex=2)
    let combo x w (items:string[])=
        let box=new ComboBox(Left=x,Top=58,Width=w,Font=normal,DropDownStyle=ComboBoxStyle.DropDownList,MaxDropDownItems=12)
        for name in items do box.Items.Add name |> ignore
        box.SelectedIndex<-0
        box
    let prefectures=net.Towns |> Array.sortBy _.Code |> Array.map _.Pref |> Array.distinct
    let pref=combo 19 158 (Array.append [|"全国"|] prefectures)
    let kind=combo 185 146 (Array.append [|"全種類"|] kinds)
    let filter=combo 339 142 [|"訪問を問わず";"訪問済み";"未訪問"|]
    let photo=new CheckBox(Left=498,Top=55,Width=180,Height=29,Text="駅写真あり",ForeColor=ink)
    let status=new Label(Left=19,Top=93,Width=664,Height=24,Font=normal,ForeColor=muted)
    let rows=new ResultsPanel(Left=18,Top=121,Width=664,Height=414,BackColor=paper,Cursor=Cursors.Default)
    let timer=new Timer(Interval=20)
    let mutable pending:Task<int[]> option=None
    let mutable serial=0
    let mutable issued= -1
    let mutable due=0L
    let mutable results:int[]=[||]
    let mutable selected= -1
    let mutable hover= -1
    let mutable answer=Cancel
    let mutable allRequested=false
    let query()=field.Text.Trim()
    let suggested()=query()="" && pref.SelectedIndex=0 && kind.SelectedIndex=0 && filter.SelectedIndex=0 && not photo.Checked
    let count()=min 9 results.Length
    let finish response=
        answer<-response
        this.DialogResult<-DialogResult.OK
    let choose i=
        if i>=0 && i<count() && (suggested() || issued=serial) then finish(Destination results[i])
    let render items=
        results<-items
        selected<- -1
        hover<- -1
        rows.Cursor<-Cursors.Default
        rows.Invalidate()
        let n=results.Length
        status.Text<-
            if suggested() then "おすすめの旅先　　各地で降りると、おみやげと絵はがきが手に入ります"
            elif n=0 then "候補がありません。短い地名や別の表記をお試しください。"
            else sprintf "候補 %d%s件　　クリックで選択　／　↑ ↓ と Enter で決定" n (if n=500 then "以上" else "")
    let title()=if query()="" then "絞り込み" else query()
    let update()=
        match pending with
        | Some work when work.IsCompleted->
            pending<-None
            if suggested() then timer.Stop()
            elif issued=serial then
                timer.Stop()
                if work.IsCompletedSuccessfully then
                    render work.Result
                    if allRequested then finish(All(title(),results))
                else
                    status.Text<-"検索できませんでした。もう一度お試しください。"
                    issued<- -1
        | None when suggested()->timer.Stop()
        | None when Environment.TickCount64>=due->
            let text,category,seen,photos=query(),kind.SelectedIndex-1,filter.SelectedIndex,photo.Checked
            let region=if pref.SelectedIndex>0 then pref.Text else ""
            let visits=Collections.Generic.HashSet<int>(trip.Visited)
            issued<-serial
            pending<-Some(Task.Run<int[]>(fun ()->
                net.Search(origin,text,pref=region,kind=category,?visited=(if seen>0 then Some visits else None),unvisited=(seen=2),photosOnly=photos)))
        | _->()
    let refresh()=
        serial<-serial+1
        allRequested<-false
        button.Enabled<-not(suggested())
        if suggested() then
            // A stale worker may still finish after a clear. Never reuse its generation.
            render trip.Book.Targets
            if pending.IsNone then timer.Stop()
        else
            render [||]
            status.Text<-"候補を検索中…"
            due<-Environment.TickCount64+95L
            timer.Start()
    let showAll()=
        if not field.Composing then
            if suggested() then finish(All("おすすめの旅先",results))
            elif issued=serial && not timer.Enabled && pending.IsNone then finish(All(title(),results))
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
    let indexAt y=y*9/rows.ClientSize.Height
    let draw (e:PaintEventArgs)=
        let g=e.Graphics
        let area x y w h=
            let sx v=v*rows.ClientSize.Width/664
            let sy v=v*rows.ClientSize.Height/414
            Rectangle(sx x,sy y,sx w,sy h)
        let text value font col x y width height align=
            let flags=TextFormatFlags.VerticalCenter ||| TextFormatFlags.EndEllipsis ||| TextFormatFlags.NoPrefix ||| TextFormatFlags.SingleLine ||| align
            TextRenderer.DrawText(g,(value:string),font,area x y width height,col,flags)
        use hoverBrush=new SolidBrush(Color.FromArgb(255,235,182))
        use selectionBrush=new SolidBrush(Color.FromArgb(211,241,235))
        for i=0 to count()-1 do
            let n=results[i]
            let p=net.Places[n]
            let city=net.City n
            let y=i*46
            let brush=if hover=i then hoverBrush :> Brush elif selected=i then selectionBrush else Brushes.White
            g.FillRectangle(brush,area 0 y 664 44)
            use tagBrush=new SolidBrush(colors[p.Kind])
            g.FillRectangle(tagBrush,area 8 (y+8) 77 28)
            text kinds[p.Kind] normal Color.White 8 (y+8) 77 28 TextFormatFlags.HorizontalCenter
            text p.Name bold ink 94 y 362 24 TextFormatFlags.Left
            let caption=city.Pref+"  "+city.Name+"   /   "+net.Souvenirs[TourBook.prefIndex city]
            text caption normal muted 94 (y+22) 362 21 TextFormatFlags.Left
            if trip.Visited.Contains n then
                g.FillRectangle(selectionBrush,area 463 (y+8) 74 28)
                text "訪問済" normal teal 463 (y+8) 74 28 TextFormatFlags.HorizontalCenter
            let label=if n=origin then "現在地" else km(distance net.Places[origin].XY p.XY)
            text label normal muted 540 y 114 44 TextFormatFlags.Right
    do
        this.Text<-"レール日和 3D　全国検索"
        this.Icon<-Icon.ExtractAssociatedIcon(Application.ExecutablePath)
        this.Font<-normal
        this.ClientSize<-Size(700,548)
        this.AutoScaleDimensions<-SizeF(96.f,96.f)
        this.AutoScaleMode<-AutoScaleMode.Dpi
        this.BackColor<-paper
        this.FormBorderStyle<-FormBorderStyle.FixedDialog
        this.StartPosition<-FormStartPosition.CenterScreen
        this.MaximizeBox<-false
        this.MinimizeBox<-false
        this.AutoScroll<-true
        button.FlatAppearance.BorderSize<-0
        clear.FlatAppearance.BorderSize<-0
        this.Controls.AddRange [|field :> Control;button;clear;pref;kind;filter;photo;status;rows|]
        this.ActiveControl<-field
        refresh()
        timer.Tick.Add(fun _->update())
        field.TextChanged.Add(fun _->refresh())
        for box in [pref;kind;filter] do box.SelectedIndexChanged.Add(fun _->refresh())
        photo.CheckedChanged.Add(fun _->refresh())
        clear.Click.Add(fun _->
            field.Clear()
            for box in [pref;kind;filter] do box.SelectedIndex<-0
            photo.Checked<-false
            field.Focus() |> ignore)
        field.KeyDown.Add(fun e->
            if command e.KeyCode then e.SuppressKeyPress<-true)
        button.Click.Add(fun _->showAll())
        rows.Paint.Add draw
        rows.MouseMove.Add(fun e->
            let i=indexAt e.Y
            let next=if i<count() then i else -1
            if next<>hover then
                hover<-next
                rows.Cursor<-(if next<0 then Cursors.Default else Cursors.Hand)
                rows.Invalidate())
        rows.MouseLeave.Add(fun _->hover<- -1;rows.Invalidate())
        rows.MouseClick.Add(fun e->if e.Button=MouseButtons.Left then choose(indexAt e.Y))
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
        if results.Length<>9 || button.Enabled then failwith "Clear"
        field.Text<-"マツエシ"
        kind.SelectedIndex<-1
        pref.SelectedIndex<-32
        wait()
        if results.Length=0 || results |> Array.exists(fun n->net.Places[n].Kind<>0 || (net.City n).Pref<>"島根県") then failwith "Kana / prefecture filter"
        clear.PerformClick()
        photo.Checked<-true
        wait()
        if results.Length<>32 || not(Array.forall net.HasPhoto results) then failwith "Photo filter"
        clear.PerformClick()
        filter.SelectedIndex<-1
        wait()
        if results<>[|origin|] then failwith "Visit filter"
        clear.PerformClick()
        field.Text<-"該当する地名は存在しません"
        wait()
        if results.Length<>0 then failwith "No match"
        field.Text<-"松江市松江駅"
        wait()
        if not(Array.contains origin results) then failwith "Bus stop with same name"
        if net.Places[results[0]].Kind<>0 then failwith "Rail station ranking"
        // Exercise both control layout and row hit testing at 150%, even on a
        // 96-dpi CI host. Keep the machine's display configuration unchanged.
        let factor=144.f/float32 this.DeviceDpi
        this.Scale(SizeF(factor,factor))
        let scaled (font:Font)=new Font(font.FontFamily,font.Size*factor,font.Style)
        use oldNormal=normal
        use oldBold=bold
        use oldField=fieldFont
        normal<-scaled oldNormal
        bold<-scaled oldBold
        fieldFont<-scaled oldField
        for c:Control in this.Controls do
            c.Font<-(if c=field then fieldFont elif c=button then bold else normal)
        if rows.Width<990 || rows.Height<610 || rows.Top<status.Bottom || field.Bottom>kind.Top then failwith "Search DPI layout"
        for i in 0..8 do
            if indexAt ((2*i+1)*rows.ClientSize.Height/18)<>i then failwith "Search DPI hit target"
        use scaledBitmap=new Bitmap(this.Width,this.Height)
        this.DrawToBitmap(scaledBitmap,Rectangle(Point.Empty,this.Size))
        scaledBitmap.Save(IO.Path.Combine(folder,"PlaceSearch150.png"),Imaging.ImageFormat.Png)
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

let find net trip=
    use form=new Finder(net,trip)
    form.ShowDialog() |> ignore
    form.Answer

let audit net origin folder=
    let trip=Journey.Trip(net,true)
    trip.Position origin
    trip.Visited.Add origin |> ignore
    use form=new Finder(net,trip)
    form.Audit folder
