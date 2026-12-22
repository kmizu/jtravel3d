module Rail3D.Flora

open System
open System.Numerics
open System.Collections.Generic
open Raylib_cs
open Rail3D.Gpu

let hex (c:int)=Color(byte(c>>>16),byte(c>>>8),byte c,255uy)
let withSeed (c:Color) (s:float32)=Color(c.R,c.G,c.B,byte(Math.Clamp(s,0.f,1.f)*255.f))
let dim (c:Color) (k:float32)=Color(byte(min 255.f (float32 c.R*k)),byte(min 255.f (float32 c.G*k)),byte(min 255.f (float32 c.B*k)),c.A)
let v3 x y z=Vector3(x,y,z)
let v2 x y=Vector2(x,y)

/// Collects vertices for one draw call.
type Draft(room:ResizeArray<Vertex>)=
    let mutable data=room
    let mutable centre=Vector2(-2000.f)
    let mutable k=Vector4.Zero
    let mutable top=0.f
    new()=Draft(ResizeArray<Vertex>())
    member _.Data=data
    /// Hands over the list and goes on without it.
    member _.Detach()=let old=data in data<-ResizeArray<Vertex>();old
    member _.Count=data.Count
    member _.Top=top
    /// Everything added next belongs to one building and moves with it.
    member _.Body(c:Vector2,height:float32,radius:float32)=
        centre<-c
        top<-max top height
        k<-Vector4(0.f,height,0.f,16.f*floor(Math.Clamp(radius/0.25f,1.f,126.f)))
    /// A roof on posts, which makes way when the traveller stands under it.
    member _.Canopy()=k<-Vector4(-1.f,k.Y,k.Z,k.W)
    member _.Loose()=centre<-Vector2(-2000.f);k<-Vector4.Zero
    member _.Shape=k
    member _.Put(p:Vector3,n,code,col,uv:Vector2,k:Vector4)=data.Add(Vertex(p,packNormal n code,col,centre,uv,k.X,k.Y,k.Z,k.W))
    member d.Put(p,n,code,col,uv)=d.Put(p,n,code,col,uv,k)
    member d.Tri(a:Vector3,b:Vector3,c:Vector3,code,col,ua,ub,uc)=
        let n=Vector3.Cross(b-a,c-a)
        let n=if n.LengthSquared()>1e-14f then Vector3.Normalize n else Vector3.UnitY
        d.Put(a,n,code,col,ua);d.Put(b,n,code,col,ub);d.Put(c,n,code,col,uc)
    /// Corners run counter-clockwise seen from outside.
    member d.Quad(a:Vector3,b:Vector3,c:Vector3,e:Vector3,code,col,ua,ub,uc,ue,k:Vector4)=
        let n=Vector3.Cross(b-a,e-a)
        let n=if n.LengthSquared()>1e-14f then n else Vector3.Cross(c-b,a-b)
        let n=if n.LengthSquared()>1e-14f then Vector3.Normalize n else Vector3.UnitY
        for p,u in [|struct(a,ua);struct(b,ub);struct(c,uc);struct(a,ua);struct(c,uc);struct(e,ue)|] |> Array.map(fun struct(p,u)->p,u) do
            d.Put(p,n,code,col,u,k)
    member d.Quad(a,b,c,e,code,col)=
        let u=Vector2.Zero
        d.Quad(a,b,c,e,code,col,u,u,u,u,k)
    /// An upright box around a point on its base. The axis is its local x.
    member d.Box(p:Vector3,axis:Vector2,w:float32,h:float32,l:float32,code,col,roof)=
        let x=v3 axis.X 0.f axis.Y*(w*0.5f)
        let z=v3 -axis.Y 0.f axis.X*(l*0.5f)
        let y=Vector3.UnitY*h
        let a,b,c,e=p-x-z,p+x-z,p+x+z,p-x+z
        let s=Vector2(w,h)
        d.Quad(b,a,a+y,b+y,code,col,v2 0.f 0.f,v2 w 0.f,s,v2 0.f h,k)
        d.Quad(e,c,c+y,e+y,code,col,v2 0.f 0.f,v2 w 0.f,s,v2 0.f h,k)
        d.Quad(a,e,e+y,a+y,code,col,v2 0.f 0.f,v2 l 0.f,v2 l h,v2 0.f h,k)
        d.Quad(c,b,b+y,c+y,code,col,v2 0.f 0.f,v2 l 0.f,v2 l h,v2 0.f h,k)
        d.Quad(a+y,e+y,c+y,b+y,(if roof>=0 then roof else code),col,v2 0.f 0.f,v2 0.f l,v2 w l,v2 w 0.f,k)
    /// A wire of the given thickness. The shader turns it towards the eye.
    member d.Wire(a:Vector3,b:Vector3,thick:float32,col)=
        let n=Vector3.Normalize(b-a)
        for p,s in [|struct(a,-1.f);struct(a,1.f);struct(b,1.f);struct(a,-1.f);struct(b,1.f);struct(b,-1.f)|] |> Array.map(fun struct(p,s)->p,s) do
            d.Put(p,n,26,col,v2 s thick,Vector4.Zero)
    /// A wire that sags between two posts.
    member d.Span(a:Vector3,b:Vector3,sag:float32,parts,thick,col)=
        let at i=let t=float32 i/float32 parts in Vector3.Lerp(a,b,t)-Vector3.UnitY*(4.f*sag*t*(1.f-t))
        for i in 0..parts-1 do d.Wire(at i,at (i+1),thick,col)
    member d.Prism(p:Vector3,r0:float32,r1:float32,h:float32,sides:int,code,col,cap)=
        let at i r y=
            let a=2.f*MathF.PI*float32 i/float32 sides
            p+v3 (cos a*r) y (sin a*r)
        for i in 0..sides-1 do
            let a,b,c,e=at i r0 0.f,at (i+1) r0 0.f,at (i+1) r1 h,at i r1 h
            d.Quad(b,a,e,c,code,col)
            if cap then d.Tri(p+Vector3.UnitY*h,c,e,code,col,Vector2.Zero,Vector2.Zero,Vector2.Zero)
    /// A slim square beam between two points.
    member d.Beam(a:Vector3,b:Vector3,w:float32,h:float32,code,col)=
        let dir=b-a
        if dir.LengthSquared()>1e-7f then
            let dir=Vector3.Normalize dir
            let side=if abs dir.Y>0.95f then Vector3.UnitX else Vector3.Normalize(Vector3.Cross(Vector3.UnitY,dir))
            let up=Vector3.Cross(dir,side)
            let s,u=side*(w*0.5f),up*(h*0.5f)
            let c i=match i with 0->s+u | 1-> -s+u | 2-> -s-u | _->s-u
            for i in 0..3 do
                let p,q=c i,c((i+1)%4)
                d.Quad(a+p,b+p,b+q,a+q,code,col)
            d.Quad(a+c 0,a+c 1,a+c 2,a+c 3,code,col)
            d.Quad(b+c 3,b+c 2,b+c 1,b+c 0,code,col)

// Foliage -------------------------------------------------------------------

/// Four clusters of leaves; brightness in red, coverage in alpha.
let leafTexture()=
    let size,half=512,256
    let data=Array.zeroCreate<byte>(size*size*4)
    let light=Array.create (size*size) 0.45f
    let cover=Array.zeroCreate<float32>(size*size)
    let rng=Random(4711)
    let r()=rng.NextSingle()
    for tile in 0..3 do
        let ox,oy=(tile%2)*half,(tile/2)*half
        // Twigs carry small leaves; gaps between them break the outline up.
        let needle=tile=3
        // Short twigs in all directions all over the tile: long ones that radiate from the middle
        // would make every spray look like one huge maple leaf. Those of conifers hang down like fingers.
        let count=if needle then 40 else 130
        let twigs=Array.init count (fun i->
            if needle then
                let x=128.f+(r()-0.5f)*150.f
                let droop=(x-128.f)*(x-128.f)*0.006f
                v2 x (118.f+r()*112.f-droop*0.4f),-1.571f+(x-128.f)*0.006f+(r()-0.5f)*0.7f,34.f+44.f*r(),(r()-0.5f)*0.7f,0.70f+0.30f*r()
            else
                let b=float32 i*2.4f+r()*0.6f
                let from=94.f*sqrt((float32 i+0.5f)/float32 count)*(0.86f+0.22f*r())
                v2 (128.f+cos b*from) (128.f+sin b*from),r()*6.28f,12.f+15.f*r(),(r()-0.5f)*1.6f,0.70f+0.30f*r())
        let many=if needle then 3900 else 2500
        for leaf in 0..many-1 do
            let share=float32 leaf/float32 many
            let root,base',reach,bend,bright=twigs[leaf%count]
            let f=r()
            let a=base'+bend*f
            let d=reach*f
            let spread=if needle then 3.f else 11.f
            let cx,cy=root.X+cos a*d+(r()-0.5f)*spread,root.Y+sin a*d+(r()-0.5f)*spread
            let turn=a+(if needle then (if leaf%2=0 then 0.75f else -0.75f)+(r()-0.5f)*0.4f else (r()-0.5f)*2.6f)
            let len,wide=if needle then 5.2f+r()*3.4f,0.80f+r()*0.35f else 3.1f+r()*2.6f,1.45f+r()*0.95f
            let tone=(0.14f+0.46f*share+0.40f*r())*bright
            let c,s=cos turn,sin turn
            for y in max 1 (int(cy-len-2.f))..min 254 (int(cy+len+2.f)) do
                for x in max 1 (int(cx-len-2.f))..min 254 (int(cx+len+2.f)) do
                    let u,v=(float32 x-cx)*c+(float32 y-cy)*s,-(float32 x-cx)*s+(float32 y-cy)*c
                    let t=u/len
                    if abs t<1.f then
                        let edge=wide*(1.f-t*t)*(1.f-0.25f*t)-abs v
                        let k=Math.Clamp(edge+0.5f,0.f,1.f)
                        if k>0.f then
                            let i=(y+oy)*size+x+ox
                            let rib=if abs v<0.6f then 0.86f else 1.f
                            light[i]<-light[i]*(1.f-k)+tone*rib*k
                            cover[i]<-max cover[i] k
    for i in 0..size*size-1 do
        let l=byte(Math.Clamp(light[i],0.f,1.f)*255.f)
        data[4*i]<-l;data[4*i+1]<-l;data[4*i+2]<-l;data[4*i+3]<-byte(cover[i]*255.f)
    mipTexture size data

/// Everyday words for shop signs, drawn with a system font at start-up.
/// The upper half holds 32 upright boards, the lower half 16 wide ones.
let upright=[|"居酒屋";"薬局";"歯科";"喫茶";"寿司";"食堂";"書店";"美容室";"うどん";"焼肉";"不動産";"ホテル";"学習塾";"内科";"カラオケ";"珈琲";"生花";"質店";"酒場";"眼科";"和菓子";"文具";"理容";"定食";"整骨院";"写真館";"銭湯";"楽器";"碁会所";"駐車場";"旅館";"ラーメン"|]
let wideSigns=[|"レール日和";"大仏まんじゅう";"筑嶺堂";"旅の宿";"駅前食堂";"全国銘菓";"貸会議室";"月極駐車場";"温泉饅頭";"旅客案内";"民宿みなと";"土産処";"時計店";"鉄道模型";"家具センター";"日和不動産"|]
/// Names over the shops, read by the facade shader: four columns of sixteen in the right half.
let shopSigns=[|
    "薬局";"書店";"喫茶店";"理容室";"美容室";"酒店";"米穀店";"寝具店";"眼鏡店";"電器店";"文具店";"靴店";"生花店";"果物店";"鮮魚店";"精肉店"
    "豆腐店";"製麺所";"和菓子";"洋菓子店";"ベーカリー";"珈琲館";"中華料理";"焼鳥";"居酒屋";"そば処";"手打うどん";"お好み焼";"寿司";"とんかつ";"定食屋";"ラーメン"
    "カレー";"洋食";"クリーニング";"銀行";"信用金庫";"歯科医院";"内科医院";"整骨院";"学習塾";"不動産";"旅行社";"写真館";"呉服店";"洋品店";"手芸店";"模型店"
    "自転車店";"金物店";"印刷所";"郵便局";"保険相談";"法律事務所";"会計事務所";"カラオケ";"ホテル";"貸衣裳";"楽器店";"古書店";"時計店";"雑貨";"スーパー";"土産処"|]
let signTexture()=
    let size=2048
    use bitmap=new Drawing.Bitmap(size,size,Drawing.Imaging.PixelFormat.Format32bppArgb)
    use g=Drawing.Graphics.FromImage bitmap
    g.Clear Drawing.Color.Black
    g.TextRenderingHint<-Drawing.Text.TextRenderingHint.AntiAlias
    use family=new Drawing.FontFamily "Meiryo"
    use layout=new Drawing.StringFormat(Drawing.StringFormat.GenericTypographic,Alignment=Drawing.StringAlignment.Center,LineAlignment=Drawing.StringAlignment.Center)
    let text (s:string) (box:Drawing.RectangleF)=
        use path=new Drawing.Drawing2D.GraphicsPath()
        path.AddString(s,family,int Drawing.FontStyle.Bold,100.f,Drawing.PointF(0.f,0.f),Drawing.StringFormat.GenericTypographic)
        let b=path.GetBounds()
        use m=new Drawing.Drawing2D.Matrix()
        let k=min (box.Width/b.Width) (box.Height/b.Height)
        m.Translate(box.X+box.Width/2.f,box.Y+box.Height/2.f)
        m.Scale(k,k)
        m.Translate(-(b.X+b.Width/2.f),-(b.Y+b.Height/2.f))
        path.Transform m
        g.SmoothingMode<-Drawing.Drawing2D.SmoothingMode.AntiAlias
        g.FillPath(Drawing.Brushes.White,path)
    upright |> Array.iteri(fun i s->
        let x,y=float32(i%16)*64.f,float32(i/16)*256.f
        let step=232.f/float32 s.Length
        let h=min 58.f step
        s |> Seq.iteri(fun j c->
            let c=if c='ー' then "\uFF5C" else string c
            text c (Drawing.RectangleF(x+7.f,y+12.f+(float32 j+0.5f)*step-h*0.44f,50.f,h*0.88f))))
    wideSigns |> Array.iteri(fun i s->text s (Drawing.RectangleF(float32(i%4)*256.f+14.f,512.f+float32(i/4)*128.f+24.f,228.f,80.f)))
    shopSigns |> Array.iteri(fun i s->text s (Drawing.RectangleF(1024.f+float32(i%4)*256.f+12.f,float32(i/4)*64.f+8.f,232.f,48.f)))
    let bits=bitmap.LockBits(Drawing.Rectangle(0,0,size,size),Drawing.Imaging.ImageLockMode.ReadOnly,Drawing.Imaging.PixelFormat.Format32bppArgb)
    let data=Array.zeroCreate<byte>(size*size*4)
    Runtime.InteropServices.Marshal.Copy(bits.Scan0,data,0,data.Length)
    bitmap.UnlockBits bits
    slimTexture 1 size size (Array.init (size*size) (fun i->data[4*i]))
/// Corners of a board in the atlas: left, right, bottom, top.
let uprightSign i=let i=i%32 in struct(float32(i%16)/32.f,float32(i%16+1)/32.f,float32(i/16+1)/8.f,float32(i/16)/8.f)
let wideSign i=let i=i%16 in struct(float32(i%4)/8.f,float32(i%4+1)/8.f,0.25f+float32(i/4+1)/16.f,0.25f+float32(i/4)/16.f)

let private icosphere=
    let t=(1.f+sqrt 5.f)/2.f
    let verts=ResizeArray([|v3 -1.f t 0.f;v3 1.f t 0.f;v3 -1.f -t 0.f;v3 1.f -t 0.f;v3 0.f -1.f t;v3 0.f 1.f t;v3 0.f -1.f -t;v3 0.f 1.f -t;v3 t 0.f -1.f;v3 t 0.f 1.f;v3 -t 0.f -1.f;v3 -t 0.f 1.f|] |> Array.map Vector3.Normalize)
    let faces=[|0,11,5;0,5,1;0,1,7;0,7,10;0,10,11;1,5,9;5,11,4;11,10,2;10,7,6;7,1,8;3,9,4;3,4,2;3,2,6;3,6,8;3,8,9;4,9,5;2,4,11;6,2,10;8,6,7;9,8,1|]
    let mids=Dictionary<int*int,int>()
    let mid a b=
        let key=min a b,max a b
        match mids.TryGetValue key with
        | true,i->i
        | _->
            verts.Add(Vector3.Normalize(verts[a]+verts[b]))
            mids[key]<-verts.Count-1
            verts.Count-1
    let next=faces |> Array.collect(fun (a,b,c)->let x,y,z=mid a b,mid b c,mid c a in [|a,x,z;b,y,x;c,z,y;x,y,z|])
    verts.ToArray(),faces,next

let private leafy,needles=[|0;1;2|],[|3|]
type private Puff={At:Vector3;Size:Vector3}
/// Three densities of the same plant: every leaf cluster, two larger ones for five, and bare crowns.
type Species={Near:Batch;Middle:Batch;Far:Batch}
let mutable private thrift=false
let private crown (tiles:int[]) (rng:Random) (puffs:Puff[]) cards (cardSize:float32) (trunk:Draft->unit) (tone:float32) detail=
    let d=Draft()
    trunk d
    let r()=rng.NextSingle()
    let verts,coarse,fine=icosphere
    let lo=puffs |> Array.map(fun p->p.At.Y-p.Size.Y) |> Array.min
    let hi=puffs |> Array.map(fun p->p.At.Y+p.Size.Y) |> Array.max
    let middle=(puffs |> Array.fold(fun s p->s+p.At) Vector3.Zero)/float32 puffs.Length
    let depth (p:Vector3) skip=
        // How far a point sits inside the other puffs.
        let mutable worst=0.f
        for j in 0..puffs.Length-1 do
            if j<>skip then
                let q=(p-puffs[j].At)/puffs[j].Size
                worst<-max worst (1.f-q.Length())
        worst
    let shade (p:Vector3) skip=
        let h=Math.Clamp((p.Y-lo)/(hi-lo),0.f,1.f)
        (0.30f+0.70f*MathF.Pow(h,0.75f))*Math.Clamp(1.f-1.9f*depth p skip,0.25f,1.f)
    let leaf=Color(byte(188.f*tone),byte(188.f*tone),byte(188.f*tone),255uy)
    for i in 0..puffs.Length-1 do
        let p=puffs[i]
        let jitter=verts |> Array.map(fun v->0.80f+0.34f*r())
        let place k=p.At+verts[k]*p.Size*jitter[k]*(if cards>0 then 0.90f else 1.05f)
        let normal k=Vector3.Normalize(Vector3.Normalize(verts[k]/p.Size)*0.75f+Vector3.Normalize(place k-middle+Vector3.UnitY*0.12f)*0.55f)
        for a,b,c in (if detail && not thrift && puffs.Length<14 then fine else coarse) do
            let pts=[|a;b;c|]
            if depth ((place a+place b+place c)/3.f) i<0.42f then
                for k in pts do
                    let q=place k
                    let s=shade q i*(if cards>0 then 0.94f else 1.f)
                    let c=dim leaf ((if cards>0 then 0.94f else 0.90f)+0.20f*(jitter[k]-0.8f))
                    d.Put(q,normal k,0,Color(c.R,c.G,c.B,byte(s*255.f)),Vector2.Zero)
    let mutable set=0
    let total=puffs |> Array.sumBy(fun p->p.Size.X*p.Size.Y+p.Size.X*p.Size.Z)
    for i in 0..puffs.Length-1 do
        let p=puffs[i]
        let n=int(float32 (cards*15/4)*(p.Size.X*p.Size.Y+p.Size.X*p.Size.Z)/total+0.5f)
        for j in 0..n-1 do
            // Spiral points keep the clusters even; the underside needs few.
            let y=1.f-1.62f*(float32 j+0.5f)/float32 n
            let a=float32 j*2.399963f+float32 i
            let ring=sqrt(max 0.f (1.f-y*y))
            let u=v3 (cos a*ring) y (sin a*ring)
            let q=p.At+u*p.Size*(0.88f+0.22f*r())
            if depth q i<0.30f then
                let out=Vector3.Normalize(u/p.Size)
                let lean=Vector3.Normalize(out+v3 (r()-0.5f) (r()*0.5f) (r()-0.5f)*1.15f)
                let side=Vector3.Normalize(Vector3.Cross(lean,(if abs lean.Y>0.9f then Vector3.UnitX else Vector3.UnitY)))
                let up=Vector3.Cross(side,lean)
                let turn=if obj.ReferenceEquals(tiles,needles) then (r()-0.5f)*0.9f else r()*6.28f
                let half=cardSize*(if thrift then 1.18f else 0.80f)*(0.52f+0.42f*r())*0.5f
                let s,t=(side*cos turn+up*sin turn)*half,(up*cos turn-side*sin turn)*half
                // Corners take the normal of the crown below them, so a card never reads as a flat plate.
                let bend (v:Vector3)=
                    let o=Vector3.Normalize((v-p.At)/(p.Size*p.Size))
                    Vector3.Normalize(o*0.80f+Vector3.Normalize(v-middle+Vector3.UnitY*0.12f)*0.45f+lean*0.14f)
                let occ=byte(shade q i*255.f)
                let c=dim leaf (0.92f+0.15f*r())
                let col=Color(c.R,c.G,c.B,occ)
                let tile=tiles[rng.Next tiles.Length]
                let ox,oy=float32(tile%2)*0.5f,float32(tile/2)*0.5f
                let at x y=q+s*x+t*y
                let uv x y=v2 (ox+0.25f+x*0.245f) (oy+0.25f+y*0.245f)
                set<-set+1
                if not thrift || set%5<2 then
                 for x,y in [|-1.f,-1.f;1.f,-1.f;1.f,1.f;-1.f,-1.f;1.f,1.f;-1.f,1.f|] do let v=at x y in d.Put(v,bend v,1,col,uv x y)
    d
let private bark=Color(92uy,78uy,66uy,170uy)
let private stem (height:float32) (r:float32) (d:Draft)=d.Prism(Vector3.Zero,r,r*0.66f,height,6,2,bark,false)
let private species (make:bool->Draft)=
    let near,far=upload (make true).Data,upload (make false).Data
    thrift<-true
    let middle=upload (make true).Data
    thrift<-false
    {Near=near;Middle=middle;Far=far}
/// A group of trees stands on several trunks, or its edge would float above the meadow.
let private stems (puffs:Puff[]) (d:Draft)=
    for p in puffs do
        let foot=v3 (p.At.X*0.86f) -0.12f (p.At.Z*0.86f)
        d.Beam(foot,v3 p.At.X (p.At.Y-p.Size.Y*0.2f) p.At.Z,0.052f,0.052f,2,bark)
/// 0 broadleaf, 1 upright street tree, 2 cedar, 3 pine, 4 shrub, 5 canopy group, 6 bamboo,
/// 7 to 9 a second shape of broadleaf, cedar and canopy.
let forest()=
    let puff x y z a b c={At=v3 x y z;Size=v3 a b c}
    let broad detail=
        let rng=Random 5
        let r()=rng.NextSingle()
        let puffs=
            [|yield puff 0.f 0.98f 0.f 0.42f 0.40f 0.42f
              for i in 0..5 do
                let a=float32 i*1.0472f+r()*0.5f
                let k=0.27f+0.09f*r()
                yield puff (cos a*0.34f) (0.76f+0.24f*r()) (sin a*0.34f) k (k*0.86f) k|]
        crown leafy rng puffs (if detail then 165 else 0) 0.265f (stem 0.62f 0.055f) 1.f detail
    let upright detail=
        let rng=Random 11
        let r()=rng.NextSingle()
        let puffs=
            [|yield puff 0.f 1.17f 0.f 0.28f 0.32f 0.28f
              yield puff 0.02f 0.86f 0.f 0.31f 0.30f 0.31f
              for i in 0..3 do
                let a=float32 i*1.571f+r()*0.6f
                yield puff (cos a*0.23f) (0.88f+0.28f*r()) (sin a*0.23f) 0.21f 0.24f 0.21f|]
        crown leafy rng puffs (if detail then 125 else 0) 0.23f (stem 0.66f 0.042f) 1.f detail
    // Whorls of drooping boughs around a pointed top.
    let cedar seed (stout:float32) detail=
        let rng=Random seed
        let r()=rng.NextSingle()
        let puffs=
            if detail then
                [|yield puff 0.f 0.72f 0.f (0.15f*stout) 0.52f (0.15f*stout)
                  for i in 0..6 do
                    let h=float32 i/6.f
                    let reach=stout*(0.385f*MathF.Pow(1.f-h,0.85f)+0.045f)
                    let n=if i<4 then 4 else 3
                    for k in 0..n-1 do
                        let a=(float32 k+0.35f*r())*2.f*MathF.PI/float32 n+float32 i*0.9f
                        let far=reach*(0.50f+0.18f*r())
                        yield puff (cos a*far) (0.30f+0.94f*h+0.07f*(r()-0.5f)) (sin a*far) (reach*0.56f) (0.085f+0.035f*(1.f-h)) (reach*0.56f)
                  yield puff 0.f 1.34f 0.f 0.055f 0.17f 0.055f|]
            else
                [|for i in 0..5 do
                    let h=float32 i/5.f
                    let k=stout*(0.37f*(1.f-h*0.86f))
                    yield puff ((r()-0.5f)*0.05f) (0.34f+h*0.88f) ((r()-0.5f)*0.05f) k (0.20f-0.03f*h) k
                  yield puff 0.f 1.32f 0.f 0.06f 0.19f 0.06f|]
        crown needles rng puffs (if detail then 150 else 0) 0.190f (stem 0.5f 0.045f) 0.92f detail
    let pine detail=
        let rng=Random 23
        let r()=rng.NextSingle()
        let puffs=[|puff 0.10f 1.10f 0.02f 0.34f 0.13f 0.32f;puff -0.24f 0.86f 0.10f 0.30f 0.11f 0.28f;puff 0.30f 0.78f -0.16f 0.28f 0.10f 0.26f;puff 0.f 0.68f 0.28f 0.24f 0.09f 0.24f|]
        crown needles rng puffs (if detail then 74 else 0) 0.25f (fun d->
            d.Beam(Vector3.Zero,v3 -0.05f 0.5f 0.02f,0.085f,0.085f,2,Color(120uy,84uy,64uy,190uy))
            d.Beam(v3 -0.05f 0.48f 0.02f,v3 0.08f 1.08f 0.02f,0.06f,0.06f,2,Color(120uy,84uy,64uy,190uy))
            d.Beam(v3 -0.04f 0.55f 0.02f,v3 -0.22f 0.84f 0.1f,0.04f,0.04f,2,bark)
            d.Beam(v3 -0.02f 0.60f 0.02f,v3 0.28f 0.76f -0.15f,0.04f,0.04f,2,bark)) 0.95f detail
    let shrub detail=
        let rng=Random 31
        let puffs=[|puff 0.f 0.36f 0.f 0.40f 0.38f 0.38f;puff 0.26f 0.24f 0.1f 0.28f 0.26f 0.28f;puff -0.22f 0.26f -0.14f 0.30f 0.28f 0.30f|]
        crown leafy rng puffs (if detail then 46 else 0) 0.30f ignore 1.f detail
    let canopy detail=
        let rng=Random 41
        let r()=rng.NextSingle()
        let puffs=
            [|for i in 0..8 do
                let a=float32 i*2.4f
                let d=sqrt(float32 i/9.f)*0.86f
                let k=0.36f+0.13f*r()
                yield puff (cos a*d) (0.66f+0.42f*r()-d*0.12f) (sin a*d) k (k*0.80f) k|]
        crown leafy rng puffs (if detail then 235 else 0) 0.285f (stems puffs[2..]) 1.f detail
    let bamboo detail=
        let rng=Random 47
        let r()=rng.NextSingle()
        // Each culm bows over at the tip, so the top of a grove is a field of plumes.
        let puffs=[|for i in 0..12 do
                        let a=float32 i*2.4f
                        let d=sqrt((float32 i+0.3f)/13.f)*0.66f
                        let h=0.92f+0.42f*r()
                        let b=r()*6.28f
                        let x,z=cos a*d,sin a*d
                        yield puff x (h*0.62f) z 0.17f (h*0.40f) 0.17f
                        yield puff (x+cos b*0.11f) (h*1.02f) (z+sin b*0.11f) 0.13f 0.19f 0.13f|]
        crown leafy rng puffs (if detail then 190 else 0) 0.20f ignore 0.98f detail
    // An older tree: heavy limbs to either side and a gap between them.
    let spreading detail=
        let rng=Random 61
        let r()=rng.NextSingle()
        let puffs=
            [|yield puff -0.06f 1.16f 0.05f 0.27f 0.25f 0.26f
              yield puff 0.20f 0.92f -0.08f 0.30f 0.24f 0.28f
              for i in 0..5 do
                let a=float32 i*1.0472f+0.4f+r()*0.55f
                let far=0.36f+0.17f*r()
                let k=0.20f+0.10f*r()
                yield puff (cos a*far) (0.64f+0.34f*r()) (sin a*far) k (k*0.80f) (k*0.95f)|]
        crown leafy rng puffs (if detail then 165 else 0) 0.250f (fun d->
            stem 0.55f 0.062f d
            for i in 0..3 do
                let a=float32 i*1.571f+0.5f
                d.Beam(v3 0.f 0.42f 0.f,v3 (cos a*0.30f) 0.78f (sin a*0.30f),0.045f,0.045f,2,bark)) 1.f detail
    let grove detail=
        let rng=Random 71
        let r()=rng.NextSingle()
        let puffs=
            [|for i in 0..9 do
                let a=float32 i*2.4f+1.1f
                let d=sqrt((float32 i+0.2f)/10.f)*0.92f
                let k=0.25f+0.24f*r()
                yield puff (cos a*d) (0.52f+0.62f*r()-d*0.16f) (sin a*d) k (k*0.85f) k|]
        crown leafy rng puffs (if detail then 235 else 0) 0.265f (stems puffs[2..]) 1.f detail
    /// A ginkgo: a narrow cone, open below.
    let ginkgo detail=
        let rng=Random 83
        let r()=rng.NextSingle()
        let puffs=
            [|for i in 0..4 do
                let h=float32 i/4.f
                let k=0.285f*(1.f-0.72f*h)+0.02f
                yield puff ((r()-0.5f)*0.05f) (0.62f+0.86f*h) ((r()-0.5f)*0.05f) k 0.24f k
              for i in 0..6 do
                let a=float32 i*2.4f
                let h=0.62f*float32 i/6.f
                let k=0.13f+0.03f*r()
                let far=0.27f*(1.f-0.75f*h)
                yield puff (cos a*far) (0.62f+0.80f*h) (sin a*far) k (k*1.25f) k|]
        crown leafy rng puffs (if detail then 135 else 0) 0.205f (stem 0.60f 0.040f) 1.04f detail
    /// A zelkova: limbs that open like a fan from a short trunk.
    let zelkova detail=
        let rng=Random 97
        let r()=rng.NextSingle()
        let puffs=
            [|yield puff 0.f 1.22f 0.f 0.32f 0.22f 0.32f
              for i in 0..6 do
                let a=float32 i*0.8976f+r()*0.4f
                let far=0.36f+0.10f*r()
                let k=0.23f+0.07f*r()
                yield puff (cos a*far) (1.00f+0.20f*r()) (sin a*far) k (k*0.80f) k
              for i in 0..2 do
                let a=float32 i*2.094f+0.6f
                yield puff (cos a*0.16f) 0.84f (sin a*0.16f) 0.18f 0.16f 0.18f|]
        crown leafy rng puffs (if detail then 160 else 0) 0.235f (fun d->
            stem 0.42f 0.052f d
            for i in 0..4 do
                let a=float32 i*1.2566f+0.3f
                d.Beam(v3 0.f 0.38f 0.f,v3 (cos a*0.30f) 0.98f (sin a*0.30f),0.032f,0.032f,2,bark)) 0.97f detail
    /// A palm of the southern islands.
    let palm detail=
        let rng=Random 101
        let r()=rng.NextSingle()
        let d=Draft()
        let grey=Color(150uy,140uy,124uy,200uy)
        let top=v3 0.06f 1.66f 0.03f
        for i in 0..3 do
            let p k=let t=float32 k/4.f in v3 (0.06f*t*t) (1.66f*t) (0.03f*t*t)
            d.Beam(p i,p (i+1),0.075f-0.009f*float32 i,0.075f-0.009f*float32 i,2,grey)
        let n=if detail then 15 else 9
        let parts=if detail then 5 else 3
        for i in 0..n-1 do
            let a=float32 i*2.4f+r()*0.4f
            let lift=0.42f*float32(i%3)-0.12f
            let long=0.60f+0.12f*r()
            let out=v3 (cos a) 0.f (sin a)
            let across=v3 (-sin a) 0.f (cos a)
            let rib t=top+out*(long*t*(1.f-0.18f*t))+Vector3.UnitY*(lift*t-(0.62f+lift*0.45f)*t*t)
            let wide t=0.012f+0.105f*MathF.Pow(max 0.f (sin(MathF.PI*(0.10f+0.88f*t))),0.7f)
            for k in 0..parts-1 do
                let t0,t1=float32 k/float32 parts,float32(k+1)/float32 parts
                for s in [-1.f;1.f] do
                    let leaf t=rib t+across*(s*wide t)-Vector3.UnitY*(0.55f*wide t)
                    let normal=Vector3.Normalize(Vector3.UnitY*0.85f+out*0.35f*t0+across*(s*0.35f))
                    let c=Color(188uy,188uy,188uy,byte(150.f+90.f*(1.f-0.4f*float32(i%3=0 |> fun b->if b then 1 else 0))))
                    for q in [|rib t0;rib t1;leaf t1;rib t0;leaf t1;leaf t0|] do d.Put(q,normal,0,c,Vector2.Zero)
        d
    [|broad;upright;cedar 17 1.f;pine;shrub;canopy;bamboo;spreading;cedar 83 0.82f;grove;ginkgo;zelkova;palm|] |> Array.map species

// Street furniture and vehicles, in map units (one unit is about 7.7 m). ---------
let private m=1.f/7.7f
let private keep=255uy
let private own (c:int)=let c=hex c in Color(c.R,c.G,c.B,keep)
let private tinted=Color(255uy,255uy,255uy,0uy)
/// Lofted car body: rows of (z, half width, bottom, top) in metres, z forward.
let private hull (d:Draft) rows code col=
    let ring (z,w,b,t)=[|v3 w b z;v3 w ((b+t)*0.5f) z;v3 (w*0.93f) t z;v3 (-w*0.93f) t z;v3 -w ((b+t)*0.5f) z;v3 -w b z|] |> Array.map((*) m)
    let rings=rows |> Array.map ring
    for i in 1..rings.Length-1 do
        for j in 0..4 do d.Quad(rings[i-1][j],rings[i-1][j+1],rings[i][j+1],rings[i][j],code,col)
    let cap (r:Vector3[]) flip=
        for j in 1..4 do if flip then d.Tri(r[0],r[j+1],r[j],code,col,Vector2.Zero,Vector2.Zero,Vector2.Zero) else d.Tri(r[0],r[j],r[j+1],code,col,Vector2.Zero,Vector2.Zero,Vector2.Zero)
    cap rings[0] true
    cap rings[rings.Length-1] false
let private wheels (d:Draft) half zs=
    for z in zs do
        for s in [-1.f;1.f] do
            let c=v3 (s*half) 0.32f z*m
            let at i=c+v3 0.f (sin(float32 i*0.7854f)*0.32f) (cos(float32 i*0.7854f)*0.32f)*m
            let off=v3 (s*0.09f) 0.f 0.f*m
            for i in 0..7 do
                d.Tri(c+off,at i+off,at(i+1)+off,2,own 0x18191b,Vector2.Zero,Vector2.Zero,Vector2.Zero)
                d.Quad(at i-off,at(i+1)-off,at(i+1)+off,at i+off,2,own 0x121314)
let private lamps (d:Draft) front back half h=
    for s in [-1.f;1.f] do
        d.Box(v3 (s*half) h front*m,Vector2.UnitX,0.34f*m,0.16f*m,0.07f*m,2,own 0xf4f1e2,-1)
        d.Box(v3 (s*half) (h+0.05f) back*m,Vector2.UnitX,0.26f*m,0.20f*m,0.07f*m,2,own 0xa81a14,-1)
/// People on foot and on bicycles, each in two steps of their stride. They face forward along z.
let folk()=
    let build f=let d=Draft() in f d;upload d.Data
    let skin,hair,shoe=own 0xd2a588,own 0x211b18,own 0x2a2624
    let limb (d:Draft) (a:Vector3) (b:Vector3) w col=d.Beam(a*m,b*m,w*m,w*m,2,col)
    let head (d:Draft) (y:float32) z=
        d.Prism(v3 0.f y z*m,0.085f*m,0.10f*m,0.20f*m,7,2,skin,true)
        d.Prism(v3 0.f (y+0.11f) (z-0.012f)*m,0.112f*m,0.085f*m,0.13f*m,7,2,hair,true)
        d.Box(v3 0.f (y+0.02f) (z-0.075f)*m,Vector2.UnitX,0.19f*m,0.16f*m,0.07f*m,2,hair,-1)
    let walker trousers skirt (step:float32) (d:Draft)=
        for s in [-1.f;1.f] do
            let hip=v3 (s*0.09f) 0.84f 0.f
            let foot=v3 (s*0.09f) 0.05f (s*step)
            let knee=(hip+foot)*0.5f+v3 0.f 0.02f (0.05f*abs step*3.f)
            limb d hip knee 0.145f trousers
            limb d knee foot 0.115f (if skirt then skin else trousers)
            d.Box((foot+v3 0.f -0.05f 0.05f)*m,Vector2.UnitX,0.10f*m,0.08f*m,0.25f*m,2,shoe,-1)
            let shoulder=v3 (s*0.235f) 1.36f 0.f
            let hand=v3 (s*0.27f) 0.84f (-s*step*0.75f)
            limb d shoulder hand 0.095f tinted
            d.Box((hand-v3 0.f 0.08f 0.f)*m,Vector2.UnitX,0.07f*m,0.09f*m,0.08f*m,2,skin,-1)
        if skirt then d.Prism(v3 0.f 0.50f 0.f*m,0.25f*m,0.16f*m,0.48f*m,8,2,tinted,false)
        else d.Box(v3 0.f 0.80f 0.f*m,Vector2.UnitX,0.33f*m,0.16f*m,0.20f*m,2,trousers,-1)
        d.Prism(v3 0.f 0.92f 0.f*m,0.165f*m,0.205f*m,0.36f*m,8,2,tinted,true)
        d.Prism(v3 0.f 1.28f 0.f*m,0.205f*m,0.09f*m,0.14f*m,8,2,tinted,true)
        head d 1.44f 0.01f
    let pupil (step:float32) (d:Draft)=
        // Yellow cap and school bag.
        for s in [-1.f;1.f] do
            limb d (v3 (s*0.07f) 0.58f 0.f) (v3 (s*0.07f) 0.04f (s*step*0.7f)) 0.10f (own 0x2b3346)
            limb d (v3 (s*0.17f) 0.94f 0.f) (v3 (s*0.19f) 0.60f (-s*step*0.5f)) 0.075f tinted
        d.Prism(v3 0.f 0.54f 0.f*m,0.13f*m,0.15f*m,0.44f*m,8,2,tinted,true)
        d.Box(v3 0.f 0.62f -0.20f*m,Vector2.UnitX,0.27f*m,0.32f*m,0.16f*m,2,own 0x8c2a24,-1)
        d.Prism(v3 0.f 1.02f 0.f*m,0.085f*m,0.105f*m,0.19f*m,7,2,skin,true)
        d.Prism(v3 0.f 1.17f 0.f*m,0.125f*m,0.075f*m,0.11f*m,8,2,own 0xe8bd2c,true)
        d.Box(v3 0.f 1.17f 0.10f*m,Vector2.UnitX,0.20f*m,0.02f*m,0.12f*m,2,own 0xe8bd2c,-1)
    let cyclist (turn:float32) (d:Draft)=
        let black=own 0x1c1d1f
        let frame=own 0x8f9aa0
        for z in [-0.52f;0.52f] do
            let c=v3 0.f 0.33f z
            let p i=let a=float32 i*MathF.PI/5.f in c+v3 0.f (sin a*0.32f) (cos a*0.32f)
            for i in 0..9 do limb d (p i) (p (i+1)) 0.045f black
        for a,b in [v3 0.f 0.33f -0.52f,v3 0.f 0.38f -0.04f;v3 0.f 0.38f -0.04f,v3 0.f 0.84f -0.20f;v3 0.f 0.42f -0.02f,v3 0.f 0.80f 0.34f;v3 0.f 0.33f 0.52f,v3 0.f 0.98f 0.32f] do limb d a b 0.045f frame
        limb d (v3 -0.24f 1.00f 0.28f) (v3 0.24f 1.00f 0.28f) 0.035f black
        d.Box(v3 0.f 0.70f 0.52f*m,Vector2.UnitX,0.32f*m,0.22f*m,0.26f*m,16,own 0x9ba3a6,-1)
        d.Box(v3 0.f 0.86f -0.22f*m,Vector2.UnitX,0.18f*m,0.05f*m,0.24f*m,2,black,-1)
        for s in [-1.f;1.f] do
            let foot=v3 (s*0.10f) (0.36f+s*0.14f*cos turn) (0.02f+s*0.14f*sin turn)
            let hip=v3 (s*0.09f) 0.94f -0.18f
            let knee=(hip+foot)*0.5f+v3 (s*0.03f) 0.06f 0.20f
            limb d hip knee 0.14f (own 0x30343c)
            limb d knee foot 0.11f (own 0x30343c)
            limb d (v3 (s*0.20f) 1.40f -0.04f) (v3 (s*0.22f) 1.02f 0.26f) 0.09f tinted
        d.Beam(v3 0.f 0.92f -0.20f*m,v3 0.f 1.46f 0.00f*m,0.34f*m,0.21f*m,2,tinted)
        head d 1.50f 0.05f
    let stride=[|0.23f;-0.23f|]
    [|for s in stride do yield build(walker (own 0x2c313b) false s)
      for s in stride do yield build(walker (own 0x5d5548) false s)
      for s in stride do yield build(walker (own 0x3a3438) true s)
      for s in stride do yield build(pupil s)
      for t in [0.f;MathF.PI] do yield build(cyclist t)|]
/// Heaps of broken concrete, bent bars and splintered beams left by a strike.
let rubble()=
    let build seed=
        let d=Draft()
        let r=Random(seed*977+5)
        let next a b=a+(b-a)*r.NextSingle()
        let block (c:Vector3) (size:Vector3) col=
            let q=Quaternion.CreateFromYawPitchRoll(next 0.f 6.28f,next -0.7f 0.7f,next -0.7f 0.7f)
            // Broken edges: every corner is off by a little.
            let corner=Array.init 8 (fun i->
                let v=Vector3((if i&&&1=0 then -1.f else 1.f)*size.X*next 0.7f 1.f,(if i&&&2=0 then -1.f else 1.f)*size.Y*next 0.8f 1.f,(if i&&&4=0 then -1.f else 1.f)*size.Z*next 0.7f 1.f)
                c+Vector3.Transform(v*0.5f,q))
            for a,b,e,f in [0,2,3,1;4,5,7,6;0,4,6,2;1,3,7,5;2,6,7,3;0,1,5,4] do
                d.Quad(corner[a],corner[b],corner[e],corner[f],2,col)
        for i in 0..8 do
            let a=next 0.f 6.28f
            let far=next 0.f 0.62f
            let size=if i%3=0 then Vector3(next 0.35f 0.7f,next 0.05f 0.10f,next 0.25f 0.5f) else Vector3(next 0.10f 0.32f,next 0.08f 0.22f,next 0.10f 0.30f)
            block (v3 (cos a*far) (0.05f+(0.62f-far)*next 0.05f 0.42f) (sin a*far)) size (if i%4=3 then own 0x4a2f28 else tinted)
        for _ in 0..2 do
            let a=next 0.f 6.28f
            let p=v3 (next -0.4f 0.4f) 0.05f (next -0.4f 0.4f)
            d.Beam(p,p+v3 (cos a*next 0.2f 0.6f) (next 0.15f 0.55f) (sin a*next 0.2f 0.6f),0.025f,0.025f,16,own 0x3a2c26)
        upload d.Data
    Array.init 4 build
type Prop=Sedan=0|Van=1|Truck=2|Pole=3|Lamp=4|Mast=5|Signal=6|Boat=7|Barge=8
let props()=
    let build f=let d=Draft() in f d;upload d.Data
    [|build(fun d->
        hull d [|-2.15f,0.76f,0.30f,0.86f;-1.95f,0.84f,0.22f,0.96f;-0.8f,0.86f,0.22f,0.98f;0.9f,0.86f,0.22f,0.95f;1.85f,0.82f,0.22f,0.80f;2.15f,0.70f,0.28f,0.64f|] 10 tinted
        hull d [|-1.75f,0.72f,0.94f,1.02f;-1.05f,0.70f,0.94f,1.40f;0.15f,0.70f,0.94f,1.42f;0.98f,0.74f,0.92f,0.98f|] 9 (own 0x222a2e)
        d.Quad(v3 -0.62f 1.435f 0.12f*m,v3 0.62f 1.435f 0.12f*m,v3 0.62f 1.425f -1.0f*m,v3 -0.62f 1.425f -1.0f*m,10,tinted)
        wheels d 0.80f [-1.30f;1.32f]
        lamps d 2.08f -2.10f 0.56f 0.52f)
      build(fun d->
        hull d [|-1.70f,0.74f,0.24f,1.74f;-1.62f,0.76f,0.22f,1.78f;0.6f,0.76f,0.22f,1.80f;1.12f,0.75f,0.22f,1.10f;1.68f,0.70f,0.26f,0.92f|] 10 tinted
        for s in [-1.f;1.f] do
            let x=s*0.775f*m
            let q a b c e=if s>0.f then d.Quad(a,b,c,e,9,own 0x20282c) else d.Quad(b,a,e,c,9,own 0x20282c)
            q (v3 x (1.02f*m) (-1.45f*m)) (v3 x (1.62f*m) (-1.45f*m)) (v3 (x*0.985f) (1.62f*m) (0.52f*m)) (v3 x (1.02f*m) (0.88f*m))
        d.Quad(v3 0.64f 1.14f 1.13f*m,v3 0.62f 1.70f 0.68f*m,v3 -0.62f 1.70f 0.68f*m,v3 -0.64f 1.14f 1.13f*m,9,own 0x20282c)
        d.Quad(v3 -0.6f 1.05f -1.71f*m,v3 -0.6f 1.62f -1.70f*m,v3 0.6f 1.62f -1.70f*m,v3 0.6f 1.05f -1.71f*m,9,own 0x20282c)
        wheels d 0.70f [-1.12f;1.12f]
        lamps d 1.64f -1.70f 0.52f 0.62f)
      build(fun d->
        d.Box(v3 0.f 0.48f -0.9f*m,Vector2.UnitX,2.1f*m,0.18f*m,5.2f*m,2,own 0x2c2e30,-1)
        d.Box(v3 0.f 0.66f -0.95f*m,Vector2.UnitX,2.2f*m,2.35f*m,5.0f*m,2,own 0xe4e2da,-1)
        hull d [|1.70f,0.98f,0.40f,2.25f;2.95f,0.98f,0.40f,2.20f;3.30f,0.96f,0.40f,1.30f|] 10 tinted
        d.Quad(v3 0.84f 1.36f 3.30f*m,v3 0.80f 2.10f 3.02f*m,v3 -0.80f 2.10f 3.02f*m,v3 -0.84f 1.36f 3.30f*m,9,own 0x20282c)
        wheels d 0.92f [-2.3f;2.2f]
        lamps d 3.28f -3.46f 0.7f 0.72f)
      build(fun d->
        let grey=own 0x8f8d86
        d.Prism(Vector3.Zero,0.17f*m,0.11f*m,10.8f*m,6,2,grey,true)
        for y in [10.2f;9.2f] do d.Beam(v3 -0.9f y 0.f*m,v3 0.9f y 0.f*m,0.09f*m,0.09f*m,2,own 0x6d6c68)
        for x in [-0.75f;0.f;0.75f] do d.Box(v3 x 10.25f 0.f*m,Vector2.UnitX,0.12f*m,0.25f*m,0.12f*m,2,own 0xd9d8d0,-1)
        d.Prism(v3 0.42f 7.4f 0.f*m,0.30f*m,0.30f*m,0.95f*m,8,2,own 0x9da09c,true))
      build(fun d->
        d.Prism(Vector3.Zero,0.10f*m,0.07f*m,7.4f*m,5,16,own 0x8b9190,false)
        d.Beam(v3 0.f 7.3f 0.f*m,v3 0.f 7.7f 1.7f*m,0.08f*m,0.08f*m,16,own 0x8b9190)
        d.Box(v3 0.f 7.62f 1.9f*m,Vector2.UnitX,0.26f*m,0.12f*m,0.7f*m,2,own 0xdfe0da,-1))
      build(fun d->
        let steel=own 0x7d8380
        d.Prism(Vector3.Zero,0.16f*m,0.13f*m,8.2f*m,5,2,own 0x9b9a93,true)
        d.Beam(v3 0.f 6.9f 0.f*m,v3 0.f 6.6f 3.2f*m,0.08f*m,0.08f*m,2,steel)
        d.Beam(v3 0.f 5.6f 0.f*m,v3 0.f 6.5f 2.9f*m,0.07f*m,0.07f*m,2,steel))
      build(fun d->
        let grey=own 0x9a9c98
        d.Prism(Vector3.Zero,0.12f*m,0.10f*m,6.6f*m,6,2,grey,true)
        d.Beam(v3 0.f 6.1f 0.f*m,v3 0.f 6.3f 3.3f*m,0.10f*m,0.10f*m,2,grey)
        d.Box(v3 -0.10f 5.9f 2.8f*m,Vector2.UnitX,0.20f*m,0.40f*m,1.25f*m,2,own 0x3a3f3d,-1)
        d.Box(v3 -0.22f 5.98f 2.42f*m,Vector2.UnitX,0.06f*m,0.24f*m,0.26f*m,11,own 0x37d0a0,-1))
      build(fun d->
        hull d [|-3.6f,0.9f,0.05f,0.95f;-1.f,1.25f,-0.1f,1.0f;1.6f,1.15f,-0.1f,1.15f;3.4f,0.45f,0.3f,1.45f;4.1f,0.06f,0.9f,1.6f|] 10 (own 0xe7e6df)
        d.Box(v3 0.f 1.0f -0.7f*m,Vector2.UnitX,1.7f*m,1.0f*m,2.0f*m,9,own 0x27343a,2)
        d.Box(v3 0.f 2.0f -0.7f*m,Vector2.UnitX,1.9f*m,0.1f*m,2.4f*m,2,own 0xf1f0ea,-1))
      build(fun d->
        // A flat excursion boat with an awning, as on moats and rivers.
        hull d [|-4.2f,0.8f,0.0f,0.7f;-2.8f,1.05f,-0.1f,0.65f;2.6f,1.05f,-0.1f,0.65f;4.4f,0.35f,0.15f,0.95f|] 2 (own 0x6b4a32)
        for x in [-0.85f;0.85f] do for z in [-2.2f;0.f;2.2f] do d.Beam(v3 x 0.6f z*m,v3 x 1.75f z*m,0.07f*m,0.07f*m,2,own 0x55443a)
        d.Box(v3 0.f 1.75f 0.f*m,Vector2.UnitX,2.0f*m,0.10f*m,5.2f*m,2,own 0xb0432f,-1))|]
let paints=[|0xeeeeea;0xeeeeea;0xf4f4f1;0x24272b;0x2a2d33;0x9aa0a4;0xb4b8ba;0x6a7076;0x2b4672;0x8e2622;0xe2dccb;0x55707e;0xc9a23a|] |> Array.map hex
