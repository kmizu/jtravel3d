module Rail3D.Lines

open System
open System.Collections.Generic
open System.Numerics
open Rail3D.Transit

/// Railways without wires, by the stations they pass. The route data has geometry but no names of lines,
/// so each line is traced along the shortest way through the stations given here.
let private diesel="""
新函館北斗 大沼 森 長万部 倶知安 小樽|大沼 鹿部 森|長万部 洞爺 東室蘭|沼ノ端 追分 岩見沢|南千歳 追分 新夕張 トマム 新得 帯広 釧路 根室
滝川 富良野|富良野 美瑛 旭川|旭川 名寄 音威子府 稚内|新旭川 上川 遠軽 北見 網走|網走 知床斜里 標茶 東釧路|苫小牧 鵡川|深川 石狩沼田
中小国 三厩|野辺地 大湊|八戸 久慈|東能代 深浦 五所川原 川部|追分 男鹿|好摩 鹿角花輪 大館|盛岡 宮古|花巻 遠野 釜石|北上 ほっとゆだ 横手|一ノ関 気仙沼
前谷地 柳津|小牛田 石巻 女川|小牛田 鳴子温泉 新庄|新庄 余目|米沢 坂町|北山形 左沢|いわき 小野新町 郡山|会津若松 喜多方 津川 新津|会津若松 会津川口 只見 小出
水戸 常陸大子 郡山|上菅谷 常陸太田|宝積寺 烏山|高麗川 寄居 倉賀野|木更津 上総亀山|小淵沢 野辺山 小諸|豊野 飯山 越後川口|南小谷 糸魚川
岐阜 美濃太田 下呂 高山 猪谷 富山|多治見 美濃太田|亀山 津 松阪 多気 尾鷲 新宮|多気 鳥羽|松阪 伊勢奥津|亀山 柘植 加茂|高岡 城端|高岡 氷見|越前花堂 九頭竜湖
城崎温泉 浜坂 鳥取 倉吉 米子|西出雲 大田市 浜田 益田 東萩 長門市 幡生|寺前 和田山|姫路 佐用 津山 新見|津山 岡山|東津山 智頭 鳥取|岡山 総社|備中神代 備後落合 三次 広島
府中 塩町|備後落合 出雲横田 宍道|新山口 津和野 益田|岩国 櫛ヶ浜|厚狭 長門市|米子 境港|伊予市 内子 伊予大洲 八幡浜 宇和島|伊予市 伊予長浜 伊予大洲
琴平 阿波池田 高知 窪川|高松 徳島|佃 佐古|池谷 鳴門|徳島 牟岐 阿波海南|若井 北宇和島|窪川 中村 宿毛|後免 奈半利
久留米 日田 由布院 大分|大分 豊後竹田 肥後大津|八代 人吉 吉松 隼人|吉松 都城|南宮崎 志布志|鹿児島中央 指宿 枕崎|宇土 三角|早岐 大村 諫早|肥前浜 諫早 長崎|久保田 唐津|山本 伊万里
城野 添田 夜明|新飯塚 田川後藤寺|若松 折尾|桂川 原田|西戸崎 宇美
津軽五所川原 津軽中里|鷹巣 阿仁合 角館|羽後本荘 矢島|盛 釜石|宮古 久慈|赤湯 荒砥|会津田島 西若松|勝田 阿字ヶ浦|水戸 鹿島サッカースタジアム|取手 水海道 下館|下館 茂木|桐生 間藤
五井 上総中野|大原 上総中野|美濃太田 北濃|恵那 明智|大垣 樽見|掛川 新所原|勝川 枇杷島|河原田 津|和倉温泉 穴水|貴生川 信楽|宮津 西舞鶴|宮津 豊岡|粟生 北条町|上郡 智頭|郡家 若桜
総社 神辺|川西 錦町|直方 行橋|金田 田川後藤寺|基山 甘木|有田 伊万里 佐世保|諫早 島原|立野 高森|人吉温泉 湯前"""

type Wires(net:Network)=
    /// Pieces of unelectrified and of all other railway, by square kilometres of the map.
    let near=Dictionary<struct(int*int),ResizeArray<struct(Vector2*Vector2*bool)>>()
    let missing=ResizeArray<string>()
    let mutable length=0.
    let traced=HashSet<Track>(HashIdentity.Reference)
    do
        let named=Dictionary<string,ResizeArray<int>>()
        net.Places |> Array.iteri(fun i p->
            if p.Kind=0 then
                match named.TryGetValue p.Name with
                | true,l->l.Add i
                | _->named[p.Name]<-ResizeArray [i])
        let stations (n:string)=match named.TryGetValue(n+"駅") with | true,l->Seq.toArray l | _->missing.Add n;[||]
        let gap a b=distance net.Places[a].XY net.Places[b].XY
        let hop=26000.
        let bucket (x,z)=struct(int(x/48.),int(z/48.))
        let all=net.Places |> Array.indexed |> Array.filter(fun (_,p)->p.Kind=0) |> Array.map fst |> Array.groupBy(fun i->bucket net.Places[i].XY) |> dict
        let trace leap a b=
            // Shortest way by rail, no farther afield than the line itself can be.
            let limit=(if leap then 7. else 3.2)*gap a b+20000.
            let dist=Dictionary<int,float>()
            let from=Dictionary<int,Track>()
            let queue=PriorityQueue<int,float>()
            dist[a]<-0.
            queue.Enqueue(a,gap a b)
            let mutable go=true
            while go && queue.Count>0 do
                let mutable n,guess=0,0.
                queue.TryDequeue(&n,&guess) |> ignore
                let d=dist[n]
                if n=b || guess>limit then go<-false
                elif guess<=d+gap n b+1. then
                    for e in net.Links n do
                        if (e.Kind=1 || e.Kind=5 || (e.Kind=2 && e.Meters<900.)) && not(express e) then
                            let o=other e n
                            // Walking between two stations of one name costs as much as a detour.
                            let v=d+(if e.Kind=1 then e.Meters else 400.+3.*e.Meters)
                            match dist.TryGetValue o with
                            | true,w when w<=v->()
                            | _->dist[o]<-v;from[o]<-e;queue.Enqueue(o,v+gap o b)
                    // The route data has holes; a hop over the country bridges them.
                    if leap then
                        let struct(bx,bz)=bucket net.Places[n].XY
                        for o in seq{for i in bx-1..bx+1 do for j in bz-1..bz+1 do match all.TryGetValue(struct(i,j)) with | true,l->yield! l | _->()} do
                            if o<>n then
                                let m=gap n o
                                if m<hop then
                                    let v=d+3.*m+2500.
                                    match dist.TryGetValue o with
                                    | true,w when w<=v->()
                                    | _->dist[o]<-v;from[o]<-{A=n;B=o;Kind=2;Service= -1;Curve=Polyline.Between(net.Places[n].XY,net.Places[o].XY);Meters=m};queue.Enqueue(o,v+gap o b)
            if from.ContainsKey b then
                let mutable n=b
                while n<>a do
                    let e=from[n]
                    if e.Kind=1 && traced.Add e then length<-length+e.Meters
                    n<-other e n
                true
            else false
        for line in diesel.Split([|'|';'\n'|],StringSplitOptions.RemoveEmptyEntries) do
            let stops=line.Trim().Split(' ') |> Array.map stations
            if stops |> Array.forall(fun s->s.Length>0) then
                // Of stations with the same name take the ones next to each other.
                let mutable at=stops[0] |> Array.minBy(fun a->stops[1] |> Array.map(gap a) |> Array.min)
                for s in stops[1..] do
                    let next=s |> Array.minBy(gap at)
                    if not(trace false at next) && not(trace true at next) then missing.Add(line+": "+net.Places[at].Name+"-"+net.Places[next].Name)
                    at<-next
        for i in 0..net.Places.Length-1 do
            if net.Places[i].Kind=0 then
                for e in net.Links i do
                    if e.Kind=1 && e.A=i then
                        let bare=traced.Contains e
                        for k in 1..e.Curve.Length-1 do
                            let p,q=e.Curve[k-1],e.Curve[k]
                            let steps=max 1 (int(max (abs(fst p-fst q)) (abs(snd p-snd q))*2.))
                            for j in 0..steps-1 do
                                let part t=fst p+(fst q-fst p)*t,snd p+(snd q-snd p)*t
                                let a,b=part(float j/float steps),part(float(j+1)/float steps)
                                let key=struct(int(floor((fst a+fst b)*0.5)),int(floor((snd a+snd b)*0.5)))
                                // Positions relative to the tile, to keep their precision.
                                let o=let struct(x,z)=key in float x,float z
                                let v (x,z)=Vector2(float32(x-fst o),float32(z-snd o))*64.f
                                match near.TryGetValue key with
                                | true,l->l.Add(struct(v a,v b,bare))
                                | _->near[key]<-ResizeArray [struct(v a,v b,bare)]
    member _.Missing=missing
    member _.Length=length
    /// Whether the line closest to a point has wires.
    member _.Electric (tx,tz) (p:Vector2)=
        let mutable best=infinityf
        let mutable bare=false
        let mutable ring=1
        while best=infinityf && ring<=12 do
            for dx in -ring..ring do
                for dz in -ring..ring do
                    match near.TryGetValue(struct(tx+dx,tz+dz)) with
                    | true,l->
                        let q=p-Vector2(float32 dx,float32 dz)*64.f
                        for struct(a,b,no) in l do
                            let e=b-a
                            let t=Math.Clamp(Vector2.Dot(q-a,e)/max 1e-6f (e.LengthSquared()),0.f,1.f)
                            let d=Vector2.DistanceSquared(q,a+e*t)
                            if d<best then best<-d;bare<-no
                    | _->()
            ring<-ring*3
        not bare
