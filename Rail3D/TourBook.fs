module Rail3D.TourBook

open System
open System.Collections.Generic
open Rail3D.Transit

let prefIndex (town:Town)=int(town.Code.Substring(0,2))-1
let recommendations (net:Network)=
    [|"白川村";"海士町";"与那国町";"函館市";"奈良市";"白浜町";"出雲市";"松江市";"小笠原村"|]
    |> Array.map(fun name->net.Towns |> Array.findIndex(fun t->t.Name=name) |> net.Anchor)

open System.Text.Json

type LegacyTour={Location:int;Places:int[];Codes:string[];Distance:float;Rides:int[]}
type LegacyPrefs={Music:int;Effects:int;Track:int;Sound:bool;Speed:int}
type Import={Tour:LegacyTour option;Settings:LegacyPrefs option}

// Accept only a manually selected export (single object or localStorage key/value
// bundle). Browser profiles are never read. Validate the entire bundle before use.
let readExport (net:Network) (json:string)=
    use doc=JsonDocument.Parse json
    let root=doc.RootElement
    let prop (name:string) (e:JsonElement)=
        match e.TryGetProperty name with
        | true,p->Some p
        | _->None
    let part key field=
        match prop key root with
        | Some v when v.ValueKind=JsonValueKind.String->Some(JsonSerializer.Deserialize<JsonElement>(v.GetString()))
        | Some v->Some v
        | None when prop field root |> Option.isSome->Some root
        | _->None
    let readTour (obj:JsonElement)=
        let towns=net.Towns |> Array.mapi(fun i city->city.Code,i) |> dict
        let hubs=net.Towns |> Array.mapi(fun i city->city.Hub,i) |> Array.filter(fun (id,_)->id<>"") |> dict
        let local=Dictionary<int,int[]>()
        let stop (id:string)=
            if hubs.ContainsKey id then net.Anchor hubs[id]
            elif id.Length=6 && id[0]='t' then net.Anchor towns[id[1..]]
            elif id.Length>7 && id[0]='s' && id[6]='_' then
                let town=towns[id[1..5]]
                if not(local.ContainsKey town) then local[town]<-net.LegacyStops town
                local[town].[int id[7..]]
            else failwith "旧版の地点番号を確認してください"
        let position=towns[obj.GetProperty("pos").GetString()]
        let here=
            match prop "block" obj with
            | Some v when v.ValueKind=JsonValueKind.String && (prop "detail" obj |> Option.forall _.GetBoolean())->stop(v.GetString())
            | _->net.Anchor position
        if net.Places[here].Town<>position then failwith "現在地の市区町村が一致しません"
        let list=obj.GetProperty("visits").Deserialize<string[]>() |> Array.distinct
        let visited=HashSet<int>(list |> Array.map(fun code->net.Anchor towns[code]))
        match prop "stamps" obj with
        | Some values->for v in values.EnumerateArray() do visited.Add(stop(v.GetString())) |> ignore
        | None->()
        let meters=obj.GetProperty("km").GetDouble()*1000.
        if meters<0. || not(Double.IsFinite meters) then failwith "距離が不正です"
        let counts=Array.zeroCreate mode.Length
        match prop "counts" obj with
        | Some values->
            for i,name in Array.indexed [|"bus";"rail";"walk";"ship";"air"|] do
                match prop name values with
                | Some value->
                    let v=value.GetInt32()
                    if v<0 || v>1000000000 then failwith "乗車回数が不正です"
                    counts[i]<-v
                | _->()
        | _->()
        {Location=here;Places=Array.ofSeq visited;Codes=list;Distance=meters;Rides=counts}
    let readSettings (obj:JsonElement)=
        let volume (name:string)=
            let v=obj.GetProperty(name).GetInt32()
            if v<0 || v>100 then failwith "音量が不正です"
            v
        let tracks=Array.concat [ [|"auto";"mix"|]; [|for n=0 to 8 do yield "bgm"+string n|]; [|"rail";"coast"|] ]
        let choice=Array.findIndex ((=) (obj.GetProperty("track").GetString())) tracks
        let speed=obj.GetProperty("speed").GetInt32()
        if not(Array.contains speed [|1;2;5|]) then failwith "速度が不正です"
        {Music=(if obj.GetProperty("music").GetBoolean() then volume "bgm" else 0)
         Effects=volume "sfx";Track=choice;Sound=obj.GetProperty("sound").GetBoolean();Speed=speed}
    let tour=part "rail-biyori-town-1" "visits" |> Option.map readTour
    let settings=part "rail-biyori-v1-prefs" "track" |> Option.map readSettings
    if tour.IsNone && settings.IsNone then failwith "旧版のひとり旅か設定の JSON を選んでください"
    {Tour=tour;Settings=settings}

// A stopover, including an early alighting, earns a local speciality. Merely
// teleporting or passing through a station never earns a stamp.
type Book(net:Network,codes:string[])=
    let stamped=HashSet<string>()
    let gifts=HashSet<int>()
    let cards=HashSet<int>()
    let targets=recommendations net
    let stamp (city:Town)=
        if stamped.Add city.Code then
            let gift=gifts.Add(prefIndex city)
            let card=cards.Add(zone city)
            let isTarget=targets |> Array.exists(fun n->(net.City n).Code=city.Code)
            [if gift then yield net.Souvenirs[prefIndex city]
             if card then yield regions[zone city]+"の絵はがき"
             if isTarget then yield "お題達成"] |> String.concat "　"
        else ""
    do
        if not(isNull codes) then
            let set=HashSet<string>(codes)
            for town in net.Towns do
                if set.Contains town.Code then stamp town |> ignore
    member _.Stamp i=stamp(net.City i)
    member _.Merge codes=
        let set=Set.ofArray codes
        for town in net.Towns do
            if set.Contains town.Code then stamp town |> ignore
    member _.Visited town=stamped.Contains net.Towns[town].Code
    member _.Codes=stamped |> Seq.sort |> Seq.toArray
    member _.Count=stamped.Count
    member _.Gifts=gifts.Count
    member _.Cards=cards.Count
    member _.HasGift i=gifts.Contains i
    member _.HasCard i=cards.Contains i
    member _.Targets=targets
    member _.Completed=targets |> Array.sumBy(fun n->if stamped.Contains (net.City n).Code then 1 else 0)
    member this.Title=
        if stamped.Count=net.Towns.Length then "全国踏破の旅人"
        elif gifts.Count=47 then "おみやげ名人"
        elif this.Completed=targets.Length then "九景の達人"
        elif cards.Count=9 then "列島縦断の旅人"
        elif gifts.Count>=3 then "旅の案内人"
        else "旅のはじまり"
