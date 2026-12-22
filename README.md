# にっぽん！レール日和 3D

ブラウザ2D版を Git タグ `web-2d-archive` にアーカイブし、Windows 3D版 `Rail3D` に一本化しました。

鉄道、バス、船、飛行機、徒歩で日本全国を旅する Windows x64 向けのゲームです。F# と raylib で地図と車両を描画します。東京発の物件すごろくと、町丁目まで行ける全国自由旅行を遊べます。

## 遊び始める

Windows x64 に .NET 11 SDK と Git をインストールし、PowerShell で次を実行します。

```powershell
git clone https://github.com/kmizu/jtravel3d.git
cd jtravel3d
.\Start-Rail3D.cmd
```

1. 初回は起動スクリプトがゲームをビルドします。全国の交通網、写真、3Dモデル、音源はリポジトリに含まれています。配布用スクリプトで作成した Windows 用 ZIP には .NET も入っているので、展開後に `Start-Rail3D.cmd` を開くだけで始められます。
2. 初回は **G** で地理院の全国地図を取得します。建物の高さを詳しくする場合は **P** で PLATEAU も取得できます。通信量は地理院のみ約16.9 GB、両方で約20.0 GBです。中断した場合は同じ場所で再実行できます。
3. タイトルで **3Dすごろく** または **全国自由旅行** を選びます。映像はクリック、Space、Enter でスキップできます。次回は `dist/Rail3D.exe` から直接起動できます。

地図を持っている場合は `maps/japan.pmtiles` と、任意で `maps/PLATEAU_2023_LOD0.pmtiles` を配置します。後から追加するときは PowerShell で `./Get-Maps.ps1 -WithPlateau` を実行します。建物の補足取得を止める場合は環境変数 `RAIL_OFFLINE=1` を設定してください。[地図の出典・通信と精度](MAP.md)

## 最初の一手

**対戦**　1〜3人で、空席はCPUが担当します。まずは1年戦で「カード」から「指定席」を使い、止まれる物件駅を確認してみてください。急行の盤面は93駅。出目の画面で「街なか」や「各駅・バス」に切り替えると、同じ出目で選べる行き先が変わります。

**自由旅行**　松江駅から「松江城へバス旅」→「出発！」で城下町を走れます。「次で降りる」で途中下車し、そこから別のバスや徒歩に乗り継げます。F キーの全国検索は入力中に候補を表示します。全国地図の「旅の手帳」に47都道府県のおみやげと9地方の絵はがきが集まります。

**シアター**　自由旅行の左上から、飛天大仏の試写、第四学群の発進、地下都市の見学、遭遇戦の観戦と迎撃演習、名所めぐりを選べます。対戦での発令には費用や被害が伴います。演出には強い光と揺れがあります。

[操作・保存・対戦ルール](Rail3D/README.md)　[第四学群](Rail3D/FOURTH-FACULTY.md)　[遭遇戦](Rail3D/ENCOUNTER.md)　[実写32枚の出典](PHOTOS.md)

## 開発

Windows x64、.NET 11 SDK、PowerShell 7 を使います。起動スクリプトは実行ファイルがある場合にビルドを省きます。`git pull` 後は次の手順で再ビルドしてください。

```powershell
dotnet publish Rail3D -c Release -p:OutputType=WinExe -o dist
./Start-Rail3D.cmd
```

[制作ツールとデータの再生成](tools/RailTools/README.md)　[移行検査記録](MIGRATION.md)

駅と路線には実在の資料を使っています。物件、収益、兵器や地下施設はフィクションです。列車や名所などのイラストには画像生成を使いました。フォントは [M PLUS Rounded 1c](assets/FONT-LICENSE.txt) と、未収録字の表示用に Windows の日本語フォントを使います。

## 旧版

ブラウザ版の最終ソースと単体HTMLは Git タグ `web-2d-archive` 時点に保存しています。タグのない環境ではコミット `6a23850` も同じ内容です。[既存の2D配布版](https://github.com/kmizu/jtravel3d/releases/download/v0.4.1/tetsudo-biyori.html) は従来版です。旅行記・設定の引き継ぎは[こちら](Rail3D/README.md#記録の引き継ぎ)。