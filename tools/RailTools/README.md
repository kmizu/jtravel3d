# レール日和 3D の制作ツール

リポジトリ直下で .NET 11 SDK と PowerShell 7 を使います。ゲーム本体からは独立したプロジェクトです。画像処理用の Svg.Skia と SkiaSharp、モデル用の ZstdSharp はこのツール内で使います。

```powershell
./tools/RailTools/Test.ps1
dotnet run --project tools/RailTools -c Release --no-build -- board-check
```

`--root` は入力リポジトリ、`--out` は生成先ルートを指定します。省略するとソースのリポジトリに出力し、**既存の同名ファイルを更新します**。次の例では作業用ディレクトリに出力します。

```powershell
$out = Join-Path $env:TEMP 'RailTools-preview'
$tool = 'tools/RailTools/bin/Release/net11.0/RailTools.dll'
dotnet $tool icons --out $out
dotnet $tool sounds --out $out
dotnet $tool model-sanitize --dry-run
dotnet $tool model-sanitize --out $out
```

* `board-check` は `maps/` の盤面、区間、駅写真と出典、物件、自治体、土産の整合性を検査します。駅数・区間数・物件数を変更した場合は、ゲーム側の検査と一緒に期待値を更新します。
* `icons` は `assets/chikurei.svg` と小サイズ専用図案から PNG 5枚と9解像度の `favicon.ico` を作ります。
* `sounds` は `maps/` に効果音9種、出目演出用8音、OP「opening」8.948秒、ED「ending」16.5秒を作ります。24 kHz・モノラル・16 bit PCM です。既存の対決曲や通常BGMは触りません。
* `model-sanitize` には手元の `maps/*.blend` 原本が必要です。Zstd 展開後に利用者ディレクトリを相対パスへ置換し、ブロックの長さと再圧縮後の往復を検査して `models/` に保存します。

## 全国地形

`--data` は Terrarium キャッシュの保存場所で、既定はカレントディレクトリです。国土数値情報の湖沼データ W09-05 を `w09.zip` としてキャッシュに置いてください。[地図データの出典](../../MAP.md)も参照してください。

```powershell
$cache = Join-Path $env:TEMP 'RailTools-terrain'
dotnet $tool fetch --data $cache
$script = Resolve-Path tools/sanin-lakes.py
Push-Location $cache
try { python $script } finally { Pop-Location }
dotnet $tool compile --data $cache --out $out
dotnet $tool islands --data $cache --out $out
dotnet $tool fourth-height --out $out
```

`fetch` は Natural Earth の国境・湖沼と標高タイル380枚を取得します。キャッシュを再利用し、既存の raw が不足する場合だけ PNG を展開します。`compile` は本州などの輪郭と琵琶湖・山陰の湖沼を投影し、海岸のぼかし、標高別の色、起伏の陰影を焼き込みます。`islands` と `fourth-height` は `--out/maps/` の入力を優先し、なければリポジトリの `maps/` を使います。飛行用 PNG のアルファは標高14 m刻みです。透明画素のRGBも水陸判定に必要です。

移行時の検査では、既存の `islands.png` から `fourth-height.bin` をバイト単位で再現しました。新たに地形全体を描画した場合は標高の全24,903,680画素が一致し、水陸判定に使う色の差で `fourth-height.bin` の6,225,920地点中3,592地点が変わりました。

## 全国交通網

[原資料](../../MAP.md)を置いたディレクトリから各 Python スクリプトを実行します。出力先はスクリプトのあるリポジトリです。再生成の比較には作業用コピーを使ってください。検査に使用した環境は Python 3.12、NumPy 2.5.5、SciPy 1.18.1、Shapely 2.2.0、NetworkX 3.7 です。

| 順序 | スクリプト | 入力 | 出力 |
| --- | --- | --- | --- |
| 1 | railways.py | rail.zip と既存の盤面・地域設定 | tools/data/locations.json、maps/board.json、maps/board-geo.json |
| 2 | municipal.py | locations.json、N03.zip、rail.zip、city.csv | tools/data/townRows.json、townLinks.json、maps/towns-meta.json、地区キャッシュ |
| 3 | streets.py | townRows.json、地区キャッシュ、district.csv、bus.zip、rail.zip | tools/data/streetData.json |
| 4 | native_routes.py | townRows.json、streetData.json、bus.zip、routes.zip | maps/places.bin、routes.bin、lines.bin |
| 5 | native_links.py | townRows.json、townLinks.json、streetData.json、rail.zip、routes.bin | maps/links.bin |

正本JSONを使う交通網だけの再生成は手順4から始められます。移行検査では全5本を実行し、出力したJSONの内容と4本のバイナリのSHA-256が元データと一致しました。

## 土地利用レイヤの標本調査

`maps/japan.pmtiles` を配置して `dotnet fsi tools/RailTools/LandUse.fsx` を実行します。ゲームと同じ `Atlas.fs` で、自治体ごとの代表地点を含むズーム16のタイルを重複除外して調べます。収録率は対象タイルのうち `LndUse` 地物が1件以上あるタイルの割合です。

使用中の地理院 `optimal_bvmap-v1` では収録レイヤ一覧24種に `LndUse` はなく、代表地点の全1,892タイルにデータがありました。地域別標本数は北海道188、東北231、関東355、中部342、近畿274、中国117、四国95、九州249、沖縄41。いずれも収録率は0%でした。全国の全タイルを数えた値ではありません。標本の `BldA` は826,445件、`RdCL` は238,213件、`RailCL` は8,292件です。

## Windows 配布パッケージ

```powershell
./tools/Package-Windows.ps1 -OutputPath "$out/rail3d-win-x64.zip"
```

一時フォルダに Windows x64 自己完結型ビルドを作り、ゲームデータ、起動スクリプト、地図取得スクリプト、説明書、ライセンスを同梱します。全国地図本体、個人の詳細タイルキャッシュ、制作モデルの原本、検査レポート、旧WebPは除外します。既存の同名ZIPを置換する場合だけ `-Force` を指定します。版管理されている久留米の補足6タイルは含みます。外部には送信しません。