# レール日和の地図

盤面と全国マップは、北を上にした同じウェブメルカトル図法で描きます。全国マップで駅名を離して置いた場合は、引き出し線の先の点が駅の位置です。画面の縦横比を変えても、地形と駅の位置関係は変わりません。

## 出典と加工内容

- 国土交通省「[国土数値情報（鉄道データ）令和6年](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N02-2024.html)」全国版 N02-24 を加工して作成。[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。駅を表す線の中点を代表位置として、駅名、経緯度、駅コードを収録しました。32の物件駅と61の色つきの駅があります。
- 宍道湖と中海は国土交通省「[国土数値情報（湖沼データ）平成17年](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-W09-v2_2.html)」W09-05 の湖岸ポリゴンを抽出し、地形画像に加工して重ねました。
- 海岸線と琵琶湖は [Natural Earth](https://www.naturalearthdata.com/) の 1:10m Admin 0 – Countries と Lakes を加工しました。パブリックドメインのデータです。日本の地形に絞り、周辺国や一部の離島を省いています。
- 山地の陰影、標高と海の色には [Mapzen Terrain Tiles](https://registry.opendata.aws/terrain-tiles/) の Terrarium を使用しました。[データ提供者の表記](https://github.com/tilezen/joerd/blob/master/docs/attribution.md)に従います。GMTED2010 and SRTM terrain data courtesy of the U.S. Geological Survey. Global ETOPO1 terrain data U.S. National Oceanic and Atmospheric Administration.
- 広島〜松山の白い破線は、[瀬戸内海汽船の航路](https://setonaikaikisen.co.jp/jet/)を参考に、駅から港への移動も含めて描いた概略です。
- [駅舎写真の出典](PHOTOS.md)は別に掲載しています。富士山などの名所、船や動物はゲーム用のイラストです。

## ゲームの路線

鉄道108区間と航路1区間を選んでいます。鉄道は線路データの近い端点を接続し、駅間の経路を探索して曲線を簡略化しました。新幹線と在来線の乗り継ぎや途中駅を省略し、橋とトンネルは線路として表示します。実際の運行経路やダイヤとは異なります。海岸線の簡略化により海沿いの線路が一部水面に重なる場合があります。

隣り合う駅の間は何キロ離れていても1マスです。同じ出目で同じ駅に着く経路が複数あれば、地図上の線の長さが短い経路を優先します。旧版の駅IDと物件の並び順を維持しています。

## 再生成

通常のプレイや配布版のビルドには取得処理は不要です。地図を作り直す場合だけ、Node.js と sharp、Python と Shapely・SciPy・NetworkX を用意します。以下はプロジェクト直下から実行する PowerShell の例です。作業用データはプロジェクトの外に保存します。

```powershell
$project = (Get-Location).Path
$cache = Join-Path $env:TEMP 'rail-biyori-map'
New-Item -ItemType Directory -Force -Path $cache | Out-Null
Push-Location $cache
$env:PYTHONUTF8 = '1'
Invoke-WebRequest 'https://nlftp.mlit.go.jp/ksj/gml/data/N02/N02-24/N02-24_GML.zip' -OutFile rail.zip
python "$project/tools/railways.py"
Invoke-WebRequest 'https://nlftp.mlit.go.jp/ksj/gml/data/W09/W09-05/W09-05_GML.zip' -OutFile w09.zip
python "$project/tools/sanin-lakes.py"
node "$project/tools/fetch-terrain.cjs"
node "$project/tools/terrain.cjs"
Pop-Location
node test.cjs
node pack.cjs
```

鉄道の出力は `geodata.js`、地形は `assets/japan.webp` と `assets/atlas.webp` です。地形はズーム8の X=215〜233、Y=91〜110 の380タイルを連結し、4864×5120ピクセルを基準にしています。タイルの取得に失敗した場合は fetch-terrain.cjs を再実行すると、既存のファイルを再利用します。

## 市区町村の路線図

- 国土交通省「[国土数値情報（行政区域データ）令和7年](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N03-2025.html)」全国版 N03-20250101 と「[鉄道データ 令和6年](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N02-2024.html)」全国版 N02-24 を加工して作成しました。[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
- Code for Fukui の [localgovjp](https://github.com/code4fukui/localgovjp) から庁舎位置と読みを利用しました。CC0。浜松市は区の再編に合わせて補正しました。
- 行政区域と庁舎のコードを突き合わせ、東京都の特別区と政令指定都市の行政区を含め、47都道府県で1,892地点としました。市とその行政区の重複はありません。境界線は表示用に簡略化し、微小な島や内側の穴は一部省いています。行政区域と庁舎の両方に一致するコードがない区域には独立したマスを置いていません。
- 従来の93駅は駅の位置を保ち、残りは庁舎付近の代表駅、または庁舎や区域内の代表点を配置しました。1,404地点に駅名があり、488地点は地域の停留所です。駅名や線名は資料時点のものです。表示する代表駅の路線名と実際に通る路線が一致するとは限りません。
- 鉄道は近接する駅間の線路をもとに自治体単位へ集約しました。乗り換えや代表地点までの接続は略線です。近接する市区町村のバス、橋の連絡、離島への船・飛行機はゲーム用の仮想区間です。陸路のない県境越えや、実際には直行便がない組合せも含みます。経路は交通手段ごとの重みと地図上の距離で探索します。表示距離は区間の描画線を緯度で補正した概算です。
- 交通網は鉄道1,794、バス2,264、船71、飛行機16の計4,145区間です。対戦の急行へ復帰する際は、この路線図での距離が最短の主要駅に1マスで接続します。

### 旅のデータを再生成する場合

作業用ディレクトリに [行政区域の全国版](https://nlftp.mlit.go.jp/ksj/gml/data/N03/N03-2025/N03-20250101_GML.zip) を `N03.zip`、上記の N02-24 全国版を `rail.zip`、[自治体一覧](https://raw.githubusercontent.com/code4fukui/localgovjp/master/localgovjp-utf8.csv) を `city.csv` として用意します。Python 3、Shapely 2、NetworkX、NumPy が必要です。

この作業ディレクトリで `python "$project/tools/municipal.py"` を実行するとプロジェクトに `tourdata.js` ができます。初回は処理済みの地形と線路を作業用ディレクトリにキャッシュします。元データを変更したときは新しい空の作業ディレクトリを使ってください。キャッシュは自分で生成したものだけを使用してください。プロジェクトで `node tour.test.cjs`、`node pack.cjs` の順に実行します。

## 街なかマップの地点と描画

- [Geolonia 住所データ](https://github.com/geolonia/japanese-addresses) の [全国CSV](https://geolonia.github.io/japanese-addresses/latest.csv) を加工して、町丁目・大字・小字などの代表点を収録しました。緯度経度のない行、行政区域から大きく離れた行、重複などを除き、浜松市は新しい区に割り当てました。遠隔地の南鳥島は収録していません。[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
- 国土交通省「[国土数値情報 バス停留所データ 2022年度](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-P11-2022.html)」の [P11-22 全国版](https://nlftp.mlit.go.jp/ksj/gml/data/P11/P11-22/P11-22_SHP.zip) を加工しました。同名で非常に近い停留所を統合しました。上記の鉄道 N02-24 の駅と行政区域 N03-2025 も加工して使っています。[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
- 利島村は町丁目一覧に該当する地点がないため、[気象庁の利島資料](https://www.jma.go.jp/jma/kishou/shingikai/ccpve/Report/084/kaiho_084_32.pdf#page=10)を参考に宮塚山の概略地点を追加しました。
- 収録地点は鉄道駅9,047、バス停245,708、町丁目など277,187（宮塚山を含む）、代表駅のない地域の中心地488の計532,430地点。広域マップの代表点を含みます。鉄道の隣接関係は線路から抽出しました。地点間の徒歩・バス等の接続は位置関係をもとに合成し、実際の路線・道路とは異なります。建物や樹木は装飾です。地図の範囲は市区町村ごとに区切り、境界を越える移動には広域マップを使います。

再生成には前節の作業用ディレクトリに自分で作成した `districts.pickle` と `rail.zip` を残し、上記の全国CSVを `district.csv`、P11-22 全国版を `bus.zip` として保存します。`python "$project/tools/streets.py"` で `streetdata.js` を書き出します。バス停データを変更した場合は新しい作業用ディレクトリで前節から実行し、古いキャッシュを再利用しないでください。

## Windows 3D版の地図と交通

上記の2D版と別に、3D版はWebメルカトルのズーム16で、カメラの周囲の地図を順次展開します。建物の真下に乗り物が隠れないよう、プレイヤーに近い建物だけ表示上の高さを下げます。

- 国土地理院「[最適化ベクトルタイル](https://github.com/gsi-cyberjapan/optimal_bvmap)」を加工。全国の[PMTiles](https://cyberjapandata.gsi.go.jp/xyz/optimal_bvmap-v1/optimal_bvmap-v1.pmtiles) を `maps/japan.pmtiles` に保存しました。道路中心線、鉄道中心線、河川中心線、水域、行政区域、建築物の外形を利用します。道路幅は幅員区分から、建物の高さは下記の都市モデルがない場所では面積や分類などから推定。屋根色、窓、壁面、影はゲーム用です。
- 国土交通省 Project PLATEAU 3D都市モデルを基にPacific Spatial Solutions株式会社がGeoParquetに変換し、shiwaku氏が作成した [2023年版の建物PMTiles](https://github.com/shiwaku/mlit-plateau-bldg-pmtiles) を加工（[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)）。[全国ファイル](https://shiworks.xsrv.jp/pmtiles-data/plateau/PLATEAU_2023_LOD0.pmtiles) を `maps/PLATEAU_2023_LOD0.pmtiles` に保存。両データの建物が二重に表示されないようタイル単位で選択します。PLATEAUの建物があるタイルはそちらの外形と measured_height または cal_height_m を使い、属性が欠ける場合は階数や面積で補います。未収録エリアは地理院の外形です。部分的に収録されたタイルでは建物が欠ける可能性があります。
- つくば以外の5つの名所は公開位置を手がかりに、Blenderでゲーム用に造形しました。位置の参照先は [松江城](https://ja.wikipedia.org/wiki/松江城)、[大阪城](https://ja.wikipedia.org/wiki/大阪城)、[東大寺](https://ja.wikipedia.org/wiki/東大寺)、[東京タワー](https://ja.wikipedia.org/wiki/東京タワー)、[京都タワー](https://ja.wikipedia.org/wiki/京都タワー) です。樹木、信号、横断歩道、屋上設備等は雰囲気を出すために配置しています。大仏は東大寺の南側から発進します。上空と遠景はブラウザ版と同じ Natural Earth と Mapzen の標高データを加工し、高低差を強調しています。走行区間の地面は平面です。カメラに近い建物の高さは手前で縮めることがあります。
- つくばはPLATEAUの建物外形と地理院の水域・道路の位置を照合し、エキスポセンターとセンター広場周辺の9地物を個別造形で置き換えました。ズーム16のタイル58274/25716の左上から東160m・北202m付近と東325m・南324m付近をそれぞれの原点にしています。距離は地図上の概算です。[つくばエキスポセンターの屋外展示](https://www.expocenter.or.jp/guide/outdoor/) と [つくばセンター広場の沿革](https://www.tsukubacenter.net/about-3)、[施設紹介](https://www.tsukubacenter.net/各施設の紹介) を参照。高さ50mのH-II実物大模型、35m×55mの楕円広場を縮尺の基準にしました。ロケットの位置、建物の細部や色、植栽、噴水、デッキの高さや階段、バスの配置はゲーム用の近似です。7タイルの1,527件は造形の置き換え前の地物数です。市全域の棟数や実測数ではありません。
- 道路が6件以上あって建物がないタイルは、国土地理院「[地理院地図Vectorのベクトルタイル](https://github.com/gsi-cyberjapan/gsimaps-vector-experiment)」の建物で補います。久留米周辺は6枚同梱。ほかは未保存時に `https://cyberjapandata.gsi.go.jp/xyz/experimental_bvmap/16/{x}/{y}.pbf` を取得し、ローカルに保存します。通信先に送る地図のリクエストにはタイル座標を含みます。`RAIL_OFFLINE=1` で追加取得を無効にできます。欠落や通信失敗の場合は手元にある地図だけで続行します。
- 国土交通省「[国土数値情報 バスルート 2022年度](https://nlftp.mlit.go.jp/ksj/gml/datalist/KsjTmplt-N07-2022.html)」[全国版](https://nlftp.mlit.go.jp/ksj/gml/data/N07/N07-22/N07-22_SHP.zip) と上記の P11-22、N02-24 を加工。[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。同一事業者のバス停を近くのルート線に投影しました。分岐点をたどり、両端で共通する系統名がある停留所間に区間を作りました。線の簡略化の許容値はバス0.000013度、鉄道0.00002度です。
- バスは245,532停留所を391,143区間で接続しています。うち363,733区間には中間の形状点があります。停留所座標と線の端点の間の最大距離は約92mです。複数の系統が重なる部分や交差点の接続は推定で、逆方向も選べます。運行方向、最新の改廃、便ごとの停車順、時刻表は未反映です。道路とルートの資料の違いでずれる箇所もあります。
- 鉄道は N02-24 の路線形状を基に9,462組の駅を接続しました。徒歩、船、飛行機や、離れた地域をつなぐ「連絡」はゲーム用の簡略線です。全移動手段で532,436地点を往来できます。実際の乗換案内には使えません。
- [各県の確認地点と地物数](reports/prefectures.csv) と [連結性・移動・対戦の検査記録](reports/verification.txt) を収録しています。各都道府県内で収録地点数が一番多い市区町村の代表点を選び、道路と建物を検査しました。全タイルの目視検査はしていません。
