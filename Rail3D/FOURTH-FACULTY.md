# 第四学群起動カード

[発進から開通までの37秒](https://github.com/kmizu/jtravel3d/releases/download/v0.4.0/Fourth.mp4)　[格納庫](../reports/FourthStage.png)　[筑嶺四号](../reports/Chikurei.png)

着想は [筑波大学新聞第343号、2018年7月17日、3面](https://www.tsukuba.ac.jp/about/public-newspaper/343.pdf#page=3) に載った「第四学群」の都市伝説。地下施設、機体、運休、工事、電力、取引の設定はフィクションです。

## ひとり旅

全国自由旅行の「シアター」→「第四学群の試写」で東京〜京都の工事を上映します。対戦やひとり旅の路線は変わりません。普段のつくばセンター広場のモデルを、街路に合わせた面で二つに分けています。地上が開いた場所から地下278mに格納庫を置き、拘束具、ケーブル、昇降機、巻き鍵と手足を個別に動かします。街全体の建物を移転させる演出ではなく、可動範囲は広場と隣接する建物・デッキです。

「地下都市見学」では次の8視点を切り替えられます。スペースまたは「次の視点」で進み、右ドラッグで回転、ホイールで拡大縮小、F4で表示切替、Escで元の画面に戻ります。

[格納庫](../reports/Facility0.png) ／ [頭部](../reports/Facility1.png) ／ [拘束装置](../reports/Facility2.png) ／ [昇降路](../reports/Facility3.png) ／ [地下鉄高架線](../reports/Facility4.png) ／ [研究棟と居住区](../reports/Facility5.png) ／ [地下鉄に並走](../reports/Facility6.png) ／ [巻き鍵](../reports/Facility7.png)

## 対戦

1. サイコロを振る前に [手札](../reports/FourthCard.png) で「第四学群起動」を選択。各社1回。赤信号の手番は使えません。工費は1,200万円に既存の最短経路1マスにつき150万円を加え、上限3,000万円です。
2. 現在のマスから2マス以上離れた物件駅を選択。現在の目的地は選べません。[発令画面](../reports/FourthConfirm.png) に短縮前のマス数を表示します。
3. 発令と同時に費用、両端、発注者、年月、元のマス数を対戦セーブに記録します。スキップしても効果は残ります。つくばエクスプレスの連続する駅名に対応した19区間を当月だけ経路探索から外し、翌月に復旧します。ひとり旅に戻ると対戦の路線変更と運休は解除されます。
4. 新線は対戦終了まで全員が両方向に1マスで使えます。他社から建設会社へ1区間当たり500万円の通行料が入ります。CPUの目的地までの距離も更新します。同じ手番で「指定席」の1を使えば、最初から [新線で移動](../reports/NewExpress.png) できます。
5. 「工事台帳・調達」から [工事費と短縮距離](../reports/Works.png)、[地下の調達](../reports/Orders.png) を確認できます。月別に研究棟の稼働数と発進件数から運行本数と電力を計算します。発注額は月末の東京駅「人形焼店」の所有者に現金で支払います。未所有なら受取人なし、被災で営業停止なら発注ゼロ。カード未使用の対戦でも動きます。過去の月から見学するとその月の本数に応じて地下鉄の通過頻度が変わります。旧セーブの過去分は遡及しません。

工事と乗車には、両端を結ぶ直線上で [地図の標高](../MAP.md) を抽出して距離を圧縮した専用の3D地形を使います。切通しや橋は同じ区間のデータから再構築します。全国の地図ファイルは書き換えません。市街地には駅付近の新線の出入り口を表示します。実際の用地や勾配、工期は考慮していません。

## 制作資料と再生成

- [機体](../models/Chikurei.blend) はボイラー胴、駅長帽、前照灯、圧力計、リベット、蒸気笛、ゼンマイと鉄拳の構成。[地下施設](../models/UnderTsukuba.blend) はゲーム用部材の原点配置。[格納庫と機体の組立版](../models/FourthStage.blend) には巻き上げ、拘束解除、昇降の確認用キーフレームがあります。ゲームのカメラ、蒸気、地上の描画は [Fourth.fs](Fourth.fs) と [View.fs](View.fs) が担当します。
- Blenderで `-b -P tools/fourth.py`、`-b -P tools/fourth.py -- base`、`-b -P tools/fourth_stage.py` の順で再生成します。`dotnet run --project tools/RailTools -c Release -- fourth-height` で工事用標高を作ります。
- 専用曲「青い街の発進令」は150 BPMのオリジナル曲です。[曲](../reports/Chikurei.mp3) ／ [MIDI](../reports/Chikurei.mid) ／ [構内放送と効果音入り](../reports/Fourth-mix.mp3)。WindowsのMicrosoft Haruka Desktopを使う `tools/fourth-pa.ps1`、次に `python tools/fourth_music.py GeneralUser.sf2` で生成します。必要パッケージは大仏の専用曲と同じです。
- [検査](../reports/verification.txt) は経路、対戦、JSON復元を検証します。`--fourth --1080` で地下見学から手札、建設、乗車、到着まで画面操作を検査します。`--record` を追加すると固定30fpsで収録し、同じ37秒のゲーム音源をFFmpegで合成します。`--paced` の場合はゲームの実時間で測ります。[最終版と初回の実測](../reports/FOURTH-PERFORMANCE.md) を掲載しました。

## 飛天大仏との遭遇戦

[迎撃条件・操作・記録](ENCOUNTER.md)を参照してください。第四学群起動カードは新線建設と迎撃のどちらか一度に使えます。