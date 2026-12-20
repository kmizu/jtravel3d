"""Report benchmark results without conflating GPU queries and wall time."""
from pathlib import Path
import re,csv,math,statistics
root=Path(__file__).resolve().parents[1]/'reports'
def read(name):
    with (root/name).open(encoding="utf-8-sig") as f:return list(csv.DictReader(f))
def field(rows,col):return [float(r[col]) for r in rows]
def q(v,f):return sorted(v)[math.ceil(f*len(v))-1]
def avg(v):return statistics.mean(v)
labels=dict(Matsue='松江',Tokyo='東京',Osaka='大阪',OsakaWide='大阪広域',Guardian='飛天大仏')
out=['# レール日和 3D 描画負荷（飛天大仏・PLATEAU対応版）','',
'Ryzen 9 5900X、GeForce RTX 3060、Windows、OpenGL 3.3、.NET 11 Release、raylib 5.5。画面サイズと4倍MSAAを実行時に検査しました。非表示ウィンドウでの測定なので、デスクトップの合成処理やディスプレイへの表示遅延は含みません。','',
'## 60fps設定の実時間測定','',
'1920×1080。音声をゲーム内で消音し、音源の読み出しと演出を動かしました。通常のフレーム制限、地図の非同期生成、移動、カメラ、UIを含みます。各試験の初回は画面遷移や準備を含むため分けました。p99は99%のフレームが収まる時間です。','',
'| コース | 枚数 | 初回 ms | 以降の平均fps | p95 ms | p99 ms | 最大 ms | 25ms超 |','|---|---:|---:|---:|---:|---:|---:|---:|']
data=read('paced.csv')
for name in ['Matsue','OsakaWide','Guardian']:
    rows=[r for r in data if r['scenario']==name]
    first,*v=field(rows,'wall_ms')
    out.append(f'| {labels[name]} | {len(rows)} | {first:.2f} | {1000/avg(v):.2f} | {q(v,.95):.2f} | {q(v,.99):.2f} | {max(v):.2f} | {sum(x>25 for x in v)} |')
load=re.search(r'TEST loading ([\d.]+)ms total, first neighbourhood ([\d.]+)ms',(root/'paced.log').read_text(encoding='utf-8-sig'))
out+=['',f'起動準備は合計{float(load[1])/1000:.2f}秒で、うち最初の地図は{float(load[2]):.1f}msでした。大阪に切り替えた直後の地図が0枚のフレームは{sum(r["scenario"]=="OsakaWide" and int(r["tiles"])==0 for r in data)}枚です。大仏は発進直前に奈良の地図を準備し、日本上空を移動している間に攻撃先の地図を読み込みます。飛行中のタイル数は直前の街の値です。[全フレーム](paced.csv)・[ログ](paced.log)','',
'## 描画上限を外した場合','',
'各1,200フレームで、毎回ゲーム内時間を1/60秒進め、視点も動かします。松江は路線バス、東京〜神田と大阪〜天満は列車で、区間を繰り返し走ります。標準で地図9枚、最大広域で25枚を要求し、読み込み途中も含めます。単位はmsです。','',
'| 解像度 | 場所・CSV | 全体平均 | p95 | p99 | 最大 | GPU平均 | GPU p95 | 16.67ms超 | 地図の最大三角形数 |','|---|---|---:|---:|---:|---:|---:|---:|---:|---:|']
worst=(0,None)
for w in [1280,1920]:
    for name in ['Matsue','Tokyo','Osaka','OsakaWide']:
        file=f'{name}-{w}.csv'
        rows=read(file);assert len(rows)==1200
        v=field(rows,'frame_ms');g=field(rows,'gpuQuery_ms')
        peak=rows[v.index(max(v))]
        if max(v)>worst[0]:worst=max(v),(name,w,peak)
        out.append(f'| {w*9//16}p | [{labels[name]}]({file}) | {avg(v):.2f} | {q(v,.95):.2f} | {q(v,.99):.2f} | {max(v):.2f} | {avg(g):.2f} | {q(g,.95):.2f} | {sum(x>1000/60 for x in v)} | {int(max(field(rows,"triangles"))):,} |')
total,(worstName,width,peak)=worst
log=(root/'benchmark-1920.log').read_text(encoding='utf-8-sig')
tiles=re.findall(r'TEST tile .*? n=(\d+) avg=([\d.]+)',log)
memory=float(re.search(r'TEST peak working set ([\d.]+)',log)[1])
out+=['','全体は移動更新から画面交換処理、glFinish でGPUの完了を確認するまで。GPUは GL_TIME_ELAPSED で地図、車両、経路、UIを測定しています。両者は重なるため合算できません。初回同期生成、予備描画、経路の再設定、スクリーンショット、音声、ログ整形は対象外です。','',
f'{width*9//16}pの{labels[worstName]}で最大の待ちが出ました。{peak["frame"]}枚目は全体{total:.2f}msのうち画面交換後の待ちが{float(peak["finishWait_ms"]):.2f}ms、GPUの描画区間が{float(peak["gpuQuery_ms"]):.2f}msでした。この計測だけでは待ちの原因は特定できません。','',
f'1080pの地図{tiles[0][0]}枚では読み込み・展開が平均{float(tiles[0][1]):.2f}ms、メッシュ生成{float(tiles[1][1]):.2f}ms、GPUへの登録処理{float(tiles[2][1]):.2f}ms。メッシュ生成は別スレッドで行い、通常の描画時には最大2枚ずつ登録します。ピークワーキングセットは約{memory:,.0f}MiBでした。','',
'[720pログ](benchmark-1280.log)・[1080pログ](benchmark-1920.log)・[再測定方法](../Rail3D/README.md)','','映像収録時は30fps固定ステップで画面を取り出しており、動画自体から実際の描画性能は推定できません。別のGPU、4K画面、WASMとの性能比較は未検証です。']
(root/'PERFORMANCE.md').write_text('\n'.join(out)+'\n',encoding='utf-8')
print('\n'.join(out[10:13]))
