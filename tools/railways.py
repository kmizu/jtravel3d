import json,zipfile,math,collections
from shapely.geometry import LineString
z=zipfile.ZipFile('rail.zip')
def load(name):
 return json.loads(z.read('UTF-8/N02-24_'+name+'.geojson'))['features']
names=dict(zip('c1 c2 c3 c4 c5 c6 c7 c8 c9 c10 c11 c12 c13 c14 c15 c16 w1 w2 w3 w4 w5 w6 w7 w8 w9 w10 w11 w12 w13 w14 w15 n1 n2 n3 n4 n5 n6 n7 n8 n9 n10 n11 n12 n13'.split(),'敦賀 福井 富山 糸魚川 長野 高崎 宇都宮 郡山 小田原 浜松 岐阜 米原 豊橋 松本 中津川 三ノ宮 武雄温泉 鳥栖 小倉 新山口 三原 福山 姫路 日田 大分 延岡 宮崎 伊予西条 高松 八代 川内 福島 一ノ関 八戸 木古内 秋田 山形 長万部 東室蘭 滝川 北見 釧路 追分 倶知安'.split()))
for city in '京都 金沢 東京 静岡 名古屋 大阪 長崎 博多 広島 岡山 熊本 松山 鹿児島 仙台 盛岡 青森 函館 札幌 旭川 帯広'.split():names[city]=city
sanin='福知山 豊岡 鳥取 倉吉 米子 松江 出雲市 大田市 浜田 益田 津和野 新見 佐用 智頭 東萩 長門市'
names.update({n:n for n in sanin.split()})
kii='和歌山 御坊 白浜 串本 新宮 尾鷲 松阪 津 四日市 伊勢市 奈良 橋本 伊賀上野'
names.update({n:n for n in kii.split()})
edges=[
 '東京 c9 静岡 c10 c13 名古屋 c11 c12 京都 大阪 c16 w7 岡山 w6 w5 広島 w4 w3 博多 w2 w1 長崎',
 '東京 c6 c5 c4 c3 金沢 c2 c1 京都','c1 c12','c5 c14 c15 名古屋',
 'w2 熊本 w14 w15 鹿児島 w11 w10 w9 w3','w2 w8 w9','岡山 w13 w12 松山 広島',
 '東京 c7 c8 n1 仙台 n2 盛岡 n3 青森 n4 函館 n7 n8 札幌 n9 旭川 n10 n11 帯広 n12 札幌',
 'n1 n6 n5 青森','n7 n13 札幌','盛岡 n5',
 '京都 福知山 豊岡 鳥取 倉吉 米子 松江 出雲市 大田市 浜田 益田 東萩 長門市 w3',
 '益田 津和野 w4','岡山 新見 米子','w7 佐用 智頭 鳥取',
 '大阪 和歌山 御坊 白浜 串本 新宮 尾鷲 松阪 津 四日市 名古屋','松阪 伊勢市',
 '大阪 奈良 伊賀上野 四日市','和歌山 橋本 奈良'
]
def props(f):
 p=f['properties']
 return p['N02_003'],p['N02_004']
stations=collections.defaultdict(list)
for f in load('Station'):
 p=f['properties']
 if p['N02_005'] in names.values() and '旅客鉄道' in p['N02_004']:
  xy=LineString(f['geometry']['coordinates']).interpolate(.5,normalized=True)
  stations[p['N02_005']].append((p['N02_003'],round(xy.x,6),round(xy.y,6),p['N02_005c']))
import networkx as nx
from scipy.spatial import cKDTree
places={}
for k,n in names.items():
 # Pin ambiguous station names to the selected N02-24 station code.
 codes={'c8':'001506','n1':'001373','n12':'000341','大阪':'007068','w13':'008163','w15':'009986','鳥取':'004542','米子':'004759','福知山':'005124','益田':'007236','新見':'006070','橋本':'008234','新宮':'008874','松阪':'007664','奈良':'007210','和歌山':'008365'}
 line,x,y,code=next(row for row in stations[n] if k not in codes or row[3]==codes[k])
 places[k]=[n,x,y,code]
def km(a,b):
 return 111*math.hypot((b[0]-a[0])*.805,b[1]-a[1])
G=nx.Graph()
for f in load("RailroadSection"):
 name,owner=props(f)
 if not any(k in owner for k in ['旅客鉄道','道南いさりび','肥薩おれんじ','青い森','いわて銀河','智頭急行']):continue
 p=f['geometry']['coordinates']
 a,b=tuple(p[0]),tuple(p[-1])
 length=sum(km(i,j) for i,j in zip(p,p[1:]))
 if a!=b:G.add_edge(a,b,points=p,name=name,weight=length*(.94 if '新幹線' in name else 1))
points=list(G)
tree=cKDTree(points)
for i,j in tree.query_pairs(.0036):
 a,b=points[i],points[j]
 if not G.has_edge(a,b):G.add_edge(a,b,points=[a,b],name='',weight=km(a,b)+.3)
for _,x,y,_ in places.values():
 a=(x,y)
 for j in tree.query_ball_point(a,.004):
  b=points[j]
  if a!=b and not G.has_edge(a,b):G.add_edge(a,b,points=[a,b],name='',weight=km(a,b))
links={}
for chain in edges:
 ids=chain.split()
 for a,b in zip(ids,ids[1:]):
  start=tuple(places[a][1:3]);end=tuple(places[b][1:3])
  label=names[a]+'-'+names[b]
  if a=='松山':
   links[a+':'+b]=[[132.70,33.857],[132.67,33.98],[132.484,34.228],[132.456,34.351]]
   continue
  # Stay on the coast from Nagatoshi instead of shortcutting via the Mine Line.
  def weight(u,v,edge):
   if a=='長門市' and edge['name']=='美祢線':return edge['weight']*100
   return edge['weight']
  try: path=nx.shortest_path(G,start,end,weight=weight)
  except Exception as e: print('FAIL',label,e);continue
  geom=[start];parts=set()
  for u,v in zip(path,path[1:]):
   edge=G[u][v];parts.add(edge['name']);coords=edge['points']
   geom.extend((coords if tuple(coords[0])==u else coords[::-1])[1:])
  print(label,round(LineString(geom).length*100),'/'.join(sorted(parts)))
  links[a+':'+b]=[list(map(lambda t:round(t,5),q)) for q in list(LineString(geom).simplify(.007).coords)[1:-1]]
from pathlib import Path
assert len(links)==sum(len(e.split())-1 for e in edges)
# Derived from MLIT N02-24 (CC BY 4.0). Preserve hand-authored game data.
root=Path(__file__).resolve().parents[1]
geo_path=root/'maps'/'board-geo.json'
board_path=root/'maps'/'board.json'
geo=json.loads(geo_path.read_text(encoding='utf8'))
board=json.loads(board_path.read_text(encoding='utf8'))
if {node['Id'] for node in board}!=set(places):
 raise ValueError('Station IDs do not match board.json')
geo['Segments']=[dict(Key=key,Pts=pts,Ferry=key=='松山:広島') for key,pts in links.items()]
neighbors=collections.defaultdict(list)
for key in links:
 a,b=key.split(':')
 neighbors[a].append(b)
 neighbors[b].append(a)
for node in board:
 key=node['Id']
 node['Name'],node['Lon'],node['Lat'],node['Code']=places[key]
 # The display order of destinations is part of the game.
 node['Links']=[v for v in node['Links'] if v in neighbors[key]]+[v for v in neighbors[key] if v not in node['Links']]
for path,values in [(root/'tools'/'data'/'locations.json',places),(geo_path,geo),(board_path,board)]:
 path.write_text(json.dumps(values,ensure_ascii=False,separators=(',',':')),encoding='utf8')
