"""Build the standalone regional travel dataset from N03-2025 and N02-24."""
from pathlib import Path
import csv,json,zipfile,collections,pickle,math
import numpy as np
import shapely as sh
from shapely.geometry import Point,LineString,shape
import networkx as nx
ROOT=Path(__file__).resolve().parents[1]
def read_districts():
    rows=collections.defaultdict(list)
    names={}
    with zipfile.ZipFile('N03.zip') as z:
        for line in z.open('N03-20250101.geojson'):
            if not line.startswith(b'{ "type": "Feature"'):continue
            obj=json.loads(line.rstrip().rstrip(b','))
            props=obj['properties']
            key=props['N03_007']
            if not key:continue
            name=props['N03_004'] or ''
            names[key]=[props['N03_001'],name+(props['N03_005'] or '')]
            poly=shape(obj['geometry'])
            if poly.area>0.0000002:rows[key].append(poly)
    districts={}
    for key,parts in rows.items():
        geom=sh.union_all([sh.make_valid(g) if not g.is_valid else g for g in parts])
        districts[key]=(names[key],geom.simplify(.00034))
    return districts
cache=Path('districts.pickle')
if not cache.exists():
    raw=read_districts()
    cache.write_bytes(pickle.dumps(raw))
else:raw=pickle.loads(cache.read_bytes())
halls={r['cid'].zfill(5):r for r in csv.DictReader(open('city.csv',encoding='utf-8-sig'))}
# Ward merger in Hamamatsu. The seats are the former Naka, Hamakita and Tenryu ward offices.
for key,old in zip(['22138','22139','22140'],['22131','22136','22137']):
    halls[key]=dict(halls[old])
    halls[key]['citykana']='はままつし '+{'22138':'ちゅうおうく','22139':'はまなく','22140':'てんりゅうく'}[key]
keys=sorted(raw.keys()&halls.keys())
assert len(keys)==1892
polys=[raw[k][1] for k in keys]
tree=sh.STRtree(polys)
def locate(x,y):
    point=Point(x,y)
    hit=tree.query(point,predicate='within')
    if len(hit):return int(hit[0])
    return int(tree.nearest(point))
def distance(p,q):
    return math.hypot((p[0]-q[0])*91,(p[1]-q[1])*111)
def title(i):return raw[keys[i]][0][1]
def point(i):
    row=halls[keys[i]]
    x,y=float(row['lng']),float(row['lat'])
    geom=polys[i]
    if not geom.buffer(.0001).contains(Point(x,y)):
        main=max(sh.get_parts(geom),key=lambda a:a.area)
        p=main.representative_point()
        return p.x,p.y
    return x,y
centers=[point(i) for i in range(len(keys))]
def buildRail():
    z=zipfile.ZipFile('rail.zip')
    def records(name):
        return json.loads(z.read('UTF-8/N02-24_'+name+'.geojson'))['features']
    tracks=nx.Graph()
    for f in records("RailroadSection"):
        path=f['geometry']['coordinates']
        a,b=tuple(path[0]),tuple(path[-1])
        if a!=b:
            tracks.add_edge(a,b,length=LineString(path).length,curve=path)
    stations=collections.defaultdict(list)
    sources={}
    for f in records("Station"):
        path=f['geometry']['coordinates']
        xy=LineString(path).interpolate(.5,normalized=True)
        prop=f['properties']
        i=locate(xy.x,xy.y)
        stations[i].append([prop['N02_005'],xy.x,xy.y,prop['N02_003']])
        for p in [tuple(path[0]),tuple(path[-1])]:
            if p in tracks:sources[p]=i
    # Follow the source rail geometry to the boundary between neighboring station catchments.
    _,paths=nx.multi_source_dijkstra(tracks,sources.keys(),weight='length')
    direct={}
    for a,b in tracks.edges:
        if a not in paths or b not in paths:continue
        start,end=paths[a][0],paths[b][0]
        i,j=sources[start],sources[end]
        if i==j:continue
        trip=paths[a]+paths[b][::-1]
        if i>j:i,j=j,i;trip.reverse()
        length=sum(tracks[u][v]['length'] for u,v in zip(trip,trip[1:]))
        if (i,j) in direct and direct[i,j][0]<=length:continue
        points=[trip[0]]
        for u,v in zip(trip,trip[1:]):
            curve=tracks[u][v]['curve']
            points.extend((curve if tuple(curve[0])==u else curve[::-1])[1:])
        direct[i,j]=length,list(LineString(points).simplify(.0012).coords)
    return stations,direct
railcache=Path('transit.pickle')
if not railcache.exists():railcache.write_bytes(pickle.dumps(buildRail()))
stations,direct=pickle.loads(railcache.read_bytes())
source=ROOT/'tools'/'data'
base=json.loads((source/'locations.json').read_text(encoding='utf8'))
hubs={}
for id,(name,x,y,_) in base.items():
    i=locate(x,y)
    if i in hubs:print('duplicate',hubs[i],id)
    hubs[i]=id
assert len(hubs)==93
def anchor(i):
    if i in hubs:
        name,x,y,_=base[hubs[i]]
        return name,x,y
    if not stations[i]:return '',*centers[i]
    def score(row):
        n,x,y,l=row
        return distance((x,y),centers[i])-(2 if title(i).endswith(n+'市') else 0)
    return min(stations[i],key=score)[:3]
places=[anchor(i) for i in range(len(keys))]
graph=nx.Graph()
graph.add_nodes_from(range(len(keys)))
def add(i,j,mode,via=None):
    if i!=j:
        graph.add_edge(i,j,mode=mode,via=via or [])
for (i,j),(_,points) in direct.items():
    a,b=places[i][1:],places[j][1:]
    if distance(a,b)>90 or distance(a,points[0])+distance(b,points[-1])>distance(a,b)*1.2+2:continue
    add(i,j,'rail',list(LineString([a]+points+[b]).simplify(.002).coords)[1:-1])
near=collections.defaultdict(list)
for i,j in tree.query(polys,predicate='dwithin',distance=.0007).T.tolist():
    if i>=j:continue
    d=distance(places[i][1:],places[j][1:])
    near[i].append((d,j));near[j].append((d,i))
for i in graph:
    for d,j in sorted(near[i])[:4]:
        if graph.has_edge(i,j) or d>58: continue
        if d>32 and graph.degree(i)>=3:continue
        add(i,j,'bus')

def routes(mode,chains):
    for line in chains.strip().splitlines():
        stops=[keys.index(key) for key in line.split()]
        for i,j in zip(stops,stops[1:]):
            if not graph.has_edge(i,j):add(i,j,mode)
routes('bus',"""
28108 28226 28205 28224 36202
43213 43212
35212 35305
46206 46404
34205 38202
35201 40101
""")
routes('ship',"""
01214 01519 01517 01214
01361 01367 01371
02201 01202
13103 13361 13362 13363 13364 22219
22205 13361
13103 13381 13382 13401 13402
13103 13421
15103 15224
15212 15586
31204 32527 32526 32525 32528 32201
34103 34215 34202
34203 34431
34205 38356 38202
37201 37322 37324 33103
34103 38201
38204 44206
23231 24211
30201 36201
40132 42210 42209
41202 42210
42202 42383 42411 42211 42201
44214 44322
46201 46303
46201 46304 46222
46201 46213 46505 46201
46201 46222 46530 46533 46535 47209
46222 46529
47308 47315
47306 47359
47306 47360
47201 47353 47354 47201
47201 47355
47201 47356 47361 47201
47201 47357 47358 47201
47214 47375
47207 47381
47207 47382
""")
routes('air',"""
47201 47207
47201 47214
47207 47214
47201 13111
47201 40132
13111 01224
13111 40132
13111 13401
13111 27213
27213 47201
40132 01224
13111 46201
13111 34204
13111 37201
27213 01224
27213 40132
""")
print('nodes with stations',sum(bool(r[0]) for r in places),'links',collections.Counter(e['mode'] for a,b,e in graph.edges(data=True)))
for group in sorted(nx.connected_components(graph),key=len,reverse=True)[1:]:
    print(len(group),' '.join(keys[i]+title(i) for i in sorted(group)[:4]))
assert nx.is_connected(graph)


def compact(pairs):
    return [round(v,4) for pair in pairs for v in pair]
def contours(i):
    parts=[poly for poly in sh.get_parts(polys[i]) if poly.geom_type=='Polygon']
    out=[]
    for poly in sorted(parts,key=lambda p:-p.area):
        if out and poly.area<.000065:break
        out.append(compact(list(poly.simplify(.0015).exterior.coords)[:-1]))
    assert out
    return out
rows=[]
for i,k in enumerate(keys):
    station,x,y=places[i]
    lines=list(dict.fromkeys(line for name,_,_,line in stations[i] if name==station))
    rows.append([k,*raw[k][0],halls[k]['citykana'].replace(' ',''),station,round(x,5),round(y,5),hubs.get(i,''),'・'.join(lines[:2]),contours(i)])
links=[]
for i,j,edge in graph.edges(data=True):
    path=edge['via']
    if path and i>j:path=path[::-1]
    links.append([i,j,edge['mode'],compact(path)])
# N03-2025, N02-24 (MLIT, CC BY 4.0), localgovjp (CC0). See MAP.md.
columns='Code Pref Name Kana Station Lon Lat Hub Line'.split()
meta=[]
for row in rows:
    pref=int(row[0][:2])
    region=next(i for i,last in enumerate((1,7,14,23,30,35,39,46,47)) if pref<=last)
    meta.append(dict(zip(columns,row[:9]),Region=region))
for path,values in [(source/'townRows.json',rows),(source/'townLinks.json',links),(ROOT/'maps'/'towns-meta.json',meta)]:
    path.write_text(json.dumps(values,separators=(',',':'),ensure_ascii=False),encoding='utf8')
print('km extremes',sorted([(round(distance(places[i][1:],places[j][1:])),title(i),title(j)) for i,j,e in graph.edges(data=True) if e['mode']=='bus'])[-6:])
print('prefectures',len(set(r[1] for r in rows)), 'shortest',min((distance(a[5:7],b[5:7]),a[2],b[2]) for i,a in enumerate(rows) for b in rows[:i]))

