"""Build compact per-municipality stop lists from N02, N03, P11 and Geolonia."""
from pathlib import Path
import json,csv,pickle,io,zipfile,collections,math
import shapely as sh
import numpy as np
import networkx as nx
from shapely.geometry import LineString,Point
ROOT=Path(__file__).resolve().parents[1]
rows=json.loads((ROOT/'tourdata.js').read_text(encoding='utf8').split('const townRows=')[1].split('const townLinks=')[0])
districts=pickle.load(open('districts.pickle','rb'))
keys=[r[0] for r in rows]
shapes=[districts[k][1] for k in keys]
tree=sh.STRtree(shapes)
sh.prepare(shapes)
def locate(coords):
    pts=sh.points(coords)
    result=np.full(len(coords),-1,dtype=int)
    # Use prepared boundaries for the many points in each prefecture.
    i,j=tree.query(pts)
    geom=np.asarray(shapes,dtype=object)[j]
    ok=sh.intersects(geom,pts[i])
    result[i[ok]]=j[ok]
    missing=result<0
    if missing.any():result[missing]=tree.nearest(pts[missing])
    return [keys[i] for i in result]

def get_bus():
    stops=collections.defaultdict(list)
    z=zipfile.ZipFile('bus.zip')
    for part in z.namelist():
        buf=zipfile.ZipFile(io.BytesIO(z.read(part)))
        geo=next(k for k in buf.namelist() if k.endswith('.geojson'))
        points=[]
        for line in buf.open(geo):
            if not line.startswith(b'{ "type": "Feature"'):continue
            obj=json.loads(line.rstrip().rstrip(b','))
            name=obj['properties']['P11_001']
            if name:points.append([name,*obj['geometry']['coordinates'][:2]])
        for code,(name,x,y) in zip(locate([r[1:] for r in points]),points):
            stops[code].append((name,x,y))
    return stops
cache=Path('bus-stops.pickle')
if not cache.exists():cache.write_bytes(pickle.dumps(get_bus()))
bus=pickle.loads(cache.read_bytes())
print('bus',sum(map(len,bus.values())),flush=True)

def rail_data():
    z=zipfile.ZipFile('rail.zip')
    def features(name):
        return json.loads(z.read('UTF-8/N02-24_'+name+'.geojson'))['features']
    stations=collections.defaultdict(list)
    points=[]
    for f in features('Station'):
        line=f['geometry']['coordinates']
        p=LineString(line).interpolate(.5,normalized=True)
        points.append((f['properties']['N02_005'],p.x,p.y,line))
    track=nx.Graph()
    for f in features('RailroadSection'):
        line=f['geometry']['coordinates']
        track.add_edge(tuple(line[0]),tuple(line[-1]),weight=LineString(line).length)
    starts={}
    for code,(name,x,y,path) in zip(locate([p[1:3] for p in points]),points):
        same=next((i for i,(n,u,v) in enumerate(stations[code]) if n==name and math.hypot(u-x,v-y)<.006),None)
        if same is None:
            same=len(stations[code])
            stations[code].append((name,x,y))
        for p in [tuple(path[0]),tuple(path[-1])]:
            if p in track:starts[p]=(code,same)
    _,paths=nx.multi_source_dijkstra(track,starts.keys())
    links=collections.defaultdict(set)
    for a,b in track.edges:
        if a not in paths or b not in paths:continue
        code,i=starts[paths[a][0]]
        ck,j=starts[paths[b][0]]
        if code==ck and i!=j:links[code].add((min(i,j),max(i,j)))
    return stations,links
rail,links=rail_data()
areas=collections.defaultdict(list)
for r in csv.reader(open('district.csv',encoding='utf8')):
    if not r[0].isdigit() or not r[-1] or not r[-2]:continue
    key=r[4]
    x,y=float(r[-1]),float(r[-2])
    if key not in districts and key.startswith('2213'):key=locate([(x,y)])[0]
    if key not in districts:continue
    name=r[8]+r[11]
    if name and districts[key][1].distance(Point(x,y))<.004:areas[key].append((name,x,y))
# Approximate hiking destination on Toshima. See MAP.md.
areas['13362'].append(('宮塚山',139.28,34.52))
def encode(v):
    s=''
    while v:
        s='0123456789abcdefghijklmnopqrstuvwxyz'[v%36]+s
        v//=36
    return s or '0'
def pack(points,x0,y0):
    result=[]
    for name,x,y in points:
        name=name.replace('<','＜').replace('>','＞').replace('|','｜')
        v=[round((n-b)*100000) for n,b in ((x,x0),(y,y0))]
        pos=''.join(encode(abs(q)*2+(q<0)).zfill(4) for q in v)
        assert len(pos)==8,(name,x,y,x0,y0)
        result.append(pos+name)
    return '|'.join(result)
data={}
counts=collections.Counter()
for key,pref,city,_,station,x,y,*rest in rows:
    stops=[]
    groups=collections.defaultdict(list)
    for n,u,v in sorted(bus[key]):
        if any(math.hypot(a-u,b-v)<.0009 for a,b in groups[n]):continue
        groups[n].append((u,v));stops.append((n,u,v))
    close=[]
    for n,a,b in areas[key]:
        if max(abs(a-x),abs(b-y))<4:close.append((n,a,b))
        else:print('distant area omitted',city,n)
    parts=[rail[key],stops,sorted(set(close))]
    counts.update({k:len(p) for k,p in zip(('rail','bus','area'),parts)})
    data[key]=[*[pack(p,x,y) for p in parts],sorted(links[key])]
    if sum(map(len,parts))<=3:print('sparse',key,city,parts)
    if city in ['松江市','千代田区','鳥取市','与那国町','浜松市中央区']:print(key,city,list(map(len,parts)))
print(counts)
out=json.dumps(data,ensure_ascii=False,separators=(',',':'))
(ROOT/'streetdata.js').write_text('// Geolonia japanese-addresses, MLIT P11-22, N02-24, N03-2025. CC BY 4.0. See MAP.md.\nconst streetData='+out+'\n',encoding='utf8')
