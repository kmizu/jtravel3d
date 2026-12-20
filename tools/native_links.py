"""Rail alignment, foot connections and cross-region transfers for the native map."""
import math,struct,json
from collections import defaultdict
from pathlib import Path
import networkx as nx
import numpy as np
import zipfile
from shapely.geometry import LineString
from scipy.spatial import cKDTree
from scipy.cluster.hierarchy import DisjointSet
root=Path(__file__).resolve().parents[1]
out=root/'maps'
town_data=(root/'tourdata.js').read_text(encoding='utf8')
cities=json.loads(town_data.split('const townRows=')[1].split('const townLinks=')[0])
links=json.loads(town_data.split('const townLinks=')[1])
raw=json.loads((root/'streetdata.js').read_text(encoding='utf8').split('const streetData=')[1])
def unpack(x):
    v=int(x,36)
    return (v//2)*(-1 if v%2 else 1)/100000
points=[];anchors=[];rail=defaultdict(list);buses=[]
for i,(code,pref,city,kana,station,x,y,*_) in enumerate(cities):
    chosen=None
    for kind,group in enumerate(raw[code][:3]):
        if not group:continue
        for p in group.split('|'):
            a=x+unpack(p[:4]);b=y+unpack(p[4:8])
            idx=len(points)
            if kind==0:
                rail[p[8:]].append(idx)
                if chosen is None or math.hypot(a-x,b-y)<math.hypot(points[chosen][0]-x,points[chosen][1]-y):chosen=idx
            if kind==1:buses.append(idx)
            points.append((a,b))
    if not station:
        chosen=len(points)
        points.append((x,y))
    assert chosen is not None
    anchors.append(chosen)
components=DisjointSet(range(len(points)))
def edge(f,a,b,mode,pts=()):
    if a==b:return
    components.merge(a,b)
    f.write(struct.pack('<iiBH',a,b,mode,len(pts)))
    for u,v in pts:f.write(struct.pack('<ii',round(u*1e6),round(v*1e6)))
with (out/'routes.bin').open('rb') as f:
    while head:=f.read(14):
        a,b,_,n=struct.unpack('<iiiH',head);f.seek(n*8,1)
        components.merge(a,b)
z=zipfile.ZipFile('rail.zip')
def features(name):
    return json.loads(z.read('UTF-8/N02-24_'+name+'.geojson'))['features']
track=nx.Graph()
for f in features('RailroadSection'):
    path=f['geometry']['coordinates']
    track.add_edge(tuple(path[0]),tuple(path[-1]),weight=LineString(path).length,path=path)
starts={}
for f in features('Station'):
    line=f['geometry']['coordinates']
    p=LineString(line).interpolate(.5,normalized=True)
    options=rail[f['properties']['N02_005']]
    if not options:continue
    pid=min(options,key=lambda i:math.hypot(points[i][0]-p.x,points[i][1]-p.y))
    for a in [tuple(line[0]),tuple(line[-1])]:
        if a in track:starts[a]=pid
_,paths=nx.multi_source_dijkstra(track,starts.keys())
best={}
for a,b in track.edges:
    if a not in paths or b not in paths:continue
    u,v=starts[paths[a][0]],starts[paths[b][0]]
    if u==v:continue
    via=paths[a]+paths[b][::-1]
    if u>v:u,v=v,u;via.reverse()
    xy=[points[u],via[0]]
    for s,t in zip(via,via[1:]):
        route=track[s][t]['path']
        xy.extend((route if tuple(route[0])==s else route[::-1])[1:])
    xy.append(points[v])
    curve=LineString(xy).simplify(.00002)
    if (u,v) not in best or curve.length<best[u,v].length:best[u,v]=curve
with (out/'links.bin').open('wb') as f:
    f.write(np.asarray(anchors,dtype='<i4').tobytes())
    for (a,b),curve in best.items():edge(f,a,b,1,curve.coords)
    print('rail pairs',len(best),flush=True)
    for a,b,mode,_ in links:
        if mode in ['air','ship']:edge(f,anchors[a],anchors[b],3 if mode=='ship' else 4)
    xy=np.asarray(points)*[90000.,111000.]
    nearby=cKDTree(xy)
    d,q=nearby.query(xy,k=5,workers=4)
    db,bq=cKDTree(xy[buses]).query(xy,k=1,workers=4)
    for i in range(len(points)):
        for j,dist in zip(q[i],d[i]):
            j=int(j)
            if i!=j and dist<750 and (dist<190 or components[i]!=components[j]):edge(f,i,j,2)
        if db[i]<500 and buses[int(bq[i])]!=i and buses[int(bq[i])] not in q[i]:
            edge(f,i,buses[int(bq[i])],2)
    print('after walking',components.n_subsets,flush=True)
    for i in range(len(points)):
        for j,dist in zip(q[i],d[i]):
            j=int(j)
            if components[i]!=components[j]:edge(f,i,j,2 if dist<1800 else 5)
    for a,b,_,_ in links:
        u,v=anchors[a],anchors[b]
        if components[u]!=components[v]:edge(f,u,v,5)
    for i in range(len(points)):
        if components[i]!=components[0]:
            u=next((j for j in nearby.query(xy[i],k=512)[1] if components[int(j)]!=components[i]),None)
            if u is not None:edge(f,i,int(u),5)
    print('connected components',components.n_subsets,flush=True)
    assert components.n_subsets==1
