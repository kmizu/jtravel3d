"""National offline road transit. Read P11 points, preserve N07 polylines and pair stops on shared services."""
import collections, zipfile, io, json, struct, math, heapq, re
from pathlib import Path
import shapely as sh
import numpy as np
from scipy.spatial import cKDTree
from shapely.ops import substring

root=Path(__file__).resolve().parents[1]
out=root/'maps'
cities=json.loads((root/'tourdata.js').read_text(encoding='utf8').split('const townRows=')[1].split('const townLinks=')[0])
raw=json.loads((root/'streetdata.js').read_text(encoding='utf8').split('const streetData=')[1])
points=[]
def unpack(x):
    v=int(x,36)
    return (v//2)*(-1 if v%2 else 1)/100000
def string(s):
    v=s.encode('utf8')
    return struct.pack('<H',len(v))+v
def geo(x,y):return round(x*1e6),round(y*1e6)
stops=[]
rail=[]
with (out/'places.bin').open('wb') as f:
    f.write(struct.pack('<i',len(cities)))
    for ci,(code,pref,city,kana,station,x0,y0,hub,line,rings) in enumerate(cities):
        data=raw[code]
        f.write(string(code)+string(pref)+string(city)+string(hub)+struct.pack('<ii',*geo(x0,y0)))
        first=len(points)
        for kind,group in enumerate(data[:3]):
            if not group:continue
            for entry in group.split('|'):
                x=x0+unpack(entry[:4]);y=y0+unpack(entry[4:8])
                name=entry[8:]
                if kind==1:stops.append((len(points),name,x,y))
                points.append((ci,kind,name,x,y))
        if not station:points.append((ci,3,city+' 中心地',x0,y0))
        for a,b in data[3]:rail.append((first+a,first+b))
    f.write(struct.pack('<i',len(points)))
    for ci,kind,name,x,y in points:f.write(struct.pack('<HBii',ci,kind,*geo(x,y))+string(name))
    f.write(struct.pack('<i',len(rail)))
    for pair in rail:f.write(struct.pack('<ii',*pair))
print('places',len(points),'rail',len(rail),flush=True)

def services():
    z=zipfile.ZipFile('bus.zip')
    nearest=cKDTree([(x,y) for _,_,x,y in stops])
    data=collections.defaultdict(dict)
    for part in z.namelist():
        buf=zipfile.ZipFile(io.BytesIO(z.read(part)))
        for line in buf.open(next(k for k in buf.namelist() if k.endswith('.geojson'))):
            if not line.startswith(b'{ "type": "Feature"'):continue
            obj=json.loads(line.rstrip().rstrip(b','))
            p=obj['properties']
            x,y=obj['geometry']['coordinates'][:2]
            cand=[stops[k] for k in nearest.query_ball_point([x,y],.001) if stops[k][1]==p['P11_001']]
            if not cand:continue
            pid=min(cand,key=lambda r:(r[2]-x)**2+(r[3]-y)**2)[0]
            names=set()
            for k,v in p.items():
                if k.startswith('P11_003') and v:
                    names.update(n.strip() for n in re.split('[,，]',v) if n.strip())
            op=p['P11_002']
            if names and op:data[op].setdefault(pid,set()).update(names)
    return data
services_by_op=services()
print('P11 operators',len(services_by_op),flush=True)
groups=collections.defaultdict(list)
with zipfile.ZipFile('routes.zip') as archive:
    with archive.open('N07-22_SHP/N07-22.geojson') as stream:
        for row in stream:
            if not row.startswith(b'{ "type": "Feature"'):continue
            obj=json.loads(row.rstrip().rstrip(b','))
            geojson=obj['geometry']
            segments=geojson['coordinates']
            if geojson['type']=='LineString':segments=[segments]
            for segment in segments:
                if len(segment)>=2:groups[obj['properties']['N07_001']].append(sh.LineString(segment))
print('operators matched',len(set(groups)&set(services_by_op)),flush=True)

def run(op,lines,st):
    ids=list(st)
    coords=sh.points([points[i][-2:] for i in ids])
    tree=sh.STRtree(lines)
    pairs=tree.nearest(coords)
    cuts=collections.defaultdict(list)
    nodes=collections.defaultdict(list)
    for pid,pt,idx in zip(ids,coords,pairs):
        l=lines[idx]
        if pt.distance(l)>.00085:continue
        along=l.project(pt)
        if along<.000035:along=0
        if l.length-along<.000035:along=l.length
        q=l.interpolate(along)
        key=geo(q.x,q.y)
        nodes[key].append(pid)
        cuts[idx].append(along)
    graph=collections.defaultdict(list)
    for i,line in enumerate(lines):
        angles=[0,*sorted(set(cuts.get(i,[]))),line.length]
        for a,b in zip(angles,angles[1:]):
            if b-a<1e-7:continue
            segment=line if a==0 and b==line.length else substring(line,a,b)
            coords=[geo(x,y) for x,y in segment.simplify(.000013).coords]
            u,v=coords[0],coords[-1]
            if u==v:continue
            graph[u].append((v,b-a,coords))
            graph[v].append((u,b-a,coords[::-1]))
    result={}
    # Branch at each junction, terminating a search at the next matching service.
    for origin,starts in nodes.items():
        for src in starts:
            queue=[(0,origin,[])]
            seen=set()
            while queue:
                cost,u,path=heapq.heappop(queue)
                if u in seen or cost>.18 or len(seen)>72:continue
                seen.add(u)
                if u!=origin and u in nodes:
                    matched=False
                    for dst in nodes[u]:
                        common=st[src]&st[dst]
                        if not common:continue
                        matched=True
                        if src>=dst:continue
                        # Reject implausible detours around junctions and short loops.
                        dx=origin[0]-u[0];dy=origin[1]-u[1]
                        if cost*1e6>math.hypot(dx,dy)*3+1000:continue
                        route=min(common,key=lambda s:(len(s),s))
                        result[src,dst]=(route,path+[u])
                    if matched:continue
                for v,d,curve in graph[u]:
                    if v not in seen:heapq.heappush(queue,(cost+d,v,path+curve[:-1]))
    return result

connected=set();edges=0;routes={};regions=set()
with (out/'routes.bin').open('wb') as f:
    for op,lines in groups.items():
        if op not in services_by_op:continue
        found=run(op,lines,services_by_op[op])
        for (a,b),(route,path) in found.items():
            rid=routes.setdefault((op,route),len(routes))
            f.write(struct.pack('<iiiH',a,b,rid,len(path)))
            f.write(np.asarray(path,dtype='<i4').tobytes())
            connected.update([a,b]);edges+=1
            regions.add(cities[points[a][0]][0][:2])
        if op in ['松江市','東京都']:print(op,len(found),flush=True)
with (out/'lines.bin').open('wb') as f:
    for op,line in routes:f.write(string(op)+string(line))
print('covered stops',len(connected),'operators',len(set(op for op,_ in routes)),'routes',len(routes),'edges',edges,'prefectures',len(regions))
