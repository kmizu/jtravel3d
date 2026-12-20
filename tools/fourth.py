"""Rail Biyori / Fourth Faculty. Blender -b -P tools/fourth.py [-- base].
The machine and cavern share a reference frame. Units are 1/10 of the
machine height. X right, Y up, Z towards camera. One mesh per moving unit.
"""
import bpy,sys,struct,math,random
from mathutils import Vector as V
from math import sin,cos,pi,tau
import numpy as np
from pathlib import Path
root=Path(__file__).resolve().parents[1]
base='base' in sys.argv
bpy.ops.wm.read_factory_settings(use_empty=True)
sc=bpy.context.scene
parts={};materials={}
nav='102040';blue='1653A4';az='237BD5';ink='081122';rub='172434';alloy='415775';steel='7792A6';silver='BACBDC';ivory='F9F4DC';red='D72F24';coral='FF5427';gold='FFAD1D';sun='FFE06A'
ice='4FF5FF';hot='FF682E';white='CDFFFF';amber='FFCE68';teal='18BDD9'
lit=[ice,hot,white,amber,teal]
def part(n):
 global active
 active=parts.setdefault(n,([],[],[]))
def mesh(vs,fs,c):
 v,f,m=active;i=len(v)
 v.extend((x,-z,y) for x,y,z in vs)
 f.extend(tuple(i+j for j in face) for face in fs)
 m.extend([c]*len(fs))
def skin(rs,c):
 n=len(rs[0]);k=len(rs)
 fs=[tuple(range(n-1,-1,-1)),tuple(range((k-1)*n,k*n))]
 for i in range(0,n*(k-1),n):
    for j in range(n):
        a=i+j;b=i+(j+1)%n
        fs.append((a,b,b+n,a+n))
 mesh([pt for r in rs for pt in r],fs,c)
def plate(poly,z,d,c,b=.035):
 # convex armor section with a machined edge
 n=len(poly)
 if sum(x*poly[(i+1)%n][1]-y*poly[(i+1)%n][0] for i,(x,y) in enumerate(poly))<0:poly=poly[::-1]
 x0=sum(p[0] for p in poly)/n;y0=sum(p[1] for p in poly)/n
 b=min(d*.32,b)
 def ring(r,h):return [(x+(x0-x)*r,y+(y0-y)*r,h) for x,y in poly]
 t=b/max(.1,max(abs(x-x0)+abs(y-y0) for x,y in poly)*.57)
 skin(([ring(t,z-d/2),ring(0,z-d/2+b),ring(0,z+d/2-b),ring(t,z+d/2)] if b else [ring(0,z-d/2),ring(0,z+d/2)]),c)
def box(x,y,z,w,h,d,c,b=0):
 u=w/2;v=h/2;r=min(u*.56,v*.56,b)
 pts=[(-u+r,-v),(u-r,-v),(u,-v+r),(u,v-r),(u-r,v),(-u+r,v),(-u,v-r),(-u,-v+r)] if b else [(-u,-v),(u,-v),(u,v),(-u,v)]
 plate([(x+a,y+t) for a,t in pts],z,d,c,b)
def tube(a,b,r,c,n=12,r2=None):
 a,b=V(a),V(b);q=(b-a).normalized()
 u=q.cross(V((1,0,0)) if abs(q.x)<.8 else V((0,1,0))).normalized()
 v=q.cross(u)
 skin([[p+(cos(i*tau/n)*u+sin(i*tau/n)*v)*s for i in range(n)] for p,s in [(a,r),(b,r if r2==None else r2)]],c)
def cy(x,y,z,r,l,c,n=16,r2=None):tube((x,y-l/2,z),(x,y+l/2,z),r,c,n,r2)
def cz(x,y,z,r,l,c,n=20,r2=None):tube((x,y,z-l/2),(x,y,z+l/2),r,c,n,r2)
def cx(x,y,z,r,l,c,n=16):tube((x-l/2,y,z),(x+l/2,y,z),r,c,n)
def hoop(x,y,z,r,t,c,n=32,up=False):
 def p(i):
    a=tau*i/n
    return (x+r*cos(a),y,z+r*sin(a)) if up else (x+r*cos(a),y+r*sin(a),z)
 for i in range(n):tube(p(i),p(i+1),t,c,6)
def bolts(x,y,z,r,n=8,size=.036,c=silver):
 for i in range(n):cz(x+r*cos(i*tau/n),y+r*sin(i*tau/n),z,size,.042,c,6)
def bevel(x,y,z,w,h,d,c):box(x,y,z,w,h,d,c,.09)
def blade(s,pts,z,d,c,b=.035):plate([(s*x,y) for x,y in pts],z,d,c,b)
def badge(x,y,z,k):
 for i in [-1,0,1]:
    a=x+.09*i*k
    plate([(a-.04*k,y-.1*k),(a+.02*k,y-.1*k),(a+.1*k,y+.1*k),(a+.04*k,y+.1*k)],z,.018,ivory,0)
def wheel(x,y,z,r):
 for m,depth,col in [(1,0,ink),(.94,.05,gold),(.85,.09,alloy),(.8,.11,nav),(.66,.14,ice),(.59,.16,ink),(.46,.18,teal),(.31,.2,white)]:
    cz(x,y,z+depth,r*m,.1,col,40)
 bolts(x,y,z+.145,r*.87,12,.025)
 for j in range(8):
    a=tau*j/8
    tube((x+r*.31*cos(a),y+r*.31*sin(a),z+.24),(x+r*.57*cos(a+.47),y+r*.57*sin(a+.47),z+.21),.032,steel,6)
source='fourth_base.py' if base else 'chikurei.py'
exec((root/'tools'/source).read_text(encoding='utf8'))
def mat(c):
 if c not in materials:
    m=bpy.data.materials.new(c);m.use_nodes=True
    p=m.node_tree.nodes.get('Principled BSDF')
    rgba=[(n/255)**2.2 for n in bytes.fromhex(c)]+[1]
    m.diffuse_color=rgba;p.inputs['Base Color'].default_value=rgba
    p.inputs['Metallic'].default_value=.43
    p.inputs['Roughness'].default_value=.29
    if c in lit:
        p.inputs['Emission Color'].default_value=rgba
        p.inputs['Emission Strength'].default_value=3.
    materials[c]=m
 return materials[c]
name='UnderTsukuba' if base else 'Chikurei'
with open(root/('maps/'+name+'.mesh'),'wb') as f:
 f.write(struct.pack('<I',len(parts)))
 for label,(vs,fs,cols) in parts.items():
    me=bpy.data.meshes.new(label);me.from_pydata(vs,[],fs);me.update()
    palette=list(dict.fromkeys(cols))
    for c in palette:me.materials.append(mat(c))
    idx=np.array([palette.index(c) for c in cols],dtype='i')
    me.polygons.foreach_set('material_index',idx)
    ob=bpy.data.objects.new(label,me);sc.collection.objects.link(ob)
    me.calc_loop_triangles()
    n=len(me.loop_triangles)
    ind=np.empty(n*3,'i');me.loop_triangles.foreach_get('vertices',ind)
    face=np.empty(n,'i');me.loop_triangles.foreach_get('polygon_index',face)
    normal=np.zeros((n,3),'f');me.loop_triangles.foreach_get('normal',normal.ravel())
    data=np.zeros(3*n,[('p','<f4',3),('n','<f4',3),('rgba','u1',4)])
    for key,arr in [('p',np.asarray(vs)[ind]),('n',np.repeat(normal,3,axis=0))]:
        data[key]=arr[:,[0,2,1]];data[key][:,2]*=-1
    data['rgba']=np.array([[*bytes.fromhex(c),255 if c in lit else (140 if c in (steel,gold,alloy,silver) else 58)] for c in palette])[idx[face]].repeat(3,axis=0)
    f.write(bytes([len(label)])+label.encode('ascii')+struct.pack('<I',3*n));f.write(data.tobytes())
    print(label,n,flush=True)
sc.world=bpy.data.worlds.new('Night');sc.world.color=(.014,.027,.06)
def aim(o,to):o.rotation_euler=(V(to)-o.location).to_track_quat('-Z','Y').to_euler()
for pt,c,pow,k in [((-6,-7,14),(1,.88,.6),3250,6),((6,-9,6),(.52,.74,1),1600,5),((1,4,8),(.16,.84,1),6200,4),((-4,1,4),(1,.16,.029),1150,3)]:
 bpy.ops.object.light_add(type='AREA',location=pt)
 o=bpy.context.object;aim(o,(0,0,5));o.data.color=c;o.data.energy=pow;o.data.size=k
if not base:
 bpy.ops.mesh.primitive_plane_add(size=120,location=(0,0,-.04))
 bpy.context.object.data.materials.append(mat('182534'))
bpy.ops.object.camera_add(location=(6.9,-21,7.5) if not base else (19,-32,17))
o=bpy.context.object;o.data.lens=67 if not base else 30;aim(o,(0,0,5));sc.camera=o
sc.render.resolution_x=960 if not base else 1440;sc.render.resolution_y=1080 if not base else 810;sc.render.resolution_percentage=100
sc.render.engine='CYCLES';sc.cycles.samples=8;sc.cycles.use_denoising=True
sc.view_settings.view_transform='AgX';sc.view_settings.look='AgX - Medium High Contrast'
sc.render.filepath=str(root/('reports/'+name+'.png'))
for area in bpy.context.screen.areas:
 if area.type=='VIEW_3D':
    area.spaces.active.region_3d.view_perspective='CAMERA'
    area.spaces.active.shading.color_type='MATERIAL'
bpy.context.preferences.filepaths.save_version=0
bpy.ops.wm.save_as_mainfile(filepath=str(root/('maps/'+name+'.blend')),compress=True)
if not base:bpy.ops.render.render(write_still=True)
