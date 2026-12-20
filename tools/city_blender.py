"""Blender scene generated from the very same nine F# tile meshes used in game."""
import bpy,struct,numpy as np,math
from pathlib import Path
from mathutils import Vector
root=Path(__file__).resolve().parents[1]
bpy.ops.wm.read_factory_settings(use_empty=True)
sc=bpy.context.scene
def material(name,solid=None):
    m=bpy.data.materials.new(name);m.use_nodes=True
    tree=m.node_tree
    surface=tree.nodes.get("Principled BSDF")
    if solid:surface.inputs['Base Color'].default_value=solid
    else:
        attr=tree.nodes.new('ShaderNodeVertexColor');attr.layer_name='Map'
        tree.links.new(attr.outputs['Color'],surface.inputs['Base Color'])
    surface.inputs['Roughness'].default_value=.82
    return m
mat=material('GSI Map • Painted blocks')
ox,oz=map(float,(root/'reports'/'Matsue.origin').read_text().split())
def glass(a):
    # Bake the game's procedural wall windows into the editable Blender scene.
    # Tagged walls consist of pairs of triangles (a,b,c) (c,d,a).
    tags=a['color'][::3,3]
    ids=np.flatnonzero((tags>=210)&(tags<=217))[::2]
    xyz=a['pos'].reshape(-1,3,3)
    quads=[]
    for ix in ids:
        p,b,c=xyz[ix]
        segment=b-p
        size=np.linalg.norm(segment[:2])
        if size<.71:continue
        width=segment/size
        normal=np.array([-width[1],width[0],0])*.012
        high=tags[ix]<215
        pitch=.47 if high else .414
        rows=max(0,int((c[2]-p[2]-.04)/pitch))
        count=max(1,int(size*2.56))
        for floor in range(rows):
            if floor>=12:break
            for k in range(count):
                start=p+width*((k+.122)*size/count)+[0,0,(floor+.29)*pitch]
                q=start+width*(size*.732/count)
                h=np.array([0.,0.,.52*pitch])
                for off in [normal,-normal]:
                    quads.append([start+off,q+off,q+h+off,q+h+off,start+h+off,start+off])
    if not quads:return a
    wall=np.zeros(len(quads)*6,dtype=a.dtype)
    wall['pos']=np.array(quads).reshape(-1,3)
    wall['color']=[67,101,119,255]
    return np.concatenate([a,wall])
def trim(a,col,row):
    # GSI includes neighbouring features outside the nominal square. Coplanar
    # duplicates create black seams in Cycles. Cut crossing faces at the edge.
    xyz=a['pos'].reshape((-1,3,3))
    colors=a['color'].reshape((-1,3,4))[:,0]
    lo=np.array([(col-1)*64-ox,oz-row*64])
    hi=lo+64
    inside=((xyz[:,:,:2]>=lo)&(xyz[:,:,:2]<=hi)).all(axis=(1,2))
    outside=((xyz[:,:,:2]<lo).all(axis=1)|(xyz[:,:,:2]>hi).all(axis=1)).any(axis=1)
    out=[];paint=[]
    for k in np.where(~inside & ~outside)[0]:
        poly=list(xyz[k].astype(float))
        for axis,bound,sign in [(0,lo[0],1),(1,lo[1],1),(0,hi[0],-1),(1,hi[1],-1)]:
            new=[]
            for u,v in zip(poly[-1:]+poly[:-1],poly):
                du,dv=(u[axis]-bound)*sign,(v[axis]-bound)*sign
                if (du<0)!=(dv<0):new.append(u+(v-u)*(du/(du-dv)))
                if dv>=0:new.append(v)
            poly=new
        for i in range(1,len(poly)-1):
            out.append([poly[0],poly[i],poly[i+1]])
            paint.append(colors[k])
    result=np.empty((inside.sum()+len(out))*3,dtype=a.dtype)
    result['pos']=np.concatenate((xyz[inside],np.array(out).reshape(-1,3,3))).reshape(-1,3)
    result['color']=np.repeat(np.concatenate((colors[inside],np.array(paint).reshape(-1,4))),3,axis=0)
    return result
with (root/'reports'/'Matsue.mesh').open('rb') as f:
    for col in range(3):
        for row in range(3):
            n,=struct.unpack('<i',f.read(4))
            a=np.frombuffer(f.read(n*16),dtype=[('pos','<f4',(3,)),('color','u1',(4,))])
            # Line strips overlap at bends. Lift each flat quad by a tiny
            # deterministic amount to avoid coincident Cycles shadow rays.
            a=a.copy()
            triangles=a['pos'].reshape((-1,3,3))
            heights=triangles[:,:,2]
            horizontal=(heights.max(axis=1)==heights.min(axis=1))
            for level in [.03,.066,.068,.085,.1,.11,.124,.13]:
                ids=np.where(horizontal & (np.abs(heights[:,0]-level)<.00001))[0]
                heights[ids]+=(((np.arange(len(ids))//2*17)%31)/31.*.002)[:,None]
            a=trim(glass(a),col,row)
            n=len(a)
            m=bpy.data.meshes.new('District')
            m.vertices.add(n)
            m.vertices.foreach_set('co',a['pos'].reshape(-1))
            m.loops.add(n)
            m.loops.foreach_set('vertex_index',np.arange(n,dtype=np.int32))
            m.polygons.add(n//3)
            m.polygons.foreach_set('loop_start',np.arange(0,n,3,dtype=np.int32))
            m.update()
            att=m.color_attributes.new(name='Map',type='BYTE_COLOR',domain='POINT')
            att.data.foreach_set('color_srgb',a['color'].astype(np.float32).flatten()/255)
            obj=bpy.data.objects.new('松江 %d-%d'%(col,row),m)
            sc.collection.objects.link(obj);m.materials.append(mat)
with bpy.data.libraries.load(str(root/'maps'/'Fleet.blend'),link=False) as (source,dest):
    dest.objects=[s for s in source.objects if s.startswith('bus-')]
rig=bpy.data.objects.new('松江市営バス',None)
sc.collection.objects.link(rig)
for o in dest.objects:
    sc.collection.objects.link(o)
    o.parent=rig
    for m in o.data.materials:
        m.use_nodes=True
        m.node_tree.nodes.get('Principled BSDF').inputs['Base Color'].default_value=m.diffuse_color
rig.location.z=.16
rig.scale=(1.4,)*3
bpy.ops.mesh.primitive_plane_add(size=490,location=(0,0,-.09))
bpy.context.object.data.materials.append(material('水面',(.08,.59,.73,1.0)))
bpy.ops.object.light_add(type='SUN',rotation=(.4,-.55,-.42))
bpy.context.object.data.energy=2.4
bpy.context.object.data.angle=math.radians(10)
sc.world=bpy.data.worlds.new('昼空')
sc.world.color=(.75,.85,.95)
bpy.ops.object.camera_add(location=(46,-50,54))
cam=bpy.context.object
cam.rotation_euler=(Vector((0,12,0))-cam.location).to_track_quat('-Z','Y').to_euler()
cam.data.lens=38;cam.data.clip_end=900
sc.camera=cam
sc.render.resolution_x=1920;sc.render.resolution_y=1080;sc.render.resolution_percentage=100
sc.render.engine='CYCLES';sc.cycles.samples=12;sc.cycles.use_denoising=True
sc.view_settings.view_transform='Standard'
sc['source']='国土地理院 最適化ベクトルタイルを加工 / 松江駅バス停周辺 / 高さ推定'
sc['game_origin']='1 game unit = 1/64 of one z16 tile (Mercator)'
for area in bpy.context.screen.areas:
    if area.type=='VIEW_3D':
        area.spaces.active.region_3d.view_perspective='CAMERA'
        area.spaces.active.shading.color_type='VERTEX'
bpy.context.preferences.filepaths.save_version=0
bpy.ops.wm.save_as_mainfile(filepath=str(root/'maps'/'Matsue.blend'),compress=True)
