"""Assemble the two Blender exports for editing and a mechanical rehearsal.
Run after fourth.py and fourth.py -- base. Game animation remains in Fourth.fs.
"""
import bpy,math
from mathutils import Matrix
from pathlib import Path
root=Path(__file__).resolve().parents[1]
bpy.ops.wm.open_mainfile(filepath=str(root/'maps/UnderTsukuba.blend'))
scene=bpy.context.scene
scene.render.fps=30
scene.frame_start=1
scene.frame_end=630
def group(label):
    ob=bpy.data.objects.new(label,None)
    scene.collection.objects.link(ob)
    return ob
def move(ob,path,time,value):
    setattr(ob,path,value)
    ob.keyframe_insert(data_path=path,frame=1+int(time*30))
def translate(ob,t,p):move(ob,'location',t,p)
def center(ob,p):
    ob.data.transform(Matrix.Translation(-p))
    ob.location=p
lift=group('中央昇降機')
machine=group('筑嶺四号')
machine.parent=lift
with bpy.data.libraries.load(str(root/'maps/Chikurei.blend'),link=False) as (available,wanted):
    wanted.objects=[k for k in available.objects if k not in ['Plane','Camera'] and not k.startswith('Area')]
from mathutils import Vector
for ob in wanted.objects:
    if ob is None:continue
    scene.collection.objects.link(ob)
    ob.parent=machine
    if ob.name=='key':
        center(ob,Vector((0,2.78,7.16)))
        for t,angle in [(0,0),(5.1,0),(7.64,math.tau*3),(20.5,math.tau*5)]:
            move(ob,'rotation_euler',t,(0,angle,0))
    if ob.name=='head':
        center(ob,Vector((0,0,7.74)))
        for t,angle in [(0,-.23),(7.5,-.23),(8.2,0)]:
            move(ob,'rotation_euler',t,(angle,0,0))
bpy.data.objects['platform'].parent=lift
translate(lift,14,(0,0,0));translate(lift,20.5,(0,0,36))
for side,s in [('L',-1),('R',1)]:
    for j in range(3):
        t=9+(2-j)*.85+(.22 if s>0 else 0)
        ob=bpy.data.objects['lock%d%s'%(j,side)]
        translate(ob,t,(0,0,0));translate(ob,t+.8,(s*(2.82 if j==0 else 1.63),0,0))
    ob=bpy.data.objects['gate'+side]
    translate(ob,12,(0,0,36));translate(ob,15.34,(s*9.1,0,36))
train=bpy.data.objects['train']
for t,x in [(0,-48),(4.2,-5),(15,48)]:translate(train,t,(x,-11,1.55))
for t,z in [(0,41),(8,2),(21,-41)]:translate(bpy.data.objects['truck'],t,(17,-z,6.95))
bpy.data.objects['cutter'].location=(29,13,4)
for t,label in [(3,'研究棟'),(4.61,'中央格納庫'),(6,'巻上機'),(8,'主電源'),(9,'拘束解除'),(12,'地上隔壁'),(14,'昇降開始'),(20.5,'地上到達')]:
    scene.timeline_markers.new(label,frame=round(t*30)+1)
scene.frame_set(153)
cam=scene.camera
cam.location=(7,-19,9)
cam.rotation_euler=(Vector((0,0,5))-cam.location).to_track_quat('-Z','Y').to_euler()
cam.data.lens=31
cam.parent=lift
scene.render.filepath=str(root/'reports/FourthStage.png')
scene.cycles.samples=5
bpy.context.preferences.filepaths.save_version=0
bpy.ops.wm.save_as_mainfile(filepath=str(root/'maps/FourthStage.blend'),compress=True)
bpy.ops.render.render(write_still=True)
