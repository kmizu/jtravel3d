"""Original flying bronze guardian sculpt. Run in Blender background mode."""
import bpy, math, struct, numpy as np
from pathlib import Path
from math import sin,cos,pi,exp,sqrt,tau
from mathutils import Vector as V
root=Path(__file__).resolve().parents[1]
bpy.ops.wm.read_factory_settings(use_empty=True)
scene=bpy.context.scene
metal='427770'; rim='71A08C'; shade='204945'; skin='639786'; dark='142D34'; lips='47736A'; shadow='233B3B'
hair='25464A';gold='ECA84B'; light='FFE291'; brass='A36A2D'; teal='2D6B65'; ruby='D94321'
paints={}
groups={}
def paint(c):
    if c not in paints:
        m=bpy.data.materials.new(c)
        m.diffuse_color=tuple((v/255)**2.2 for v in bytes.fromhex(c))+(1,)
        m.use_nodes=True
        p=m.node_tree.nodes['Principled BSDF']
        p.inputs['Base Color'].default_value=m.diffuse_color
        p.inputs['Metallic'].default_value=.72 if c in (gold,light,brass) else .36
        p.inputs['Roughness'].default_value=.3 if c in (gold,light,brass) else .48
        paints[c]=m
    return paints[c]
def part(title):
    global name
    name=title
def grid(n,m,fn,c,wrap=True,reverse=False):
    vs,fs=groups.setdefault((name,c),([],[]))
    s=len(vs)
    for j in range(m+1):
        for i in range(n):vs.append(tuple(fn(i/n if wrap else i/(n-1),j/m)))
    for j in range(m):
        for i in range(n if wrap else n-1):
            a=s+j*n+i;b=s+j*n+(i+1)%n
            f=(a,b,b+n,a+n)
            fs.append(f[::-1] if reverse else f)
def ball(p,s,c,n=20,m=12,tilt=0):
    def fn(u,v):
        a=tau*u;b=pi*(v-.5)
        x,y,z=s[0]*cos(b)*cos(a),s[1]*cos(b)*sin(a),s[2]*sin(b)
        return p[0]+x*cos(tilt)-z*sin(tilt),p[1]+y,p[2]+x*sin(tilt)+z*cos(tilt)
    grid(n,m,fn,c)
def smooth(points,t):
    s=t*(len(points)-1);i=min(len(points)-2,int(s));f=s-i
    a,b,d,e=[points[min(len(points)-1,max(0,i+k))] for k in [-1,0,1,2]]
    return b+.5*f*(d-a+f*(2*a-5*b+4*d-e+f*(3*(b-d)+e-a)))
def tube(points,r,c,n=9,m=None,roundEnds=False):
    if m is None:m=(len(points)-1)*3
    pts=list(map(V,points))
    def radius(t):
        return max(.0001,smooth(r,t)) if isinstance(r,list) else r
    line=[smooth(pts,j/m) for j in range(m+1)]
    axes=[]
    for j,q in enumerate(line):
        w=(line[min(j+1,m)]-line[max(0,j-1)]).normalized()
        if j==0:axis=w.orthogonal().normalized()
        else:axis=(axis-axis.dot(w)*w).normalized()
        axes.append((axis,w.cross(axis)))
    def fn(u,t):
        j=round(t*m);a,b=axes[j]
        return line[j]+radius(t)*(cos(u*tau)*a+sin(u*tau)*b)
    grid(n,m,fn,c)
    if roundEnds:
        for k in [0,1]:ball(line[k*m],[radius(k)]*3,c,n,8)
def ellipse(p,rx,ry,r,c,vertical=False,n=96):
    def fn(u,v):
        a=u*tau;b=v*tau
        x,y,z=(rx+r*cos(b))*cos(a),(ry+r*cos(b))*sin(a),r*sin(b)
        return (p[0]+x,p[1]-z,p[2]+y) if vertical else (p[0]+x,p[1]+y,p[2]+z)
    grid(n,9,fn,c)
def revolve(profile,c,n=80,sub=3,shape=None):
    rows=list(map(V,profile))
    def fn(u,t):
        x,y,z,d=smooth(rows,t);a=u*tau
        x,y=x*sin(a),d-y*cos(a)
        return shape(x,y,z,a) if shape else (x,y,z)
    grid(n,(len(rows)-1)*sub,fn,c)
part('01  蓮華座')
revolve([(.001,.001,.03,0),(1.88,1.88,.03,0),(2,2,.12,0),(1.88,1.88,.28,0),(1.8,1.8,.43,0),(2.25,2.25,.85,0),(2.2,2.2,.96,0),(.01,.01,.97,0)],shade)
for z,r,w,c in [(.10,1.97,.065,gold),(.22,1.95,.04,brass),(.31,1.875,.045,light),(.87,2.24,.043,gold),(.95,2.18,.05,brass)]:
    ellipse((0,0,z),r,r,w,c)
for j in range(44):
    a=j*tau/44
    ball((1.94*sin(a),-1.94*cos(a),.206),(.056,.056,.057),light,8,5)
for layer in range(2):
    for j in range(20):
        a=tau*(j+.5*layer)/20
        def petal(u,v):
            k=.01+sin(v*pi)**.74
            x=.39*k*cos(tau*u)
            y=1.79+.49*sin(v*1.55)+.18*k*sin(tau*u)+layer*.072
            z=.37+v*.7 if layer==0 else .72-v*.54
            return (x*cos(a)+y*sin(a),x*sin(a)-y*cos(a),z)
        grid(16,12,petal,teal if layer==0 else metal,reverse=layer==0)
        for i in [.25,.52,.98]:
            tube([petal(i,k/9) for k in range(10)],.016 if i!=.25 else .026,gold if i!=.25 else rim,6,10)
part('02  結跏趺坐')
ball((0,0,1.24),(2.18,1.62,.52),shade,60,28)
for s in [-1,1]:
    ball((s*1.09,-.39,1.435),(1.18,1.19,.55),metal,46,26,tilt=-s*.09)
    tube([(s*1.95,-.46,1.52),(s*1.45,-1.17,1.51),(s*.68,-1.32,1.62),(-s*.19,-1.19,1.85),(-s*.69,-.83,1.88)],[.25,.42,.36,.275,.17],metal,30,27,True)
    for j in range(5):
        q=j*.098
        tube([(s*2.01,-.43,1.68-q),(s*1.8,-1.23,1.65-q),(s*1.25,-1.58,1.54-q*.8),(s*.65,-1.67,1.6-q*.7),(-s*.14,-1.42,1.95-q)],[.008,.068,.072,.05,.01],rim if j==0 else (metal if j%2 else shade),9,22)
for i in range(15):
    x=(i-7)/7
    tube([(x*.52,-1.25,1.87),(x*.72,-1.66,1.57),(x*.98,-1.81,1.09),(x*1.05,-1.9,.97)],[.086,.114,.127,.10],gold if abs(x)==1 else (metal if i%2 else teal),10,12,True)
part('03  袈裟と胸飾り')
body=[(.81,.74,1.38,.02),(1.11,.79,1.86,0),(1.055,.745,2.4,0),(1.245,.805,2.97,0),(1.385,.73,3.41,0),(1.24,.656,3.68,0),(.66,.56,3.89,0),(.38,.43,4.01,0)]
revolve(body,metal,96,5,lambda x,y,z,a:(x,y+.025*sin(14*a+z*1.5),z))
revolve([(.6,.54,3.6,0),(.52,.485,3.94,0),(.5,.49,4.27,0),(.64,.51,4.46,0)],skin)
for j in range(3):
    ellipse((0,0,3.96+j*.103),.527,.496,.025,metal)
for j in range(8):
    dz=.127*j
    pts=[(-1.24,-.17,3.6-dz*.45),(-.89,-.614,3.32-dz*.84),(-.36,-.797,3.04-dz),(.18,-.82,2.96-dz),(.79,-.644,3.38-dz*1.24),(1.08,-.43,3.69-dz*1.35)]
    tube(pts,[.03,.065,.077,.07,.07,.024],rim if j==0 else (teal if j%2 else metal),12,32)
    if j==0:tube([(x,y-.055,z+.05) for x,y,z in pts],.034,gold,10,38)
for j in range(22):
    a=pi*(j+.5)/22
    ball((.889*cos(a),-.50-.37*sin(a),3.75-.59*sin(a)),(.065,)*3,gold if j%3 else light,12,7)
ellipse((0,-.914,3.06),.129,.164,.035,gold,True,36)
ball((0,-.937,3.06),(.105,.073,.136),ruby)
part('04  施無畏印と与願印')
for s in [-1,1]:
    tube([(s*.93,0,3.53),(s*1.31,0,3.28),(s*1.5,-.05,2.8),(s*1.53,-.33,2.34),(s*1.48,-.62,2.17)],[.34,.466,.43,.412,.318],teal,32,22,True)
    for j in range(5):
        ellipse((s*(1.38+j*.034),-.04-j*.075,3.1-j*.18),.43,.468,.047,rim if j==4 else metal,False,32)
tube([(-1.52,-.55,2.19),(-1.56,-.81,2.41),(-1.56,-.976,2.81),(-1.565,-1.06,3.19)],[.32,.327,.249,.191],skin,28,21,True)
ball((-1.56,-1.08,3.455),(.331,.161,.435),skin,36,24)
for i in range(4):
    x=-1.815+i*.167
    h=[4.025,4.215,4.283,4.18][i]
    tube([(x,-1.067,3.57),(x,-1.098,3.78),(x+(i-1.5)*.023,-1.085,h-.16),(x+(i-1.48)*.048,-1.01,h)],[.096,.091,.084,.071],skin,16,12,True)
tube([(-1.354,-1.07,3.38),(-1.24,-1.148,3.512),(-1.132,-1.18,3.663),(-1.1,-1.095,3.745)],[.128,.109,.091,.072],skin,16,14,True)
ellipse((-1.56,-1.241,3.475),.137,.137,.025,gold,True,38)
for i in range(8):
    a=tau*i/8
    tube([(-1.56,-1.25,3.475),(-1.56+.136*cos(a),-1.249,3.475+.136*sin(a))],.009,light,6)
tube([(1.49,-.52,2.19),(1.37,-1,2.106),(.998,-1.24,2.033),(.807,-1.359,2.024)],[.318,.303,.226,.174],skin,26,20,True)
ball((.638,-1.374,2.085),(.389,.303,.136),skin,32,16)
for j in range(4):
    y=-1.59+j*.145
    tube([(.47,y,2.086),(.24,y-.023,2.097),(.078+abs(1.4-j)*.047,y-.035,2.163)],[.094,.074,.061],skin,13,10,True)
tube([(.801,-1.21,2.118),(.606,-1.124,2.194),(.415,-1.124,2.26)],[.13,.105,.068],skin,15,10,True)
for s in [-1,1]:
    for j in range(14):
        a=tau*j/14
        p=(-1.56+.22*cos(a),-1.038+.224*sin(a),3.11) if s<0 else (.898,-1.301+.21*cos(a),2.04+.212*sin(a))
        ball(p,(.057,)*3,gold,9,6)

part('05  面相と白毫')
face=[(.04,.05,4.087,-.14),(.36,.445,4.14,-.116),(.573,.571,4.28,-.065),(.698,.677,4.5,-.014),(.763,.71,4.775,0),(.765,.71,5.095,0),(.765,.732,5.354,0),(.672,.68,5.63,0),(.44,.44,5.817,0),(.045,.1,5.88,0)]
def face_shape(x,y,z,a):
    def hill(x0,z0,w,h):
        return exp(-((abs(x)-x0)/w)**2-((z-z0)/h)**2)*max(0,cos(a))
    y-=.092*hill(.374,4.65,.245,.18)+.045*hill(0,4.45,.38,.18)+.05*hill(0,4.229,.267,.087)
    y+=.052*hill(.32,4.836,.187,.113)-.05*hill(.36,5.009,.177,.065)
    y-=.121*hill(.0,4.828,.087,.25)+.15*hill(.0,4.661,.12,.114)
    return x,y,z
revolve(face,skin,128,9,face_shape)
for s in [-1,1]:
    ball((s*.098,-.79,4.645),(.088,.079,.068),skin,24,16)
    ball((s*.091,-.856,4.611),(.028,.011,.014),shade,16,10)
    # half-lowered eyelids, fine lash and high curved brow
    arc=[(.127,-.702,4.848),(.199,-.705,4.826),(.30,-.678,4.812),(.414,-.625,4.823),(.522,-.538,4.862)]
    tube([(s*x,y+.028,z+.034) for x,y,z in arc],[.006,.049,.066,.051,.006],rim,16,26)
    tube([(s*x,y-.012,z) for x,y,z in arc],[.004,.018,.023,.018,.003],dark,10,26)
    tube([(s*x,y+.009,z-.041) for x,y,z in arc],[.003,.025,.037,.023,.004],skin,10,25)
    tube([(s*x,y,z) for x,y,z in [(.074,-.763,4.999),(.204,-.735,5.05),(.362,-.673,5.083),(.509,-.561,5.055),(.62,-.433,4.985)]],[.006,.032,.034,.027,.004],hair,11,25)
    ball((s*.762,-.014,4.727),(.166,.173,.424),skin,30,18,-s*.15)
    ball((s*.815,-.159,4.797),(.093,.053,.251),shade,24,15,-s*.15)
    tube([(s*.76,-.176,4.91),(s*.846,-.175,4.993),(s*.904,-.114,4.91),(s*.858,-.167,4.733),(s*.795,-.159,4.518),(s*.76,-.138,4.356)],[.027,.061,.046,.047,.059,.082],rim,12,30,True)
    ellipse((s*.751,-.139,4.245),.112,.19,.032,gold,True,36)
tube([(-.251,-.693,4.442),(-.122,-.754,4.467),(-.057,-.765,4.48),(0,-.77,4.466),(.057,-.765,4.48),(.122,-.754,4.467),(.251,-.693,4.442)],[.004,.034,.033,.027,.033,.034,.004],lips,14,30)
tube([(-.246,-.695,4.442),(-.127,-.757,4.398),(0,-.766,4.392),(.127,-.757,4.398),(.246,-.695,4.442)],[.004,.031,.039,.031,.004],rim,14,32)
tube([(-.242,-.709,4.45),(-.113,-.783,4.431),(0,-.8,4.426),(.113,-.783,4.431),(.242,-.709,4.45)],[.001,.009,.012,.009,.001],shade,9,26)
ball((0,-.721,5.142),(.074,.06,.074),gold)
ball((0,-.769,5.146),(.049,.034,.047),'FFFAE2')
ball((0,-.855,4.684),(.101,.096,.091),skin,32,19)
part('06  螺髪')
ball((0,.036,5.311),(.801,.777,.632),hair,56,25)
ball((0,.036,5.863),(.432,.419,.318),hair,32,20)
for j in range(9):
    a=j*.171
    r=.768*cos(a)
    num=round(34*cos(a))
    for k in range(num):
        theta=tau*(k+j*.5)/num
        x=r*sin(theta);y=-r*cos(theta)+.025
        z=5.343+.58*sin(a)-(.39-.39*cos(theta))*(1-sin(a))
        ball((x,y,z),(.097,.098,.113),hair if (k+j)%3 else shadow,11,8)
        ball((x*1.055,(y-.025)*1.055+.025,z+.061),(.05,.05,.057),shade,9,6)
for j,num in enumerate([17,15,11,6,1]):
    for k in range(num):
        a=tau*(k+.5*j)/num
        ball((.397*cos(j*.37)*sin(a),.397*cos(j*.37)*cos(a),5.876+.293*sin(j*.37)),(.089,.089,.095),hair,11,8)
part('07  円光背')
for r,t,c in [(1.49,.036,light),(1.584,.058,gold),(1.933,.082,brass),(1.982,.038,light),(2.12,.023,gold)]:
    ellipse((0,.872,4.094),r,r,t,c,True,140)
for i in range(48):
    a=tau*i/48
    def ray(theta,r,y=.872):return (r*sin(theta),y,4.094+r*cos(theta))
    l=2.52 if i%4==0 else (2.323 if i%2==0 else 2.214)
    tube([ray(a,1.51),ray(a,1.73),ray(a,1.971),ray(a+.022,l-.105),ray(a,l)],[.019,.039,.097,.042,.002],gold if i%2==0 else brass,8,13)
    ball(ray(a,1.889,.787),(.055,)*3,light,9,6)
    if i%2==0:ball(ray(a,2.067,.787),(.044,)*3,ruby,9,6)
    tube([ray(a,1.647),ray(a+.07,1.83),ray(a+.129,1.647)],.018,light,6,10)
# Smooth vertex normals are preserved in the binary consumed by the game.
with open(root/'maps/Guardian.mesh','wb') as f:
    f.write(struct.pack('<I',0));count=0
    for (label,c),(vs,faces) in groups.items():
        m=bpy.data.meshes.new(label)
        m.from_pydata(vs,[],faces)
        m.update()
        m.materials.append(paint(c))
        m.polygons.foreach_set('use_smooth',np.ones(len(faces),dtype=bool))
        o=bpy.data.objects.new(label+'  '+c,m);scene.collection.objects.link(o)
        m.calc_loop_triangles()
        index=np.empty(len(m.loop_triangles)*3,dtype='i')
        m.loop_triangles.foreach_get('vertices',index)
        normals=np.zeros((len(vs),3),'f')
        m.vertices.foreach_get('normal',normals.ravel())
        data=np.zeros(len(index),[('p','<f4',3),('n','<f4',3),('rgba','u1',4)])
        for key,arr in [('p',np.asarray(vs)),('n',normals)]:
            data[key]=arr[index][:,[0,2,1]]
            data[key][:,2]*=-1
        data['rgba']=[*bytes.fromhex(c),255 if c in (gold,light,brass) else 60]
        f.write(data.tobytes());count+=len(index)
    f.seek(0);f.write(struct.pack('<I',count))
print('export',len(groups),'parts',count//3,'triangles')
scene.world=bpy.data.worlds.new('Indigo');scene.world.color=(.024,.048,.09)
def aim(o,target):
    o.rotation_euler=(V(target)-o.location).to_track_quat('-Z','Y').to_euler()
for p,color,energy,size in [((-5,-5,8),(1,.91,.74),890,4),((3,-6,6),(.49,.84,1),620,4),((1,3,7),(1,.57,.15),1380,3)]:
    bpy.ops.object.light_add(type='AREA',location=p)
    o=bpy.context.object;aim(o,(0,0,3));o.data.color=color;o.data.energy=energy;o.data.shape='DISK';o.data.size=size
bpy.ops.object.camera_add(location=(4,-15,5.5))
cam=bpy.context.object;cam.data.lens=69;aim(cam,(0,0,3.22));scene.camera=cam
scene.render.resolution_x=960;scene.render.resolution_y=960;scene.render.resolution_percentage=100
scene.render.engine='CYCLES';scene.cycles.samples=10;scene.cycles.use_denoising=True
scene.view_settings.view_transform='AgX'
scene['Design']='飛天大仏   /   銅・金彩・蓮華座   /   Rail Biyori'
for area in bpy.context.screen.areas:
    if area.type=='VIEW_3D':
        area.spaces.active.region_3d.view_perspective='CAMERA'
        area.spaces.active.shading.color_type='MATERIAL'
bpy.context.preferences.filepaths.save_version=0
bpy.ops.wm.save_as_mainfile(filepath=str(root/'maps/Guardian.blend'),compress=True)
