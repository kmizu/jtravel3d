"""Build the native board's miniature pieces with Blender in background mode."""
import bpy,math,struct,bmesh,os
from mathutils import Vector
from pathlib import Path
root=Path(__file__).resolve().parents[1]
bpy.ops.wm.read_factory_settings(use_empty=True)
dest=Path(os.environ.get("RAIL_ASSET_OUT",root/'maps'))
dest.mkdir(exist_ok=True)
mats={}
pieces={}
def finish(obj,color):
    if color not in mats:
        m=bpy.data.materials.new(color)
        m.diffuse_color=[(n/255)**2.2 for n in bytes.fromhex(color)]+[1]
        mats[color]=m
    obj.data.materials.append(mats[color])
    pieces.setdefault(kind,[]).append(obj)
    obj.name=kind+'-'+color
    return obj
def make(bm,loc):
    m=bpy.data.meshes.new(kind);bm.to_mesh(m);bm.free()
    o=bpy.data.objects.new(kind,m);bpy.context.scene.collection.objects.link(o)
    o.location=loc
    return o
def box(loc,size,c,r=.035):
    bm=bmesh.new();bmesh.ops.create_cube(bm,size=1)
    for v in bm.verts:v.co=Vector(tuple(a*b for a,b in zip(v.co,size)))
    o=make(bm,loc)
    if r:
        mod=o.modifiers.new('Round edges','BEVEL');mod.width=r;mod.segments=3
    return finish(o,c)
def cyl(loc,r,d,c,axis='Z'):
    bm=bmesh.new()
    bmesh.ops.create_cone(bm,cap_ends=True,cap_tris=False,segments=24,radius1=r,radius2=r,depth=d)
    o=make(bm,loc);o.rotation_euler=(math.pi/2 if axis=='Y' else 0,math.pi/2 if axis=='X' else 0,0)
    return finish(o,c)
def ball(loc,size,c):
    bm=bmesh.new();bmesh.ops.create_uvsphere(bm,u_segments=20,v_segments=12,radius=1)
    o=make(bm,loc);o.scale=size
    return finish(o,c)
cream='FFF6D5';glass='1D4258';shine='4BB2C3';black='263449';silver='99B5BB';red='E34A30';gold='FFB728'
def rod(a,b,w,c):
    vec=Vector(b)-Vector(a)
    obj=box((Vector(a)+Vector(b))/2,(w,w,vec.length),c,0)
    obj.rotation_euler=vec.to_track_quat('Z','Y').to_euler()
    return obj
for kind,body in [('bus','D95127'),('train','118876')]:
    bus=kind=='bus'
    L=2.03 if bus else 2.55
    shell='FFF3CE' if bus else 'DAE2E0'
    box((0,0,.25),(2*L-.12,.82,.29),black,.053)
    box((0,0,.699),(2*L,1,1.082),shell,.108)
    box((0,0,.379),(2*L+.028,1.012,.292),body,.061)
    box((0,0,.859),(2*L+.041,1.02,.56),'192F3A',.06)
    box((0,0,1.205),(2*L-.02,1.024,.15),body if bus else 'ABBAC3',.074)
    box((-.24,0,1.304),(1.32,.69,.134),'D9DDD3',.046)
    for x in [-.52,.056]:
        cyl((x,0,1.377),.228,.026,black)
        cyl((x,0,1.392),.179,.01,'899B9D')
        for j in range(-3,4):box((x+.047*j,0,1.402),(.012,.34,.014),black,0)
    for side in [-1,1]:
        y=side*.51
        box((0,y,.522),(2*L-.04,.018,.058),gold if bus else '70C341',0)
        box((0,y,.2),(2*L-.16,.024,.049),silver,0)
        for j in range(8 if bus else 10):
            x=-L+.302+j*.494
            door=(bus and side==1 and j in [3,7]) or (not bus and j in [1,4,8])
            if door:
                box((x,y,.644),(.497,.032,.996),black,.021)
                for t in [-1,1]:
                    box((x+t*.118,y*1.037,.653),(.219,.024,.932),shell,.01)
                    box((x+t*.118,y*1.066,.828),(.175,.014,.52),'335260',.006)
                    box((x+t*.118,y*1.067,.45),(.176,.015,.06),body,0)
                box((x,y*1.055,.19),(.51,.051,.042),silver,0)
            else:
                box((x,y*1.012,.866),(.448,.021,.457),'375565',.021)
                box((x,y*1.034,.935),(.42,.012,.265),'53879A',.006)
                box((x,y*1.05,1.015),(.41,.011,.028),'92B9BF',0)
                box((x,y*1.054,.799),(.448,.018,.023),black,0)
        for x in [-L+.72,L-.74]:
            for cx in ([x] if bus else [x-.195,x+.195]):
                cyl((cx,.485*side,.219),.225 if bus else .158,.158,'1A2531','Y')
                cyl((cx,.57*side,.219),.139 if bus else .097,.024,silver,'Y')
                cyl((cx,.585*side,.219),.071,.018,'394451','Y')
                if bus:
                    for j in range(6):
                        a=math.tau*j/6
                        cyl((cx+.1*math.cos(a),side*.59,.219+.1*math.sin(a)),.019,.02,black,'Y')
        x=side*(L+.028)
        box((x,0,.872),(.036,.914,.603),black,.028)
        box((x+side*.026,0,.822),(.027,.849,.408),'305364',.012)
        box((x+side*.045,0,.924),(.018,.834,.148),'588499',.006)
        box((x+side*.06,0,1.101),(.019,.654,.131),'191C20',.008)
        for j in range(11):
            box((x+side*.074,(j-5)*.051,1.1),(.015,.035,.038 if j%3 else .069),gold,0)
        box((x,0,.244),(.07,.976,.084),'C6CFCC',.016)
        box((x+side*.044,0,.339),(.049,.207,.111),'185C4B',.005)
        for t in [-1,1]:
            box((x+side*.017,t*.362,.454),(.04,.224,.138),black,.012)
            for d in [-1,1]:cyl((x+side*.053,t*.365+d*.048,.456),.042,.027,'FFEEA5' if side==1 else red,'X')
            rod((x+side*.066,t*.21,.648),(x+side*.066,t*.21+.14,.786),.016,black)
        if bus:
            rod((1.73,y,1.15),(2.049,y*1.35,1.11),.031,black)
            box((2.05,y*1.35,1.026),(.071,.118,.201),black,.033)
            for j in range(5):box((-1.752,y*1.013,.342+j*.034),(.32,.025,.018),black,0)
        else:
            for j in [-1,1]:
                rod((-1.81,j*.189,1.29),(-1.22,j*.189,1.62),.033,black)
                rod((-1.22,j*.189,1.62),(-1.82,j*.189,1.913),.029,black)
            box((-1.82,0,1.913),(.063,1,.04),black,.01)
            box((1.36,0,1.334),(.743,.666,.169),silver,.04)
            box((x+side*.07,0,.823),(.04,.33,.728),shell,.012)
            box((x+side*.098,0,.871),(.018,.277,.411),glass,.006)
kind='walk'
for s in (-1,1):
    ball((s*.17,s*.18,.13),(.265,.145,.132),black)
    ball((s*.1,s*.17,.365),(.15,.15,.28),'386FB1')
    ball((s*-.15,s*.395,.84),(.16,.135,.255),gold)
ball((0,0,.86),(.355,.387,.53),red)
box((-.318,0,.89),(.28,.61,.62),'208E96',.12)
ball((.03,0,1.53),(.499,.51,.476),'FFDAA0')
for s in [-1,1]:
    ball((.481,s*.159,1.55),(.043,.047,.08),black)
    ball((-.02,s*.47,1.54),(.15,.085,.11),'E49864')
cyl((.11,0,1.85),.64,.074,gold)
ball((0,0,1.848),(.51,.51,.266),gold)
kind='tree'
cyl((0,0,.34),.1,.68,'784C37')
ball((0,0,.92),(.49,.49,.557),'58AA4D')
ball((-.1,0,1.176),(.384,.384,.416),'84C856')
kind='ship'
ball((0,0,.33),(1.69,.71,.36),red)
box((-.075,0,.6),(2.94,1.21,.37),glass,.18)
box((-.14,0,.93),(2.13,1.14,.39),cream,.09)
box((.23,0,1.32),(1.14,.95,.45),cream,.1)
box((.23,0,1.39),(1.16,.98,.21),shine,.07)
box((.23,0,1.58),(1.3,1.04,.095),red)
cyl((-.69,0,1.39),.218,.62,red)
cyl((-.69,0,1.71),.224,.135,black)
for i in range(6):
    cyl((i*.34-.93,0,.935),.095,1.162,glass,'Y')
kind='plane'
ball((0,0,1.65),(1.95,.37,.392),cream)
ball((1.28,0,1.8),(.465,.306,.18),glass)
box((-1.505,0,2.087),(.53,.105,.82),red,.045).rotation_euler.y=-.42
for s in [-1,1]:
    box((-.152,s*.941,1.583),(.657,1.97,.135),silver,.062).rotation_euler.z=s*.39
    box((-1.416,s*.379,1.783),(.35,.952,.096),gold,.041).rotation_euler.z=s*.38
    cyl((.115,s*1.05,1.412),.18,.65,red,'X')
    cyl((.452,s*1.05,1.412),.139,.032,glass,'X')
    for i in range(6):
        ball((i*.28-.75,s*.346,1.74),(.078,.033,.062),shine)
# Regional miniatures, exported in the same batch as the rolling stock.
def stepped(z,w,d,W,D,h,c):
    verts=[(sx*l,sy*b,z+t) for t,l,b in [(0,w,d),(h,W,D)] for sx,sy in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    faces=[(0,3,2,1),(4,5,6,7)]+[(k,(k+1)%4,(k+1)%4+4,k+4) for k in range(4)]
    mesh=bpy.data.meshes.new('Roof');mesh.from_pydata(verts,[],faces);mesh.update()
    o=bpy.data.objects.new('Roof',mesh);bpy.context.scene.collection.objects.link(o);finish(o,c)
def pagodaRoof(z,w,d,h,c):
    stepped(z,w,d,w*.72,d*.65,h*.31,c)
    stepped(z+h*.31,w*.72,d*.65,w*.46,.04,h*.69,c)
    for s in [-1,1]:
        rod((-w,s*d,z),(w,s*d,z),.074,'303F46')
        for i in range(-13,14):
            a=i/13
            rod((w*a,s*d,z+.018),(w*a*.72,s*d*.65,z+h*.31+.018),.022,'60727A')
            rod((w*a*.72,s*d*.65,z+h*.31+.018),(w*a*.46,.04*s,z+h+.018),.022,'516775')
        for k in [-1,1]:
            rod((w*k,s*d,z),(w*k*1.06,s*d*1.046,z+.137),.079,c)
            rod((w*k,s*d,z),(w*.72*k,s*d*.65,z+h*.31),.074,silver)
            rod((w*.72*k,s*d*.65,z+h*.31),(w*.46*k,0,z+h),.074,silver)
    rod((-w*.57,0,z+h),(w*.57,0,z+h),.118,c)
for kind in ['matsue','osaka','hall']:
    hall=kind=='hall';blackwall=kind=='matsue'
    roof='246B5D' if kind=='osaka' else '344858'
    stepped(0,2.25,2,1.95,1.74,.77,'757575' if not hall else 'B5AB95')
    if not hall:
        for level in range(4):
            extent=2.25-level*.076
            for side in [-1,1]:
                for j in range(11):
                    x=(j-5)*extent*.181
                    g=['76736D','838484','6B6A68','95928A'][(j*13+level)%4]
                    box((x,side*(extent-.249),.093+level*.183),(.173*extent,.073,.177),g,0)
                    box((side*extent,x*.86,.093+level*.183),(.073,.152*extent,.177),g,0)
    else:
        for j in range(6):
            box((0,-3.18-j*.17,.73-j*.11),(2.36,.41,.134),'ADA08B',.018)
        for side in [-1,1]:
            box((0,side*3.11,.69),(8.195,.76,.15),'796456',0)
            for j in range(-5,6):
                cyl((j*.717,side*3.15,1.73),.084,2.03,'8A3724')
                for z in [.86,2.58]:cyl((j*.717,side*3.15,z),.115,.193,'BD7A40')
    for floor in range(2 if hall else 5):
        w=(3.7-.65*floor if hall else 1.93-.256*floor)
        z=.74+floor*(1.93 if hall else .864)
        d=w*.79;h=2.02 if hall else .887
        box((0,0,z+h*.5),(2*w,2*d,h),'642F22' if hall else ('4A4140' if blackwall else 'FFF3DD'),.02)
        for s in [-1,1]:
            for k in range(-3,4):
                p=k*w*.282
                if hall:
                    box((p,(d+.036)*s,z+h*.5),(.17,.132,h),'A84322',0)
                    box((p+.33,(d+.044)*s,z+h*.688),(.427,.088,.547),'E3C996',0)
                else:
                    box((p,(d+.03)*s,z+h*.61),(.124,.083,h*.35),'19252E',0)
                    box(((w+.022)*s,p*.78,z+h*.61),(.068,.11,h*.35),'19252E',0)
            box((0,s*d,z+h*.87),(w*2+.083,.14,.117),'C79146' if hall else 'F6ECDB',0)
            box((w*s,0,z+h*.87),(.133,d*2,.117),'C79146' if hall else 'E1DAC9',0)
        if not hall and floor in [1,3,4]:
            for side in [-1,1]:
                box((0,side*d*1.04,z+h*.21),(w*2.25,.196,.088),'312820',0)
                box((0,side*d*1.11,z+h*.41),(w*2.25,.053,.054),gold if kind=='osaka' else 'B6552E',0)
                for j in range(-5,6):box((j*w*.2,side*d*1.11,z+h*.33),(.031,.038,.179),'715034',0)
        pagodaRoof(z+h,w*1.24,d*1.267,.79 if not hall else 1.67,roof)
        if not hall and floor in [1,3]:
            for side in [-1,1]:
                a=w*.48
                for s in [-1,1]:
                    rod((a*s,side*d*1.27,z+h+.01),(0,side*d*1.27,z+h+.39),.099,'F4E8D0')
                    rod((a*s,side*d*1.34,z+h+.09),(0,side*d*1.34,z+h+.47),.116,roof)
                box((0,side*d*1.17,z+h+.099),(a,.244,.182),'332E27',0)
    for s in [-1,1]:
        rod((s*w*.51,0,z+h+(.79 if not hall else 1.67)),(s*w*.65,0,z+h+(1.123 if not hall else 2.15)),.131,gold)
kind='tokyo'
levels=[(0,4.35),(2.15,3.32),(4,2.51),(6,1.873),(8,1.393),(10,1.14),(12,.923),(14,.783),(16,.65),(18,.495),(20,.431),(22,.375),(24,.246)]
for j,((z,r),(b,q)) in enumerate(zip(levels,levels[1:])):
    c='F4431E' if j<4 or j%2==0 else 'FFF7EC'
    for sx,sy in [(-1,-1),(-1,1),(1,-1),(1,1)]:
        rod((sx*r,sy*r,z),(sx*q,sy*q,b),.19,c)
        rod((sx*r,sy*r,z),(-sx*q,sy*q,b),.095,c)
        rod((sx*r,sy*r,z),(sx*q,-sy*q,b),.095,c)
        if sx==1:rod((r,sy*q,b),(-r,sy*q,b),.131,c)
        if sy==1:rod((sx*q,r,b),(sx*q,-r,b),.131,c)
box((0,0,1.3),(5.4,5.4,2.6),cream,.04)
for z,r in [(11,1.67),(21,.94)]:
    box((0,0,z),(2*r,2*r,1.23),cream,.106)
    box((0,0,z),(2*r+.05,2*r+.05,.72),glass,.106)
for j in range(5):cyl((0,0,24.47+j*.91),.217-.033*j,1,red if j%2==0 else cream)
kind='kyoto'
box((0,0,1.745),(5.84,4.71,3.49),cream,.046)
for j in range(7):box((0,0,.566+j*.406),(5.91,4.77,.199),glass,.038)
for j in range(15):cyl((0,0,3.661+j*.432),.412+1.07*(1-j/15)**3,.461,'FFFBEA')
for j,c in enumerate([red,cream,glass,cream,red]):cyl((0,0,10.14+.267*j),1.08+.15*math.sin(j*.8),.268,c)
for j in range(8):cyl((0,0,11.42+j*.301),.366-.038*j,.31,red if j%2==0 else cream)
# Tsukuba, metres in a local frame aligned with the long axis of the streets.
# The two origins are offsets (160,-202) and (325,324) from tile 58274/25716.
from mathutils import Matrix
def align_block():
    rot=Matrix.Rotation(math.radians(29.35),4,'Z')
    for o in pieces[kind]:
        o.location=rot.to_3x3()@o.location
        o.rotation_euler=(rot.to_3x3()@o.rotation_euler.to_matrix()).to_euler()
def facade(x,y,w,d,h,levels,c):
    box((x,y,h/2),(w,d,h),c,.26)
    for j in range(levels):
        z=(j+.54)*h/levels
        box((x,y,z),(w+.18,d+.18,h/levels*.54),glass,0)
        box((x,y,z-h/levels*.29),(w+.54,d+.54,.27),silver,0)
    for s in [-1,1]:
        for j in range(int(w/4)+1):
            box((x+w*(j/int(w/4)-.5),y+s*(d/2+.12),h/2),(.42,.56,h),c,0)
        for j in range(int(d/4)+1):
            box((x+s*(w/2+.12),y+d*(j/int(d/4)-.5),h/2),(.56,.42,h),c,0)
    box((x,y,h+.2),(w+.9,d+.9,.48),c,0)
    box((x,y,h+.48),(w-.4,d-.4,.14),'8696A2',0)
    for j in range(4):
        box((x+w*.19,y+(j-1.5)*2.7,h+1.16),(3.6,2.1,1.35),'DDE8EA',.1)
        cyl((x+w*.19,y+(j-1.5)*2.7,h+1.86),.82,.12,'647789')
def grove(x,y,n,dx,dy):
    for j in range(n):
        a,b=x+j*dx,y+j*dy
        h=5.8+math.sin(j*1.4)*1.3
        box((a,b,h*.39),(.58,.58,h*.78),'614B39',0)
        bm=bmesh.new();bmesh.ops.create_icosphere(bm,subdivisions=2,radius=1)
        o=finish(make(bm,(a,b,h)),['598544','559857','7FA749','497E42','93B754'][j%5])
        o.scale=(h*.55,h*.58,h*.77)
def frustum(x,y,z,r1,r2,h,c):
    bm=bmesh.new()
    bmesh.ops.create_cone(bm,cap_ends=True,segments=32,radius1=r1,radius2=r2,depth=h)
    finish(make(bm,(x,y,z+h/2)),c)
kind='expo'
facade(-5,25,115,26,13,2,'E9E8DA')
facade(46,-8,30,52,15,3,'EFE9D9')
box((43,-34,7.7),(19,15,15.4),'D4D5C9',.2).rotation_euler.z=-.78
# Planetarium projecting into the pond.
for z,r,h,c in [(4.3,18,8.6,'B9C5CC'),(7,18.2,2.4,glass),(8.8,18.8,1.3,cream)]:
    cyl((-33,11,z),r,h,c)
for j in range(12):
    a,b=math.pi*j/24,math.pi*(j+1)/24
    frustum(-33,11,9.4+14*math.sin(a),18.4*math.cos(a),18.4*math.cos(b),14*(math.sin(b)-math.sin(a)),['F8F5E7','EDEDE6'][j%2])
for j in range(17):
    a=j*math.pi/16
    for k in range(8):
        def shell(t):
            r=18.44*math.cos(t)
            return -33+r*math.cos(a),11-r*math.sin(a),9.48+14*math.sin(t)
        rod(shell(k*math.pi/16),shell((k+1)*math.pi/16),.19,'BBC3C6')
# Outdoor H-II exhibit. Main stage, paired solid boosters, fairing and plumbing.
x,y=9,-36
cyl((x,y,.98),10.4,1.96,'D7D4C3')
for z,h,r,c in [(0,3,2.1,black),(3,5,2.52,cream),(8,18,2.5,'F08020'),(26,4,2.53,'263249'),(30,7.5,2.5,'F88E27'),(37.5,8,2.56,'FAFAF2')]:
    cyl((x,y,2+z+h/2),r,h,c)
for z in [3,7.9,25.8,29.9,37.5,38.4,45]:
    cyl((x,y,z+2),2.59,.28,'65717E')
frustum(x,y,47.5,2.56,1.6,2.7,cream)
frustum(x,y,50.2,1.6,.04,1.8,cream)
cyl((x,y-2.54,43),.83,.16,'DC3123','Y')
for s in [-1,1]:
    a=x+3.48*s
    cyl((a,y,14.2),1.07,24.4,'FDF9F1')
    frustum(a,y,26.4,1.07,.06,3.45,cream)
    for z in [3,5,10,15,20,25.8]:cyl((a,y,z),1.11,.42,black if z<6 else red)
    rod((x+s*1.82,y-1.82,5),(x+s*1.82,y-1.82,39),.3,silver)
    for z in [7,22]:rod((a,y,z),(x,y,z),1.1,'D2D8D9')
for j in range(5):
    box((0,-10+4*j,4.1),(16,3,1.3),'94B9C9',0)
    for s in [-1,1]:box((s*7,-10+4*j,2),(.46,.46,4),cream,0)
# Exhibition forecourt, entrance bays and a short colonnade at the east wing.
box((5,-22,1.1),(44,69,.28),'D1CAB8',0)
for i in range(9):
    box((-16+i*5,-22,1.26),(.19,69,.045),'F1F0DD',0)
for i in range(7):
    box((5,-52+i*10,1.27),(44,.19,.045),'F1F0DD',0)
for j in range(6):
    box((0,-18+j*1.55,1.38+j*.22),(16,1.6,.28),'EFE4CF',0)
for s in [-1,1]:
    for j in range(6):
        box((s*7,-18+j*2.7,2.92),(.4,.4,3.56),silver,0)
    box((s*7,-11,4.8),(.52,17,.38),cream,0)
for j in range(6):
    box((36+j*2.8,-42.1,8),(1.8,.6,10),'79B7C4',0)
for j in range(9):
    a=j*math.pi/4.5
    b,c=x+11*math.cos(a),y+11*math.sin(a)
    cyl((b,c,1.96),.19,1.5,black)
    rod((b,c,2.59),(x+11*math.cos(a+.7),y+11*math.sin(a+.7),2.59),.16,silver)
grove(30,-54,6,5,0)
grove(-64,-15,7,4.9,-3.1)
for j in range(5):
    box((-15,-14-j*9,1.57),(1.7,4,.52),'B4976A',.08)
    box((-15.8,-14-j*9,2.18),(.22,4,1.1),'8B6747',0)
# Low pools of shade beneath the colonnade, and the display's long shadow.
box((0,-9,1.32),(14,15,.09),'A1A294',0)
rod((x-8,y+4,1.34),(x-24,y+12,1.34),.21,'969888')
box((x-17,y+8,1.35),(18,4.3,.09),'97998F',0).rotation_euler.z=-.45
grove(-79,-1,10,5.1,-4.2)
grove(64,-51,11,1.8,6.5)
grove(-68,43,20,7,0)
grove(-16,-36,6,4,-4)
align_block()
kind='forum'
stone='D6C6AE'
box((0,0,1.14),(54,84,.31),'BCAFA0',0)
box((43.5,66,1.08),(48,70,.18),'82858A',0)
for side in [27,60]:
    for i in range(4):
        box((side,40+i*15,1.205),(5.2,.33,.05),cream,0)
    for i in range(10):
        box((side+(5 if side==27 else -5),40+i*6,1.205),(.29,3.6,.05),cream,0)
box((43.5,64,1.4),(16,49,.55),'C6BEAE',.25)
grove(43,45,6,0,7.6)
for a,b,livery in [(26,47,'CC4A35'),(61,64,'26929B'),(26,78,'258398')]:
    box((a,b,2.89),(2.86,11.8,3.3),'FFFAE1',.25)
    box((a,b,3.34),(2.94,11.91,1.54),glass,.1)
    box((a,b,2.36),(2.98,11.89,.58),livery,0)
    box((a,b,4.68),(2.3,5.54,.49),silver,.1)
    for s in [-1,1]:
        for j in range(6):box((a+s*1.49,b-4.6+j*1.84,3.38),(.08,.14,1.57),black,0)
        for dy in [-3.6,3.6]:cyl((a+s*1.46,b+dy,1.77),.61,.22,black,'X')
facade(-34,7,19,96,20,5,'C7BAB0')
facade(-39,51,26,40,13,3,'EFE4D3')
facade(45,-13,34,35,24,6,'C4B29C')
facade(49,15,20,21,13,3,'BFB7B3')
for j in range(4):
    box((-24,45-j*23,9.4),(5,7,18.8),'918985',.13)
    for k in range(3):box((-21.4,45-j*23,5+k*4),(.45,4.3,2.4),glass,0)
# Sunken oval, stepped stone seating, inlaid paving and fountain.
for i in range(13):
    r=1+.028*i
    for j in range(48):
        def rim(t):return 17.5*r*math.cos(t),27.5*r*math.sin(t),1.5+i*.36
        a,b=rim(j*math.pi/24),rim((j+1)*math.pi/24)
        plank=box((Vector(a)+Vector(b))/2,(math.dist(a,b)+.13,1.1,.48),['E3D4BA','C1AC98'][i%2],0)
        plank.rotation_euler.z=math.atan2(b[1]-a[1],b[0]-a[0])
cyl((0,0,.73),1,1.46,'978579').scale=(18,28,1)
for j in range(16):
    a=j*math.pi/8
    rod((0,0,1.48),(17*math.cos(a),27*math.sin(a),1.48),.41,'FFF4E1')
for r,z,c in [(10,1.62,stone),(9,1.82,'269BAF'),(3,2.1,'BAAB95'),(2,2.36,'74D9DD')]:
    cyl((0,0,z),r,.32,c).scale.y=1.45
for j in range(12):
    a=j*math.pi/6
    def jet(t):return (2+t*5)*math.cos(a),(2+t*7)*math.sin(a),2.4+12*t*(1-t)
    for k in range(7):rod(jet(k/7),jet((k+1)/7),.21,'B8F3F9')
def deck(x,y,w,d):
    box((x,y,5.74),(w,d,.97),stone,0)
    for s in [-1,1]:
        b=x+s*(w/2-.23)
        box((b,y,7.36),(.29,d,.29),silver,0)
        for i in range(int(d/4)+1):box((b,y-d/2+i*4,6.7),(.19,.21,1.2),black,0)
    for i in range(int(d/16)+1):box((x,y-d/2+2+i*16,2.8),(w*.33,1.68,5.6),'BDAF9F',0)
deck(27,-33,7,143)
deck(-16,74,10,90)
for j in range(21):
    box((-5,59-j*.68,1.04+j*.248),(8.6,.72,.29),'E6D6BB',0)
for x in [-9,-1]:
    rod((x,59,2.24),(x,45.4,7.22),.25,black)
    for j in range(6):
        box((x,59-j*2.72,1.62+j*.99),(.21,.21,1.25),black,0)
for s in [-1,1]:
    box((0,41*s,5.7),(51,9,1.04),stone,0)
    for i in range(8):
        box((i*6.1-21,41*s,6.24),(.17,9,.06),'948777',0)
        x=i*6.1-21
        if i%2==0:
            cyl((x,44*s,8.38),.18,4.42,'473F38')
            ball((x,44*s,10.69),(.67,.67,.67),cream)
# Open-sided bus platforms, with a clear roadway between the shelter roofs.
for side in [20,67]:
    for i in range(8):
        b=38+i*8
        box((side,b,4.84),(5.8,7.91,.51),'F5EDDF',.14)
        box((side,b,2.6),(.41,.41,5.2),silver,0)
        box((side,b,4.47),(5.91,7.8,.36),'008D8F',0)
        box((side,b,1.05),(1.6,3,.36),'C88448',0)
        if i%2==1:box((side-1.1,b,2.6),(.18,2.75,1.12),'214460',0)
for j in range(9):
    t=math.pi*j/8
    x,y=43.5+23.5*math.cos(t),97+13*math.sin(t)
    box((x,y,4.84),(10,5.9,.55),cream,0).rotation_euler.z=math.atan2(13*math.cos(t),-23.5*math.sin(t))
    box((x,y,2.4),(.38,.38,4.8),silver,0)
grove(-55,-40,16,0,8)
grove(14,46,8,0,8)
grove(-16,-49,6,7,0)
align_block()
bpy.context.view_layer.update()
bpy.context.preferences.filepaths.save_version=0
deps=bpy.context.evaluated_depsgraph_get()
with open(dest/'fleet.mesh','wb') as f:
    for kind,group in pieces.items():
        data=bytearray()
        for o in group:
            ev=o.evaluated_get(deps)
            mesh=ev.to_mesh()
            mesh.calc_loop_triangles()
            base=bytes.fromhex(o.data.materials[0].name)
            for t in mesh.loop_triangles:
                vs=[ev.matrix_world@mesh.vertices[i].co for i in t.vertices]
                normal=(vs[1]-vs[0]).cross(vs[2]-vs[0]).normalized()
                light=.7+.3*max(0,normal.dot(Vector((.44,-.55,.71))))
                for v in vs:data.extend(struct.pack('<fffBBBB',v.x,v.z,-v.y,*[int(a*light) for a in base],255))
            ev.to_mesh_clear()
        f.write(struct.pack('<i',len(data)//16))
        f.write(data)
for i,(piece,items) in enumerate(pieces.items()):
    coll=bpy.data.collections.new(piece)
    bpy.context.scene.collection.children.link(coll)
    for o in items:
        bpy.context.scene.collection.objects.unlink(o)
        coll.objects.link(o)
        o.location.y+=i*3 if i<6 else (28 if i<11 else 205)
        if i>=6:o.location.x+=(i-8)*17 if i<11 else (i-11.5)*360
    print(piece,len(items),flush=True)
bpy.ops.wm.save_as_mainfile(filepath=str(dest/'Fleet.blend'),compress=True)
