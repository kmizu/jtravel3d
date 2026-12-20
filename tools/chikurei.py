"""Chikurei 04. Riveted tin clocks, stationmaster's peaked cap, steam chest,
old railcar paint, breaker's mitts and the huge key of a clockwork toy."""
pine='0D5B5B'; lacquer='12847B'; lip='49BAA6'; shadow='08353C'
soot='182430'; tyre='16222B'; carbon='0C141B'; iron='3B515A'
tomato='BC301D'; lightred='F55122'; oxide='802525'; caramel='C77926'
enamel='FFE4AC'; brass='EEA83A'; copper='B75B2A'; foil='FFE59A'; buff='DED2A9'
lamp='FFF5A4'
lit.append(lamp)
def lathe(x,z,steps,c,n=32):
    for (a,r),(b,q) in zip(steps,steps[1:]):
        cy(x,(a+b)*.5,z,r,b-a,c,n,q)
def globe(x,y,z,rx,ry,rz,c,n=18,m=10):
    def loop(a):
        return [(x+rx*cos(a)*cos(tau*j/n),y+ry*sin(a),z-rz*cos(a)*sin(tau*j/n)) for j in range(n)]
    skin([loop(-pi*.5+.001+(pi-.002)*k/m) for k in range(m+1)],c)
def ringbolts(x,y,z,r,count=22,col=brass,k=.047):
    for j in range(count):
        a=tau*j/count
        tube((x+r*sin(a),y,z+r*cos(a)),(x+(r+.036)*sin(a),y,z+(r+.036)*cos(a)),k,col,6)
def hose(path,r,c,n=10):
    for a,b in zip(path,path[1:]):tube(a,b,r,c,n)
    for a in path[1:-1]:globe(*a,r*1.01,r*1.01,r*1.01,c,10,6)
def vent(x,y,z,w,h,count):
    box(x,y,z,w,h,.18,caramel,.062)
    box(x,y,z+.09,w-.095,h-.087,.1,carbon,.05)
    for k in range(count):
        box(x+w*.79*(k/(count-1)-.5),y,z+.16,w*.49/count,h-.11,.075,buff,.031)
def pin(x,y,z,r):
    cz(x,y,z,r,.07,soot,10)
    cz(x,y,z+.043,r*.76,.065,foil,6)
def stencil4(x,y,z,k):
    # 四, modeled in relief, on the cast builder's plate
    for s in [-1,1]:
        box(x+.404*k*s,y,z,.092*k,.74*k,.042,foil)
        box(x,y+.325*k*s,z,.8*k,.092*k,.042,foil)
    for a,b in [((-.128,.31),(-.128,.12)),((-.128,.12),(-.19,-.059)),((-.19,-.059),(-.33,-.185)),((.116,.309),(.116,-.068)),((.116,-.068),(.18,-.108)),((.18,-.108),(.35,-.108))]:
        tube((x+a[0]*k,y+a[1]*k,z),(x+b[0]*k,y+b[1]*k,z),.05*k,foil,6)
part('core')
# Barrel with copper hoops, ivory flashes, and the flywheel of the main motor.
lathe(0,0,[(4.01,.96),(4.14,1.24),(4.54,1.24),(4.75,.94)],pine)
for y in [4.16,4.54]:cy(0,y,0,1.27,.084,brass,32)
ringbolts(0,4.32,0,1.24,26)
for j in range(5):
    cy(0,4.77+j*.143,0,1.06,.135,iron if j%2 else carbon,24)
    cy(0,4.71+j*.143,0,1.092,.037,copper,24)
lathe(0,0,[(5.29,1.12),(5.55,1.49),(5.95,1.72),(6.35,1.83),(6.96,1.83),(7.26,1.72),(7.57,1.31),(7.64,.89)],lacquer,40)
for y,r,h,c in [(5.46,1.405,.112,shadow),(5.6,1.558,.11,brass),(5.72,1.638,.063,enamel),(6.28,1.856,.074,enamel),(6.48,1.866,.24,enamel),(7.04,1.84,.12,pine),(7.26,1.735,.087,caramel),(7.57,1.31,.09,brass)]:
    cy(0,y,0,r,h,c,40)
ringbolts(0,7.048,0,1.84,36,foil)
ringbolts(0,5.86,0,1.695,32,brass)
cy(0,7.71,0,.82,.34,soot)
cy(0,7.739,0,.91,.13,brass,24)
for s in [-1,1]:
    # locomotive funnels, cab steps, handrails, whistles
    x=s*1.65
    lathe(x,-1.12,[(5.16,.337),(5.56,.472),(6.9,.472),(7.18,.262),(7.76,.262),(8.24,.477),(8.46,.477)],soot,20)
    cy(x,8.479,-1.12,.495,.119,brass,24)
    cy(x,8.545,-1.12,.395,.02,carbon,24)
    for i in range(4):cy(x,5.34+i*.449,-1.12,.498,.083,copper)
    for j in range(3):
        a=x+s*(.13*j-.11)
        cy(a,7.38,-.71,.058,.75+.31*j,brass,10)
        cy(a,7.78+.148*j,-.71,.092,.053,foil,10)
    cy(s*.79,6.25,-1.57,.54,2.24,iron)
    cy(s*.79,5.31,-1.57,.61,.52,tyre,16,.36)
    cy(s*.79,5.02,-1.57,.52,.09,hot)
    for i in range(4):cy(s*.79,7.33-i*.35,-1.57,.568,.095,caramel)
    hose([(s*.87,7.51,.76),(s*1.38,7.39,1.14),(s*1.68,7.04,1.22),(s*1.68,6.27,1.24),(s*1.3,5.85,1.25)],.094,brass)
    for i in range(3):
        box(s*1.349,6.55+i*.14,1.348,.348,.062,.1,soot,.016)
    hose([(s*.74,4.55,.85),(s*1.19,4.81,.95),(s*1.36,5.17,.952),(s*1.17,5.68,.92)],.132,ink)
    for i in range(5):
        cy(s*(1.25+.094*sin(i*.77)),4.83+i*.142,.946,.163,.071,brass,10)
    for i in range(2):
        cz(s*(1.08+i*.306),6.1,1.47,.151,.19,soot)
        cz(s*(1.08+i*.306),6.1,1.581,.106,.063,hot if i else lamp)
# Clockwork key high on the back, with a square arbor.
part('key')
cz(0,7.16,-2.06,.36,1.47,copper,12)
cz(0,7.16,-2.76,.46,.23,brass,12)
for s in [-1,1]:
    tube((0,7.16,-2.86),(s*1.73,7.16,-2.86),.193,caramel)
    hoop(s*2.56,7.16,-2.86,.84,.171,brass,24)
    hoop(s*2.56,7.16,-2.86,.866,.048,foil,24)
part('core')
# Power wheel and red enamel service number 4.
cz(0,6.45,1.647,1.12,.43,shadow,40)
cz(0,6.45,1.84,1.05,.29,copper,40)
cz(0,6.45,1.994,1.006,.08,brass,40)
bolts(0,6.45,2.055,.959,18,.045,soot)
wheel(0,6.45,2.063,.88)
for x in [-.63,.63]:
    box(x,4.36,1.04,.49,.39,.214,oxide,.039)
box(0,4.36,1.26,1.18,.862,.24,brass,.081)
box(0,4.36,1.4,1.042,.746,.061,tomato,.027)
stencil4(0,4.36,1.45,.8)
for x in [-.446,.446]:pin(x,4.36,1.443,.046)
part('head')
# Tin cab, cast cheeks, twin round headlamps under an old railway cap.
lathe(0,0,[(7.73,.74),(7.88,1.035),(8.16,1.173),(9.18,1.173),(9.41,.88)],pine)
box(0,8.56,.66,2.05,1.514,1.28,enamel,.231)
box(0,8.72,1.174,1.99,.886,.51,soot,.195)
vent(0,8.037,1.37,1.35,.415,9)
for s in [-1,1]:
    x=s*.53
    for r,z,c in [(.46,1.34,shadow),(.421,1.414,caramel),(.37,1.498,brass),(.296,1.566,carbon),(.246,1.612,lamp)]:
        cz(x,8.724,z,r,.108,c,32)
    globe(x,8.724,1.669,.216,.216,.061,lamp)
    for j in [-1,1]:pin(.857*s,8.128+j*.131,1.277,.055)
    # Enameled red cheeks with inset pressure valves
    cx(s*1.103,8.55,.05,.576,.386,oxide,24)
    cx(s*1.333,8.55,.05,.49,.159,lightred,24)
    cx(s*1.426,8.55,.05,.349,.063,brass,24)
    cx(s*1.474,8.55,.05,.209,.068,iron,20)
    cy(s*1.31,9.079,.01,.111,.43,brass)
    cy(s*1.31,9.538,.01,.042,.653,iron,8)
    globe(s*1.31,9.897,.01,.146,.146,.146,tomato)
    # small angled eyebrow at the top edge of each lens
    blade(s,[(.039,8.915),(.99,9.181),(.89,9.025),(.141,8.788)],1.68,.093,caramel,.012)
cz(0,8.436,1.522,.171,.29,tomato,12,.116)
lathe(0,0,[(9.087,1.146),(9.22,1.19),(9.36,1.326),(9.547,1.38),(9.69,1.22),(9.83,.64),(9.846,.19)],lacquer,36)
cy(0,9.247,0,1.24,.237,soot,36)
cy(0,9.3,0,1.273,.067,brass,36)
cy(0,9.55,0,1.395,.05,lip,36)
globe(0,9.143,.9,1.227,.093,1.116,tyre,36,8)
globe(0,9.183,.9,1.239,.091,1.126,shadow,36,8)
cz(0,9.444,1.359,.316,.163,brass,24)
cz(0,9.444,1.456,.256,.091,tomato,24)
stencil4(0,9.444,1.53,.412)
for s in [-1,1]:
    for j in range(3):box(s*(.379+j*.089),9.491-j*.054,1.322,.19,.049,.105,foil,.008)
cy(0,9.865,0,.208,.083,brass)
for s in [-1,1]:
    tag='L' if s<0 else 'R'
    part('arm'+tag)
    x=s*2.594
    cx(s*2.247,6.832,0,.54,1.7,tyre)
    for i in range(6):
        cy(x,5.41+i*.171,0,.564,.168,iron,20,.49)
        cy(x,5.51+i*.171,0,.513,.051,steel,20)
    # Round buoys on the shoulders, with bullseyes and a whistle pipe
    lathe(x,0,[(6.31,.86),(6.43,1.042),(7.19,1.042),(7.48,.936),(7.71,.674),(7.83,.31),(7.85,.055)],tomato,28)
    cy(x,6.48,0,1.093,.163,oxide,28)
    cy(x,6.65,0,1.056,.073,brass,28)
    cy(x,7.05,0,1.055,.148,enamel,28)
    ringbolts(x,6.814,0,1.045,22,foil)
    cx(s*3.57,6.99,0,.522,.214,soot,20)
    cx(s*3.73,6.99,0,.43,.123,brass,20)
    cx(s*3.808,6.99,0,.266,.091,pine,20)
    for i in range(3):
        box(x,7.22+i*.126,.971-i*.055,.714-i*.126,.06,.09,oxide,.019)
    part('fist'+tag)
    cx(x,5.168,0,.489,1.198,tyre)
    for i,c in enumerate([iron,brass,soot,caramel]):cx(s*(3.18+i*.066),5.168,0,.44-i*.104,.097,c)
    lathe(x,0,[(3.44,.63),(3.54,.847),(3.88,.91),(4.68,.713),(4.87,.524)],pine,24)
    for h,r,c in [(4.76,.67,brass),(4.64,.746,lip),(3.89,.924,enamel),(3.73,.931,caramel),(3.57,.882,brass)]:
        cy(x,h,0,r,.099,c,28)
    ringbolts(x,4.01,0,.872,18,brass)
    vent(x,4.33,.798,.88,.421,6)
    for i in [-1,1]:cy(x+s*.671,4.25,i*.37,.127,1.13,brass,10)
    cy(x,3.385,0,.57,.26,rub,16)
    # Riveted striking mitts
    box(x,2.875,.062,1.287,.986,1.177,oxide,.25)
    for j in range(4):
        a=x+s*(j-1.5)*.325
        box(a,2.971,.549,.32,.663,.547,tomato,.112)
        box(a,2.544,.386,.323,.334,.61,lightred,.09)
        pin(a,3.046,.817,.087)
    globe(s*1.97,2.973,.35,.29,.42,.412,lightred)
    part('leg'+tag)
    x=.886*s
    for j in range(7):
        cy(x,2.91+j*.177,0,.625,.175,tyre,20,.544)
        cy(x,2.989+j*.177,0,.601,.056,steel,20)
    part('shin'+tag)
    cx(x,2.64,0,.49,1.23,soot)
    for i,col in enumerate([iron,brass,tyre,steel]):cx(s*(1.48+.058*i),2.628,0,.465-.098*i,.083,col)
    lathe(x,0,[(.64,.78),(.94,.79),(2.049,.684),(2.334,.617)],lacquer,24)
    for h,r,c in [(.93,.843,shadow),(1.06,.799,brass),(1.79,.724,enamel),(1.934,.721,enamel),(2.183,.69,pine)]:
        cy(x,h,0,r,.088,c,24)
    ringbolts(x,1.198,0,.773,18)
    for r,z,col in [(.594,.56,pine),(.502,.66,brass),(.401,.731,soot),(.278,.805,tomato),(.122,.897,brass)]:
        cz(x,2.478,z,r,.184,col,24)
    bolts(x,2.478,.832,.432,10,.036,buff)
    for i in range(3):box(x,1.351+.118*i,.731,.743,.064,.101,shadow,.02)
    part('foot'+tag)
    box(x,.184,.37,1.697,.362,2.91,tyre,.156)
    box(x,.375,.39,1.69,.216,2.85,caramel,.099)
    box(x,.55,.276,1.643,.416,2.64,oxide,.161)
    globe(x,.556,.711,.831,.594,1.105,tomato,24)
    for j in range(7):pin(x+(j-3)*.192,.353,1.806,.049)
    for j in range(3):box(x,.99-j*.083,1.123+j*.176,.872,.076,.158,lightred,.025)
    cy(x,.064,0,.628,.135,hot)
