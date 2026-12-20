# Underground site. Common local axes with the rotating cap above the shaft.
rng=random.Random(426)
def polar(r,a,y):return (r*cos(a),y,r*sin(a))
def rail(r,y,t,c,n=40):hoop(0,y,0,r,t,c,n,True)
def brace(r,h,y,n,c):
 for i in range(n):
    a=i*tau/n;b=(i+1)*tau/n
    tube(polar(r,a,y),polar(r,b,y+h),.098,c,5)
    tube(polar(r,a,y+h),polar(r,b,y),.098,c,5)
part('platform')
for y,r,d,col in [(-1.58,4.75,1.68,ink),(-1.4,5.17,.29,alloy),(-1.25,5.15,.07,teal),(-.83,5.54,.65,nav),(-.55,5.58,.135,gold),(-.35,5.66,.28,rub),(-.19,5.73,.073,ice),(-.102,5.77,.19,steel),(-.04,5.31,.08,alloy)]:
 cy(0,y,0,r,d,col,48)
for i in range(48):
 a=tau*i/48
 tube(polar(4.55,a,.008),polar(5.31,a+.056,.008),.086,gold if i%2 else ink,5)
 tube(polar(5.4,a,-.53),polar(5.4,a,-1.25),.081,steel,6)
for r in [2.6,2.77,4.37,5.55]:rail(r,.015,.033,ice if r==2.77 else ink,48)
for s in [-1,1]:
 part("platform")
 for i in range(6):box(s*(1.7+i*.42),.024,0,.09,.03,5.6,nav)
 # Four retractable service locks on separate hydraulic carriages.
 for j,y in enumerate([.81,4.16,7.05]):
    part('lock'+str(j)+('L' if s<0 else 'R'))
    a=1.64 if j==0 else 3.38 if j==1 else 3.65
    bevel(s*(a+.23),y,0,.58,.91,2.76,coral)
    for k in [-1,1]:
        bevel(s*(a-.25),y,k*1.25,1.39,.77,.4,gold)
        for m in range(4):
            x=s*(a-.84+m*.32)
            tube((x,y-.316,k*1.46),(x+s*.26,y+.31,k*1.46),.087,ink,5)
        cz(s*(a+.23),y,k*1.5,.124,.1,hot)
        cx(s*(a+6)/2,y,k*.59,.21,6-a,silver)
        cx(s*5.87,y,k*.59,.32,1.48,alloy)
    bevel(s*6.38,y,0,.87,1.27,2.16,red)
    box(s*6.37,y,1.099,.52,.118,.061,amber)
part('well')
cy(0,-2.88,0,68,1,rub,64)
cy(0,-2.29,0,8,.19,nav,48)
for r in [6.5,8,12,15,27,42]:rail(r,-2.14,.065,teal)
# maintenance towers
for s in [-1,1]:
 for z in [-1.19,1.19]:
    x=6.68*s
    box(x,3.5,z,.62,11.8,.58,alloy)
    box(x,3.5,z+.31,.26,11.78,.056,nav)
    box(x,3.5,z+.36,.079,11.74,.044,amber)
    for i in range(12):box(x,i-1.82,z,.78,.15,.84,steel)
    for i in range(6):
        tube((x,i*1.8-1.9,z),(s*8.05,i*1.8-.1,z),.13,alloy,6)
        tube((x,i*1.8-.1,z),(s*8.05,i*1.8-1.9,z),.13,alloy,6)
    cy(s*8.05,3.3,z,.17,11.4,steel,8)
    cy(s*8.05,9.03,z,.106,.15,hot,8)
 for h in [1.7,5.6,8.7]:
    box(s*7.32,h,0,2.17,.26,3.96,nav)
    box(s*7.32,h,2,2.17,.087,.12,gold)
    for i in range(9):box(s*7.32,h+.29,i*.49-2,.034,.58,.035,silver)
    box(s*7.32,h+.59,0,.065,.052,4,silver)
 for z in [-1,1]:
    for j in range(4):
        a,b=s*(9+j*.32),z*1.1
        cy(a,2.21,b,.136,8.97,red if j%2 else steel,8)
        tube((a,6.69,b),(s*7.,6.69,b),.138,steel,8)
for r,y in [(8.7,12.7),(11.4,13.9),(18,15.1),(30,17.7),(48,19.2)]:
 rail(r,y,.32,alloy)
 rail(r,y+.96,.2,nav)
 rail(r,y-.32,.055,amber if r<10 else ice)
 brace(r,.96,y,40,steel)
# dome, cavern wall, ducts, hoists
for j in range(48):
 a=tau*j/48;b=tau*(j+1)/48
 p=lambda r,t:polar(r,a,t)
 mesh([p(8.5,14),p(63,24),polar(63,b,24),polar(8.5,b,14),p(63,-3),polar(63,b,-3)],[(0,1,2,3),(1,4,5,2)],'0B1427' if j%2 else '13223A')
 tube(p(8.5,13.53),p(62,22.5),.14,alloy,6)
 tube(p(8.6,13.35),p(17,14.76),.038,white,5)
 if j%2==0:
    tube(p(46,19.2),p(23,-2.35),.44,steel,6)
    tube(p(46,19.2),p(42,-2.35),.63,alloy,6)
    tube(p(42,15),p(42,5),.17,ice,5)
    tube(p(42,4.7),p(42,-1.75),.17,hot,5)
    tube(p(34,16.7),p(47,18.62),.11,teal,6)
 for k in range(3):
    tube(p(14+k*11,14.3+k*1.89),p(17+k*11,14.82+k*1.89),.073,amber if j%3==0 else teal,5)
# clear vertical travel from hangar roof to street level
part('shaft')
for k in range(32):
 a=tau*k/32;b=a+tau/32
 p=lambda r,t:polar(r,a,t)
 mesh([p(8.55,13.8),p(8.55,36),polar(8.55,b,36),polar(8.55,b,13.8)],[(3,2,1,0)],nav if k%2 else rub)
 tube(p(8.38,14),p(8.38,36),.14,alloy,6)
 if k%2==0:tube(p(8.2,14),p(8.2,35.8),.067,ice if k%4 else amber,6)
for j in range(10):
 y=14.65+j*2.25
 rail(8.15,y,.175,steel)
 rail(8.1,y+.35,.045,hot if j%3==0 else teal)
rail(8.51,36.11,.14,gold)
# Deep city, three varieties of buildings on a staggered grid.
part('city')
for i in range(-8,9):
 for j in range(-7,8):
    x=i*6.6+1;z=j*7.2+.5
    radius=math.hypot(x,z)
    if -32<z<-12 and -15<x<15:continue
    if 12<z<26 and -11<x<16:continue
    if radius>56 or radius<14 or abs(z-11)<3.5 or abs(z+10)<3.5 or abs(x+17)<3.2:continue
    w,d=rng.uniform(2.35,5.1),rng.uniform(2.59,4.97)
    y=-2.34;h=min(6+radius*.215,rng.uniform(3.3,17))
    floors=int(h/.69)
    fac=rng.choice([nav,'1E3551','2E4456','27334E','183348'])
    window=rng.choice([ice,teal,amber,white])
    box(x,y+h/2,z,w,h,d,fac)
    box(x,y+h,z,w+.17,.26,d+.18,alloy)
    box(x,y+h+.31,z,w*.47,.49,d*.73,steel)
    box(x,y+h+.91,z,.066,1.44,.069,steel)
    box(x,y+h+1.63,z,.136,.147,.136,hot)
    for k in range(1,floors):
        c=window if rng.random()>.29 else alloy
        m=y+.69*k
        if i%3==0:
            box(x,m,z,w+.09,.132,d+.064,c)
        else:
            for s in [-1,1]:
                box(x,m,z+s*(d/2+.018),w*.74,.117,.04,c)
                box(x+s*(w/2+.018),m,z,.04,.117,d*.79,window if k%4==0 else c)
    for s in [-1,1]:
        for v in [-1,0,1]:
            box(x+v*w*.214,y+h*.5,z+s*(d/2+.042),.125,h,.078,nav)
            box(x+s*(w/2+.04),y+h*.5,z+v*d*.214,.105,h,.13,rub)
    if (i+j)%4==0:
        box(x,y+h*.7,z,w+.19,.19,d+.19,hot)
# Life-sciences precinct beneath the park. Light wells, terraced housing,
# elevated inter-lab walkway and two hydroponic conservatories.
part("district")
box(0,-1.98,-22,30,.89,21,alloy)
for s in [-1,1]:
 x=s*7
 for y,r,d,c in [(-.72,4.62,1.64,nav),(.05,4.68,.14,teal),(.5,4.36,.75,steel),(.91,4.48,.17,amber)]:
    cy(x,y,-22,r,d,c,32)
 for j in range(8):
    a,b=j*pi/16,(j+1)*pi/16
    cy(x,1+1.94*(sin(a)+sin(b)),-22,4.26*cos(a),3.88*(sin(b)-sin(a)),['146879','178894','26A2A2','5DBEB5'][j//2],32,4.26*cos(b))
 for i in range(16):
    theta=i*tau/16
    def dome(j):return (x+4.29*cos(j*pi/16)*cos(theta),1+3.9*sin(j*pi/16),-22+4.29*cos(j*pi/16)*sin(theta))
    for j in range(8):tube(dome(j),dome(j+1),.063,white if i%4==0 else silver,5)
 for k in range(4):
    hoop(x,1+3.88*sin(k*pi/8),-22,4.28*cos(k*pi/8),.064,steel,32,True)
 for k in range(5):
    x0=s*(3.35+2.34*k)
    box(x0,2.6,-30,2.26,8.35,3.75,nav)
    for j in range(9):
        y=-.92+.887*j
        box(x0,y,-28.11,2.17,.51,.07,amber if (k+j)%3 else teal)
        box(x0,y-.26,-27.95,2.23,.11,.44,steel)
        for t in [-1,0,1]:box(x0+t*.6,y,-28.02,.076,.59,.08,ink)
    box(x0,6.85,-30,1.75,.38,2.1,silver)
 for x0 in [1.4,12.4]:
    box(s*x0,1.28,-21,.62,5.56,16,nav)
    box(s*x0,4.06,-21,.17,.072,16,teal)
 for j in range(13):
    x0=s*(1+j*1.05)
    box(x0,.27,-14.4,.089,3.61,.093,alloy)
    box(x0,2.12,-14.4,.5,.15,.16,white)
    if j%2:
        cy(x0,-.84,-15.8,.1,1.56,alloy,6)
        cy(x0,.06,-15.8,.54,1.38,'359260',7,.085)
box(0,2.28,-26,25.4,.85,1.01,steel)
box(0,2.29,-26,25.4,.42,1.12,ice)
for j in range(30):box(-12.5+j*.86,2.34,-25.4,.1,.99,.12,nav)
for j in range(9):
    cy(0,j*.95,-28,2.32,.89,nav,8)
    cy(0,j*.95+.39,-28,2.39,.12,ice,8)
for k in range(3):
    cy(0,8.28+k*.75,-28,1.8-k*.45,.8,steel,8)
cy(0,11,-28,.093,2.5,white)
cy(0,12.29,-28,.147,.18,hot)
for v in [-1,1]:
    for k in range(22):
        box(v*.69,-1.48,-13-k*.65,.07,.07,.46,amber)
part("city")
# Suspended subway viaducts with two levels of service.
for z,y in [(11,1.55),(-10,4.33)]:
 box(0,y-.49,z,110,.61,2,alloy)
 for s in [-1,1]:
    box(0,y-.05,z+.33*s,110,.085,.069,silver)
    box(0,y-.4,z+1.017*s,110,.073,.063,teal)
 for i in range(-55,56):box(i,y-.131,z,.155,.097,1.4,ink)
 for i in range(-7,8):
    box(i*7,y/2-1.55,z,.69,y+2,1.04,steel)
    for s in [-1,1]:
        tube((i*7,y-1.7,z),(i*7+s*1.39,y-.59,z),.16,alloy,6)
        box(i*7,y+.33,z+s*.95,.067,1.09,.067,gold)
        box(i*7,y+.94,z+s*.95,.107,.18,.111,amber)
for s in [-1,1]:
 box(17*s,6.6,0,3,.46,93,nav)
 box(17*s,6.87,0,2.91,.09,93,alloy)
 for a in [-1,1]:box(17*s+a*1.28,6.98,0,.074,.09,93,amber)
 for i in range(-15,16):box(17*s,6.971,i*3,.067,.075,1.28,silver)
 for j in range(-5,6):box(17*s,2.02,j*8,.68,8.91,1,alloy)
part('train')
for j in range(5):
 x=(j-2)*2.95
 box(x,.49,0,2.89,.73,.73,silver,.085)
 box(x,.6,0,2.92,.29,.76,nav,.042)
 box(x,.39,0,2.89,.09,.76,coral)
 for k in range(7):box(x-1.15+k*.382,.62,0,.251,.151,.785,amber)
 for s in [-1,1]:
    box(x+s*.88,.129,0,.52,.26,.72,rub)
    box(x,.89,s*.17,1.5,.123,.25,alloy)
for s in [-1,1]:
 for a in [-1,1]:box(s*7.375,.429,a*.26,.083,.121,.14,white)
part('truck')
box(0,.18,0,.58,.27,1.4,nav)
box(0,.47,.36,.63,.51,.46,coral)
box(0,.56,.36,.645,.18,.53,teal)
box(0,.51,-.315,.59,.62,.83,steel)
for s in [-1,1]:box(s*.187,.31,.703,.15,.1,.035,white)
# Wedge-shaped street shutters and reinforced underside girders.
for s in [-1,1]:
 part('gate'+('L' if s<0 else 'R'))
 box(s*4.45,-.53,0,8.91,.93,18.2,rub)
 for j in range(-8,9):
    box(s*4.45,-1.12,j,8.91,.31,.32,steel)
    box(s*.32,-.48,j,.67,.56,.65,gold if j%2 else ink)
    box(s*.138,-.22,j,.316,.12,.76,ice)
 for k in range(4):
    box(s*(1.4+k*1.95),-1.32,0,.18,.18,17,white if k==1 else alloy)
# Cutter head for the engineering sequence
part('cutter')
for r,d,c in [(3.5,0,alloy),(3.38,.16,gold),(3.14,.28,nav),(2.9,.34,steel),(2.68,.41,rub)]:
 cz(0,0,d,r,.19,c,48)
for i in range(12):
 a=tau*i/12
 tube((.3*cos(a),.3*sin(a),.59),(3.25*cos(a+.32),3.25*sin(a+.32),.57),.217,coral,6)
 for k in range(4):
    r=1+k*.59;b=a+.12+k*.065
    cz(r*cos(b),r*sin(b),.82,.179,.37,silver,8,.037)
wheel(0,0,.83,1)
