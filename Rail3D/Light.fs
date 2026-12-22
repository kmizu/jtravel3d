module Rail3D.Light

open System.Numerics

/// Everything the materials need to know about the air. Colours are linear.
type Air={
    Sun:Vector3          // direction towards the sun
    Beam:Vector3         // direct light
    Zenith:Vector3
    Horizon:Vector3
    Bounce:Vector3       // light returned by the ground
    Haze:float32         // extinction per map unit
    Lamps:float32 }      // share of lit windows
let v x y z=Vector3(x,y,z)
let day={
    Sun=Vector3.Normalize(v 0.60f 0.72f 0.42f)
    Beam=v 1.62f 1.47f 1.24f
    Zenith=v 0.115f 0.265f 0.56f
    Horizon=v 0.56f 0.69f 0.80f
    Bounce=v 0.20f 0.185f 0.16f
    Haze=0.0021f
    Lamps=0.02f }
let dusk={
    Sun=Vector3.Normalize(v -0.80f 0.30f 0.36f)
    Beam=v 1.75f 0.86f 0.42f
    Zenith=v 0.075f 0.075f 0.24f
    Horizon=v 0.78f 0.34f 0.22f
    Bounce=v 0.13f 0.095f 0.10f
    Haze=0.0030f
    Lamps=0.30f }

/// Shared by every material: sky, sun shadow, haze, filtered patterns.
let library="""
uniform vec3 eye;
uniform vec3 sunDir;
uniform vec3 beam;
uniform vec3 zenith;
uniform vec3 horizon;
uniform vec3 bounce;
uniform vec4 air;          // haze, start distance, seconds, lamps
uniform sampler2DShadow shadowMap;
uniform mat4 shadowMat;
uniform vec4 shadowInfo;   // texel in world units, 1/size, strength, unused
uniform float clipBelow;
uint mixBits(uvec2 v){
 v=v*1664525u+1013904223u;
 v.x+=v.y*1664525u; v.y+=v.x*1664525u;
 v^=v>>16u;
 v.x+=v.y*1664525u; v.y+=v.x*1664525u;
 return v.x^(v.y>>13u);
}
float hash(vec2 p){return float(mixBits(uvec2(ivec2(floor(p))))&0xffffffu)/16777215.;}
float noise(vec2 p){
 vec2 i=floor(p),q=p-i;
 q=q*q*(3.-2.*q);
 return mix(mix(hash(i),hash(i+vec2(1,0)),q.x),mix(hash(i+vec2(0,1)),hash(i+vec2(1)),q.x),q.y);
}
float fbm(vec2 p){
 float n=0.,a=.5;
 for(int i=0;i<4;i++){n+=noise(p)*a;p=mat2(1.6,1.2,-1.2,1.6)*p+17.3;a*=.5;}
 return n/.9375;
}
// Exact box filters. They fade to their average instead of shimmering.
float line(float x,float c,float r,float w){
 return clamp((min(x+w*.5,c+r)-max(x-w*.5,c-r))/w,0.,1.);
}
float ramp(float x,float p,float q){return floor(x/p)*q+min(mod(x,p),q);}
float dash(float x,float p,float q,float w){return clamp((ramp(x+w*.5,p,q)-ramp(x-w*.5,p,q))/w,0.,1.);}
float band(float x,float a,float b,float w){return line(x,(a+b)*.5,(b-a)*.5,w);}
vec3 sky(vec3 d){
 float h=max(d.y,0.);
 float mu=max(dot(d,sunDir),0.);
 vec3 c=mix(horizon,zenith,1.-exp(-h*3.4));
 c+=beam*(.05*pow(mu,5.)+.12*pow(mu,40.));
 return c;
}
#ifdef FRAGMENT
float shadowed(vec3 p,vec3 n){
 float slope=1.-max(dot(n,sunDir),0.);
 vec3 q=p+n*shadowInfo.x*(1.1+2.4*slope)+sunDir*shadowInfo.x*.6;
 vec4 s=shadowMat*vec4(q,1.);
 vec3 c=s.xyz*.5+.5;
 vec2 e=min(c.xy,1.-c.xy);
 float edge=smoothstep(0.,.06,min(e.x,e.y));
 if(edge<=0. || c.z>=1.) return 1.;
 float k=shadowInfo.y,a=0.;
 float turn=hash(gl_FragCoord.xy)*1.57;
 vec2 r=vec2(cos(turn),sin(turn))*k*1.25;
 a+=texture(shadowMap,vec3(c.xy,c.z))*2.;
 a+=texture(shadowMap,vec3(c.xy+r,c.z));
 a+=texture(shadowMap,vec3(c.xy-r,c.z));
 a+=texture(shadowMap,vec3(c.xy+vec2(-r.y,r.x),c.z));
 a+=texture(shadowMap,vec3(c.xy+vec2(r.y,-r.x),c.z));
 return mix(1.,a/6.,edge*shadowInfo.z);
}
#endif
float cloudShade(vec2 w){
 return mix(.86,1.,smoothstep(.36,.60,fbm(w*.011+vec2(air.z*.006,air.z*.0025))));
}
vec3 ambient(vec3 n){
 vec3 up=mix(horizon,zenith,.42)*1.02;
 return mix(bounce,up,n.y*.5+.5);
}
vec3 haze(vec3 c,vec3 p){
 vec3 d=p-eye;
 float len=length(d);
 float f=1.-exp(-max(len-air.y,0.)*air.x);
 d/=len;
 // The last hills melt into the sky just above them.
 vec3 tint=mix(mix(horizon,zenith,.16)*.92,horizon,f*f*f*f);
 tint+=beam*.06*pow(max(dot(d,sunDir),0.),6.);
 return mix(c,tint,f*mix(.94,1.,f*f*f*f));
}
// How far a place on the map of the country is sea: above a half, or below nothing on land.
float sea_(vec4 t){return t.r*2.-1.00392;}
vec4 encode(vec3 c){return vec4(pow(max(c,0.),vec3(.45454)),1.);}
"""

/// How buildings give way to the cameras of the cinematics, and how they come down.
let private motion="""
uniform vec4 blast;        // tile xz, seconds since impact, radius
uniform vec4 bowl;         // tile xz, height, radius of an open arena
uniform float lines;       // sight lines of the current cut
uniform vec4 lineA[16];    // eye, clear radius
uniform vec4 lineB[16];    // subject, clear radius
float clearing(vec2 c,float h,float r){
 float roof=1e4;
 if(bowl.w>0.) roof=bowl.z+max(distance(c,bowl.xy)-r-bowl.w,0.)*.7;
 int n=int(lines+.5);
 for(int i=0;i<n;i++){
  vec4 A=lineA[i],B=lineB[i];
  vec2 e=B.xz-A.xz;
  float l=max(length(e),.01);
  float u=clamp(dot(c-A.xz,e)/(l*l),0.,1.);
  float w=mix(A.w,B.w,u);
  if(distance(c,A.xz+e*u)<r+w){
   float k=(r+w)/l;
   roof=min(roof,min(mix(A.y,B.y,clamp(u-k,0.,1.)),mix(A.y,B.y,clamp(u+k,0.,1.)))-w*.8);
  }
 }
 return max(h-max(roof,.35),0.);
}
float ruin(inout vec3 p,vec2 c,float up,float h,float wide,out float glow){
 glow=0.;
 if(blast.w<=0.) return 0.;
 float rng=hash(c*53.+9.);
 vec2 delta=c-blast.xy;
 float dist=length(delta);
 float reach=1.-smoothstep(blast.w-11.,blast.w-1.,dist+rng*7.);
 if(reach<=0.) return 0.;
 // Tall houses stand for a moment, then the whole block drops faster and faster.
 float dt=blast.z-dist*.043-.10-.38*rng*min(h*.12,1.);
 float span=.62+.62*sqrt(max(h,.2)*.42)+rng*.45;
 float k=clamp(dt/span,0.,1.);
 float fall=k*k*(1.+.35*k)/1.35;
 vec2 o=delta/(dist+.01);
 o=normalize(o+(vec2(hash(c*7.+1.),hash(c*11.+3.))-.5)*1.1);
 // A long shed sags where it stands; only slim blocks topple.
 float lean=fall*mix(.05,.40,rng)*mix(1.,.55,smoothstep(5.,14.,h))*min(1.,2.6/max(wide,.1));
 float along=dot(p.xz-c,o),up_=p.y;
 float cs=cos(lean),sn=sin(lean);
 vec2 at0=p.xz;
 p.xz+=o*(along*(cs-1.)+up_*sn+fall*.4);
 p.y=up_*cs-along*sn;
 // What stays up ends in a broken edge, not in a clean roof.
 float share=up_/max(h,.1),crumb=share>1.02?.95:hash(floor(at0*3.1)+c*7.);
 p.y-=fall*h*.42*crumb*smoothstep(.50,.96,share)*step(.8,h);
 // At the rim only the upper floors come down.
 float left=mix(.62,mix(.05,.20,rng*rng),smoothstep(0.,.75,reach));
 p.y-=fall*(h*(1.-left)+.05);
 glow=max(0.,1.-max(dt-.05,0.)*1.1)*step(0.,dt)*reach;
 return smoothstep(0.,.35,k)*mix(.55,1.,reach);
}
"""
let private inputs="""#version 330
layout(location=0) in vec3 P;
layout(location=1) in vec4 N;
layout(location=2) in vec4 C;
layout(location=3) in vec2 M;
layout(location=4) in vec2 T;
layout(location=5) in vec4 K;
uniform mat4 viewProj;
uniform mat4 model;
"""
let private crowdInputs="""
layout(location=6) in vec4 I;
layout(location=7) in vec2 J;
layout(location=8) in vec4 H;
"""

let private surface="""
// Soot with drifts of grey ash; embers glow in patches and go out in a few seconds.
vec3 charred(vec3 col,vec3 p,vec2 amount_){
 vec2 amount=amount_;
 // Soot climbs in tongues above the openings of each floor.
 // On roofs and slabs the ash lies in drifts instead.
 vec3 g=abs(cross(dFdx(p),dFdy(p)));
 vec2 q=g.y>max(g.x,g.z)?p.xz*vec2(.8,1.1):vec2(g.x>g.z?p.z:p.x,p.y);
 float a=noise(q*vec2(1.7,.55)),b=noise(q*vec2(6.,4.));
 vec3 soot=mix(vec3(.026,.021,.020),vec3(.13,.115,.10),smoothstep(.45,.85,a*.7+b*.4));
 float ember=noise(q*vec2(2.6,3.4))*.65+noise(q*vec2(9.,7.))*.35;
 if(g.y<=max(g.x,g.z)){
  // Walls keep the grid of their burnt-out windows under the soot.
  soot=mix(vec3(.022,.019,.018),vec3(.060,.053,.047),smoothstep(.35,.8,a))+col*.16;
  amount.y*=smoothstep(.45,.62,noise(q*vec2(.55,1.3)+31.));
 }
 return mix(col,soot*(.6+.7*b),amount.x)+vec3(1.4,.30,.02)*amount.y*(.05+1.3*smoothstep(.52,.80,ember));
}
vec3 ashes(vec2 q,float dt,out float weight){
 float r=length(q)+(fbm(q*.31+5.)-.5)*13.;
 weight=(1.-smoothstep(25.,31.,r))*smoothstep(0.,.57,dt);
 float k=fbm(q*.63+fbm(q*.28));
 float patchy=smoothstep(.44,.66,fbm(q*.19+9.));
 float cool=1.-smoothstep(.25,5.,dt);
 float vein=1.-smoothstep(.003,.026,abs(k-.48));
 float glow=1.-smoothstep(.0,.13,abs(k-.48));
 vec3 c=mix(vec3(.024,.019,.018),vec3(.105,.094,.086),smoothstep(.42,.74,fbm(q*.83+4.))*.8);
 c*=.55+.9*noise(q*5.3);
 return c+(vec3(1.5,.24,.01)*vein+vec3(.42,.045,.0)*glow*glow)*patchy*cool;
}
vec3 light(vec3 albedo,vec3 n,vec3 p,vec2 w,float ao){
 float d=max(dot(n,sunDir),0.);
 float s=d>0.?shadowed(p,n):0.;
 return albedo*(beam*d*s*cloudShade(w)*mix(1.,ao,.35)+ambient(n)*ao);
}
"""
/// Streets turn to glass over an underground line. The segments are in the space of the picture.
let private cuts="""
uniform vec4 cuts[48];
uniform float cutCount;
float opened(vec2 p){
 float m=1e4;
 int n=int(cutCount+.5);
 for(int i=0;i<n;i++){
  vec2 e=cuts[i].zw-cuts[i].xy,d=p-cuts[i].xy;
  d-=e*clamp(dot(d,e)/max(dot(e,e),1e-5),0.,1.);
  m=min(m,dot(d,d));
 }
 return sqrt(m);
}
/// What is left of the surface at p. The ground over a tunnel is cut away along the lines of
/// sight that lead into it, with a clean edge like that of a sectional model.
float brim=0.;   // the pale lip along the edge
float glass(vec3 p){
 if(cutCount<.5) return 1.;
 vec3 d=p-eye;
 if(d.y>=-.0001) return 1.;
 float r=opened(eye.xz+d.xz*((-.50-eye.y)/d.y)),far=length(d);
 float w=.0010*far*far/max(-d.y,.05);
 brim=1.-smoothstep(.80-w,.80+w,r);
 return clamp((r-.74)/w+.5,0.,1.);
}
vec3 lipped(vec3 c,vec3 n){return mix(c,vec3(.50,.46,.39)*(ambient(n)+beam*.45*max(dot(n,sunDir),0.)),brim*.9);}
"""
/// The share of a surface that is kept, in the samples of a pixel. A change is dithered.
let private share="""
float kept(float a){
 float d=fract(52.9829189*fract(dot(gl_FragCoord.xy,vec2(.06711056,.00583715))))-.5;
 // Nothing at all is left of what has gone: a dither around zero would leave a screen of dots.
 return a>.995?1.:a<.02?0.:clamp(a+d*.25*smoothstep(.0,.06,abs(a-.25))*min(1.,a*8.),.0,1.);
}
"""
/// A tree or a post between the eye and the vehicle turns thin as a whole.
let private window="""
uniform vec4 frameA;       // front of the vehicle, radius of the opening
uniform vec4 frameB;       // its end
float veil(vec3 p,float size,float rest,float soft){
 if(frameA.w<=0.) return 1.;
 float y=mix(frameA.y,frameB.y,.5);
 vec3 d=p-eye;
 if(d.y>=-.0001) return 1.;
 vec2 q=eye.xz+d.xz*((y-eye.y)/d.y)-frameA.xz,e=frameB.xz-frameA.xz;
 // On a slope one end of a long train is well above the other.
 y=mix(frameA.y,frameB.y,clamp(dot(q,e)/max(dot(e,e),1e-5),0.,1.));
 if(p.y<y+.10) return 1.;
 q=eye.xz+d.xz*((y-eye.y)/d.y)-frameA.xz;
 q-=e*clamp(dot(q,e)/max(dot(e,e),1e-5),0.,1.);
 float r=length(q)-size*(eye.y-y)/max(eye.y-p.y,.1)-frameA.w;
 return mix(1.,mix(rest,1.,smoothstep(.45-soft,.45,r)),smoothstep(y+.10,y+.10+soft*.78,p.y));
}
float veil(vec3 p,float size){return veil(p,size,.25,.45);}
"""
/// Ripples of open water, shared by the towns and the country beyond.
let private waves="""
vec2 slope(vec2 p){
 // Analytic derivative of value noise.
 vec2 i=floor(p),f=p-i;
 vec2 u=f*f*(3.-2.*f),du=6.*f*(1.-f);
 float a=hash(i),b=hash(i+vec2(1,0)),c=hash(i+vec2(0,1)),d=hash(i+vec2(1));
 float k=a-b-c+d;
 return du*vec2(b-a+k*u.y,c-a+k*u.x);
}
vec2 ripple(vec2 w,float open,float px,out float wind){
 vec2 g=vec2(0.);
 vec2 drift=vec2(.23,.11)*air.z;
 // Wind waves run across the longer swell. Each octave retires below a pixel.
 g+=slope(mat2(.8,.6,-.6,.8)*w*.62+drift*.55)*mix(.04,.17,open)*(1.-smoothstep(.5,1.3,px*.62));
 g+=slope(w*vec2(1.2,1.9)-drift.yx*1.2+3.)*mix(.10,.22,open)*(1.-smoothstep(.4,1.1,px*1.55));
 // Ponds and moats have no room for more than cat's paws.
 g+=slope(mat2(.6,-.8,.8,.6)*w*vec2(5.6,2.7)+drift*2.3)*mix(.13,.36,open)*(1.-smoothstep(.35,1.,px*4.6));
 g+=slope(mat2(.75,-.66,.66,.75)*w*vec2(12.5,6.1)-drift*4.1)*mix(.17,.30,open)*(1.-smoothstep(.3,.9,px*10.));
 g+=slope(mat2(.5,-.866,.866,.5)*w*vec2(23.,12.)+drift*7.)*.20*(1.-smoothstep(.3,.9,px*19.));
 wind=smoothstep(.30,.74,fbm(w*.085+drift*.05));
 g*=mix(.40,1.15,wind);
 return g;
}
"""
/// The country around the detailed towns: its map and its relief.
let private realm="""
uniform sampler2D heights;   // metres above the sea
uniform sampler2D covers;    // roads, woods, water, fields
uniform vec4 realm;          // corner in the space of the picture, 1/side, strength
uniform vec4 middle_;        // focus, its altitude, distance from which the relief shows
uniform float climb;         // units for each metre
vec2 onRealm(vec2 p){return (p-realm.xy)*realm.z;}
float within(vec2 p){vec2 u=abs(onRealm(p)-.5);return realm.w*(1.-smoothstep(.41,.485,max(u.x,u.y)));}
float lift(vec2 p){vec2 d=abs(p-middle_.xy);return smoothstep(middle_.w,middle_.w+200.,max(d.x,d.y));}
float terrain(vec2 p){
 float w=within(p);
 return w<=0.?0.:max((textureLod(heights,onRealm(p),0.).r-middle_.z)*climb,-6.)*w*lift(p);
}
"""
let private pieces=["realm",realm;"share",share;"window",window;"cuts",cuts;"waves",waves;"library",library;"motion",motion;"inputs",inputs;"crowdInputs",crowdInputs;"surface",surface]
let private glsl (s:string)=pieces |> List.fold(fun (s:string) (k,v)->s.Replace("//@"+k+"\n",v)) (s.Replace("\r",""))
let solidVertex=glsl("""//@inputs
//@library
//@motion
out vec3 wp;
out vec3 lp;
out vec3 normal;
out vec3 paint;
out vec2 uv;
flat out vec4 par;
flat out int code;
flat out float seed;
out vec2 char_;
flat out float thin;
flat out float loose;      // part of the streets or of a bridge, not of a building
uniform vec4 thinned[24];  // centre of a building, the share of it that is kept
uniform float thinCount;
uniform float pixel;       // width of a pixel at a distance of one
invariant gl_Position;
void main(){
 vec3 p=P;
 vec2 burn=vec2(0.);
 thin=1.;
 if(M.x>-1000.){
  int n=int(thinCount+.5);
  for(int i=0;i<n;i++) if(distance(M,thinned[i].xy)<.004) thin=thinned[i].z;
  float r=floor(K.w/16.)*.25;
  p.y-=clearing(M,K.y,r);
   float glow;
  burn.x=ruin(p,M,N.y/127.,K.y,floor(K.w/16.)*.25,glow);
  burn.y=glow;
 }
 char_=burn;
 paint=pow(C.rgb,vec3(2.2));
 code=int(N.w+.5);
 loose=M.x>-1000.||code==19||code==26?0.:1.;
 seed=C.a;
 par=vec4(K.xyz,mod(K.w,16.));
 uv=T;
 lp=p;
 wp=(model*vec4(p,1.)).xyz;
 normal=mat3(model)*(N.xyz/127.);
 if(code==26){
  // A wire is drawn at least a pixel wide and pales as it gets thinner than that.
  vec3 along=normalize(normal),v=eye-wp;
  float h=max(T.y*.5,length(v)*pixel*.55);
  thin=T.y*.5/h;
  // Too thin to see: the end of this piece closes to a point where it is.
  wp+=normalize(cross(along,normalize(v)))*T.x*h*step(.05,thin);
  normal=vec3(0.,1.,0.);
 }
 gl_Position=viewProj*vec4(wp,1.);
}""")

let solidFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec3 lp;
in vec3 normal;
in vec3 paint;
in vec2 uv;
flat in vec4 par;
flat in int code;
flat in float seed;
in vec2 char_;
uniform vec2 grid;
uniform float metre;
uniform sampler2D relief;
uniform vec2 reliefOn;
uniform vec4 hatch;
uniform vec4 blast;
uniform vec4 slice;
uniform sampler2D signs;
out vec4 finalColor;
//@library
//@surface
float openness(vec3 q,float y){
 if(reliefOn.x<.5) return 1.;
 float h=texture(relief,(q.xz*2.+1.)/130.).a*10.;
 return 1./(1.+.42*max(h-y*.8,0.));
}
// What a tower sees in its glass: the blocks opposite in three rows, streets below, sky above.
vec3 opposite(vec3 p,vec3 r,float rough){
 float l=max(length(r.xz),.03),climb=r.y/l;
 vec2 h=r.xz/l;
 vec3 lit=ambient(vec3(0.,1.,0.)),c=sky(vec3(r.x,abs(r.y)+.02,r.z));
 // Broken cloud drifts over the upper panes.
 vec2 q=h*5.+vec2(climb*4.,0.)+p.xz*.012;
 c=mix(c,(beam*.32+lit)*.92,smoothstep(.40,.80,fbm(q*.6))*.24*smoothstep(.02,.30,climb));
 if(climb<-.01){
  vec2 g=p.xz+h*min(p.y/-climb,160.)+grid;
  // From above, streets and roofs run together into one even tone: patches would read as stains.
  vec3 street=mix(vec3(.205,.208,.208),vec3(.240,.237,.228),noise(g*.13));
  c=mix(c,street*(beam*.62+lit),smoothstep(.01,.05,-climb));
 }
 for(int i=2;i>=0;i--){
  float D=i==0?8.:(i==1?19.:46.);
  vec2 at=(p.xz+h*D+grid)/(i==0?vec2(5.3,6.1):(i==1?vec2(7.1,5.9):vec2(9.7,11.3)));
  float a=hash(at+float(i)*37.),b=hash(at+float(i)*53.+11.);
  float top=(i==0?1.2+3.6*a*a:(i==1?1.5+9.*a*a*a+2.*b:2.+17.*a*a*a));
  float y=p.y+climb*D,e=max(fwidth(y),.05+.006*D);  // rolled glass is never quite flat
  float hit=(1.-smoothstep(top-e,top+e,y))*step(.18,b);
  vec3 wall=mix(vec3(.27,.28,.29),vec3(.54,.52,.48),fract(b*7.3));
  // Their floors show only from close by: repeated in every pane they turn a tower into wickerwork.
  wall*=1.-.20*dash(y,.43,.21,max(fwidth(y),.03))*(1.-smoothstep(.006,.030,rough));
  wall*=beam*(.12+.50*fract(a*9.7))+lit*.62;
  // The blocks opposite stay a quiet shape in the glass.
  c=mix(c,mix(wall,lit*.62+beam*.10,.42+float(i)*.12),hit*.80);
 }
 return c;
}
vec3 pane(vec3 n,vec3 v,float rnd,float rnd2,vec3 inside){
 if(par.y>5.5||par.w==4.||par.w==15.){
  // Coated glass of a tower: a third of the light comes back even face on.
  vec3 m=normalize(n+vec3(rnd-.5,(rnd2-.5)*.8,rnd2-.5)*.0042);
  vec3 r=reflect(-v,m);
  float coat=par.w==4.||par.w==15.?1.:.55;
  float f=mix(.10,.34,coat)+mix(.90,.66,coat)*pow(1.-clamp(dot(n,v),0.,1.),4.);
  vec3 hue=paint/max(max(paint.r,paint.g),max(paint.b,.02));
  vec3 env=opposite(lp,r,fwidth(lp.y))*mix(vec3(1.),hue,.62*coat);
  return inside*(1.-f)+env*f*(.95+.10*rnd)+beam*pow(max(dot(r,sunDir),0.),420.)*3.;
 }
 // Every pane leans a little. That is what makes real glazing flicker.
 vec3 m=normalize(n+vec3(rnd-.5,(rnd2-.5)*.7,rnd2-.5)*.075);
 vec3 r=reflect(-v,m);
 float f=.05+.95*pow(1.-clamp(dot(n,v),0.,1.),4.);
 vec3 far=mix(vec3(.10,.115,.125),vec3(.21,.22,.22),rnd2)*(ambient(vec3(0,1,0))*1.7+.14);
 vec3 up=sky(vec3(r.x,abs(r.y)+.02,r.z));
 vec3 env=mix(far,up,smoothstep(-.02,.22,r.y));
 float g=pow(max(dot(r,sunDir),0.),240.);
 return inside*(1.-f)+env*(f*1.25+.075)+beam*g*2.2;
}
/// Shops side by side along the ground floor, each with its own sign, awning and window.
vec3 shopfront(vec3 wall,float s,float len,float tall,int kind,float across,float upward,out float glass,out vec3 room,inout vec2 dice){
 float n=max(1.,floor(len/mix(5.2,8.6,fract(s*3.13))+.5));
 float x=uv.x*metre,y=uv.y*metre,w=len/n;
 float who=floor(clamp(x/w,0.,n-.001)),m=x-who*w,far=smoothstep(.05,.22,across);
 vec2 key=vec2(who+floor(s*811.),floor(s*397.));
 float a=hash(key+3.),b=hash(key+17.),e=hash(key+29.);
 float sill=.14,head=tall*.70,top=tall*.95;
 float pier=1.-band(m,.16,w-.16,across);
 // Glass from the plinth to the transom, in panes about a metre wide with a pair of doors.
 float panes=max(2.,floor(w/1.15)),pw=w/panes,pm=mod(m,pw);
 float frame=max(1.-band(pm,.035,pw-.035,across),max(line(y,head-.55,.022,upward),1.-band(y,sill,head-.03,upward)));
 float door=floor(panes*(.2+.6*b));
 float at=(door+.5)*pw;
 float isDoor=band(m,at-pw,at+pw,across);
 frame=max(frame*(1.-.0*isDoor),0.);
 glass=band(y,sill*(1.-isDoor),head,upward)*(1.-frame);
 // What stands inside: shelves in rows, a counter, a pale back wall, lamps under the ceiling.
 vec2 shelf=vec2(x/.31,y/.36);
 float goods=hash(floor(shelf)+key*3.);
 vec3 tint=.5+.5*cos(6.283*(vec3(.0,.33,.67)+goods*1.7+a));
 vec3 inside=mix(vec3(.30,.255,.20),mix(vec3(.36,.33,.29),tint,.20)*(.30+.45*goods),band(y,.30,1.75,upward)*step(.35,goods)*(1.-far*.6));
 inside=mix(inside,vec3(.20,.17,.14),1.-smoothstep(.0,.30,y));
 inside=mix(inside,vec3(1.35,1.22,.98),line(y,head-.30,.05,upward)*step(.25,fract(x/1.3)));
 room=inside*mix(.75,1.5,b);
 vec3 c=mix(wall*.80,vec3(.075,.078,.08),step(.35,e)*.85);
 c=mix(c,mix(wall*.55,vec3(.16,.13,.10),step(.6,e)),1.-smoothstep(sill,sill+upward,y));
 // Papers on some of the panes.
 float paper=step(.80,hash(vec2(floor(m/pw),who)+key))*band(pm,pw*.22,pw*.72,across)*band(y,1.05,1.70,upward)*(1.-far);
 c=mix(c,vec3(.62,.60,.54),paper);glass*=1.-paper;
 dice=vec2(a,b);
 // The sign over the shop, in the colours that signs have.
 int hue=int(e*8.99);
 vec3 board=hue==0?vec3(.62,.60,.55):hue==1?vec3(.46,.035,.030):hue==2?vec3(.030,.105,.30):hue==3?vec3(.020,.20,.105):hue==4?vec3(.62,.40,.035):hue==5?vec3(.055,.045,.040):hue==6?vec3(.66,.65,.62):hue==7?vec3(.21,.115,.060):vec3(.50,.16,.030);
 if(a<.17){                                     // closed: the shutter is down
  float slat=dash(y,.085,.030,upward);
  c=mix(c,mix(vec3(.30,.31,.31),vec3(.36,.345,.30),b)*(1.-.22*slat),band(m,.16,w-.16,across)*band(y,.02,head,upward));
  glass=0.;dice.y=0.;
 }else if(a<.30){                               // an office behind blinds
  room=vec3(.36,.36,.34)*(.8+.3*dash(y,.12,.05,upward));
 }else if(a>.62){                               // an awning, plain or striped
  float drop=.16*step(.5,fract(b*7.))*abs(fract(m/.42)-.5);
  float cloth=band(m,.10,w-.10,across)*band(y,head-.62+drop,head+.06,upward);
  vec3 dye=hue==0||hue==6?vec3(.030,.13,.075):board;
  vec3 stripe=mix(dye,vec3(.62,.60,.54),step(.55,b)*mix(dash(m,.56,.28,across),.5,smoothstep(.12,.4,across)));
  c=mix(c,stripe*mix(.62,1.05,smoothstep(head-.62,head+.06,y)),cloth);
  glass*=1.-cloth;
 }
 float fascia=band(m,.06,w-.06,across)*band(y,tall*.745,top,upward);
 float h=(top-tall*.745)*.86,wide=h*4.,mid=(top+tall*.745)*.5;
 vec2 letter=vec2((m-w*.5)/wide+.5,(y-mid)/h+.5);
 // Outlines run either way round, but signs are read from left to right.
 vec3 reading=vec3(normal.z,0.,-normal.x);
 if(dFdx(uv.x)*dot(dFdx(wp),reading)+dFdy(uv.x)*dot(dFdy(wp),reading)<0.) letter.x=1.-letter.x;
 float which=floor(hash(key+41.)*63.99);
 vec2 spot=vec2(.5+(mod(which,4.)+clamp(letter.x,0.,1.))*.125,(floor(which/4.)+1.-clamp(letter.y,0.,1.))/32.);
 float scale=.125/wide;
 float ink=textureGrad(signs,spot,vec2(dFdx(uv.x)*metre*scale,-dFdx(uv.y)*metre/h/32.),vec2(dFdy(uv.x)*metre*scale,-dFdy(uv.y)*metre/h/32.)).r;
 ink*=step(0.,letter.x)*step(letter.x,1.)*step(0.,letter.y)*step(letter.y,1.);
 vec3 letters=dot(board,vec3(.33))>.22?(b<.5?vec3(.42,.03,.03):vec3(.03,.045,.10)):vec3(.72,.70,.64);
 board*=1.-.10*line(y,tall*.745+.03,.02,upward);
 c=mix(c,mix(board,letters,ink),fascia);
 glass*=1.-fascia;
 c=mix(c,wall*.86,pier*(1.-fascia));glass*=1.-pier;
 return c;
}
// The wall is returned; openings report their share, the room and two dice.
vec3 facade(out float glass,out vec3 room,out vec2 dice,out bool shop,out vec4 spot){
 float L=max(par.x,.05),H=max(par.y,.05);
 int kind=int(par.w+.5);
 // The backs of commercial buildings have windows down to the ground instead of shops.
 bool back=kind>11;
 if(back) kind=kind==12?2:(kind==15?4:3);
 float s=par.z;
 float rise=(kind==0?2.9:(kind==4?3.9:(kind==11?5.6:3.35)))/metre;
 float floors=max(1.,floor(H/rise+.4));
 // High blocks get an office tower's grid instead of small punched windows.
 if((kind==3||kind==5) && floors>13.) kind=fract(s*5.77)<.62?9:2;
 float bayM=kind==9?mix(2.4,4.2,fract(s*9.1)):kind==0?2.75:(kind==1?5.9:(kind==4?1.7:(kind==2?3.2:(kind==11?4.1:3.5))));
 float bays=max(1.,floor(L*metre/bayM+.45));
 vec2 q=vec2(uv.x/L*bays,uv.y/H*floors);
 vec2 fw=max(fwidth(q),vec2(1e-4));
 vec2 cell=floor(q),f=q-cell;
 vec2 id=cell+floor(vec2(s*911.,s*377.));
 // Cells smaller than a pixel all count as the average one, or a far town turns to sand.
 float sand=smoothstep(.45,1.25,max(fw.x,fw.y));
 float a=mix(hash(id),.5,sand),b=mix(hash(id+71.),.5,sand);
 dice=vec2(a,b);
 // Offices are lit by the floor, homes by the room. Some buildings are empty.
 float office=(kind==2||kind==4||kind==5)?1.:0.;
 float busy=mix(.25,1.55,fract(s*17.31));
 float storey=mix(hash(vec2(cell.y+floor(s*211.),floor(s*877.))),.5,sand);
 spot=vec4(f,max(fw.x,fw.y),mix(a,mix(a,storey,.72),office)/busy);
 float across=max(fwidth(uv.x*metre),1e-4),upward=max(fwidth(uv.y*metre),1e-4);
 vec3 wall=paint*.90*(.90+.16*noise(vec2(uv.x*1.3,uv.y*.45)+s*90.));
 // Rain washes dirt down from the coping.
 float streak=noise(vec2(uv.x*metre*1.7+s*70.,uv.y*.35))*smoothstep(1.6,.0,H-uv.y);
 wall*=1.-.16*streak*step(.30,s);
 vec3 dark=vec3(.028,.036,.04);
 vec3 blind=mix(vec3(.30,.28,.24),vec3(.20,.22,.23),b);
 room=mix(dark,blind,step(.62,b)*.6);
 glass=0.;
 shop=!back && cell.y<.5 && floors>1.5 && (kind==9||kind==2||kind==3||kind==4||kind==5);
 vec3 c=wall;
 if(kind==0){                                   // house siding
  float has=step(.30,a)*step(.5,bays);
  // One bay of a wall in two has the front door, under a small canopy.
  float porch=step(5.,L*metre)*step(.5,hash(vec2(floor(L*37.),floor(s*613.))))*step(cell.y,.5)*step(abs(cell.x-floor(bays*fract(s*7.7))),.5);
  has*=1.-porch;
  float wide=mix(.17,.30,b);
  float y0=cell.y<.5?.20:.34;
  float win=band(f.x,wide,1.-wide,fw.x)*band(f.y,y0,.78,fw.y)*has;
  float trim=band(f.x,wide-.045,1.045-wide,fw.x)*band(f.y,y0-.04,.82,fw.y)*has;
  float mull=line(f.x,.5,.018,fw.x);
  wall*=1.-.10*dash(uv.y*metre,.42,.05,upward);
  wall=mix(wall,vec3(.17,.165,.16),1.-smoothstep(.0,.06,uv.y));
  c=mix(wall,mix(vec3(.55),vec3(.07),step(.55,s)),trim);
  c=mix(c,vec3(.12),win*mull);
  float shutters=step(.80,b)*win;
  c=mix(c,vec3(.36,.34,.30),shutters);
  glass=win*(1.-mull)*(1.-shutters);
  if(porch>.5){
   vec2 m=vec2((f.x-.5)*L*metre/bays,uv.y*metre);
   float leaf=band(m.x,-.48,.48,across)*band(m.y,.12,2.18,upward);
   float jamb=band(m.x,-.58,.58,across)*band(m.y,.06,2.28,upward);
   vec3 wood=s<.35?vec3(.105,.058,.034):(s<.6?vec3(.052,.040,.034):(s<.8?vec3(.150,.090,.048):vec3(.060,.072,.080)));
   wood*=1.-.35*max(line(m.x,-.16,.012,across),line(m.x,.16,.012,across));
   c=mix(c,vec3(.16,.155,.15),jamb);
   c=mix(c,wood,leaf);
   c=mix(c,vec3(.34,.36,.35),leaf*line(m.x,.28,.05,across)*band(m.y,1.15,1.95,upward));  // a slip of frosted glass
   c=mix(c,vec3(.42,.41,.38),leaf*line(m.x,-.38,.022,across)*band(m.y,.85,1.35,upward)); // the handle
   c*=1.-.45*band(m.x,-.80,.80,across)*band(m.y,2.02,2.42,upward);
   c=mix(c,wall*1.18+.03,band(m.x,-.92,.92,across)*band(m.y,2.42,2.56,upward));
   c=mix(c,vec3(.27,.26,.24),band(m.x,-.80,.80,across)*(1.-smoothstep(.12,.12+upward,m.y)));
   // The letter box and the lamp beside it.
   c=mix(c,vec3(.10,.09,.085),band(m.x,.72,.96,across)*band(m.y,1.10,1.36,upward));
   c=mix(c,vec3(.75,.68,.50),band(m.x,.78,.90,across)*band(m.y,1.80,1.98,upward));
  }
 }else if(kind==1){                             // balconies
  float slab=band(f.y,.0,.07,fw.y);
  float rail=band(f.y,.07,.40,fw.y);
  float recess=band(f.y,.40,1.,fw.y);
  float party=clamp(line(f.x,0.,.025,fw.x)+line(f.x,1.,.025,fw.x),0.,1.);
  vec3 parapet=mix(wall*1.08,vec3(.21,.25,.26),step(.62,s)*.7);
  vec3 deep=mix(wall*.40,wall*.16,smoothstep(.55,1.,f.y));
  c=parapet*rail+wall*1.12*slab+deep*recess;
  float frame=line(f.x,.5,.012,fw.x)+line(f.x,.32,.010,fw.x)+line(f.x,.68,.010,fw.x);
  glass=band(f.x,.14,.86,fw.x)*recess*(1.-min(frame,1.))*.85;
  c=mix(c,wall*.62,party*recess);
  // Futons and washing hang over some of the rails.
  c=mix(c,vec3(.55,.53,.50),step(.80,b)*band(f.x,.2,.46,fw.x)*band(f.y,.16,.43,fw.y));
  room*=.45;
 }else if(kind==2){                             // ribbon glazing
  float win=band(f.y,.30,.80,fw.y);
  float mull=dash(f.x+.02,.3334,.04,fw.x);
  c=mix(wall,vec3(.10),win*mull);
  glass=win*(1.-mull);
 }else if(kind==4){                             // curtain wall
  float mull=clamp(line(f.x,0.,.035,fw.x)+line(f.x,1.,.035,fw.x),0.,1.);
  float bar=band(f.y,0.,.045,fw.y);
  float spandrel=band(f.y,.045,.27,fw.y);
  c=mix(paint*.55+.02,paint*.9+.05,clamp(mull+bar,0.,1.));
  glass=(1.-mull)*(1.-bar);
  dark=mix(dark,paint*.35,.55);
  // Blinds are drawn in runs along a floor, not pane by pane.
  float run=mix(hash(vec2(floor((cell.x+3.*storey)/5.),cell.y)+s*70.),.5,sand);
  room=mix(mix(dark,blind*.22+.02,step(.84,run)*.35),paint*.22,spandrel);
 }else if(kind==6){                             // corrugated shed
  c=wall*(.86+.20*dash(uv.x*metre,.55,.25,across));
  float win=band(f.x,.25,.75,fw.x)*band(f.y,.55,.80,fw.y)*step(.72,a);
  float shutter=band(f.x,.12,.88,fw.x)*step(uv.y,.62)*step(.70,b);
  c=mix(c,vec3(.30,.31,.31)*(.8+.3*dash(uv.y*metre,.4,.2,upward)),shutter);
  glass=win*(1.-shutter);
 }else if(kind==7){                             // side wall with few openings
  c=wall*(1.-.12*line(f.y,0.,.02,fw.y));
  glass=band(f.x,.40,.62,fw.x)*band(f.y,.42,.72,fw.y)*step(.52,hash(vec2(cell.x,3.)+s*300.));
 }else if(kind==9){                             // piers and spandrels
   float pierW=mix(.07,.20,fract(s*6.3));
   float strong=step(mod(cell.x,3.),.5)*step(.5,fract(s*4.1));
   float pier=1.-band(f.x,pierW*(1.+strong*.6),1.-pierW,fw.x);
   float y0=mix(.22,.42,fract(s*3.3));
   float win=(1.-pier)*band(f.y,y0,.95,fw.y);
   vec3 panel=mix(wall*.62,vec3(.10,.115,.12),step(.45,fract(s*8.7)));
   c=mix(panel,wall*1.06,pier);
   float mull=line(f.x,.5,.018,fw.x);
   c=mix(c,vec3(.10),win*mull);
   c*=1.-.25*band(f.x,pierW,pierW+.07,fw.x)*(1.-pier);
   glass=win*(1.-mull);
 }else if(kind==11){                            // brick with bands of granite
  float bx=uv.x*metre,by=uv.y*metre;
  vec2 br=vec2(bx/.22+.5*mod(floor(by/.075),2.),by/.075),bw=max(fwidth(br),vec2(1e-4));
  float mortar=max(dash(br.x,1.,.09,bw.x),dash(br.y,1.,.16,bw.y))*(1.-smoothstep(.3,.8,max(bw.x,bw.y)));
  wall=paint*(.86+.20*noise(vec2(bx,by)*.9))*mix(1.,.86+.3*hash(floor(br)),1.-smoothstep(.3,.8,max(bw.x,bw.y)));
  wall=mix(wall,vec3(.42,.38,.33),mortar*.6);
  vec3 white=vec3(.66,.63,.57)*(.92+.12*noise(vec2(bx,by)*1.7));
  // Two thin courses on every floor, a broad one between the floors, pilasters at every third bay.
  float course=max(max(band(f.y,.30,.345,fw.y),band(f.y,.56,.605,fw.y)),band(f.y,.90,1.,fw.y));
  float pier=band(abs(f.x-.5),.42,.5,fw.x)*step(mod(cell.x,3.),.5);
  c=mix(wall,white,max(course,pier*.0));
  // The top floor has round heads, the others straight ones.
  float half_=.21,top=cell.y>1.5?.74:.80;
  float arch=cell.y>1.5?sqrt(max(0.,1.-pow((f.x-.5)/half_,2.)))*.12-.12:0.;
  float win=band(f.x,.5-half_,.5+half_,fw.x)*band(f.y,.24,top+arch,fw.y);
  float trim=band(f.x,.5-half_-.05,.5+half_+.05,fw.x)*band(f.y,.20,top+arch*.6+.055,fw.y);
  c=mix(c,white,trim);
  float mull=max(line(f.x,.5,.016,fw.x),line(f.y,.52,.010,fw.y));
  c=mix(c,vec3(.50,.49,.45),win*mull);
  c=mix(c,white*.92,1.-smoothstep(.055,.075,uv.y/H));
  glass=win*(1.-mull);
 }else if(kind==10){                            // louvred plant floor
   c=wall*(.55+.45*dash(uv.y*metre,.45,.22,upward));
   c=mix(c,wall,line(fract(uv.x*metre/3.),0.,.05,across/3.));
 }else if(kind==8){                             // plaster and dark boards of old towns
  float edge=q.y/floors-.46,soft=fw.y/floors*.7+.0012;
  float upper=smoothstep(-soft,soft,edge);
  vec3 plank=vec3(.050,.040,.034)*(.8+.5*dash(uv.x*metre,.5,.44,across));
  c=mix(plank,vec3(.62,.60,.55),upper);
  c=mix(c,vec3(.085,.068,.056),band(edge,-.012,.004,soft));
  float lattice=band(f.x,.12,.88,fw.x)*band(f.y,.18,.74,fw.y)*step(.35,a);
  c=mix(c,vec3(.075,.055,.043)*(.55+.9*dash(uv.x*metre,.24,.12,across)),lattice);
 }else{                                         // punched windows
  float style=fract(s*7.31);
  float x0=mix(.13,.25,fract(s*3.7)),y0=mix(.26,.36,fract(s*5.3));
  float win=band(f.x,x0,1.-x0,fw.x)*band(f.y,y0,.80,fw.y);
  float mull=line(f.x,.5,.016,fw.x);
  if(style>.66) mull=max(line(f.x,.5,.05,fw.x),line(f.y,y0+.12,.012,fw.y));
  // Storey joints, projecting bays or tiled piers, depending on the building.
  wall*=1.-.16*line(f.y,.045,.018,fw.y);
  if(style<.30) wall*=mix(1.,.80,band(f.y,y0,.80,fw.y)*(1.-win));
  else if(style<.50) wall*=1.+.10*band(f.x,-.02,.09,fw.x)-.14*line(f.x,.10,.014,fw.x);
  c=mix(wall,wall*1.18,band(f.x,x0-.03,1.03-x0,fw.x)*band(f.y,y0-.045,y0,fw.y));
  c*=1.-.22*band(f.x,x0,1.-x0,fw.x)*band(f.y,y0-.10,y0-.045,fw.y);
  c=mix(c,vec3(.11),win*mull);
  // Cooling units hang below some of the windows.
  float unit=step(.72,b)*step(.42,style)*band(f.x,x0+.05,x0+.27,fw.x)*band(f.y,.07,.22,fw.y);
  vec2 fan=vec2((f.x-x0-.13)*L*metre/bays,(f.y-.145)*H*metre/floors);
  float near=1.-smoothstep(.02,.07,max(fw.x,fw.y));
  c=mix(c,mix(wall,vec3(.36,.37,.355),.75)*(1.-.62*(1.-smoothstep(.15,.17,length(fan)))*near),unit*mix(.45,1.,near));
  glass=win*(1.-mull);
 }
 if(kind==0||kind==3||kind==2||kind==7){
  // The reveal keeps the head of a window in shade.
  float top=kind==0?.78:(kind==7?.72:.80);
  room*=1.-.62*smoothstep(top-.16,top-.03,f.y)*(1.-smoothstep(.25,.9,fw.y*4.));
 }
 if(floors>17. && (kind==2||kind==4||kind==9)){ // plant floors break up a tower
  float at=cell.y==floors-1.?1.:(mod(cell.y+floor(s*13.),17.)==9.?1.:0.);
  vec3 vane=mix(wall,paint*.5,.5)*(.40+.45*dash(uv.y*metre,.5,.22,upward));
  c=mix(c,vane,at);
  glass*=1.-at;
 }
 if(shop) c=shopfront(wall,s,L*metre,H*metre/floors,kind,across,upward,glass,room,dice);
 return c;
}
//@cuts
//@share
//@window
flat in float thin;
flat in float loose;
void main(){
 if(wp.y<clipBelow) discard;
 if(slice.w>.5 && dot(lp.xz,slice.xy)<slice.z) discard;
 if(slice.w>.2 && slice.w<.3 && uv.y<slice.z) discard;
 // Decks and girders over the vehicle open like glass.
 // A building in the line of sight is cut off at the height of a parapet, like a plan of it:
 // walls that stayed as a veil would stand in the picture as streaks.
 float shown=thin>.99?1.:mix(clamp((.115-wp.y)/max(fwidth(wp.y),1e-4)+.5,0.,1.),1.,clamp((thin-.25)/.75,0.,1.));
 float left=min(min(shown,wp.y<.62?glass(wp):1.),loose>.5?veil(vec3(wp.x,wp.y-.42,wp.z),.10,0.,.10):1.);
 // Dither would turn a wire into a row of dots; it keeps the same share all along.
 float stay=code==26?max(.25,floor(left*4.+.5)*.25):kept(left);
 if(stay<=0.) discard;
 vec2 w=lp.xz+grid;
 if(hatch.z>0. && distance(lp.xz,hatch.xy)<8.53) discard;
 vec3 n=normalize(normal);
 vec3 v=normalize(eye-wp);
 if(dot(n,v)<0. && code!=3 && code!=26) n=-n;
 vec3 albedo=paint;
 vec3 extra=vec3(0.);
 float spec=0.,power=24.;
 float ao=openness(lp+n*.35,lp.y);
 if(code==3){
  float glass;
  vec3 room;
  vec2 dice;
  bool shop;
  vec4 spot;
  albedo=facade(glass,room,dice,shop,spot);
  float d=max(dot(n,sunDir),0.);
  float sh=d>0.?shadowed(wp,n):0.;
  // Below a few pixels the panes lose their own lean and curtains and share an average.
  float even=smoothstep(.22,.75,spot.z);
  vec2 lean=mix(dice,vec2(.5),even);
  if(!shop) room=mix(room,mix(vec3(.028,.036,.04),room,.35)+vec3(.035,.033,.030),even*.8);
  vec3 g=pane(n,v,lean.x,lean.y,room*(ambient(n)*ao*1.1+beam*d*sh*.30))*mix(.55,1.,ao);
  // Lamps: ceilings glow more than sills, curtains tint a few of them.
  float pick=fract(dice.y*7.13+dice.x*3.7);
  vec3 lampHue=pick<.46?vec3(1.10,.60,.23):(pick<.80?vec3(1.02,.80,.50):vec3(.72,.92,1.02));
  if(pick>.955) lampHue=vec3(1.05,.42,.22);
  float level=(.22+1.5*pow(fract(dice.x*13.7+dice.y*5.1),2.2))*mix(.35,1.25,smoothstep(.15,.85,spot.y));
  level*=.72+.28*noise(vec2(spot.x*3.+dice.x*40.,spot.y*2.+dice.y*40.));
  float on=1.-smoothstep(air.w-.012,air.w+.012,spot.w);
  float far_=smoothstep(.26,.95,spot.z);
  g+=mix(on*level*lampHue,air.w*.62*vec3(1.,.74,.44),far_)*air.w*3.6;
  if(shop) g+=mix(vec3(1.10,.72,.36),vec3(.95,.95,.88),step(.6,dice.y))*air.w*2.6*step(.25,dice.y);
  vec3 col=albedo*(1.-glass)*(beam*d*sh*cloudShade(w)+ambient(n)*ao)+g*glass;
  // Windows seen through windows are only noise: what has turned to glass is almost plain.
  col=mix(col,(paint*.62+.03)*(beam*d*mix(sh,1.,.5)+ambient(n)*ao),.84*(1.-smoothstep(.30,.92,left)));
  col*=1.-.22*(1.-smoothstep(0.,.5,lp.y));
  if(char_.x>0.) col=charred(col,lp,char_);
  finalColor=encode(haze(col,wp));
  finalColor.a=stay;
  return;
 }
 if(code==4){                                   // clay tile
  float rows=dash(uv.y*metre,.42,.09,max(fwidth(uv.y*metre),1e-4));
  float waves=dash(uv.x*metre,.36,.12,max(fwidth(uv.x*metre),1e-4));
  float age=noise(w*2.1+seed*40.);
  albedo*=(.84+.34*age)*(1.-.34*rows)*(1.-.20*waves);
  albedo=mix(albedo,vec3(.13,.14,.10),.18*smoothstep(.62,.86,noise(w*.9+7.)));
  spec=.22;power=18.;
 }else if(code==5){                             // membrane or concrete roof
  float stain=fbm(w*.75+seed*60.);
  float seams=dash(uv.x*metre,2.,.05,max(fwidth(uv.x*metre),1e-4))+dash(uv.y*metre,2.,.05,max(fwidth(uv.y*metre),1e-4));
  albedo*=.80+.30*stain+.08*noise(w*6.);
  albedo*=1.-.12*min(seams,1.);
  albedo=mix(albedo,albedo*vec3(.72,.70,.67),.40*smoothstep(.50,.85,fbm(w*2.6+3.)));
 }else if(code==6){                             // carriageway
  float hw=par.y,x=uv.x*hw,d=uv.y,Len=par.x;
  float fx=max(fwidth(x),1e-4),fd=max(fwidth(d),1e-4);
  float tone=.80+.28*noise(w*.55)+.12*noise(w*3.7);
  albedo=mix(vec3(.128,.131,.135),vec3(.205,.203,.197),smoothstep(.2,.75,noise(w*.10+11.)))*tone;
  float patch_=smoothstep(.70,.74,noise(vec2(d*.9,floor(uv.x*2.)*7.)+paint.b*31.));
  albedo*=1.-.20*patch_*step(.3,hw);
  bool wide=hw>.40;
  float lanes=hw>1.12?2.:1.;
  if(wide){
   float lane=hw/lanes;
   float k=mod(abs(x),lane)-lane*.5;
   albedo*=1.-.13*(exp(-pow((abs(k)-lane*.20)*13.,2.)));
  }
  float a0=d-par.z,a1=Len-par.w-d;
  float clear=smoothstep(-.02,.02,a0)*smoothstep(-.02,.02,a1);
  float mark=0.;
  vec3 ink=vec3(.66,.66,.63);
  // The flags 1, 2 and 3 went through the gamma curve of the colours.
  bool zebra0=(paint.g>.005&&paint.g<.025)||paint.g>.08;
  bool zebra1=paint.g>.025;
  float body=smoothstep(.02,.06,a0-(zebra0?.92:.0))*smoothstep(.02,.06,a1-(zebra1?.92:.0));
  if(hw>.30) mark=max(mark,line(abs(x),hw-.075,.0105,fx)*clear);
  if(wide){
   float centre=paint.r>.5?line(abs(x),.018,.009,fx):line(x,0.,.0115,fx)*(hw>.95?1.:dash(d,1.3,.65,fd));
   vec3 tint=paint.r>.5?vec3(.62,.36,.04):ink;
   ink=mix(ink,tint,step(.001,centre));
   mark=max(mark,centre*body);
   if(lanes>1.5) mark=max(mark,line(abs(x),hw*.5,.0105,fx)*dash(d,1.3,.65,fd)*body);
   float bars=dash(x+hw,.118,.059,fx)*step(abs(x),hw-.13);
   if(zebra0){
    float z=bars*band(a0,.16,.54,fd);
    z=max(z,band(a0,.76,.82,fd)*step(0.,-x*1.)*step(abs(x),hw-.1));
    if(z>0.) ink=vec3(.70,.70,.67);
    mark=max(mark,z);
   }
   if(zebra1){
    float z=bars*band(a1,.16,.54,fd);
    z=max(z,band(a1,.76,.82,fd)*step(0.,x)*step(abs(x),hw-.1));
    if(z>0.) ink=vec3(.70,.70,.67);
    mark=max(mark,z);
   }
  }
  float worn=.62+.38*smoothstep(.25,.6,noise(w*4.3));
  albedo=mix(albedo,ink,mark*worn*.92);
  if(hw<=.40) albedo=mix(albedo,vec3(.33,.32,.30),line(abs(x),hw-.022,.022,fx)*.7);
 }else if(code==7 && par.z>.5){                 // tram track between slabs of stone, flush with the street
  float hw=par.y,x=uv.x*hw,d=uv.y;
  float fx=max(fwidth(x),1e-4),fd=max(fwidth(d),1e-4);
  vec2 q=vec2(x/.075,d/.115),qw=max(fwidth(q),vec2(1e-4));
  q.x+=.5*mod(floor(q.y),2.);
  float joint=max(dash(q.x,1.,.09,qw.x),dash(q.y,1.,.07,qw.y));
  albedo=mix(vec3(.205,.198,.185),vec3(.275,.262,.240),noise(w*1.1))*(.86+.22*mix(hash(floor(q)+3.),.5,smoothstep(.3,.9,max(qw.x,qw.y))))*(1.-.26*joint);
  float edge=line(abs(x),hw,.012,fx);
  albedo=mix(albedo,vec3(.33,.32,.30),edge*.7);
  float rail=line(abs(x),.071,.010,fx),groove=line(abs(x),.058,.007,fx);
  albedo=mix(albedo,vec3(.035),groove*.85);
  albedo=mix(albedo,vec3(.55,.56,.57),rail);
  spec=rail*.8;power=40.;
 }else if(code==7){                             // ballast, sleepers, rails
  float hw=par.y,x=uv.x*hw,d=uv.y;
  float fx=max(fwidth(x),1e-4),fd=max(fwidth(d),1e-4);
  // Stones and sleepers are finer than a pixel in a distant yard.
  float fine_=1.-smoothstep(.45,1.5,max(fwidth(w.x),fwidth(w.y))*17.);
  albedo=mix(vec3(.17,.125,.095),vec3(.24,.205,.175),noise(w*1.3))*(.97+.5*(noise(w*17.)-.5)*fine_);
  albedo*=1.-.25*line(abs(x),hw,.09,fx);
  float tie=dash(d,.095,.036,fd)*step(abs(x),.155);
  albedo=mix(albedo,vec3(.30,.285,.265),tie*.62);
  float rust=line(abs(x),.080,.021,fx);
  float shine=line(abs(x),.080,.0095,fx);
  albedo=mix(albedo,vec3(.085,.050,.032),rust*.85);
  albedo=mix(albedo,vec3(.62,.63,.64),shine);
  spec=shine*.8;power=40.;
 }else if(code==8){                             // retaining wall and quay
  vec2 st=vec2(uv.x*metre/.92,uv.y*metre/.50);
  // No two courses and no two stones are alike.
  st.y+=(noise(vec2(st.x*.55,floor(st.y)*3.1+seed*9.))-.5)*.34;
  float course=floor(st.y);
  st.x+=hash(vec2(course,seed*31.))*3.+(noise(vec2(st.x*1.3,course*5.7))-.5)*.9;
  vec2 fw=max(fwidth(st),vec2(1e-4));
  float joint=max(dash(st.x+.04,1.,.08,fw.x),dash(st.y+.05,1.,.10,fw.y));
  float cell=hash(floor(st)+floor(seed*200.));
  albedo*=(.86+.24*mix(cell,.5,smoothstep(.4,1.,max(fw.x,fw.y)))+.12*(noise(w*5.)-.5))*(1.-.36*joint);
  float tide=smoothstep(.20,.02,lp.y+.24);
  albedo=mix(albedo,vec3(.045,.058,.032),tide*.75);
 }else if(code==23){                            // ramparts of large, irregular stones
  vec2 st=uv*metre/1.15;
  st.y*=1.18;
  float wide=max(length(fwidth(st)),1e-4);
  vec2 i=floor(st),q=st-i;
  float d1=9.,d2=9.;
  vec2 who=vec2(0.);
  for(int y=-1;y<=1;y++) for(int x=-1;x<=1;x++){
   vec2 o=vec2(x,y),c=i+o;
   vec2 r=o+.5+(vec2(hash(c+seed*91.),hash(c+57.+seed*91.))-.5)*vec2(.62,.46)-q;
   r*=vec2(.82+.3*hash(c+13.),1.05);
   float e=dot(r,r);
   if(e<d1){d2=d1;d1=e;who=c;}else if(e<d2) d2=e;
  }
  float fade=smoothstep(.35,1.1,wide);
  float joint=1.-smoothstep(.0,.055+wide*.35,sqrt(d2)-sqrt(d1));
  float tone=mix(hash(who+3.),.5,fade);
  // Granite, tuff and later repairs stand side by side; rain leaves dark runs.
  vec3 stone=albedo*(.74+.40*tone)*mix(vec3(1.),vec3(1.10,.99,.84),step(.7,hash(who+29.))*(1.-fade));
  stone*=.86+.28*noise(uv*metre*2.3)*(1.-fade);
  stone*=1.-.62*joint*mix(1.,.45,fade);
  stone*=.80+.34*smoothstep(.25,.75,fbm(vec2(uv.x*metre*.35,uv.y*metre*.09)+seed*7.));
  // Long squared blocks bond the corners.
  if(par.x>0.){
   float course=floor(uv.y*metre/.78),edge=min(uv.x,par.x-uv.x)*metre;
   float long_=mod(course,2.)<.5?2.3:1.25,ew=max(fwidth(edge),1e-3);
   float inCorner=1.-smoothstep(long_-ew,long_+ew,edge);
   float seam_=max(line(fract(uv.y*metre/.78),0.,.05,fwidth(uv.y*metre/.78)),line(edge,long_,.06,ew));
   vec3 dressed=albedo*(1.12+.22*(hash(vec2(course,seed*50.))-.5))*(1.-.45*seam_);
   stone=mix(stone,dressed,inCorner);
  }
  albedo=stone;
  albedo=mix(albedo,vec3(.050,.066,.030),.55*smoothstep(.55,.8,fbm(uv*metre*.31+seed*17.))*(1.-smoothstep(0.,5.,uv.y*metre)));
 }else if(code==9){                             // glazing on vehicles and landmarks
  extra=pane(n,v,.5,.5,vec3(.012,.018,.022));
  albedo=vec3(0.);
 }else if(code==21){                            // rows of round tiles, or slate
  float rib=uv.x*metre/.70,wide=max(length(vec2(dFdx(rib),dFdy(rib))),1e-4);
  float x=fract(rib)-.5,round_=sqrt(max(0.,1.-x*x*7.));
  float fade=1.-smoothstep(.42,1.05,wide);
  float lap=dash(uv.y*metre,.46,.07,max(fwidth(uv.y*metre),1e-4));
  vec3 along=normalize(dFdx(wp)*dFdy(uv.x)-dFdy(wp)*dFdx(uv.x)+1e-6);
  // Light catches one flank of each round tile, the pan between them stays dark.
  float hump=step(abs(x),.36);
  vec3 across=normalize(cross(n,vec3(0.,1.,0.))+vec3(1e-4,0.,0.));
  n=normalize(n+across*(x*2.1*hump*fade)*sign(dot(across,dFdx(wp)*dFdx(uv.x)+dFdy(wp)*dFdy(uv.x))));
  float age=noise(w*1.7+seed*40.);
  albedo*=(.86+.30*age)*(1.-.52*(1.-hump)*fade)*(1.-.22*lap*fade)*mix(.88,1.,fade);
  spec=.16;power=16.;
 }else if(code==22){                            // weatherboards held by battens
  float y=uv.y*metre,x=uv.x*metre;
  float lap=dash(y,.38,.06,max(fwidth(y),1e-4)),batten=dash(x,.92,.09,max(fwidth(x),1e-4));
  albedo*=(.80+.45*noise(vec2(x*.7,floor(y/.38)*3.7)))*(1.-.45*lap)*(1.+.55*batten);
 }else if(code==20){                            // clipped hedge
  vec3 q=vec3(w.x,lp.y*1.2,w.y);
  float a=noise(q.xz*13.+q.y*17.),b=noise(q.zx*31.-q.y*29.);
  albedo=mix(vec3(.022,.040,.014),vec3(.075,.105,.034),a*.55+b*.45);
  n=normalize(n+(vec3(a,b,fract(a*3.+b))-.5)*.9);
  ao*=mix(.55,1.,smoothstep(0.,.16,lp.y));
 }else if(code==10){                            // enamel
  spec=.55;power=70.;
  extra=sky(reflect(-v,n))*(.035+.42*pow(1.-max(dot(n,v),0.),5.));
 }else if(code==19){                            // the way ahead, painted on the road
  float flow=fract(uv.y*.42-air.z*.9-abs(uv.x)*.16);
  float px=max(fwidth(uv.y*.42),1e-4);
  float arrow=smoothstep(-px,px,flow-.10)*(1.-smoothstep(-px,px,flow-.46));
  arrow=mix(arrow,.36,smoothstep(.25,.7,px));
  float rim=smoothstep(.62,.80,abs(uv.x));
  vec3 c=mix(vec3(.88,.30,.03),vec3(1.05,.70,.20),arrow);
  c=mix(c,vec3(.52,.13,.01),rim*.8);
  float s=shadowed(wp,n);
  finalColor=encode(haze(c*(.55+.55*s),wp));
  finalColor.a=stay;
  return;
 }else if(code==27){
  // A screen: a new picture every few seconds, made of bold shapes, on a grid of lamps.
  float t=air.z*.22+seed*9.,k=floor(t),f=fract(t);
  vec3 dice=vec3(hash(vec2(k,seed*91.)),hash(vec2(k+7.,seed*57.)),hash(vec2(k+19.,seed*23.)));
  vec2 q=(uv-.5)*vec2(par.x/par.y,1.);
  vec3 a=dice.x<.25?vec3(.86,.06,.10):(dice.x<.5?vec3(.02,.16,.55):(dice.x<.75?vec3(.02,.42,.30):vec3(.42,.08,.50)));
  vec3 b=dice.y<.4?vec3(1.,.75,.05):(dice.y<.7?vec3(.95,.92,.88):vec3(.10,.70,.95));
  float r=length(q-vec2(0.,-.10+.12*smoothstep(0.,.5,f))),px=max(fwidth(q.x),fwidth(q.y));
  vec3 c;
  if(dice.z<.34){                              // the sun over the sea
   float ray=step(0.,sin(atan(q.y+.10,q.x)*12.+t*1.5));
   c=mix(a,a*.72+b*.16,ray);
   c=mix(c,b,1.-smoothstep(.24-px,.24+px,r));
   float wave=-.26+.03*sin(q.x*16.+t*9.);
   c=mix(c,vec3(.90,.92,.95),1.-smoothstep(wave-px,wave+px,q.y));
  }else if(dice.z<.67){                        // bands that run across, and a badge
   c=mix(a,b,smoothstep(-px*4.,px*4.,sin((q.x+q.y)*9.-t*6.)));
   c=mix(c,vec3(.95),1.-smoothstep(.27-px,.27+px,length(q)));
   c=mix(c,a,1.-smoothstep(.21-px,.21+px,length(q)));
   c=mix(c,vec3(.95),band(q.x,-.13,.13,px)*band(q.y,-.045,.045,px));
  }else{                                       // a train passes in front of hills
   c=mix(vec3(.42,.70,.95),vec3(.92,.95,.98),smoothstep(.45,-.1,q.y));
   float hill=.06+.10*sin(q.x*3.1+dice.x*9.)+.05*sin(q.x*7.3+dice.y*9.);
   c=mix(c,vec3(.06,.36,.14),1.-smoothstep(hill-px,hill+px,q.y));
   float x=q.x+1.9-f*3.8;
   float car=band(x,-.95,.95,px)*band(q.y,-.27,-.06,px);
   c=mix(c,b,car);
   c=mix(c,vec3(.05,.10,.16),car*band(q.y,-.16,-.09,px)*step(.18,fract(x*6.)));
   c=mix(c,vec3(.30,.24,.18),1.-smoothstep(-.30-px,-.30+px,q.y));
  }
  c*=smoothstep(0.,.05,f)*smoothstep(1.,.96,f)*.9+.1;
  vec2 dots=abs(fract(uv*vec2(par.x,par.y)*42.)-.5);
  c*=mix(.72+.5*step(max(dots.x,dots.y),.38),1.,smoothstep(.3,.9,max(fwidth(uv.x)*par.x,fwidth(uv.y)*par.y)*42.));
  finalColor=encode(haze(c*1.15+sky(reflect(-v,n))*.05,wp));
  finalColor.a=stay;
  return;
 }else if(code==11){
  finalColor=encode(paint*1.8);
  finalColor.a=stay;
  return;
 }else if(code==12){                            // footway blocks
  vec2 st=vec2(uv.y,uv.x*par.y)*metre/.62;
  vec2 fw=max(fwidth(st),vec2(1e-4));
  float joint=max(dash(st.x,1.,.10,fw.x),dash(st.y,1.,.10,fw.y));
  albedo=mix(vec3(.31,.300,.285),vec3(.25,.225,.20),step(.55,paint.b))*(.80+.30*noise(w*1.1))*(1.-.18*joint);
 }else if(code==13){                            // painted signs
  // The letters are drawn as crisp as a pixel allows.
  float ink=smoothstep(.26,.74,texture(signs,uv,-1.3).r);
  albedo=mix(paint,dot(paint,vec3(.33))>.22?vec3(.035,.04,.06):vec3(.80),ink);
 }else if(code==24){                            // swimming pool, uv in metres from its centre
  vec2 fw=max(fwidth(uv),vec2(1e-3)),h=par.xy;
  float t=air.z;
  float lanes=max(3.,floor(2.*h.y/2.1)),y=(uv.y+h.y)/(2.*h.y)*lanes;
  float mark=line(fract(y),.5,.07,fw.y*lanes/(2.*h.y))*line(uv.x,0.,h.x-2.,fw.x);
  mark=max(mark,line(fract(y),.5,.22,fw.y*lanes/(2.*h.y))*line(abs(uv.x),h.x-2.1,.13,fw.x));
  float wide=max(fw.x,fw.y);
  // Refraction shakes the lines, light gathers in a net on the tiles.
  vec2 q=uv*.9;
  float net=noise(q*1.7+vec2(t*.5,-t*.3))+noise(q*1.7+vec2(-t*.4,t*.45)+9.);
  net=pow(1.-abs(net-1.)*1.6,5.)*(1.-smoothstep(.25,.9,wide));
  float rope=line(fract(y+.5),.5,.035,fw.y*lanes/(2.*h.y));
  albedo=mix(paint,paint*vec3(.72,.86,.92),smoothstep(-.6,1.,uv.x/h.x)*.6);
  albedo=mix(albedo,vec3(.03,.07,.16),mark*.75);
  albedo*=1.+.55*max(net,0.);
  albedo=mix(albedo,mix(vec3(.62,.60,.54),vec3(.60,.13,.08),step(.5,fract(uv.x*.5))),rope*.75*(1.-smoothstep(.3,1.,wide)*.6));
  vec3 m=normalize(vec3((noise(w*7.+t*.9)-.5)*.10,1.,(noise(w*7.+31.-t*.8)-.5)*.10));
  float f=.022+.978*pow(1.-max(dot(m,v),0.),5.);
  albedo*=1.-f;
  extra=sky(normalize(reflect(-v,m)))*f;
  spec=.5;power=240.;
  n=m;
 }else if(code==25){                            // school yard: raked sand, marked with lime
  vec2 fw=max(fwidth(uv),vec2(1e-3)),h=par.xy;
  float a=fbm(uv*.055+seed*31.),b=noise(uv*.62+seed*17.),c=noise(uv*3.1);
  albedo=paint*(.80+.22*a+.13*b+.12*c*(1.-smoothstep(.15,.6,max(fw.x,fw.y))));
  // Drag marks of the brush, worn patches in front of the goals, a damp corner.
  albedo*=1.-.05*(noise(vec2(uv.x*.12+seed*9.,uv.y*2.6))-.3);
  albedo=mix(albedo,paint*vec3(.70,.66,.60),.55*smoothstep(.56,.74,fbm(uv*.034+seed*71.)));
  float goal=length((vec2(abs(uv.x)-h.x+9.,uv.y))/vec2(4.,5.5));
  albedo*=1.+.10*(1.-smoothstep(.4,1.2,goal));
  float R=min(h.y-5.,19.),S=min(h.x-5.-R,26.);
  float d=length(vec2(max(abs(uv.x)-S,0.),uv.y))-R;
  float px=max(length(vec2(dFdx(d),dFdy(d))),1e-3);
  float lime=0.;
  for(int i=0;i<4;i++) lime=max(lime,line(d,-1.1*float(i),.045,px));
  lime=max(lime,line(uv.x,0.,.045,fw.x)*step(abs(abs(uv.y)-R+1.65),1.7)*step(uv.y,0.));
  albedo=mix(albedo,vec3(.70,.69,.65),lime*(.50+.45*b)*step(12.5,R));
  // Kerb and gutter all around.
  vec2 e=h-abs(uv);
  float rim=min(e.x,e.y),rw=max(fw.x,fw.y);
  albedo=mix(albedo,vec3(.115,.120,.055)*(.7+.6*c),(1.-smoothstep(.3,1.6,rim+1.2*(b-.5)))*.55*step(.42,noise(uv*.21+seed*5.)));
  albedo=mix(albedo,vec3(.40,.385,.35),line(rim,.13,.13,rw));
  albedo=mix(albedo,vec3(.10,.10,.095),line(rim,.33,.06,rw)*.8);
 }else if(code==14){                            // car park bays, uv in metres
  vec2 fw=max(fwidth(uv),vec2(1e-3));
  albedo=mix(vec3(.135,.137,.14),vec3(.20,.198,.19),noise(w*.4+seed*30.))*(.82+.30*noise(w*2.4));
  float row=par.x;
  float bay=dash(uv.x+.06,2.5,.12,fw.x)*band(mod(uv.y,16.),.2,5.,fw.y);
  bay=max(bay,dash(uv.x+.06,2.5,.12,fw.x)*band(mod(uv.y,16.),11.,15.8,fw.y));
  albedo=mix(albedo,vec3(.62),bay*row*.8);
 }else if(code==17){                            // open country: cut, field, wood
  vec3 k=pow(clamp(paint,0.,1.),vec3(.45454));  // samples beyond the edge extrapolate
  float steep=1.-n.y;
  float a=fbm(w*.42),b=noise(w*2.7),c=noise(w*9.3);
  vec3 grass=mix(vec3(.088,.118,.034),vec3(.185,.180,.070),a)*(.66+.42*b+.26*c);
  vec3 litter=vec3(.050,.052,.030)*(.65+.7*b);
  float strata=fbm(vec2(lp.y*2.3+fbm(w*.2)*2.2,w.x*.10));
  vec3 rock=mix(vec3(.205,.175,.140),vec3(.36,.32,.265),strata)*(.70+.45*b);
  albedo=mix(grass,litter,k.b*.9);
  albedo=mix(albedo,rock,smoothstep(.34,.56,steep+(b-.5)*.22)*(1.-k.b*.6));
  if(k.g>.02){                                  // paddies between levees
   vec2 size=vec2(6.4,3.9);
   vec2 st=w/size;
   st.x+=.37*floor(st.y);
   vec2 fw=max(fwidth(st),vec2(1e-4));
   float which=hash(floor(st)+3.);
   float rows=dash(w.y,.34,.15,max(fwidth(w.y),1e-4));
   vec3 crop=which<.45?mix(vec3(.100,.150,.040),vec3(.148,.186,.058),a):(which<.70?vec3(.270,.228,.085):(which<.85?vec3(.072,.112,.038):vec3(.150,.113,.080)));
   crop*=(.80+.28*b)*(1.-.25*rows*step(.45,which));
   float levee=max(dash(st.x+.022,1.,.044,fw.x),dash(st.y+.035,1.,.07,fw.y));
   crop=mix(crop,grass*.95,levee);
   albedo=mix(albedo,crop,smoothstep(.35,.65,k.g));
  }
  float shoreY=lp.y+(b-.5)*.22;
  albedo=mix(albedo,mix(vec3(.40,.355,.27),rock,.35)*(.75+.35*c),(1.-smoothstep(.10,.34,shoreY)));
  albedo*=mix(.42,1.,smoothstep(-.26,-.06,shoreY));
  if(k.r>.01){                                  // new cut: concrete lattice over bare earth
   vec2 fw=max(fwidth(uv),vec2(1e-4));
   float frame=max(dash(uv.x,1.05,.17,fw.x),dash(uv.y,1.05,.17,fw.y));
   float lip=max(dash(uv.x-.17,1.05,.05,fw.x),dash(uv.y-.17,1.05,.05,fw.y));
   vec3 sown=mix(rock*.80,mix(grass*.95,vec3(.070,.095,.030),.5),smoothstep(.30,.58,a+(b-.5)*.5));
   vec3 slab=vec3(.265,.262,.245)*(.70+.42*noise(w*1.7))*(1.-.25*smoothstep(.45,.8,noise(vec2(w.x*2.3,lp.y*.5))));
   vec3 cut=mix(sown*(1.-.45*lip),slab,frame);
   // A paved berm beside the track; farther out gentle ground is simply sown.
   float berm=1.-smoothstep(2.6,3.6,abs(lp.z)),gentle=smoothstep(.80,.93,n.y);
   cut=mix(cut,mix(grass,slab*.92,berm),gentle);
   albedo=mix(albedo,cut,smoothstep(.3,.6,k.r+(b-.5)*.2));
  }
 }else if(code==18){                            // fresh ballast
  albedo=mix(vec3(.21,.175,.145),vec3(.30,.27,.235),noise(w*2.3))*(.60+.62*noise(w*21.));
 }else if(code==16){                            // bare metal
  spec=.35;power=30.;
  extra=sky(reflect(-v,n))*.08;
 }
 float d=max(dot(n,sunDir),0.);
 float s=d>0.?shadowed(wp,n):0.;
 vec3 sun=beam*s*cloudShade(w);
 vec3 col=albedo*(sun*d+ambient(n)*ao);
 if(spec>0.) col+=sun*spec*pow(max(dot(n,normalize(v+sunDir)),0.),power)*(power*.02+.3);
 col+=extra*mix(.6,1.,ao);
 if(blast.w>0.){
  float r=length(lp.xz-blast.xy);
  float dt=blast.z-.043*r;
  float weight;
  vec3 burnt=ashes(lp.xz-blast.xy,dt,weight);
  col=mix(col,burnt,weight*.90);
  col+=vec3(1.3,.30,.05)*.55*(1.-smoothstep(.02,.42,abs(dt)))*(1.-smoothstep(28.,36.,r));
 }
 if(char_.x>0.) col=charred(col,lp,char_);
 if(brim>0. && n.y>.7) col=lipped(col,n);
 finalColor=encode(haze(col,wp));
 finalColor.a=stay;
}""")

let depthVertex=glsl("""//@inputs
//@library
//@motion
flat out float thin;
uniform vec4 thinned[24];
uniform float thinCount;
void main(){
 vec3 p=P;
 thin=1.;
 if(M.x>-1000.){
  int n=int(thinCount+.5);
  for(int i=0;i<n;i++) if(distance(M,thinned[i].xy)<.004) thin=thinned[i].z;
  float r=floor(K.w/16.)*.25;
  p.y-=clearing(M,K.y,r);
   float glow;
  ruin(p,M,N.y/127.,K.y,floor(K.w/16.)*.25,glow);
 }
 gl_Position=viewProj*(model*vec4(p,1.));
}""")
let depthFragment="""#version 330
void main(){}"""
/// A building that has been opened loses its shadow on the way.
let thinFragment="""#version 330
flat in float thin;
void main(){
 if(thin<.99){
  ivec2 i=ivec2(gl_FragCoord.xy)&1;
  if((thin-.25)/.75<(float(i.x^i.y)*2.+float(i.y)+.5)*.25) discard;
 }
}"""
/// Pieces that are cut by a plane need the same cut in their shadow.
let cutVertex=glsl("""//@inputs
out vec2 at;
void main(){
 at=P.xz;
 gl_Position=viewProj*(model*vec4(P,1.));
}""")
let cutFragment="""#version 330
in vec2 at;
uniform vec4 slice;
void main(){if(dot(at,slice.xy)<slice.z) discard;}"""

let groundVertex=glsl("""//@inputs
//@library
out vec3 wp;
out vec2 lp;
void main(){
 lp=P.xz;
 wp=(model*vec4(P,1.)).xyz;
 gl_Position=viewProj*vec4(wp,1.);
}""")
let groundFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec2 lp;
uniform vec2 grid;
uniform float metre;
uniform sampler2D relief;   // paved, green, soil, building height
uniform sampler2D cover;    // paddy, field, woodland, water distance
uniform sampler2D lots;
uniform vec4 hatch;
uniform vec4 blast;
uniform vec2 axis;
out vec4 finalColor;
//@library
//@surface
//@cuts
//@share
/// One surface for a whole plot. The hundreds of the code are its use, the rest its age and tone.
vec3 lotSurface(float code,vec2 w,vec2 u,float fine,float mid,float broad){
 float use=floor(code/28.),k=(code-use*28.)/27.;
 float px=max(fwidth(u.x),fwidth(u.y));
 float grain=.88+.24*mix(fine,.5,smoothstep(.03,.12,px));
 float stain=1.-.13*smoothstep(.56,.78,fbm(w*.8+k*9.));
 if(use<1.5){                                    // concrete, poured in bays
  vec3 c=mix(vec3(.235,.228,.208),vec3(.335,.325,.300),k);
  vec2 q=u/.52,f=fract(q),fw=max(fwidth(q),vec2(1e-4));
  float joint=min(line(f.x,0.,.012,fw.x)+line(f.x,1.,.012,fw.x)+line(f.y,0.,.012,fw.y)+line(f.y,1.,.012,fw.y),1.);
  c*=1.-.20*joint+(hash(floor(q))-.5)*.07*(1.-smoothstep(.02,.08,px));
  return c*grain*stain;
 }
 if(use<2.5||(use>6.5&&use<7.5)){                // asphalt, with a patch cut into it here and there
  vec3 c=mix(vec3(.082,.085,.088),vec3(.150,.150,.146),k);
  c*=1.+.22*step(.88,hash(floor(u*vec2(.8,1.3))+code));
  return c*grain*stain;
 }
 if(use<3.5){                                    // gravel
  vec3 c=mix(vec3(.225,.212,.185),vec3(.315,.300,.268),k);
  float pebble=noise(w*46.)*.6+noise(w*91.)*.4;
  c*=mix(.62+.76*pebble,1.,smoothstep(.004,.018,px));
  // Wheels keep two bare lines open; between them and along the edges the weeds come through in tufts.
  float tuft=mix(noise(w*23.)*.6+noise(w*51.)*.4,.5,smoothstep(.016,.055,px));
  float rut=1.-smoothstep(.05,.13,abs(abs(fract(u.x/1.7+(noise(w*.35)-.5)*.35)-.5)*1.7-.10));
  rut*=smoothstep(.42,.62,noise(w*.22+k*5.));
  c*=1.-.08*rut*(.6+.5*mid);
  float weeds=smoothstep(.60,.74,mid*.40+broad*.16+tuft*.44+.03)*(1.-.8*rut);
  c=mix(c,mix(vec3(.118,.140,.050),vec3(.200,.195,.090),tuft),weeds*.72);
  return c*(.92+.14*mid);
 }
 if(use<4.5){                                    // a garden: lawn or moss, raked earth, stepping stones
  vec3 lawn=mix(vec3(.088,.118,.042),vec3(.150,.165,.066),k);
  vec3 earth=vec3(.215,.188,.140);
  float tuft=mix(noise(w*31.)*.6+noise(w*63.)*.4,.5,smoothstep(.012,.045,px));
  vec3 c=mix(lawn*(.76+.48*tuft),earth,smoothstep(.46,.68,noise(w*1.9+k*31.)*.55+fine*.22+tuft*.24)*.78);
  vec2 q=u/.115,f=fract(q)-.5;
  float path=step(.86,hash(vec2(floor(u.x/.9),code)))*step(abs(fract(u.x/.9)-.5),.075);
  c=mix(c,vec3(.33,.325,.30),path*(1.-smoothstep(.30,.36+px*8.,length(vec2((fract(u.x/.9)-.5)*7.8,f.y)))));
  return c*(.74+.52*mix(fine,.5,smoothstep(.03,.12,px)));
 }
 if(use<5.5){                                    // a vacant lot under summer weeds
  vec3 weed=mix(vec3(.120,.150,.052),vec3(.205,.205,.088),smoothstep(.3,.7,noise(w*2.7+k*17.)));
  vec3 bare=mix(vec3(.225,.195,.145),vec3(.275,.250,.205),k);
  // Ragged edges: the weeds thin out in tufts instead of ending at a line.
  float tuft=mix(noise(w*27.)*.6+noise(w*58.)*.4,.5,smoothstep(.012,.045,px));
  vec3 c=mix(weed,bare,.72*smoothstep(.44,.74,mid*.45+fine*.20+broad*.15+tuft*.24));
  return c*(.80+.34*mix(fine,.5,smoothstep(.03,.12,px)))*(.78+.44*tuft);
 }
 if(use<6.5){                                    // a kitchen garden in beds of a metre
  float bw=max(fwidth(u.y),1e-4),bed=u.y+(noise(w*1.3)-.5)*.02;
  float beds=mix(dash(bed,.155,.092,bw),.6,smoothstep(.02,.06,px));
  float crop=hash(vec2(floor(bed/.155),code));
  float leaf=mix(smoothstep(.32,.60,noise(w*vec2(17.,17.)+crop*40.)),.6,smoothstep(.02,.07,px));
  vec3 green=mix(vec3(.080,.135,.040),vec3(.165,.205,.075),fract(crop*7.));
  vec3 earth=vec3(.165,.120,.078)*(.8+.4*fine);
  return mix(earth,green,beds*leaf*step(.22,crop));
 }
 // Paving round tall buildings: large tiles in two tones with a band every few metres.
 vec2 q=u/.115,f=fract(q),fw=max(fwidth(q),vec2(1e-4));
 float joint=min(line(f.x,0.,.03,fw.x)+line(f.x,1.,.03,fw.x)+line(f.y,0.,.03,fw.y)+line(f.y,1.,.03,fw.y),1.);
 vec3 c=mix(vec3(.255,.246,.228),vec3(.340,.325,.298),k);
 c*=1.+(hash(floor(q)+code)-.5)*.16*(1.-smoothstep(.02,.06,px));
 // Not every square has the bands, and none of them is a chessboard.
 float wide=mix(.69,1.38,step(.5,fract(k*3.7)));
 vec2 g=abs(fract(u/wide)-.5);
 float gw=max(fwidth(u.x),fwidth(u.y))/wide,thick=.029/wide;
 float bands=max(1.-smoothstep(thick,thick+gw+.004,g.x),(1.-smoothstep(thick,thick+gw+.004,g.y))*step(.35,fract(k*7.3)));
 c=mix(c,c*vec3(.83,.82,.81),bands*step(.25,fract(k*5.1)));
 return c*(1.-.16*joint)*(.95+.10*fine)*stain;
}
void main(){
 if(wp.y<clipBelow) discard;
 if(hatch.z>0. && distance(lp,hatch.xy)<8.53) discard;
 vec2 w=lp+grid;
 vec4 a=texture(relief,(lp*2.+1.)/130.);
 vec4 b=texture(cover,(lp*2.+1.)/130.);
 float fine=noise(w*7.3),mid=noise(w*1.45),broad=noise(w*.23);
 float edge=(noise(w*2.6)-.5)*.42+(fine-.5)*.16;
 // Paving. Lots differ in age and material.
 vec2 u=vec2(dot(w,axis),dot(w,vec2(-axis.y,axis.x)));
 vec2 slab=u/vec2(3.3,2.3);
 slab.x+=.5*mod(floor(slab.y),2.)+.3*hash(vec2(floor(slab.y),7.));
 float own=hash(floor(slab)+vec2(17.,5.));
 vec2 sf=fract(slab),sw=max(fwidth(slab),vec2(1e-4));
 float seam=min(line(sf.x,0.,.010,sw.x)+line(sf.x,1.,.010,sw.x)+line(sf.y,0.,.014,sw.y)+line(sf.y,1.,.014,sw.y),1.);
 float t=clamp(.16+.50*own+(fine-.5)*.03,0.,1.);
 vec3 paved=mix(vec3(.175,.175,.172),vec3(.30,.288,.262),smoothstep(.30,.92,t));
 paved*=.88+.10*mid+.16*fine*(1.-smoothstep(.2,.8,fwidth(w.x)*7.));
 paved*=1.-.16*step(.84,hash(floor(u*vec2(.9,1.6))+41.))-.22*seam;
 paved*=1.-.10*smoothstep(.60,.75,fbm(w*.9));
 // Weeds collect at the edges of paving.
 float weeds=smoothstep(.62,.80,mid*.55+broad*.45+edge*.4)*(1.-a.r*.55);
 vec3 grass=mix(vec3(.105,.140,.048),vec3(.205,.200,.092),smoothstep(.25,.75,broad*.6+mid*.4));
 float blades=mix(noise(w*28.)*.6+noise(w*61.)*.4,.5,smoothstep(.012,.045,max(fwidth(w.x),fwidth(w.y))));
 grass*=(.76+.24*fine+.22*noise(w*3.1))*(.76+.48*blades);
 vec3 soil=mix(vec3(.265,.220,.158),vec3(.355,.300,.222),mid*.6+broad*.4)*(.84+.24*fine);
 vec3 wood=mix(vec3(.040,.048,.022),vec3(.078,.066,.038),mid)*(.7+.5*fine);
 // Fields are laid out on the local street axis.
 vec2 plot=u/vec2(3.9,13.);
 plot.x+=floor(plot.y)*.0;
 vec2 id=floor(plot),pf=plot-id,pw=max(fwidth(plot),vec2(1e-4));
 float r=hash(id+3.);
 float ridge=max(line(pf.x,0.,.030,pw.x)+line(pf.x,1.,.030,pw.x),line(pf.y,0.,.010,pw.y)+line(pf.y,1.,.010,pw.y));
 vec3 rice=mix(vec3(.098,.148,.044),vec3(.185,.198,.066),r);
 rice=mix(rice,vec3(.30,.225,.115),step(.86,r));
 // Rows melt together well before they are as fine as a pixel, or they weave a moire.
 float rw_=max(fwidth(u.x),fwidth(u.y)),melt=smoothstep(.012,.040,rw_);
 float rows=mix(dash(u.x,.115,.05,max(fwidth(u.x),1e-4)),.43,melt);
 rice*=.80+.24*mid+.12*rows+.10*(fine-.5);
 rice*=.90+.20*noise(w*.55+id*3.);
 // Drills run the length of a field in bundles as wide as the planter; growth differs from bundle to bundle.
 float drill=hash(vec2(floor(u.x/.23),id.y*7.+id.x));
 rice*=1.+(.16*drill-.08)*(1.-smoothstep(.08,.26,rw_));
 // Between the fields a grassy bank with the shade of the crop on one side, and a ditch along the short ends.
 float shade_=line(pf.x,.036,.020,pw.x);
 rice*=1.-.42*shade_;
 rice=mix(rice,vec3(.215,.225,.105)*(.75+.45*fine),min(ridge,1.));
 float ditch=line(pf.y,.018,.0045,pw.y)*step(.35,hash(vec2(id.y,3.)));
 rice=mix(rice,vec3(.070,.085,.080),ditch*.85);
 vec3 crop=mix(vec3(.20,.140,.085),vec3(.095,.150,.045),step(.45,hash(id*vec2(3.,2.)+9.)));
 // Beds a metre wide; no field is hoed quite evenly.
 float bed=u.x+(noise(w*.9)-.5)*.05,bw=max(fwidth(u.x),1e-4);
 float kind=hash(id*vec2(7.,3.)+21.);
 float beds=mix(dash(bed,.155,.075,bw),.48,smoothstep(.016,.052,rw_));
 crop=mix(crop,vec3(.150,.165,.062),step(.72,kind)*.8);
 crop=mix(crop,vec3(.33,.33,.31),step(.93,kind)*.55);           // mulch film
 crop*=.84+.22*beds+.22*(mid-.5)+.22*(fine-.5)+.16*(noise(w*.7+id*5.)-.5);
 vec4 s=vec4(a.r,a.g,a.b,b.b);
 s=max(s+vec4(edge*.7,edge*-.5,edge*.4,edge*.5)*step(.04,s),0.);
 s.y+=weeds*.16*s.x;
 float both=min(s.y,s.z);
 float patchy=smoothstep(.40,.60,mid*.55+broad*.35+fine*.10+(s.z-s.y)*.35);
 s.y=mix(s.y,s.y*(1.-patchy)+.0*both,step(.03,both));
 s.z=mix(s.z,s.z*patchy,step(.03,both));
 vec3 c=paved*s.x+grass*s.y+soil*s.z+wood*s.w+rice*b.r+crop*b.g;
 float total=s.x+s.y+s.z+s.w+b.r+b.g;
 c=total>.02?c/total:grass;
 // Plots of land: each has one use and one surface, and a kerb where two of them meet.
 vec2 lq=lp*8.+.5,lf=fract(lq);
 ivec2 li=ivec2(floor(lq));
 float code[4],part[4],far[4];
 float blank=0.;
 for(int i=0;i<4;i++){
  ivec2 o=ivec2(i&1,i>>1);
  vec2 t=texelFetch(lots,clamp(li+o,ivec2(0),ivec2(513)),0).rg;
  code[i]=floor(t.r*255.+.5);far[i]=t.g*.25;
  part[i]=(o.x==1?lf.x:1.-lf.x)*(o.y==1?lf.y:1.-lf.y);
  blank=max(blank,step(code[i],.5));
 }
 float best=0.,own1=0.,own2=-1.;
 for(int i=0;i<4;i++){
  float g=0.;
  for(int j=0;j<4;j++) g+=code[j]==code[i]?part[j]:0.;
  if(g>best){best=g;own1=code[i];}
 }
 for(int i=0;i<4;i++) if(code[i]!=own1) own2=code[i];
 vec3 c1=own1>27.?lotSurface(own1,w,u,fine,mid,broad):c;
 if(own2>=0.){
  // The distances to the border run straight through it, whatever its direction.
  float d=0.,px=max(max(fwidth(lp.x),fwidth(lp.y))*.7,.0025);
  for(int i=0;i<4;i++) d+=part[i]*(code[i]==own1?far[i]:-far[i]);
  if(blank>.5) d=(best-.5)*.125;
  vec3 c2=own2>27.?lotSurface(own2,w,u,fine,mid,broad):c;
  c1=mix(c2,c1,smoothstep(-px,px,d));
  if(own1>27. && own2>27.) c1=mix(c1,vec3(.34,.33,.31)*(.8+.3*fine),(1.-smoothstep(.007,.007+px,abs(d)))*.75*min(1.,.012/px));
 }
 c=c1;
 // Damp margin beside water.
 c*=mix(.70,1.,smoothstep(0.,.12,b.a));
 float h=a.a*10.;
 float ao=1./(1.+.42*h);
 vec3 col=light(c,vec3(0.,1.,0.),wp,w,ao);
 if(blast.w>0.){
  vec2 q=lp-blast.xy;
  float rr=length(q),dt=blast.z-.043*rr;
  float weight;
  vec3 burnt=ashes(q,dt,weight);
  col=mix(col,burnt*(.75+fine*.5),weight*.92);
  col+=vec3(1.3,.22,.02)*(1.-smoothstep(.08,.84,abs(dt)))*(1.-smoothstep(28.,36.,rr));
 }
 float left=glass(wp);
 if(left<=0.) discard;
 col=lipped(col,vec3(0.,1.,0.));
 finalColor=encode(haze(col,wp));
 finalColor.a=kept(left);
}""")

let waterFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec2 lp;
uniform vec2 grid;
uniform sampler2D cover;
uniform vec3 coverMap;
uniform sampler2D mirror;
uniform vec4 mirrorInfo;   // 1/width, 1/height, on
uniform vec4 seas;         // how much of a sea the water is, at the corners of the tile
out vec4 finalColor;
//@library
//@surface
//@waves
//@cuts
//@share
void main(){
 vec2 w=lp+grid;
 float t=air.z;
 float shore=texture(cover,coverMap.x>0.?lp*coverMap.x+coverMap.yz:(lp*2.+1.)/130.).a;
 float open=smoothstep(.12,.95,shore);
 vec2 mid_=clamp(lp/64.,0.,1.);
 float sea=mix(mix(seas.x,seas.y,mid_.x),mix(seas.z,seas.w,mid_.x),mid_.y);
 float px=max(length(dFdx(w)),length(dFdy(w)));
 vec2 drift=vec2(.23,.11)*t;
 float wind;
 vec2 g=ripple(w,open,px,wind);
 float height=mix(.115,.170,sea);
 vec3 n=normalize(vec3(-g.x*height,1.,-g.y*height));
 vec3 v=normalize(eye-wp);
 float nv=max(dot(n,v),0.);
 float f=.024+.976*pow(1.-nv,4.6);
 f=min(f*1.35+.010,1.);
 // Waves too small to see still tilt the surface: it then shows sky from higher up,
 // and less of it, in streaks that follow the wind.
 float lost=smoothstep(.02,.30,px)*mix(.55,1.,open);
 f*=1.-lost*mix(.16,.44,wind);
 vec3 r=reflect(-v,n);
 r.y=abs(r.y)+.01+lost*mix(.10,.30,wind);
 vec3 env=sky(normalize(r))*mix(vec3(.90,.88,.80),vec3(1.),sea);
 vec2 suv=gl_FragCoord.xy*mirrorInfo.xy;
 // A rough surface draws reflections out towards the viewer.
 float dist=length(eye-wp);
 vec2 push=n.xz*vec2(.55,.75)*clamp(9./dist,.05,.5);
 float smear=(.010+.022*wind)*clamp(40./dist,.35,1.3);
 vec4 m=vec4(0.);
 float total=0.;
 for(int i=0;i<7;i++){
  float k=float(i)/3.-1.;
  float q=1.-.72*k*k;
  vec2 at=suv+push*(1.+.5*k)+vec2(0.,k*smear);
  vec4 c=texture(mirror,clamp(at,.001,.999));
  m+=vec4(pow(max(c.rgb,0.),vec3(2.2)),c.a)*q;
  total+=q;
 }
 m/=total;
 env=mix(env,m.rgb/max(m.a,.05),mirrorInfo.z*smoothstep(.0,1.,m.a));
 float murk=fbm(w*.11+drift*.03);
 vec3 deep=mix(vec3(.036,.049,.036),vec3(.022,.048,.053),max(sea,open*.18));
 vec3 silt=vec3(.088,.088,.058);
 vec3 body=mix(deep,silt,.62*exp(-shore*7.)+.24*smoothstep(.46,.78,murk));
 // Light entering the front of a wavelet comes back out of it.
 body*=1.+.55*clamp(dot(g,normalize(sunDir.xz)),-1.2,1.2)*mix(.8,1.,wind);
 float d=max(sunDir.y,0.);
 float s=shadowed(wp,vec3(0.,1.,0.));
 // Light spreads below the surface, so a shadow on deep water is only a hint of itself.
 vec3 sun=beam*s*cloudShade(w);
 vec3 col=body*(sun*d*.95+beam*cloudShade(w)*d*.95*(1.-s)*.72+ambient(vec3(0.,1.,0.))*.85);
 col=mix(col,env,f);
 // Sun glitter widens as single waves fall below a pixel.
 float broad=clamp(px*2.4,0.,1.);
 float hn=max(dot(n,normalize(v+sunDir)),0.);
 col+=sun*mix(1.9,.35,broad)*pow(hn,mix(520.,90.,broad))*mix(.5,1.,open);
 float foam=smoothstep(.045,.0,shore)*smoothstep(.35,.85,noise(w*8.3+vec2(t*.5,-t*.3))*.6+noise(w*2.3+vec2(-t*.2,t*.3))*.4);
 col=mix(col,vec3(.42,.45,.43)*(sun*d+ambient(vec3(0,1,0))),foam*.30*(.35+sea));
 finalColor=encode(haze(col,wp));
 finalColor.a=kept(glass(wp));
}""")

let treeVertex=glsl("""//@inputs
//@crowdInputs
//@library
//@motion
out vec3 wp;
out vec3 lp;
out vec3 normal;
out vec4 paint;
out vec2 uv;
out vec3 own;
flat out float card;
flat out float thin;
//@window
uniform vec4 slice;
uniform vec4 hatch;
invariant gl_Position;     // two passes meet at exactly the same depth
void main(){
 float c=cos(J.x),s=sin(J.x);
 vec3 p=P*I.w;
 float gust=sin(air.z*1.3+I.x*.7+I.z*.9)*.6+sin(air.z*2.7+P.y*4.+J.y*40.)*.4;
 p.x+=gust*.022*P.y*P.y*I.w;
 p=vec3(c*p.x+s*p.z,p.y,-s*p.x+c*p.z);
 vec3 at=I.xyz;
 float h=I.w*1.5;
 float down=clearing(at.xz,h,I.w*.5);
 float keep=1.-.80*clamp(down/h,0.,1.);
 p*=keep;
 if(slice.w>.5 && dot(at.xz,slice.xy)<slice.z) p*=0.;
 if(hatch.z>0. && distance(at.xz,hatch.xy)<8.8) p*=0.;
 if(blast.w>0.){
  float dist=length(at.xz-blast.xy);
  p*=1.-.94*smoothstep(0.,.6,blast.z-dist*.043)*(1.-smoothstep(blast.w-3.,blast.w,dist));
 }
 vec3 stem=(model*vec4(at,1.)).xyz;
 thin=min(veil(stem+vec3(0.,h*.55,0.),I.w*.45),veil(stem+vec3(0.,h*.90,0.),I.w*.25));
 vec3 q=at+p;
 lp=q;
 wp=(model*vec4(q,1.)).xyz;
 vec3 n=N.xyz/127.;
 normal=vec3(c*n.x+s*n.z,n.y,-s*n.x+c*n.z);
 card=N.w;
 paint=vec4(pow(C.rgb,vec3(2.2)),C.a);
 if(N.w<1.5) paint.rgb*=pow(H.rgb,vec3(2.2))*3.45;
 uv=T;
 own=P;
 gl_Position=viewProj*vec4(wp,1.);
}""")
let treeFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec3 lp;
in vec3 normal;
in vec4 paint;
in vec2 uv;
in vec3 own;
flat in float card;
uniform sampler2D leaves;
uniform sampler2D relief;
uniform vec2 grid;
out vec4 finalColor;
//@library
//@surface
//@share
flat in float thin;
void main(){
 if(wp.y<clipBelow) discard;
 float alpha=1.;
 vec3 c=paint.rgb;
 if(card>.5 && card<1.5){
  vec4 t=texture(leaves,uv);
  vec2 q=uv*512.;
  float level=max(0.,.5*log2(max(dot(dFdx(q),dFdx(q)),dot(dFdy(q),dFdy(q)))));
  alpha=t.a*(1.+level*.24);
  alpha=(alpha-.40)/max(fwidth(alpha),.10)+.5;
  if(alpha<.12) discard;
  // Averaging flattens the leaves with distance, so the contrast is given back.
  float leaf=.46+(t.r-.46)*(1.+.75*min(level,3.));
  // A spray is brightest in its middle and sinks into the crown at its edge.
  vec2 e=fract(uv*2.)-.5;
  float core=1.-smoothstep(.10,.44,length(e));
  c*=max(.12,.36+1.10*leaf)*mix(.95,1.03,core);
 }else if(card<.5){
  // The mass behind the sprays shows leaves too: the full middle of a spray, mirrored.
  vec3 g=cross(dFdx(own),dFdy(own)),a=abs(g);
  vec2 q=a.y>a.x&&a.y>a.z?own.xz:(a.x>a.z?own.zy:own.xy);
  q+=.02*sin(own.yz*23.);
  vec2 k=abs(fract(q*5.3)*2.-1.);
  vec2 gx=dFdx(q)*2.1,gy=dFdy(q)*2.1;
  float level=max(0.,.5*log2(max(dot(gx,gx),dot(gy,gy))*262144.));
  float leaf=.46+(textureGrad(leaves,.15+.20*k,gx,gy).r-.46)*(1.+.75*min(level,3.));
  c*=max(.12,.36+1.10*leaf)*.80;
 }
 // Boughs differ in tone; the sprays and the mass behind them share it.
 if(card<1.5){
  float bough=noise(own.xz*5.1+own.y*vec2(4.1,-3.3))*.65+noise(own.xz*13.+own.y*vec2(-9.,7.))*.35;
  c*=.62+.76*bough;
  // Young leaves on the outside are paler than the old ones below.
  c*=mix(vec3(.92,.96,1.02),vec3(1.10,1.05,.86),smoothstep(.35,.75,bough)*clamp(normal.y*.6+.5,0.,1.));
 }
 vec3 n=normalize(normal);
 vec3 v=normalize(eye-wp);
 float occ=paint.a;
 float d=dot(n,sunDir);
 float wrap=clamp(d*.72+.28,0.,1.);
 float s=shadowed(wp+sunDir*.16,sunDir);
 vec3 sun=beam*s*cloudShade(lp.xz+grid);
 float through=pow(max(dot(-v,sunDir),0.),3.)*.5+.13;
 vec3 col=c*(sun*wrap*mix(.35,1.,occ)+ambient(n)*occ*.95);
 if(card>.5) col+=c*vec3(1.2,1.15,.5)*sun*through*occ*.40;
 finalColor=vec4(encode(haze(col,wp)).rgb,clamp(alpha,0.,1.)*kept(thin));
}""")
/// The same for walls, roofs and streets: everything that decides whether a sample is covered
/// stands before the colours in the shader above.
let solidCoverFragment=
    let mark=" vec3 n=normalize(normal);\n vec3 v=normalize(eye-wp);\n if(dot(n,v)<0. && code!=3"
    let cut=solidFragment.IndexOf mark
    if cut<0 then failwith "solid cover"
    solidFragment.Substring(0,cut)+" finalColor=vec4(0.,0.,0.,stay);\n}"
/// Which samples a tree covers, and nothing else: the colours follow in a second pass, only
/// where a leaf is really seen.
let treeCoverFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec2 uv;
flat in float card;
flat in float thin;
uniform sampler2D leaves;
out vec4 finalColor;
//@library
//@share
void main(){
 if(wp.y<clipBelow) discard;
 float alpha=1.;
 if(card>.5 && card<1.5){
  vec2 q=uv*512.;
  float level=max(0.,.5*log2(max(dot(dFdx(q),dFdx(q)),dot(dFdy(q),dFdy(q)))));
  alpha=texture(leaves,uv).a*(1.+level*.24);
  alpha=(alpha-.40)/max(fwidth(alpha),.10)+.5;
  if(alpha<.12) discard;
 }
 finalColor=vec4(0.,0.,0.,clamp(alpha,0.,1.)*kept(thin));
}""")
let treeDepthFragment=glsl("""#version 330
#define FRAGMENT
in vec4 paint;
in vec2 uv;
flat in float card;
uniform sampler2D leaves;
void main(){if(card>.5 && card<1.5 && texture(leaves,uv).a<.36) discard;}""")

let propVertex=glsl("""//@inputs
//@crowdInputs
//@library
//@motion
out vec3 wp;
out vec3 lp;
out vec3 normal;
out vec3 paint;
flat out int code;
flat out float thin;
//@window
uniform vec4 hatch;
uniform float debris;
void main(){
 float c=cos(J.x),s=sin(J.x);
 vec3 p=P*I.w;
 if(hatch.z>0. && distance(I.xz,hatch.xy)<8.8) p*=0.;
 p=vec3(c*p.x+s*p.z,p.y,-s*p.x+c*p.z);
 if(blast.w>0.){
  float dist=length(I.xz-blast.xy);
  float gone=smoothstep(0.,.6,blast.z-dist*.043)*(1.-smoothstep(blast.w-3.,blast.w,dist));
  if(debris<.5) p*=1.-gone;
 }
 vec3 foot=(model*vec4(I.xyz,1.)).xyz;
 thin=min(veil(foot+vec3(0.,I.w*.5,0.),.12),veil(foot+vec3(0.,I.w,0.),.12));
 vec3 spot=I.xyz;
 float hot=0.;
 if(debris>.5){                                 // thrown out from the centre, tumbling, then at rest
  float u=hash(I.xz*7.1),v=hash(I.zx*5.3);
  float age=blast.z-.05-.45*v;
  float s=clamp(age/(.75+1.25*u),0.,1.);
  float turn=(1.-s)*(7.+9.*v);
  vec2 cs=vec2(cos(turn),sin(turn));
  p.xy=mat2(cs.x,cs.y,-cs.y,cs.x)*p.xy;
  p.yz=mat2(cs.x,cs.y,-cs.y,cs.x)*p.yz;
  p*=step(0.,age);
  spot.xz*=mix(.08,1.,s);
  spot.y+=(5.+22.*u*v)*s*(1.-s)*2.;
  hot=(1.-s)*step(.45,u);
 }
 vec3 q=spot+p;
 lp=q;
 wp=(model*vec4(q,1.)).xyz;
 vec3 n=N.xyz/127.;
 normal=vec3(c*n.x+s*n.z,n.y,-s*n.x+c*n.z);
 code=int(N.w+.5);
 paint=pow(C.a>.5?C.rgb:H.rgb,vec3(2.2));
 paint=mix(paint,vec3(1.5,.42,.05),hot*.8);
 gl_Position=viewProj*vec4(wp,1.);
}""")
let propFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec3 lp;
in vec3 normal;
in vec3 paint;
flat in int code;
uniform vec2 grid;
uniform sampler2D relief;
uniform vec2 reliefOn;
out vec4 finalColor;
//@library
//@surface
//@share
flat in float thin;
void main(){
 if(wp.y<clipBelow) discard;
 vec3 n=normalize(normal),v=normalize(eye-wp);
 float ao=1.;
 if(reliefOn.x>.5) ao=1./(1.+.42*texture(relief,(lp.xz*2.+1.)/130.).a*10.);
 ao*=mix(.45,1.,smoothstep(0.,.12,lp.y));
 float d=max(dot(n,sunDir),0.);
 float s=shadowed(wp,n);
 vec3 sun=beam*s*cloudShade(lp.xz+grid);
 vec3 col=paint*(sun*d+ambient(n)*ao);
 float f=pow(1.-max(dot(n,v),0.),5.);
 if(code==9) col=vec3(.010,.013,.016)+sky(reflect(-v,n))*(.10+.8*f)*ao;
 if(code==10) col+=sky(reflect(-v,n))*(.045+.5*f)*ao+sun*.9*pow(max(dot(n,normalize(v+sunDir)),0.),90.);
 finalColor=encode(haze(col,wp));
 finalColor.a=kept(thin);
}""")

let skyFragment=glsl("""#version 330
#define FRAGMENT
in vec2 uv;
uniform mat4 unproject;
uniform vec4 cloud;
out vec4 finalColor;
//@library
void main(){
 vec4 q=unproject*vec4(uv*2.-1.,1.,1.);
 vec3 d=normalize(q.xyz/q.w-eye);
 vec3 c=sky(d);
 float disc=smoothstep(.99955,.99985,dot(d,sunDir));
 if(d.y>.012){
  vec2 p=d.xz/(d.y+.11)*1.35+vec2(air.z*.004,air.z*.0015)+cloud.xy;
  float n=fbm(p*1.25)*.62+fbm(p*3.4+5.)*.38;
  float k=smoothstep(cloud.z,cloud.z+.24,n);
  float inner=fbm(p*1.25+sunDir.xz*.16)*.62+fbm(p*3.4+5.+sunDir.xz*.10)*.38;
  float shade=clamp(.78+(n-inner)*2.6,.35,1.25);
  vec3 white=mix(ambient(vec3(0,1,0))*1.25,beam*.72+ambient(vec3(0,1,0))*.45,shade*.72);
  c=mix(c,white,k*.88*smoothstep(.012,.16,d.y));
  disc*=1.-k;
 }
 c+=beam*disc*9.;
 finalColor=encode(c);
}""")

/// Japan as a relief map: real coasts and mountains under a ship or an aircraft.
let chartVertex=glsl("""//@inputs
//@library
uniform vec4 geo;         // place of the centre, place per unit
uniform vec4 chart;       // tallest mountain, units per texel, height of the clouds, ship
uniform sampler2D islands;
out vec3 wp;
out vec2 place;
void main(){
 place=geo.xy+P.xz*geo.zw;
 float lod=max(0.,log2(P.y/chart.y));
 vec4 t=textureLod(islands,place,lod);
 float h=min(t.a,textureLod(islands,place,lod+2.5).a*2.6);       // no needles on small islands
 h*=1.-smoothstep(.40,.60,sea_(t));
 if(min(place.x,place.y)<0.||max(place.x,place.y)>1.) h=0.;
 wp=vec3(P.x,h*chart.x,P.z);
 gl_Position=viewProj*vec4(wp,1.);
}""")
let chartFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec2 place;
uniform vec4 geo;
uniform vec4 chart;
uniform vec4 wake;        // heading, strength
uniform sampler2D islands;
uniform sampler2D cover;   // towns, woods, fields: measured from the national map
out vec4 finalColor;
//@library
float veil(vec2 p){
 p+=vec2(fbm(p*.9+3.),fbm(p*.9+17.))*.7;
 return fbm(p);
}
void main(){
 vec2 grid=vec2(4864.,5120.);
 vec2 w=place*grid;              // tiles
 vec2 u=w*chart.y;               // units
 vec4 t=texture(islands,place);
 bool off=min(place.x,place.y)<0.||max(place.x,place.y)>1.;
 float foot=length(fwidth(u));
 float soft=clamp(foot/chart.y*.5,.06,.4);
 float sea=off?1.:smoothstep(.55-soft,.55+soft,sea_(t));
 vec3 v=normalize(eye-wp);
 float lit=shadowed(wp+vec3(0.,.02,0.),vec3(0.,1.,0.));
 // Land ------------------------------------------------------------------
 float e=max(1.,foot/chart.y);
 float hx=texture(islands,place+vec2(e,0.)/grid).a-texture(islands,place-vec2(e,0.)/grid).a;
 float hy=texture(islands,place+vec2(0.,e)/grid).a-texture(islands,place-vec2(0.,e)/grid).a;
 vec2 tilt=vec2(hx,hy)*chart.x/(2.*e*chart.y);
 float fine=1.-smoothstep(.10,.55,foot);
 float g1=fbm(u*1.3),g2=fbm(u*4.7+31.);
 float gully=(g2-.5)*fine;
 vec3 n=normalize(vec3(-tilt.x+gully*length(tilt)*1.6,1.,-tilt.y+(g1-.5)*length(tilt)*1.6*fine));
 float high=t.a;
 float flatness=1.-smoothstep(.10,.42,length(tilt));
 vec3 plain=mix(vec3(.085,.125,.042),vec3(.150,.145,.066),smoothstep(.36,.70,fbm(w*.31))*mix(.55,1.,fine));
 // Fields lie at a different angle in every valley.
 vec2 vale=floor(u*.45+fbm(u*.5)*1.6);
 float turn=hash(vale)*3.1;
 vec2 lot=mat2(cos(turn),sin(turn),-sin(turn),cos(turn))*u*vec2(5.2,8.4);
 float plots=1.-smoothstep(.06,.22,foot);
 plain*=mix(1.,.86+.28*hash(floor(lot)+vale*7.),plots);
 plain=mix(plain,plain*vec3(1.18,1.0,.74),plots*step(.80,hash(floor(lot)+3.)));
 // Towns, woods and farmland lie where the survey has them.
 vec4 k=texture(cover,place);
 float town=smoothstep(.30,.74,k.r+(g2-.5)*.20*fine+(noise(w*1.9)-.5)*.10);
 // Towns read as a fine grain of roofs between darker streets.
 vec2 block=mat2(cos(turn),sin(turn),-sin(turn),cos(turn))*u*46.;
 float far_=smoothstep(.006,.020,foot);
 float roof=hash(floor(block)+11.);
 vec2 gap=abs(fract(block)-.5);
 vec3 roofs=mix(vec3(.115,.11,.105),vec3(.31,.295,.27),roof*roof)*mix(1.,.55,step(.40,max(gap.x,gap.y)));
 roofs=mix(roofs,vec3(.24,.10,.055),step(.93,roof)*.6);
 // Streets every few houses, and greenery between them.
 vec2 quarter=block/vec2(7.,5.),qf=abs(fract(quarter)-.5);
 roofs=mix(roofs,vec3(.16,.16,.162),step(.43,max(qf.x,qf.y)));
 roofs=mix(roofs,vec3(.055,.080,.030),step(.80,hash(floor(block)+27.))*.8);
 plain=mix(plain,mix(roofs,vec3(.150,.148,.130)*(.85+.3*g2),far_),town*mix(.86,.92,fine));
 vec3 wood=mix(vec3(.020,.046,.017),vec3(.052,.080,.026),g1*.55+g2*.45);
 float woods=smoothstep(.40,.60,k.g+(g1-.5)*.22+(noise(w*2.3+5.)-.5)*.16)*(1.-town);
 vec3 land=mix(plain,wood,woods);
 land=mix(land,vec3(.085,.105,.050),smoothstep(.62,.80,high)*woods*.5);
 land=mix(land,vec3(.15,.125,.095),smoothstep(.46,.74,high+(g2-.5)*.18));
 land=mix(land,vec3(.80,.84,.88),smoothstep(.70,.86,high+(g2-.5)*.14));
 vec3 ground=land*(beam*max(dot(n,sunDir),0.)*lit+ambient(n));
 // Sea -------------------------------------------------------------------
 float shelf=0.;
 // The share of land around a place, taken from blurred copies of the coast so that no
 // copy of its outline shows in the water.
 for(int k=0;k<3;k++){
  float level=2.6+float(k)*1.1;
  for(int i=0;i<6;i++){
   float a=float(i)*1.0472+float(k)*.5;
   vec4 s=textureLod(islands,place+vec2(cos(a),sin(a))*exp2(level)*.85/grid,level);
   shelf+=1.-clamp((sea_(s)+.03)/.77,0.,1.);
  }
 }
 shelf=off?0.:shelf/18.;
 float clock=air.z;
 vec2 q1=u*1.7+vec2(clock*.35,clock*.12),q2=u*4.3-vec2(clock*.30,-clock*.42);
 float calm=1./(1.+foot*foot*30.);
 vec2 wave=vec2(noise(q1+vec2(.2,0.))-noise(q1-vec2(.2,0.)),noise(q1+vec2(0.,.2))-noise(q1-vec2(0.,.2)))*.22
          +vec2(noise(q2+vec2(.2,0.))-noise(q2-vec2(.2,0.)),noise(q2+vec2(0.,.2))-noise(q2-vec2(0.,.2)))*.16*calm;
 // Where the ship has passed.
 float s=-1.,c=0.,wedge=0.;
 if(wake.z>0.){
  s=-dot(wp.xz,wake.xy)-1.0;
  c=wp.x*wake.y-wp.z*wake.x-.5*wake.w*max(s,0.)*max(s,0.);
  float b=max(s+2.6,0.);
  wedge=(1.-smoothstep(.30*b+.10,.36*b+.45,abs(c)))*exp(-b*.11)*wake.z*step(0.,s+2.6);
  float swell=cos((s-c*c/(b+.6)*1.2)*5.2+clock*1.5);
  wave+=wake.xy*swell*.050*wedge*calm;
 }
 vec3 m=normalize(vec3(-wave.x,1.,-wave.y));
 vec3 body=mix(vec3(.010,.044,.072),vec3(.030,.150,.165),smoothstep(.02,.62,shelf));
 body*=.88+.24*fbm(u*.12+vec2(clock*.01,0.));
 vec3 water=body*(beam*.85*lit+ambient(vec3(0.,1.,0.)));
 float f=.02+.98*pow(1.-max(dot(m,v),0.),5.);
 vec3 r=reflect(-v,m);
 r.y=abs(r.y)+.02;
 water=mix(water,sky(normalize(r)),min(f,.75));
 // The sun breaks up into sparks on the small ripples; far away only a sheen is left.
 vec2 q3=u*15.+vec2(-clock*.9,clock*.6);
 vec2 fleck=vec2(noise(q3+vec2(.3,0.))-noise(q3-vec2(.3,0.)),noise(q3+vec2(0.,.3))-noise(q3-vec2(0.,.3)));
 vec3 half_=normalize(v+sunDir);
 float near_=1.-smoothstep(.02,.09,foot);
 float spark=0.;
 float chance=pow(max(dot(normalize(vec3(-wave.x*.8-fleck.x*.10,1.,-wave.y*.8-fleck.y*.10)),half_),0.),70.);
 chance*=smoothstep(.30,.75,noise(u*1.4+vec2(clock*.25,3.)));
 vec2 across=normalize(vec2(eye.z,-eye.x)+1e-4);
 for(int k=0;k<2;k++){
  // Single flashes: each small patch of water faces the sun for a moment.
  vec2 g=u*(k==0?11.:18.)+float(k)*5.3,i=floor(g),q=fract(g)-.5;
  float beat=clock*(.7+hash(i+3.)*.9)+hash(i+9.)*9.;
  float on=step(1.-chance*.42,hash(i+floor(beat)*7.7))*sin(3.14159*fract(beat));
  q-=(vec2(hash(i+13.),hash(i+17.))-.5)*.4;
  q=vec2(dot(q,across)*.75,dot(q,vec2(-across.y,across.x))*2.4);
  spark+=on*(1.-smoothstep(.02,.26,length(q)));
 }
 float sheen=pow(max(dot(normalize(vec3(-wave.x*.4,1.,-wave.y*.4)),half_),0.),70.);
 water+=beam*lit*(spark*.44*near_+sheen*mix(.050,.016,near_));
 float surf=noise(u*6.5+vec2(clock*.35,-clock*.3))*.6+noise(u*15.)*.4;
 float rim=0.;
 for(int i=0;i<8;i++){
  float a=float(i)*.7854;
  vec4 s=textureLod(islands,place+vec2(cos(a),sin(a))*min(1.5,.42/chart.y)/grid,0.);
  rim+=1.-smoothstep(.45,.65,sea_(s));
 }
 rim=off?0.:rim/8.;
 float swash=.5+.5*sin(clock*.9+fbm(u*.8)*14.);
 float foam=smoothstep(.02,.40,rim)*smoothstep(.34,.66,surf+.22*rim)*(.35+.40*swash)*mix(.4,1.,calm);
 // The wake: churned water behind the stern and two arms spreading from the bow.
 if(wake.z>0.){
  float rough=noise(u*7.+vec2(0.,clock*.6))*.55+noise(u*17.)*.45;
  float back=max(s,0.),b=max(s+2.6,0.);
  float half_w=.20+.075*back;
  float churn=(1.-smoothstep(half_w*.35,half_w,abs(c)))*smoothstep(-.4,.5,s)*exp(-back*.13);
  // Air bubbles leave a pale lane long after the foam is gone.
  float lane=(1.-smoothstep(half_w*.5,half_w*1.25,abs(c)))*smoothstep(-.2,1.2,s)*exp(-back*.055);
  water=mix(water,vec3(.055,.215,.235)*(beam*.85*lit+ambient(vec3(0.,1.,0.))),lane*.55*wake.z);
  // The arms are rows of short crests, each a little askew.
  float edge=abs(abs(c)-.26-.31*b);
  float crest=.5+.5*sin((s*.7+abs(c)*2.3)*9.+noise(u*1.6)*2.2);
  float arm=exp(-edge*edge/((.05+.052*b)*(.05+.052*b)))*exp(-b*.105)*mix(1.,.62+.38*crest,smoothstep(.5,3.,b));
  float hull=(1.-smoothstep(0.,.22,abs(abs(c)-.42-.10*b)))*smoothstep(0.,.3,b)*(1.-smoothstep(1.6,3.2,b));
  arm*=step(-2.4,s);
  foam=max(foam,wake.z*max(smoothstep(.20,.90,(churn*1.25+hull*.9)*(.30+1.15*rough)),.60*smoothstep(.10,.95,arm*(.45+1.0*rough))));
 }
 water=mix(water,vec3(.74,.80,.82)*(beam*.55*lit+ambient(vec3(0.,1.,0.))),foam*.85);
 vec3 col=mix(ground,water,sea);
 // Clouds float above the map and shade it.
 float hc=chart.z;
 vec2 drift=vec2(clock*.16,clock*.05);
 float cover=mix(.545,.565,chart.w);
 vec2 sh=u+sunDir.xz/max(sunDir.y,.2)*hc;
 col*=1.-mix(.42,.12,chart.w)*smoothstep(cover,cover+.14,veil((sh+drift)*.060));
 if(eye.y>hc && v.y>.02){
  vec2 step_=v.xz/v.y*max(hc-wp.y,0.);
  vec2 c=u+step_;
  float tuft=fbm((c+drift)*.75+5.),wisp=fbm((c+drift)*2.9);
  float curl=(tuft-.5)*.20+(wisp-.5)*.10*fine;
  float d=veil((c+drift)*.060)+curl;
  float a=smoothstep(cover+.01,cover+.085,d);
  if(a>0.){
   float d2=veil((c+drift+sunDir.xz*1.5)*.060)+(fbm((c+drift+sunDir.xz*.35)*.75+5.)-.5)*.20;
   float thick=smoothstep(cover,cover+.26,d);
   float side=clamp(.50+(d-d2)*4.2,0.,1.);
   vec3 shade=mix(ambient(vec3(0.,1.,0.))*.95,beam*.62+ambient(vec3(0.,1.,0.))*.85,side)*(.80+.20*thick);
   a*=mix(.55,.96,thick)*mix(1.,smoothstep(9.,22.,length(wp.xz+step_)),chart.w);
   col=mix(col,shade*.80,a);
  }
 }
 finalColor=encode(haze(col,wp));
}""")
/// The ground of the country beyond the towns: rings that widen with distance,
/// raised to the real relief. The vertices have no data of their own.
let farRings,farSides=214,360
let farVertex=glsl("""//@inputs
//@library
//@realm
uniform vec4 geo;
uniform sampler2D islands;
out vec3 wp;
out vec2 place;
void main(){
 int q=gl_VertexID/6,c=gl_VertexID%6;
 int side=q%360+(c==1||c==2||c==4?1:0),ring=q/360+(c==2||c==4||c==5?1:0);
 float a=float(side)*6.2831853/360.,r=ring==0?0.:40.*pow(1.0202,float(ring-1));
 vec2 q2=vec2(cos(a),sin(a))*r;
 vec3 p=(model*vec4(q2.x,0.,q2.y,1.)).xyz;
 place=geo.xy+q2*geo.zw;
 // The rough map of the whole country takes over where the finer one ends.
 float rough=max((textureLod(islands,place,1.).a*3790.-middle_.z)*climb,-6.)*lift(p.xz);
 p.y=-.05+mix(rough,0.,within(p.xz))+terrain(p.xz);
 wp=p;
 gl_Position=viewProj*vec4(p,1.);
}""")
let farFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec2 place;
uniform vec4 geo;
uniform vec4 middle;      // focus, offset to map coordinates of the land
uniform vec2 grid;        // the same for the sea, as in the detailed towns
uniform vec4 plots;       // corner of the detailed tiles, tiles per side
uniform float have[49];
uniform sampler2D islands;
uniform sampler2D census;     // towns, woods, fields of the whole country
out vec4 finalColor;
//@library
//@waves
//@realm
const vec2 block=vec2(7.,4.);
const float s=1.80;                       // width of a lot
bool detailed(vec2 p){
 vec2 i=floor((p-plots.xy)/64.);
 if(min(i.x,i.y)<0. || max(i.x,i.y)>=plots.z) return false;
 return have[int(i.x)+int(i.y)*int(plots.z)]>.5;
}
vec3 roofed(float seed){
 vec3 c=mix(vec3(.085,.085,.09),vec3(.20,.17,.145),step(.34,seed));
 c=mix(c,vec3(.33,.32,.30),step(.56,seed));
 c=mix(c,vec3(.16,.23,.18),step(.86,seed));
 return mix(c,vec3(.27,.095,.05),step(.93,seed));
}
void main(){
 // Where the towns themselves are loaded, only their own openings show.
 // Their water lies lower than this sheet, so at the rim one sees past its edge.
 vec3 v=normalize(eye-wp);
 bool hole=detailed(wp.xz);
 vec2 w=wp.xz+middle.zw;
 float dist=length(wp.xz-middle.xy);
 float px=max(length(dFdx(w)),length(dFdy(w)));
 if(hole){
  // Overlap by a pixel, or the sky shines through the joint.
  vec2 q=wp.xz-v.xz*((wp.y+.31)/max(v.y,.02));
  float m=clamp(px*1.3,.04,1.2);
  if(detailed(q+vec2(m,m)) && detailed(q+vec2(-m,m)) && detailed(q+vec2(m,-m)) && detailed(q-vec2(m,m))) discard;
 }
 vec3 up=vec3(0.,1.,0.);
 const mat2 lay=mat2(.93,.3676,-.3676,.93);
 float own=within(wp.xz);
 vec2 at=onRealm(wp.xz);
 vec4 k=own>0.?texture(covers,at):vec4(0.);
 vec4 t=textureLod(islands,place,0.),wide=texture(census,place);
 bool off=min(place.x,place.y)<0.||max(place.x,place.y)>1.;
 float sea=off?1.:smoothstep(-.20,-.04,sea_(t)+(noise(w*.05)-.5)*.10);
 sea=mix(sea,smoothstep(.35,.65,k.b),own);
 if(hole && sea<.5) discard;
 vec3 col=vec3(0.);
 if(sea<1.){
  vec2 tilt=vec2(0.);
  if(own<1.){
   vec2 cell=1./vec2(4864.,5120.);
   tilt+=(1.-own)*climb*3790./128.*vec2(textureLod(islands,place+vec2(cell.x,0.),.5).a-textureLod(islands,place-vec2(cell.x,0.),.5).a,
                 textureLod(islands,place+vec2(0.,cell.y),.5).a-textureLod(islands,place-vec2(0.,cell.y),.5).a);
  }
  if(own>0.){
   float e=max(4.,px*1.5),d=e*realm.z;
   tilt+=own*climb/(2.*e)*vec2(texture(heights,at+vec2(d,0.)).r-texture(heights,at-vec2(d,0.)).r,
                               texture(heights,at+vec2(0.,d)).r-texture(heights,at-vec2(0.,d)).r);
  }
  tilt*=lift(wp.xz);
  float steep=length(tilt);
  float fade1=1.-smoothstep(.25,1.1,px*.10),fade2=1.-smoothstep(.25,1.1,px*.42);
  float g1=mix(.5,fbm(w*.045),fade1),g2=mix(.5,fbm(w*.21+7.),fade2);
  // Gullies follow the slope.
  vec3 n=normalize(vec3(-tilt.x+(g1-.5)*steep*1.1+(g2-.5)*steep*.9,1.,-tilt.y+(g2-.5)*steep*1.4));
  // Fields on their terraces.
  vec2 u=lay*w;
  vec2 plot=u/vec2(5.2,13.),id=floor(plot),pf=plot-id;
  float r=hash(id+3.),sharp=1.-smoothstep(.3,1.,px/5.);
  vec3 field=mix(vec3(.125,.165,.045),mix(mix(vec3(.098,.148,.044),vec3(.185,.198,.066),r),vec3(.27,.205,.115),step(.84,r)),sharp);
  field*=.92+.16*g2;
  vec3 grass=mix(vec3(.115,.140,.052),vec3(.185,.180,.085),g1);
  // Crowns of the woods, lit from one side.
  float fine=1.-smoothstep(.3,1.,px*1.1);
  float crown=noise(w*1.1)-noise(w*1.1-sunDir.xz*.55);
  vec3 wood=mix(vec3(.026,.050,.020),vec3(.058,.082,.028),smoothstep(.3,.7,g1*.5+g2*.5))*(1.+fine*crown*1.3);
  float q=g1*.6+g2*.4;
  float woods=smoothstep(-.12,.12,mix(wide.g,k.g,own)-.5+(g2-.5)*.7);
  float farm=smoothstep(-.10,.10,mix(wide.b,k.a,own)-.30+(g2-.5)*.25);
  float town=mix(smoothstep(.30,.70,wide.r+(g1-.5)*.2),smoothstep(.25,.75,1.-k.g*1.4-k.a*1.4),own);
  vec3 land=mix(grass,field,farm);
  if(town>0.){
   vec2 lot=lay*w/s,cell_=mod(floor(lot),block);
   float grain=1.-smoothstep(.3,1.1,px/s);
   float seed=hash(floor(lot)+61.);
   vec3 yard=mix(vec3(.200,.195,.185),mix(vec3(.15,.165,.095),vec3(.110,.140,.060),step(.80,seed)),step(.55,seed));
   // Beyond the last houses their roofs are painted on.
   float painted=mix(1.,smoothstep(390.,460.,dist),own);
   vec3 roofs=mix(roofed(hash(floor(lot)+23.)),vec3(.205,.195,.180),.25);
   vec3 near_=mix(yard,roofs,painted);
   land=mix(land,mix(mix(vec3(.185,.180,.160),vec3(.190,.183,.170),painted),near_,grain),town);
  }
  land=mix(land,wood,woods);
  land=mix(land,vec3(.155,.155,.158)*(1.+.25*(g2-.5)),clamp(k.r*1.15,0.,1.)*own*(1.-.45*woods));
  land=mix(land,vec3(.80,.82,.86),smoothstep(.50,.62,t.a+(g1-.5)*.10));
  col=land*(beam*max(dot(n,sunDir),0.)*cloudShade(w)+ambient(n)*mix(1.,.86,town));
 }
 if(sea>0.){
  vec2 q=wp.xz+grid;
  float wind;
  vec2 g=ripple(q,1.,px,wind);
  vec3 n=normalize(vec3(-g.x*.170,1.,-g.y*.170));
  float nv=max(dot(n,v),0.);
  float f=min((.024+.976*pow(1.-nv,4.6))*1.35+.010,1.);
  float lost=smoothstep(.02,.30,px);              // as for the water of the towns
  f*=1.-lost*mix(.16,.44,wind);
  vec3 r=reflect(-v,n);
  r.y=abs(r.y)+.01+lost*mix(.10,.30,wind);
  vec3 sun=beam*cloudShade(q);
  vec3 body=vec3(.022,.048,.053);
  body=mix(body,vec3(.088,.088,.058),.24*smoothstep(.46,.78,fbm(q*.11)));
  body*=1.+.55*clamp(dot(g,normalize(sunDir.xz)),-1.2,1.2)*mix(.8,1.,wind);
  vec3 wet=body*(sun*max(sunDir.y,0.)*.95+ambient(up)*.85);
  wet=mix(wet,sky(normalize(r)),f);
  float broad=clamp(px*2.4,0.,1.);
  wet+=sun*mix(1.9,.35,broad)*pow(max(dot(n,normalize(v+sunDir)),0.),mix(520.,90.,broad));
  col=mix(col,wet,sea);
 }
 if(air.w>.1){                                  // towns come alight after sunset
  float lit=mix(smoothstep(.25,.65,wide.r),clamp(1.-k.g*1.4-k.a*1.2,0.,1.),own)*.8+.08;
  for(int i_=0;i_<2;i_++){
   vec2 cell=wp.xz*(i_==0?.42:.16)+middle.zw*(i_==0?.42:.16);
   vec2 i=floor(cell),g=fract(cell)-.5;
   float p=max(length(fwidth(cell)),.02);
   float on=step(.90-.45*lit,hash(i+float(i_)*37.));
   vec2 spotAt=g-(vec2(hash(i+5.),hash(i+9.))-.5)*.7;
   float spot=exp(-dot(spotAt,spotAt)/(.010+p*p*.35))*min(1.,.05/p);
   vec3 hue=hash(i+13.)>.3?vec3(1.3,.72,.30):vec3(.95,.98,1.05);
   col+=hue*on*spot*(1.-sea)*air.w*(i_==0?3.6:7.);
  }
 }
 finalColor=encode(haze(col,wp));
}""")
/// Houses of the wider country: one box for all, shaped by its placement.
let homeVertex=glsl("""//@inputs
//@crowdInputs
//@library
//@realm
uniform float grown;
uniform vec4 skip;           // where houses of a finer kind stand
out vec3 wp;
out vec3 normal;
flat out vec3 paint;
out vec2 uv;
flat out vec3 kind;          // roof, tall, seed
void main(){
 const vec3 tones[8]=vec3[8](vec3(.658,.624,.552),vec3(.584,.533,.440),vec3(.479,.407,.309),vec3(.462,.456,.434),vec3(.296,.181,.114),vec3(.255,.312,.345),vec3(.165,.205,.232),vec3(.347,.385,.385));
 int flags=int(H.a*255.+.5);
 bool plain=flags>=128;
 float c=cos(J.x),t=sin(J.x),h=J.y*grown;
 vec2 at=(model*vec4(I.x,0.,I.z,1.)).xz;
 if(at.x>skip.x && at.y>skip.y && at.x<skip.z && at.y<skip.w) h=0.;
 float rise=plain?0.:min(I.y*.21,h*.42);
 vec2 q=vec2(P.x*I.w,P.z*I.y);
 if(N.w>1.5 && !plain) q+=sign(vec2(P.x,P.z))*.085*step(P.y,1.5)+vec2(sign(P.x)*.085*step(1.5,P.y),0.);
 float y=P.y<.5?-2.5:(P.y<1.5?h-rise:h);
 if(plain && P.y>1.5) q.y=0.;
 float ground=terrain(at);
 if(h<=0.) q*=0.;
 wp=vec3(at.x+q.x*c-q.y*t,ground+y,at.y+q.x*t+q.y*c);
 vec3 n=N.xyz/127.;
 if(N.w>1.5) n=normalize(vec3(0.,I.y*.5,n.z*rise));
 normal=vec3(n.x*c-n.z*t,n.y,n.x*t+n.z*c);
 float seed=float((flags>>3)&7)/7.;
 paint=N.w>1.5?pow(H.rgb,vec3(2.2)):tones[flags&7]*(.90+.2*seed);
 kind=vec3(N.w>1.5?1.:0.,(flags&64)!=0?1.:0.,seed);
 uv=vec2(abs(N.x)>60.?P.z*I.y:P.x*I.w,y);
 gl_Position=viewProj*vec4(wp,1.);
}""")
let homeFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec3 normal;
flat in vec3 paint;
in vec2 uv;
flat in vec3 kind;
out vec4 finalColor;
//@library
void main(){
 vec3 n=normalize(normal),v=normalize(eye-wp);
 vec3 c=paint;
 float ao=1.;
 if(kind.x<.5){
  float w=max(max(length(vec2(dFdx(uv.x),dFdy(uv.x))),length(vec2(dFdx(uv.y),dFdy(uv.y)))),.01);
  float rows=dash(uv.y+.30,.42,.20,w),cols=kind.y>.5?mix(dash(uv.x,.42,.27,w),1.,step(.55,kind.z)):dash(uv.x+kind.z,.80,.34,w);
  float glass=rows*cols*step(0.,uv.y);
  float f=.04+.96*pow(1.-max(dot(n,v),0.),5.);
  c=mix(c,vec3(.035,.045,.055),glass*.85);
  // What is left of a facade when its windows melt together: bays, groups of floors, a plinth.
  float far_=smoothstep(.10,.34,w)*(kind.y>.5?1.:.55);
  float bays=dash(uv.x+kind.z*3.,mix(1.15,1.9,kind.z),mix(.30,.62,fract(kind.z*5.)),w);
  float tiers=dash(uv.y,mix(1.7,2.9,fract(kind.z*3.)),.22,w);
  c*=1.-far_*(.30*bays*step(.3,fract(kind.z*7.+.2))+.34*tiers);
  ao=mix(.55,1.,smoothstep(-.1,.7,uv.y));
  vec3 col=c*(beam*max(dot(n,sunDir),0.)*cloudShade(wp.xz)+ambient(n)*ao)+glass*sky(reflect(-v,n))*(.10+f*.6);
  if(air.w>.1) col+=vec3(1.3,.74,.32)*air.w*glass*step(.55,hash(floor(vec2(uv.x/.42,uv.y/.42))+kind.z*91.))*1.6;
  finalColor=encode(haze(col,wp));
  return;
 }
 c*=.90+.2*noise(uv*3.+kind.z*40.);
 finalColor=encode(haze(c*(beam*max(dot(n,sunDir),0.)*cloudShade(wp.xz)+ambient(n)),wp));
}""")
/// Loose crowns: the map decides which of a regular crowd of trees exist.
let copseVertex=glsl("""//@inputs
//@crowdInputs
//@library
//@realm
out vec3 wp;
out vec3 normal;
flat out vec3 paint;
uniform float grown;
void main(){
 vec2 at=(model*vec4(I.x,0.,I.z,1.)).xz;
 vec4 k=textureLod(covers,onRealm(at),0.);
 vec2 cell=floor(at-realm.xy);
 float dice=hash(cell+J.y*97.);
 float open_=(1.-k.r*1.6)*(1.-smoothstep(.02,.2,k.b));
 float want=max(smoothstep(.30,.62,k.g)*.93,.10*(1.-k.a)+.012)*open_;
 float size=step(dice,want)*I.w*mix(.62,1.12,smoothstep(.3,.6,k.g))*grown;
 float c=cos(J.x),t=sin(J.x);
 vec3 p=P*size*vec3(1.25,1.15,1.25);
 wp=vec3(at.x+p.x*c-p.z*t,terrain(at)+p.y-.05,at.y+p.x*t+p.z*c);
 vec3 n=N.xyz/127.;
 normal=vec3(n.x*c-n.z*t,n.y,n.x*t+n.z*c);
 paint=mix(vec3(.030,.052,.022),vec3(.070,.092,.032),hash(cell+31.))*mix(.8,1.12,noise(cell*.05));
 gl_Position=viewProj*vec4(wp,1.);
}""")
let copseFragment=glsl("""#version 330
#define FRAGMENT
in vec3 wp;
in vec3 normal;
flat in vec3 paint;
out vec4 finalColor;
//@library
void main(){
 vec3 n=normalize(normal);
 float lump=noise(wp.xz*5.+wp.y*3.);
 float sun=clamp(dot(n,sunDir)*.72+.28,0.,1.);
 vec3 c=paint*(.62+.76*lump);
 finalColor=encode(haze(c*(beam*sun*cloudShade(wp.xz)+ambient(n)*.9)*mix(.55,1.,clamp(n.y*.5+.6,0.,1.)),wp));
}""")
let brightFragment=glsl("""#version 330
#define FRAGMENT
in vec2 uv;
uniform sampler2D image;
uniform vec3 step_;
out vec4 finalColor;
void main(){
 vec3 c=vec3(0.);
 vec2 k=step_.xy;
 for(int i=-1;i<=1;i++)for(int j=-1;j<=1;j++){
  vec3 s=min(texture(image,uv+vec2(i,j)*k).rgb,vec3(4.));
  if(step_.z>.5){
   s=pow(max(s,0.),vec3(2.2));
   float l=max(s.r,max(s.g,s.b));
   s*=max(l-1.05,0.)/max(l,1e-3);
  }
  c+=s*(i==0?2.:1.)*(j==0?2.:1.);
 }
 finalColor=vec4(c/16.,1.);
}""")
let finishFragment=glsl("""#version 330
#define FRAGMENT
in vec2 uv;
uniform sampler2D image;
uniform sampler2D glowA;
uniform sampler2D glowB;
uniform sampler2D glowC;
uniform vec4 look;          // bloom, vignette, saturation, tilt blur
uniform vec2 pixel;
uniform sampler2D before;    // the picture before a change of scene
uniform float fade;
out vec4 finalColor;
float dither(vec2 p){return fract(52.9829189*fract(dot(p,vec2(.06711056,.00583715))))-.5;}
vec3 fetch(vec2 p){return pow(max(texture(image,p).rgb,0.),vec3(2.2));}
void main(){
 vec3 c=fetch(uv);
 float blur=look.w*smoothstep(.16,.52,abs(uv.y-.50));
 if(blur>.01){
  vec3 sum=c;
  float n=1.;
  for(int i=0;i<28;i++){
   float a=float(i)*2.399963,r=sqrt(float(i)+.5)/5.3;
   sum+=fetch(uv+vec2(cos(a),sin(a))*r*blur*pixel*11.);
   n+=1.;
  }
  c=sum/n;
 }
 if(fade>0.) c=mix(c,pow(max(texture(before,uv).rgb,0.),vec3(2.2)),fade);
 c+=(texture(glowA,uv).rgb*.5+texture(glowB,uv).rgb*.35+texture(glowC,uv).rgb*.25)*look.x;
 vec2 q=uv-.5;
 c*=1.-look.y*smoothstep(.18,.62,dot(q,q)*1.45);
 c*=1.09;
 // Leave the lower range alone and roll highlights off towards paper white.
 vec3 hi=.70+.30*(1.-exp(-(c-.70)/.30));
 c=mix(c,hi,step(.70,c));
 float l=dot(c,vec3(.2126,.7152,.0722));
 c=max(mix(vec3(l),c,look.z),0.);
 vec3 g=pow(c,vec3(.45454));
 g=mix(g,g*g*(3.-2.*g),.20);
 finalColor=vec4(g+dither(gl_FragCoord.xy)/255.,1.);
}""")
