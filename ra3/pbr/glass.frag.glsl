#version 330 compatibility
in vec3 eye,normal;
in vec2 pane;
uniform sampler2D background,film;
uniform samplerCube insideEnv,outsideEnv;
uniform mat4 view;
uniform vec4 climate,surfaceState;
uniform vec2 light;
uniform int side;
float hash(vec2 p){
 vec3 q=fract(vec3(p.xyx)*vec3(.1031,.11369,.13787));
 q+=dot(q,q.yzx+19.19);
 return fract((q.x+q.y)*q.z);
}
float rivulets(vec2 uv,float t){
 vec2 p=uv*vec2(23.,5.2);
 float seed=hash(vec2(floor(p.x),24.));
 p.y+=t*(.33+.28*seed)+seed*4.;
 float head=fract(p.y);
 float line=fract(p.x)-.5+.09*sin(p.y*6.+seed*40.)+.035*cos(p.y*12.);
 return (1.-smoothstep(.0,.044,abs(line)))*(1.-smoothstep(.08,.72,head))*smoothstep(.16,.43,seed);
}
vec3 beads(vec2 uv,float freq,float t,float wet,float flow){
 vec2 p=uv*freq;
 float column=hash(vec2(floor(p.x),11.2));
 p.y+=column*19.+t*flow*(.32+column);
 vec2 id=floor(p);
 float seed=hash(id);
 float cycle=t*(.095+seed*.12)+hash(id+8.)*13.;
 float age=fract(cycle);
 float a=hash(id+floor(cycle));
 float gate=smoothstep(.0,.11,age)*(1.-smoothstep(.72,1.,age))*smoothstep(a,a+.12,wet*1.12);
 vec2 q=fract(p)-.5;
 q.x+=(seed-.5)*.49+.043*sin(6.*p.y+column*16.)*flow;
 q.y+=(hash(id+5.)-.5)*.34;
 float radius=mix(.064,.225,hash(id+3.))*sqrt(gate);
 q.y/=1.+.64*flow;
 float dist=length(q);
 float aa=max(.008,.66*freq*length(fwidth(uv)));
 float mask=(1.-smoothstep(radius-aa,radius+aa,dist))*gate;
 vec2 slope=q/max(.025,radius);
 return vec3(slope*mask,mask);
}
void main(){
 vec2 res=vec2(textureSize(background,0)),st=gl_FragCoord.xy/res;
 vec3 N=normalize(normal),V=normalize(-eye);
 bool outside=dot(N,V)>0.;
 if(!outside)N=-N;
 float fr=pow(1.-clamp(dot(N,V),0.,1.),5.);
 vec3 R=normalize(transpose(mat3(view))*reflect(-V,N));
 vec4 env=outside?textureLod(outsideEnv,R,1.4):textureLod(insideEnv,R,1.8);
 vec3 fallback=mix(vec3(.09,.12,.15),vec3(.57,.69,.8),smoothstep(-.2,.6,R.z))*light.x;
 vec3 refl=outside?mix(fallback,env.rgb,env.a):env.rgb*(.02+.5*light.x+.48*light.y);
 float wet=side==0?texture(film,vec2(pane.x/2.36+.5,pane.y/1.26)).r:climate.y;
 vec3 drops=vec3(0.);
 if(wet>.003){
   vec2 xy=pane; float t=climate.x;
   drops=beads(xy,51.,t,wet,0.)+.65*beads(xy+6.32,104.,t,wet*.87,0.);
   xy.x+=side==2?climate.z:(side==0?0.:t*.00095*climate.w);
   drops+=beads(xy,25.,t,wet*wet,1.);
   float run=rivulets(xy,t)*wet*wet;
   drops.xy+=vec2(.26*run,-.10*run);
   drops.z+=.34*run;
 }
 vec2 bend=drops.xy*vec2(.009,.015);
 vec3 base=texture(background,clamp(st+bend,vec2(.001),vec2(.999))).rgb;
 vec3 result=mix(base*vec3(.964,.986,.989),refl,(outside?.15:.045)+fr*.49);
 if(side==2){
   // Neutral green laminated glazing. The driver's cab cube is not a saloon.
   float sky=smoothstep(-.18,.48,R.z+.055*drops.y);
   vec3 tint=mix(vec3(.045,.079,.094),vec3(.39,.54,.69),sky)*(.27+.73*light.x);
   vec3 reflected=outside?mix(refl,tint,.42):mix(base,tint,.42);
   float weight=outside?.19+.08*wet+.44*fr:.055+.12*fr;
   result=mix(base*vec3(.79,.894,.939),reflected,weight);
   result+=drops.z*vec3(.054,.081,.099)*(.37+.63*light.x);
 }
 float glint=pow(max(0.,1.-length(drops.xy-vec2(-.24,.46))*2.2),4.);
 result+=drops.z*(glint*.65+(.11*drops.y-.014))*(.13+.87*light.x+.25*light.y);
 float edge=side==0?smoothstep(.55,1.13,max(abs(pane.x),abs(pane.y-.63)*1.8)):smoothstep(.2,.48,abs(pane.y-.42));
 float grain=hash(floor(pane*370.));
 float crystal=.5+.24*sin(pane.x*147.+sin(pane.y*69.))+.26*sin((pane.y+pane.x)*227.);
 float frost=surfaceState.y*clamp(.24+.63*edge+.24*crystal+.18*grain,0.,1.);
 float mist=surfaceState.x*(.52+.44*edge);
 if(mist+frost>.003){
   vec2 r=vec2(2.+5.*frost)/res;
   vec3 blur=.25*(texture(background,st+r).rgb+texture(background,st-r).rgb+texture(background,st+vec2(r.x,-r.y)).rgb+texture(background,st+vec2(-r.x,r.y)).rgb);
   result=mix(result,blur,min(.8,mist+frost));
   result=mix(result,vec3(.75,.82,.86)*(.05+.78*light.x+.17*light.y),min(.91,.42*mist+frost));
 }
 result=mix(result,vec3(.38,.31,.23)*light.x,surfaceState.z*(.08+.36*step(.91,grain)+.22*edge));
 gl_FragColor=vec4(result,1.);
}
