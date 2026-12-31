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
#ifdef CLEAR_PANE
layout(location=0,index=0) out vec4 reflection;
layout(location=0,index=1) out vec4 transmission;
#else
#include "WindowWater"
#endif
void main(){
#ifndef CLEAR_PANE
 vec2 res=vec2(textureSize(background,0)),st=gl_FragCoord.xy/res;
#endif
 vec3 N=normalize(normal),V=normalize(-eye);
 bool outside=dot(N,V)>0.;
 if(!outside)N=-N;
 float fr=pow(1.-clamp(dot(N,V),0.,1.),5.);
 vec3 R=normalize(transpose(mat3(view))*reflect(-V,N));
 vec4 env=outside?textureLod(outsideEnv,R,1.4):textureLod(insideEnv,R,1.8);
 vec3 fallback=mix(vec3(.09,.12,.15),vec3(.57,.69,.8),smoothstep(-.2,.6,R.z))*light.x;
 vec3 refl=outside?mix(fallback,env.rgb,env.a):env.rgb*(.02+.5*light.x+.48*light.y);
 float edge=side==0?smoothstep(.55,1.13,max(abs(pane.x),abs(pane.y-.63)*1.8)):smoothstep(.2,.48,abs(pane.y-.42));
 float grain=hash(floor(pane*370.));
 float dust=surfaceState.z*(.08+.36*step(.91,grain)+.22*edge);
 vec3 dirt=vec3(.38,.31,.23)*light.x;
 float specular=(outside?.15:.045)+fr*.49;
 vec3 tintGlass=vec3(.964,.986,.989);
#ifdef CLEAR_PANE
 // For a single intact pane the result is linear in the unshifted
 // background colour. Blend it directly at the original sample count.
 reflection=vec4(mix(refl*specular,dirt,dust),1.);
 transmission=vec4(tintGlass*(1.-specular)*(1.-dust),0.);
#else
 float wet=climate.y;
 float rim=0.;
 vec3 drops=vec3(0.);
 // Same dry threshold as paneWater. Preserve any residual water after rain.
 if(wet>=.005){
   float age=side==0?sinceBlade(film,pane,climate.z):100.;
   drops=paneWater(pane,climate.x,wet,.66*length(fwidth(pane)),age,rim);
 }
 vec2 bend=drops.xy*vec2(.009,.015);
 vec3 base=texture(background,clamp(st+bend,vec2(.001),vec2(.999))).rgb;
 vec3 result=mix(base*tintGlass,refl,specular);
 if(side==2){
   // Neutral green laminated glazing. The driver's cab cube is not a saloon.
   float sky=smoothstep(-.18,.48,R.z+.055*drops.y);
   vec3 tint=mix(vec3(.045,.079,.094),vec3(.39,.54,.69),sky)*(.27+.73*light.x);
   vec3 reflected=outside?mix(refl,tint,.42):mix(base,tint,.42);
   float weight=outside?.19+.08*wet+.44*fr:.055+.12*fr;
   result=mix(base*vec3(.79,.894,.939),reflected,weight);
   result+=drops.z*vec3(.054,.081,.099)*(.37+.63*light.x);
 }
 result+=rim*vec3(.83,.93,1.)*(.06+.94*light.x+.20*light.y);
 float glint=pow(max(0.,1.-length(drops.xy-vec2(-.24,.46))*2.2),4.);
 result+=drops.z*(glint*.65+(.11*drops.y-.014))*(.13+.87*light.x+.25*light.y);
 float frost=0.;
 if(surfaceState.y>0.){
   float crystal=.5+.24*sin(pane.x*147.+sin(pane.y*69.))+.26*sin((pane.y+pane.x)*227.);
   frost=surfaceState.y*clamp(.24+.63*edge+.24*crystal+.18*grain,0.,1.);
 }
 float mist=surfaceState.x*(.52+.44*edge);
 if(mist+frost>.003){
   vec2 r=vec2(2.+5.*frost)/res;
   vec3 blur=.25*(texture(background,st+r).rgb+texture(background,st-r).rgb+texture(background,st+vec2(r.x,-r.y)).rgb+texture(background,st+vec2(-r.x,r.y)).rgb);
   result=mix(result,blur,min(.8,mist+frost));
   result=mix(result,vec3(.75,.82,.86)*(.05+.78*light.x+.17*light.y),min(.91,.42*mist+frost));
 }
 result=mix(result,dirt,dust);
 gl_FragColor=vec4(result,1.);
#endif
}
