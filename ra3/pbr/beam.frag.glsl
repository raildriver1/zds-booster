#version 330 compatibility
uniform sampler2D depthTex,road;
uniform float strength,daylight;
in vec2 uv;
void main(){
 vec3 base=texture(road,uv).rgb;
 float depth=texture(depthTex,uv).r;
 vec4 q=gl_ModelViewProjectionMatrixInverse*vec4(uv*2.-1.,min(depth,.9999999)*2.-1.,1.);
 vec3 origin=vec3(0.,9.73,4.28);
 vec3 p=q.xyz/q.w-origin;
 vec3 axis=normalize(vec3(0.,1.,-.073));
 float d=dot(p,axis);
 float power=mix(.26,1.,smoothstep(.0,1.,strength*strength));
 float sun=mix(1.,.04,daylight);
 vec3 warm=vec3(1.,.957,.864);
 vec3 add=vec3(0.);
 if(depth<1. && d>0. && d<340.){
  vec3 r=p-axis*d;
  float radius=length(vec2(r.x*.80,r.z))/(.65+.11*d);
  float core=exp(-2.2*radius*radius);
  float spill=.29*exp(-.38*radius*radius);
  float falloff=(1.-smoothstep(185.,335.,d))/(1.+d*d*.000079);
  // Recover surface contrast from the existing ZDS light pass.
  float gain=power*sun*(core+spill)*falloff;
  add=warm*gain*(base*7.9+.012)/(1.+base*3.4);
 }
 vec4 c=gl_ModelViewMatrixInverse[3];
 vec3 eye=c.xyz/c.w-origin;
 vec3 ray=normalize(p-eye);
 float b=dot(ray,axis),denom=1.-b*b;
 // Integrate a thin, depth-clipped shaft for observers outside the light.
 if(denom>.012 && length(eye-axis*dot(eye,axis))>1.8){
  float t=(b*dot(eye,axis)-dot(ray,eye))/denom;
  vec3 h=eye+ray*t;
  float s=dot(h,axis);
  if(t>0. && s>0. && s<170.){
   float width=.18+.065*s;
   float miss=length(h-axis*s)/width;
   float clip=depth>=1.?1.:smoothstep(-width,width,length(p-eye)-t);
   float haze=exp(-2.8*miss*miss)*exp(-s*.025)*clip*smoothstep(0.,.75,s);
   add+=warm*power*sun*haze*.17;
  }
 }
 gl_FragColor=vec4(add*(1.-base),0.);
}
