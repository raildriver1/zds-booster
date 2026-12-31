#version 330 compatibility
uniform sampler2D depthTex,road;
uniform float strength,daylight,moisture;
in vec2 uv;
// Integral of a Gaussian along a finite chord of the cone. Dividing
// the transverse offset by the local radius makes the chord linear;
// the Jacobian accounts for the inverse-square falloff. This also works
// when the eye is on the axis or the ray runs parallel to it.
float erfApprox(float x){
 float a=abs(x);
 float t=1./(1.+.3275911*a);
 float p=(((((1.061405429*t-1.453152027)*t)+1.421413741)*t-.284496736)*t+.254829592)*t;
 return sign(x)*(1.-p*exp(-a*a));
}
float shaft(vec3 eye,vec3 ray,vec3 axis,float limit,float wet){
 float s=dot(eye,axis),b=dot(ray,axis);
 float lo=0.,hi=limit;
 if(b>1.e-6){lo=max(lo,-s/b);hi=min(hi,(320.-s)/b);}
 else if(b< -1.e-6){lo=max(lo,(320.-s)/b);hi=min(hi,-s/b);}
 else if(s<0. || s>320.)return 0.;
 if(hi<=lo)return 0.;
 vec3 offset=eye-axis*s;
 vec3 lateral=ray-axis*b;
 float sa=max(0.,s+lo*b),sb=max(0.,s+hi*b);
 float wa=.21+.078*sa,wb=.21+.078*sb;
 vec3 a=(offset+lateral*lo)/wa;
 vec3 delta=(offset+lateral*hi)/wb-a;
 float d2=dot(delta,delta);
 float closest=clamp(-dot(a,delta)/max(1.e-10,d2),0.,1.);
 vec3 nearPoint=a+delta*closest;
 if(dot(nearPoint,nearPoint)>7.)return 0.;
 float integral;
 if(d2<.0004){
   vec3 mid=a+.5*delta;
   integral=exp(-2.4*dot(mid,mid));
 }else{
   float len=sqrt(d2);
   float x=dot(a,delta)/len;
   vec3 perp=a-(x/len)*delta;
   integral=exp(-2.4*dot(perp,perp))*.572057/len*
     (erfApprox(1.549193*(x+len))-erfApprox(1.549193*x));
 }
 float travel=(hi-lo)*closest*wa/mix(wb,wa,closest);
 float axial=max(0.,sa+travel*b);
 float density=integral*(hi-lo)/(wa*wb);
 float scatter=density*(.033+.062*wet)*sqrt(.24+.078*axial);
 // Soften the driver's view into the beam without an angular cutoff.
 float cab=(1.-smoothstep(1.5,4.,length(offset)))*(1.-smoothstep(1.,6.,s));
 float transmission=mix(1.,.04+.28*wet,cab*smoothstep(.24,.93,b));
 return .37*(1.-exp(-max(0.,scatter)*2.7))*transmission*
        exp(-axial*.011)*(1.-smoothstep(154.,320.,axial));
}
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
  // A weak, broad shoulder illuminates the near ballast as the main
  // lobe narrows toward the housing. It fades into the distant hot spot.
  spill+=.083*exp(-.088*radius*radius)*(1.-smoothstep(12.,64.,d));
  float falloff=(1.-smoothstep(185.,335.,d))/(1.+d*d*.000079);
  // Recover surface contrast from the existing ZDS light pass.
  float gain=power*sun*(core+spill)*falloff*smoothstep(0.,1.1,d);
  // Ambient light can be quantized down to 0 at night. Keep an
  // incident term, then recover local rail and ballast detail.
  add=warm*gain*(.165+11.5*base/(1.+15.5*base));
 }
 vec4 c=gl_ModelViewMatrixInverse[3];
 vec3 eye=c.xyz/c.w-origin;
 vec3 ray=normalize(p-eye);
 float limit=depth<1.?length(p-eye):length(eye)+340.;
 add+=warm*power*sun*shaft(eye,ray,axis,limit,moisture);
 gl_FragColor=vec4(add*(1.-base),0.);
}
