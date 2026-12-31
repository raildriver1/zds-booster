#version 330 compatibility
in vec3 pos,n,car;
uniform ivec2 markers;
uniform int midCar;
in vec2 uv;
in vec4 tint;
uniform sampler2D baseTex,normTex,ormTex;
uniform mat4 view;
uniform int zone;
uniform vec2 slope;
uniform float skyLevel,soil;
uniform sampler2DShadow shadowMap;
uniform samplerCube cabin,outsideMap;
uniform vec4 lamps;
uniform mat4 activeCab;
uniform vec2 serviceLamps;
uniform float mirrorMist;
float visibility(vec3 p){
 vec3 q=p-vec3(0,10,2.55);
 vec3 st=vec3((q.xy-slope*q.z)/2.45,-q.z*.38)*.5+.5;
 if(any(greaterThan(abs(st-.5),vec3(.497))))return 1.;
 float sum=0.;
 for(int i=-1;i<=1;i++)for(int j=-1;j<=1;j++)
  sum+=texture(shadowMap,st+vec3(vec2(i,j)/1024.,-.0012));
 return sum/9.;
}
uniform int fogged,night;
const float pi=3.14159265;
vec3 linearRGB(vec3 c){return pow(max(c,vec3(0)),vec3(2.2));}
vec3 environment(vec3 r,float rough){
 // World and cab probes are independent of the driver's field of view.
 vec3 sky=mix(vec3(.006,.009,.018),vec3(.50,.66,.92),skyLevel);
 vec3 ground=mix(vec3(.002,.003,.004),vec3(.15,.16,.12),skyLevel);
 vec3 ambient=mix(ground,sky,smoothstep(-.24,.46,r.z));
 vec4 around=textureLod(outsideMap,r,rough*6.5);
 return linearRGB(around.rgb)+ambient*(1.-around.a);
}
// Finite strip emitter. Integrate along its axis with two Gauss samples.
// x = diffuse irradiance, y = broadened reflection of the diffuser.
vec2 stripLight(vec3 delta,vec3 axis,vec3 normal,vec3 reflected,float rough){
 vec2 sum=vec2(0.);
 for(int i=-1;i<=1;i+=2){
  vec3 ray=delta+float(i)*axis*.57735;
  float r2=max(.001,dot(ray,ray));
  vec3 l=ray*inversesqrt(r2);
  float incidence=max(dot(normal,l),0.);
  float flux=max(l.z,0.)*incidence/(.36+r2);
  float width=.012+.42*rough*rough+.014/(.1+r2);
  float lobe=width/(width+max(0.,1.-dot(reflected,l)));
  sum+=vec2(flux,flux*lobe*lobe/(width+.045));
 }
 return sum*.5;
}
void main(){
 vec4 tex=texture(baseTex,uv);
 vec3 c=linearRGB(tex.rgb);
 vec3 orm=texture(ormTex,uv).rgb;
 // Filter normal variance before evaluating the BRDF and sampling probes.
 // JPEG ORM maps carry linear data. Reject compression noise near both endpoints.
 float ao=orm.r,metal=smoothstep(.08,.94,orm.b);
 vec3 sampled=texture(normTex,uv).xyz*2.-1.;
 vec3 nx=dFdx(sampled),ny=dFdy(sampled);
 float variance=min(.12,.25*(dot(nx,nx)+dot(ny,ny)));
 float rough=sqrt(clamp(orm.g*orm.g+variance+.055,.072,1.));
 bool trim=zone==1 || zone==2 || zone==6 || zone==7;
 if(trim)rough=max(rough,mix(.51,.37,metal));
 vec3 map=sampled;
 map.xy*=mix(.48,.92,rough);
 vec3 dx=dFdx(pos),dy=dFdy(pos);
 vec2 du=dFdx(uv),dv=dFdy(uv);
 vec3 N=dot(n,n)>.000001?normalize(n):normalize(cross(dx,dy));
 vec3 V=normalize(-pos);
 if(dot(N,V)<0.)N=-N;
 vec3 u=cross(dy,N),v=cross(N,dx);
 vec3 T=u*du.x+v*dv.x,B=u*du.y+v*dv.y;
 float s=inversesqrt(max(1.e-18,max(dot(T,T),dot(B,B))));
 N=normalize(N*max(map.z,.1)+(T*map.x+B*map.y)*s);
 vec3 worldN=normalize(transpose(mat3(view))*N);
 vec3 R=normalize(transpose(mat3(view))*reflect(-V,N));
 vec3 L=normalize(mat3(view)*vec3(slope,1.));
 vec3 H=normalize(V+L);
 float nv=max(dot(N,V),.001),nl=max(dot(N,L),0.),nh=max(dot(N,H),0.);
 float a=rough*rough,a2=a*a,d=nh*nh*(a2-1.)+1.;
 float D=a2/(pi*d*d);
 float k=(rough+1.)*(rough+1.)*.125;
 float vis=.25/((nv*(1.-k)+k)*(nl*(1.-k)+k));
 vec3 f0=mix(vec3(.04),c,metal);
 vec3 F=f0+(1.-f0)*pow(max(0.,1.-dot(V,H)),5.);
 mat4 cabView=activeCab[3].w==0.?view:activeCab;
 vec3 local=(inverse(cabView)*vec4(pos,1.)).xyz;
 bool lining=zone==2 && midCar==0 && car.y>8.45 && car.z>1.8;
 // The windscreen pillars share a mesh with the painted shell.
 if(zone==8 && local.y>8.38 && local.y<11.26 && local.z>1.68 && local.z<3.96 && abs(local.x)<1.49){
  vec3 inward=vec3(0.,9.67,2.88)-local;
  // Use the cabin-space face plane. Bump detail must never switch a
  // fragment between the exterior and interior lighting models.
  vec3 face=normalize(transpose(mat3(cabView))*cross(dx,dy));
  lining=dot(face,inward)>.06;
 }
 bool inside=zone==1 || zone==6 || zone==7 || lining;
 vec3 env;
 if(inside){
  vec3 b=mix(vec3(-1.5,8.5,1.65),vec3(1.5,11.35,3.8),step(vec3(0),R));
  vec3 t=(b-local)/(R+vec3(.000001));
  vec3 dir=local+R*max(0.,min(t.x,min(t.y,t.z)))-vec3(.35,9.95,2.96);
  vec4 hit=textureLod(cabin,dir,rough*6.5);
    // Missing interior probe samples see bounced light, not the track outside.
  vec3 room=vec3(.008,.009,.011)+vec3(.18,.19,.21)*skyLevel+vec3(.15,.14,.12)*lamps.y;
  vec3 reflectedRoom=room*(1.-hit.a)+linearRGB(hit.rgb)*(.012+.60*skyLevel+.38*lamps.y);
  env=mix(reflectedRoom,room,smoothstep(.22,.62,rough)*.82);
 }else if(zone==2){
  env=vec3(.004,.006,.009)+vec3(.22,.23,.25)*skyLevel+vec3(.32,.30,.26)*lamps.w;
 }else env=environment(R,rough);
 float day=skyLevel;
 vec3 sunColor=mix(vec3(1.,.58,.33),vec3(1.,.968,.91),day);
 vec3 direct=((1.-F)*(1.-metal)*c/pi+D*vis*F)*nl*day*day*1.35*sunColor;
 // Split-sum approximation of integrated GGX response.
 vec4 r=rough*vec4(-1.,-.0275,-.572,.022)+vec4(1.,.0425,1.04,-.04);
 float t=min(r.x*r.x,exp2(-9.28*nv))*r.x+r.y;
 vec2 ab=vec2(-1.04,1.04)*t+r.zw;
 vec3 spec=env*max(f0*ab.x+ab.y,vec3(0.));
 float shade=inside?visibility(local):1.;
 float up=clamp(.5+.5*worldN.z,0.,1.);
 vec3 hemi=mix(vec3(.34,.32,.28),vec3(.76,.84,.99),up);
 vec3 ambient=vec3(.004,.006,.010)+hemi*day;
 vec3 extra=vec3(0.);
 if(inside){
  float front=smoothstep(8.65,10.95,local.y);
  float side=smoothstep(.35,1.45,abs(local.x));
  float windowLight=.37+.29*front+.10*side;
  ambient*=windowLight*mix(.81,1.,shade);
  // Footwell is shielded by the desk. Only indirect light reaches its underside.
  float under=smoothstep(9.78,10.28,local.y)*(1.-smoothstep(2.18,2.44,local.z));
  float exposed=1.-.94*under;
  spec*=.36+.64*day;
  if(lamps.y>0.){
   // RRS cabin_light, Y-up to Z-up, including the ZDS rail offset.
   vec3 delta=vec3(.00027,9.63808,3.53449)-local;
   vec2 light=stripLight(delta,vec3(.83,0.,0.),worldN,R,rough);
   float cone=smoothstep(.50,1.,delta.z*inversesqrt(max(.001,dot(delta,delta))));
   vec3 lamp=vec3(.937,.921,.847)*lamps.y;
   float wall=1.-abs(worldN.z);
   float ceiling=smoothstep(3.12,3.82,local.z);
   float bounce=(.085+.15*wall+.15*ceiling+.08*smoothstep(1.7,2.9,local.z))*(1.-.83*under);
   extra+=lamp*(bounce+exposed*(.52*cone+.48)*light.x);
   spec+=lamp*f0*(exposed*.14*light.y+.047);
   if(zone==6) extra+=lamp*.24;
  }
  if(lamps.z>0.){
   vec3 delta=vec3(.39,10.65,2.84)-local;
   float pool=(1.-smoothstep(.68,.98,abs(delta.x)))*
              (1.-smoothstep(.28,.78,abs(delta.y)))*exposed;
   vec2 task=stripLight(delta,vec3(.56,0.,0.),worldN,R,rough);
   vec3 warm=vec3(1.,.79,.52)*lamps.z*pool;
   extra+=warm*(.028+.33*task.x);
   spec+=warm*f0*.052*task.y;
  }
  if(serviceLamps.x>0.){
   vec3 delta=vec3(-.64,10.65,2.84)-local;
   float pool=(1.-smoothstep(.68,.98,abs(delta.x)))*
              (1.-smoothstep(.28,.78,abs(delta.y)))*exposed;
   vec2 task=stripLight(delta,vec3(.56,0.,0.),worldN,R,rough);
   vec3 warm=vec3(1.,.79,.52)*serviceLamps.x*pool;
   extra+=warm*(.028+.33*task.x);
   spec+=warm*f0*.052*task.y;
  }
 }else if(zone==2){
  // Two long diffusers, intermittent ceiling panels and wall bounce.
  float strip=exp(-pow(abs(abs(car.x)-.65)*2.1,2.));
  float pool=.86+.14*cos(car.y*3.18);
  float height=smoothstep(.86,3.8,car.z);
  float bounce=.40+.27*height+.35*up+.30*strip*pool;
  float level=lamps.w*(.14+.86*lamps.w);
  float mask=midCar==1?1.:1.-smoothstep(7.85,8.45,car.y);
  extra=vec3(1.,.945,.84)*level*bounce*.96*mask;
  spec*=.3;

 }
 vec3 rgb=direct*mix(.06,1.,shade)+((ambient+extra)*c*(1.-metal*.92)+spec)*mix(.13,1.,ao);
 // Local inspection lamps on the two bogies of the active motor car.
 if(serviceLamps.y>0. && (zone==0 || zone==8) && local.z<1.6){
  float dist=min(abs(local.y-7.285),abs(local.y+7.724));
  float pool=(1.-smoothstep(.72,2.38,dist))*(1.-smoothstep(.84,1.58,local.z));
  rgb+=vec3(1.,.85,.64)*serviceLamps.y*pool*(.16+.42*up)*c;
 }
 // Reflective face of each outboard mirror, in the active cab frame.
 if((zone==0 || zone==8) && abs(local.x)>1.49 && abs(local.x)<1.76 &&
    local.y>10.33 && local.y<10.50 && abs(car.y-10.387)<.008){
    vec2 p=vec2(abs(car.x)-1.620,car.z-2.807);
    vec2 edge=abs(p)-vec2(.081,.174);
    float mask=1.-smoothstep(.007,.012,length(max(edge,0.)));
    float grain=fract(52.982*fract(dot(floor(p*720.),vec2(.06711,.005837))));
    float frost=mirrorMist*(.63+.18*grain+.16*smoothstep(-.075,.008,max(edge.x,edge.y)));
    vec3 surface=environment(R,.09+.48*frost)*.72;
    surface=mix(surface,vec3(.49,.54,.58)*(.05+.72*day),clamp(frost,0.,1.));
    rgb=mix(rgb,surface,mask);
 }
 if(zone==2 && !lining)rgb+=extra*c*(.16+.42*metal);
 if(zone>=3 && zone<=5){
  bool rear=zone==4;
  int flags=rear?markers.y:markers.x;
  vec3 emission=vec3(0.);
  if(zone!=5 && car.y>9.){
    bool left=car.x<0.;
    bool white=(flags & (left?1:2))!=0;
    if(car.z>4.1 && !rear) emission=vec3(1.,.965,.89)*lamps.x*lamps.x*7.;
    else if(car.z>3.70 && car.z<3.93 && (flags&8)!=0) emission=vec3(2.6,.004,.001);
    else if(car.z<2.1){
      if(white)emission=vec3(2.6,2.47,2.22);
      else if(left && (flags&4)!=0)emission=vec3(2.2,.004,.001);
    }
  }else if(car.z>3.65 && abs(car.x)<.94){
    emission=vec3(1.,.945,.84)*lamps.w*(.18+1.6*lamps.w);
  }
  rgb=rgb*.14+emission;
 }
 if(zone==7 && local.z>3.88 && local.z<3.92 && abs(local.x)<1.02 && local.y>9.29 && local.y<9.98)
   rgb+=vec3(.937,.921,.847)*lamps.y*1.35;
 // RRS number decal uses base colour only.
 if(zone==9)rgb=c*(.015+.84*day);
 if(zone==0 || zone==8){
   float grime=soil*(1.-smoothstep(.6,3.8,car.z))*(.45+.18*sin(car.y*67.)+.17*cos(car.x*144.+car.z*5.));
   rgb=mix(rgb,vec3(.09,.063,.042)*(.02+day),grime);
 }
 // Soft shoulder only above diffuse white.
 vec3 high=max(rgb-.78,vec3(0.));
 rgb=min(rgb,vec3(.78))+high/(1.+high/.22);
 rgb=pow(max(rgb,vec3(0.)),vec3(1./2.2))*tint.rgb;
 if(fogged!=0)rgb=mix(rgb,gl_Fog.color.rgb,clamp((-pos.z-gl_Fog.start)*gl_Fog.scale,0.,1.));
 gl_FragColor=vec4(rgb,tex.a*tint.a);
}

