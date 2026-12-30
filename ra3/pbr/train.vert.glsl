#version 330 compatibility
uniform vec2 shake;
uniform int zone;
out vec3 pos,n,car;
out vec2 uv;
out vec4 tint;
void main(){
 car=gl_Vertex.xyz;
 vec4 v=gl_Vertex;
 if(zone==1 || zone==6 || zone==7 || zone==8){
   float mirror=smoothstep(1.38,1.58,abs(v.x))*smoothstep(2.2,2.65,v.z)*smoothstep(9.,10.,v.y);
   float seat=(1.-smoothstep(9.3,9.82,v.y))*smoothstep(8.,8.55,v.y)*smoothstep(1.7,2.3,v.z);
   float desk=zone==1?.00028:0.;
   v.z+=(desk+.00085*seat+.0014*mirror)*(shake.x+.6*shake.y);
   v.x+=.00095*mirror*shake.y;
 }
 pos=(gl_ModelViewMatrix*v).xyz;
 n=gl_NormalMatrix*gl_Normal;
 uv=gl_MultiTexCoord0.xy;
 tint=gl_Color;
 gl_Position=gl_ModelViewProjectionMatrix*v;
}
