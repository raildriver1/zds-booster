#version 330 compatibility
uniform mat4 previous;
uniform vec2 slope;
uniform int face,outside;
out vec2 uv;
out vec3 normal;
void main(){
 mat4 local=outside!=0?gl_ModelViewMatrix:inverse(previous)*gl_ModelViewMatrix;
 vec3 p=(local*gl_Vertex).xyz;
 normal=normalize(mat3(local)*gl_Normal);
 uv=gl_MultiTexCoord0.xy;
 if(face==6){
   vec3 q=p-vec3(0,10,2.55);
   gl_Position=vec4((q.xy-slope*q.z)/2.45,-q.z*.38,1.);
 }else{
   vec3 q=outside!=0?p:p-vec3(.35,9.95,2.96);
   vec3 t=face==0?vec3(-q.z,-q.y,q.x):
          face==1?vec3(q.z,-q.y,-q.x):
          face==2?vec3(q.x,q.z,q.y):
          face==3?vec3(q.x,-q.z,-q.y):
          face==4?vec3(q.x,-q.y,q.z):vec3(-q.x,-q.y,-q.z);
   gl_Position=vec4(t.xy,outside!=0?1.001*t.z-.20:1.006*t.z-.06,t.z);
 }
}
