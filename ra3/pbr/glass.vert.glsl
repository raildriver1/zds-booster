#version 330 compatibility
out vec3 eye,normal;
out vec2 pane;
void main(){
 eye=(gl_ModelViewMatrix*gl_Vertex).xyz;
 normal=normalize(gl_NormalMatrix*gl_Normal);
 pane=gl_MultiTexCoord0.xy;
 gl_Position=ftransform();
}
