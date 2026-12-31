#version 330 compatibility
uniform vec4 lamp;
out vec2 uv;
out float facing;
void main(){
 vec4 center=gl_ModelViewMatrix*vec4(lamp.xyz,1.);
 vec3 axis=normalize(mat3(gl_ModelViewMatrix)*vec3(0.,1.,0.));
 facing=smoothstep(.04,.88,dot(normalize(-center.xyz),axis));
 uv=gl_Vertex.xy;
 center.xy+=uv*lamp.w;
 center.z+=.025;
 gl_Position=gl_ProjectionMatrix*center;
}
