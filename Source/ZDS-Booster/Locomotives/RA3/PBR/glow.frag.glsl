#version 330 compatibility
uniform vec3 radiance;
in vec2 uv;
in float facing;
void main(){
 float r2=dot(uv,uv);
 float a=.68*exp(-r2*32.)+.18*exp(-r2*5.5);
 gl_FragColor=vec4(radiance*a*facing,0.);
}
