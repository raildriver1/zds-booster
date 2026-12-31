#version 330 compatibility
in vec2 uv;
uniform sampler2D scene;
uniform int first;
uniform float elapsed;
uniform sampler2D history;
void main(){
 float a=(uv.x-.5)*6.2831853,b=(uv.y-.5)*3.14159265;
 vec3 dir=vec3(cos(b)*cos(a),cos(b)*sin(a),sin(b));
 vec4 p=gl_ProjectionMatrix*vec4(mat3(gl_ModelViewMatrix)*dir,0.);
 vec2 t=p.xy/max(.0001,p.w)*.5+.5;
 if(p.w>0. && all(lessThan(abs(t-.5),vec2(.499))))
   gl_FragColor=vec4(textureLod(scene,t,0.).rgb,1.);
 else if(first!=0)gl_FragColor=vec4(0.);
 else gl_FragColor=textureLod(history,uv,0.)*exp(-elapsed*.55);
}

