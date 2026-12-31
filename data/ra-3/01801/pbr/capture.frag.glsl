#version 330 compatibility
uniform sampler2D albedo;
uniform int face,outside,night;
in vec2 uv;
in vec3 normal;
void main(){
 if(outside!=0){
  vec4 c=texture(albedo,uv);if(c.a<.45)discard;
  gl_FragColor=vec4(c.rgb*(night!=0?.135:.89),1);return;
 }
 if(face==6){gl_FragColor=vec4(gl_FragCoord.zzz,1);return;}
 gl_FragColor=vec4(texture(albedo,uv).rgb*(.62+.32*abs(normal.z)),1);
}
