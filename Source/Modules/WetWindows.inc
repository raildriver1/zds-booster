// An additional pass on the locomotive's original glass only. Vertex
// positions are in metres in the vehicle frame, so the water stays on the
// same pane through camera pans, zoom and switches between views.
var
  wetProgram,wetImage:GLuint;
  wetW,wetH:Integer;
  wetUnavailable:Boolean;
  locationImage,locationGlass,locationWet,locationOrigin:GLint;
  locationEnds,locationMask,locationWiping,locationLayout:GLint;

function NativeGlassReady:Boolean;
const
  GlassVertex:AnsiString=
    '#version 330 compatibility'#10+
    'out vec2 glassUV;'#10+
    'out vec3 localPos;'#10+
    'out float eyeDepth;'#10+
    'void main(){'#10+
    'glassUV=gl_MultiTexCoord0.xy;'#10+
    'localPos=gl_Vertex.xyz;'#10+
    'eyeDepth=-(gl_ModelViewMatrix*gl_Vertex).z;'#10+
    'gl_Position=ftransform();'#10+
    '}'#10;
  GlassFragment:AnsiString=
    '#version 330 compatibility'#10+
    'in vec2 glassUV;'#10+
    'in vec3 localPos;'#10+
    'in float eyeDepth;'#10+
    'uniform vec2 wetState,origin;'#10+
    'uniform sampler2D imageRGB,glassTex,wipeTex;'#10+
    'uniform bool wiping;'#10+
    'uniform int layoutID;'#10+
    'uniform vec2 endsY;'#10+
    'float hash(vec2 p){'#10+
    'vec3 q=fract(vec3(p.xyx)*vec3(.1031,.11369,.13787));'#10+
    'q+=dot(q,q.yzx+19.19);'#10+
    'return fract((q.x+q.y)*q.z);'#10+
    '}'#10+
    'float rivulets(vec2 uv,float t){'#10+
    'vec2 p=uv*vec2(23.,5.2);'#10+
    'float seed=hash(vec2(floor(p.x),24.));'#10+
    'p.y+=t*(.33+.28*seed)+seed*4.;'#10+
    'float head=fract(p.y);'#10+
    'float line=fract(p.x)-.5+.09*sin(p.y*6.+seed*40.)+.035*cos(p.y*12.);'#10+
    'return (1.-smoothstep(.0,.044,abs(line)))*(1.-smoothstep(.08,.72,head))*smoothstep(.16,.43,seed);'#10+
    '}'#10+
    'vec3 beads(vec2 uv,float freq,float t,float wet,float flow){'#10+
    'vec2 p=uv*freq;'#10+
    'float column=hash(vec2(floor(p.x),11.2));'#10+
    'p.y+=column*19.+t*flow*(.32+column);'#10+
    'vec2 id=floor(p);'#10+
    'float seed=hash(id);'#10+
    'float cycle=t*(.095+seed*.12)+hash(id+8.)*13.;'#10+
    'float age=fract(cycle);'#10+
    'float a=hash(id+floor(cycle));'#10+
    'float gate=smoothstep(.0,.11,age)*(1.-smoothstep(.72,1.,age))*smoothstep(a,a+.12,wet*1.12);'#10+
    'vec2 q=fract(p)-.5;'#10+
    'q.x+=(seed-.5)*.49+.043*sin(6.*p.y+column*16.)*flow;'#10+
    'q.y+=(hash(id+5.)-.5)*.34;'#10+
    'float radius=mix(.064,.225,hash(id+3.))*sqrt(gate);'#10+
    'q.y/=1.+.64*flow;'#10+
    'float dist=length(q);'#10+
    'float aa=max(.008,.66*freq*length(fwidth(uv)));'#10+
    'float mask=(1.-smoothstep(radius-aa,radius+aa,dist))*gate;'#10+
    'vec2 slope=q/max(.025,radius);'#10+
    'return vec3(slope*mask,mask);'#10+
    '}'#10+
    'void main(){'#10+
    'vec3 n=abs(cross(dFdx(localPos),dFdy(localPos)));'#10+
    'float materialAlpha=layoutID==2 ? 0. : texture(glassTex,glassUV).a;'#10+
    '// Some cab glass meshes also contain solid door frames and handles.'#10+
    '// Limit refraction to the clear parts of the original material.'#10+
    'if(materialAlpha>.64 || n.z>max(n.x,n.y))discard;'#10+
    // Merged window meshes include ventilator grilles, internal bulkheads,
    // equipment cages and lamps. Only expose the side skin and end glazing.
    'bool side=n.x>n.y;'#10+
    'vec2 edge=abs(endsY-localPos.y);'#10+
    'if(localPos.z<2.45 || (side ? abs(localPos.x)<1.20 : min(edge.x,edge.y)>.89))discard;'#10+
    // Combined cab models have a transparent rear wall and cab equipment.
    'if(layoutID==1 && (localPos.z<2.75 || localPos.z>4.13 || (side ? abs(localPos.x)<1.36 : edge.y>.56)))discard;'#10+
    'if(layoutID==3 && (localPos.z<3.15 || localPos.z>4.14 || (!side && abs(localPos.x)<.94)))discard;'#10+
    'vec2 pane=vec2(side?localPos.y:localPos.x,localPos.z);'#10+
    'float nearWeight=1.-smoothstep(4.,20.,eyeDepth);'#10+
    'float wet=wetState.y;'#10+
    'float t=wetState.x;'#10+
    'if(!side && wiping){'#10+
    'vec2 uv=(pane-vec2(0.,2.25))*64./vec2(textureSize(wipeTex,0));'#10+
    'if(uv.y>0. && uv.y<.5){'#10+
    'uv+=vec2(.5,edge.x<edge.y?0.:.5);'#10+
    'float stamp=texture(wipeTex,uv).r;'#10+
    'if(stamp>0.)wet*=smoothstep(.14,mix(4.5,2.1,wet),t+1.-stamp);'#10+
    '}'#10+
    '}'#10+
    'vec3 d=beads(pane,48.,t,wet,0.)+.50*beads(pane+6.32,91.,t,wet*.87,0.);'#10+
    'd+=beads(pane,24.,t,wet*wet,1.);'#10+
    'float run=rivulets(pane,t)*wet*wet;'#10+
    'd+=vec3(.26,-.1,.42)*run;'#10+
    'if(nearWeight*d.z<.004)discard;'#10+
    'vec2 st=(gl_FragCoord.xy-origin)/vec2(textureSize(imageRGB,0));'#10+
    'vec3 c=texture(imageRGB,st+vec2(.008,.013)*d.xy*nearWeight).rgb;'#10+
    'float l=dot(c,vec3(.21,.72,.07));'#10+
    'float glint=pow(max(0.,1.-length(d.xy-vec2(-.24,.46))*2.2),4.);'#10+
    'vec3 tint=vec3(.78,.89,1.)*(.06+.94*sqrt(l));'#10+
    'c+=d.z*nearWeight*((.64*glint+.13*d.y+.014)*tint-.031*c);'#10+
    'gl_FragColor=vec4(c,1.);'#10+
    '}'#10;
var vs,fs:GLuint;ok:GLint;
  function Stage(kind:GLenum;const data:AnsiString):GLuint;
  var ptr:PAnsiChar;
  begin
    Result:=glCreateShader(kind);ptr:=PAnsiChar(data);
    glShaderSource(Result,1,@ptr,nil);glCompileShader(Result)
  end;
begin
  Result:=False;
  if wetUnavailable or not Assigned(glCreateShader) then Exit;
  if wetProgram=0 then begin
    vs:=Stage(GL_VERTEX_SHADER,GlassVertex);fs:=Stage(GL_FRAGMENT_SHADER,GlassFragment);
    wetProgram:=glCreateProgram();glAttachShader(wetProgram,vs);glAttachShader(wetProgram,fs);
    glLinkProgram(wetProgram);glDeleteShader(vs);glDeleteShader(fs);
    glGetProgramiv(wetProgram,GL_LINK_STATUS,@ok);
    if ok=0 then begin
      glDeleteProgram(wetProgram);wetProgram:=0;wetUnavailable:=True;
      AddToLogFile(EngineLog,'Weather: native glass shader unavailable');
      Exit
    end;
    locationImage:=glGetUniformLocation(wetProgram,'imageRGB');
    locationGlass:=glGetUniformLocation(wetProgram,'glassTex');
    locationWet:=glGetUniformLocation(wetProgram,'wetState');
    locationOrigin:=glGetUniformLocation(wetProgram,'origin');
    locationEnds:=glGetUniformLocation(wetProgram,'endsY');
    locationMask:=glGetUniformLocation(wetProgram,'wipeTex');
    locationWiping:=glGetUniformLocation(wetProgram,'wiping');
    locationLayout:=glGetUniformLocation(wetProgram,'layoutID');
    glGenTextures(1,@wetImage);
    AddToLogFile(EngineLog,'Weather: native glass shader ready')
  end;
  Result:=True
end;

// The 54.006 ChS4 walls have a local origin and no front window polygons.
// Keep the glass in the same rotating cab frame as the two native arms.
procedure LegacyFrontGlass;
var i:Integer;
begin
  glDisable(GL_CULL_FACE);
  glBegin(GL_QUADS);
  for i:=-1 to 1 do if i<>0 then begin
    glVertex3f(0.056*i,9.56,3.245);glVertex3f(1.08*i,9.45,3.245);
    glVertex3f(1.04*i,9.17,4.075);glVertex3f(0.056*i,9.28,4.075);
    glVertex3f(1.515*i,7.55,3.25);glVertex3f(1.515*i,8.78,3.25);
    glVertex3f(1.43*i,8.75,4.06);glVertex3f(1.43*i,7.55,4.06)
  end;
  glEnd
end;

procedure WetPass(Mesh:TGLMultyMesh;layout:TGlassLayout);
var vp:array[0..3] of GLint;mv:TWipeMatrix;
    part:TGLMesh;lowY,highY:Single;
    rf,df,active,pr:GLint;
begin
  if (layout<>glTEM18) and (glassWater<0.006) then Exit;
  if bump_active or not Mesh.TexturePresent then Exit;
  if not frameOpen then Exit;
  glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@df);
  if df<>frameTarget then Exit;
  glGetIntegerv(GL_VIEWPORT,@vp[0]);
  if (vp[2]<=0) or (vp[3]<=0) or not CompareMem(@vp[0],@frameViewport[0],SizeOf(vp)) then Exit;
  glGetFloatv(GL_MODELVIEW_MATRIX,@mv[0]);
  if Sqr(mv[12])+Sqr(mv[13])+Sqr(mv[14])>Sqr(55.0) then Exit;
  part:=TGLMesh(Mesh.Meshes[Mesh.CurrentFrame]);
  if (layout=glTEM18) and (bladeCount=0) then DrawShunterWipers(mv);
  if (glassWater<0.006) or not part.BoundsReady or not NativeGlassReady then Exit;
  lowY:=part.BoxCenter.y-part.BoxHalf.y;highY:=part.BoxCenter.y+part.BoxHalf.y;
  if layout=glChS4 then begin lowY:=-9.6;highY:=9.6 end;
  glGetIntegerv(GL_CURRENT_PROGRAM,@pr);glGetIntegerv(GL_ACTIVE_TEXTURE,@active);
  glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@rf);
  glPushAttrib(GL_ENABLE_BIT or GL_TEXTURE_BIT or GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
  try
    glActiveTexture(GL_TEXTURE0+1);
    glBindTexture(GL_TEXTURE_2D,wetImage);
    if (wetW<>vp[2]) or (wetH<>vp[3]) then begin
      wetW:=vp[2];wetH:=vp[3];
      glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,wetW,wetH,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
      wetCopied:=False
    end;
    if not wetCopied then begin
      if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,df);
      glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],wetW,wetH);
      if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,rf);
      wetCopied:=True
    end;
    glDisable(GL_ALPHA_TEST);glEnable(GL_DEPTH_TEST);glDepthMask(False);glDepthFunc(GL_LEQUAL);
    glDisable(GL_BLEND);glColorMask(True,True,True,False);
    glUseProgram(wetProgram);
    glUniform1i(locationImage,1);
    glUniform1i(locationGlass,0);
    glUniform2f(locationEnds,lowY,highY);
    glUniform1i(locationLayout,Ord(layout));
    glUniform1i(locationMask,2);
    glUniform1i(locationWiping,Ord(BindWipers(Mesh,mv,lowY,highY)));
    glUniform2f(locationWet,WeatherSeconds,glassWater);
    glUniform2f(locationOrigin,vp[0],vp[1]);
    if layout=glChS4 then LegacyFrontGlass else Mesh.Draw
  finally
    glUseProgram(pr);glPopAttrib;glActiveTexture(active)
  end
end;

procedure WeatherGlass(Mesh:TGLMultyMesh;layout:TGlassLayout);
begin
  if layout=glTEM18 then shuntSeen:=True;
  if layout<>glChS4 then begin WetPass(Mesh,layout);Exit end;
  if glassWater<0.006 then Exit;
  glPushMatrix;
  try
    glTranslatef(-7.8,0.55,-3.75);glRotatef(-90,0,0,1);
    WetPass(Mesh,layout)
  finally glPopMatrix end
end;
