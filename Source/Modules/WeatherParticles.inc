// The immutable particle field is shared with the immediate-mode fallback.
// Each instance is a streak (two vertices) or a billboard (four vertices).
var
  particleVAO,particleVBO,particleProgram:GLuint;
  particleFailed:Boolean;
  locBasis,locMotion,locWind,locSnow,locHead,locAim,locFlurry:GLint;

function ParticleReady:Boolean;
const
  vertex:AnsiString=
    '#version 330 compatibility'#10+
    'layout(location=0) in vec4 seed;'#10+
    'layout(location=1) in vec2 phase;'#10+
    'uniform mat3 basis;'#10+
    'uniform vec4 motion,wind,head,aim;'#10+
    'uniform bool snow;uniform vec3 flurry;'#10+
    'out vec2 uv;out vec4 tint;'#10+
    'void main(){'#10+
    ' float f=seed.w, t=motion.x;'#10+
    ' vec3 velocity=vec3(snow?1.15:.75,-motion.z,snow?-(.72+1.4*f):-(7.+3.*f));'#10+
    ' vec3 box=vec3(26.,34.,14.);'#10+
    // Extra drops occupy the near half-size cell. Double the wrapping
    // frequency on all axes so neither train speed nor gravity changes.
    ' bool localRain=!snow && gl_InstanceID>=int(wind.z);'#10+
    // Fill the full field first. Only the densest snowfall adds nearby
    // flakes. Keep full height and fade those flakes before they wrap.
    ' bool localSnow=snow && gl_InstanceID>=int(flurry.x);'#10+
    ' if(localRain){box*=.5;velocity.x=.55+.65*f;}'#10+
    ' if(localSnow)box.xy*=.5;'#10+
    ' vec3 pos=(fract(seed.xyz+vec3(t*velocity.x/box.x,(localRain||localSnow)?-2.*motion.y:-motion.y,t*velocity.z/box.z))-.5)*box;'#10+
    ' if(snow)pos.xy+=vec2(dot(wind.xy,phase),dot(wind.zw,phase));'#10+
    ' pos.y+=aim.w;vec3 p=basis*pos;'#10+
    ' if(p.z > -1.95 || abs(p.x*gl_ProjectionMatrix[0][0])>.3-p.z || abs(p.y*gl_ProjectionMatrix[1][1])>.3-p.z){'#10+
    '   gl_Position=vec4(2.,2.,2.,1.);return;'#10+
    ' }'#10+
    ' float lit=0.;'#10+
    ' if(head.w>0.){'#10+
    '   vec3 v=p-head.xyz;float d=dot(v,aim.xyz);'#10+
    '   vec3 r=v-aim.xyz*d;float w=.46+.15*max(0.,d);'#10+
    '   lit=head.w*smoothstep(.35,1.8,d)*(1.-smoothstep(42.,130.,d))*exp(-1.55*dot(r,r)/(w*w));'#10+
    ' }'#10+
    ' float air=aim.w==0.?max(0.,1.+p.z/19.):0.;'#10+
    ' float reach=max(0.,1.+p.z/34.);'#10+
    ' float a=min(1.,(-p.z-1.95)*1.6)*(.55+.45*f)*(air*motion.w+1.14*lit*reach);'#10+
    ' if(localRain)a*=clamp((8.5+p.z)*.25,0.,1.);'#10+
    ' if(localSnow)a*=clamp((35.-dot(pos,pos))*.04,0.,1.);'#10+
    ' if(a<.0005){gl_Position=vec4(2.,2.,2.,1.);return;}'#10+
    ' if(snow){'#10+
    '   uv=vec2(gl_VertexID&1,gl_VertexID>>1);'#10+
    '   p.xy+=(uv*2.-1.)*(.012+.018*f)*flurry.y;'#10+
    '   tint=vec4(.95,.97,1.,min(1.,1.55*a*flurry.z));'#10+
    ' }else{'#10+
    '   uv=vec2(0.);'#10+
    '   a*=wind.x;'#10+
    '   if(gl_VertexID==0)tint=vec4(.77,.86,.94,wind.w*a);'#10+
    '   else{p+=basis*velocity*(.014+wind.y*(.003+.007*f));tint=vec4(.84,.91,1.,.59*a);}'#10+
    ' }'#10+
    ' tint.rgb=mix(tint.rgb,vec3(1.,.955,.855),lit);'#10+
    ' gl_Position=gl_ProjectionMatrix*vec4(p,1.);'#10+
    '}';
  fragment:AnsiString=
    '#version 330 compatibility'#10+
    'uniform sampler2D flakeTex;uniform bool snow;'#10+
    'in vec2 uv;in vec4 tint;'#10+
    'void main(){gl_FragColor=tint;if(snow)gl_FragColor.a*=texture(flakeTex,uv).a;}';
var vs,fs:GLuint;ok,bytes,oldBuffer:GLint;
  function Compile(kind:GLenum;const data:AnsiString):GLuint;
  var ptr:PAnsiChar;
  begin
    Result:=glCreateShader(kind);ptr:=PAnsiChar(data);
    glShaderSource(Result,1,@ptr,nil);glCompileShader(Result)
  end;
begin
  Result:=particleProgram<>0;
  if Result or particleFailed then Exit;
  particleFailed:=True;
  if not Assigned(glCreateShader) or not Assigned(glGenVertexArrays) or
     not Assigned(glBindVertexArray) or not Assigned(glDrawArraysInstanced) or
     not Assigned(glVertexAttribDivisor) then Exit;
  vs:=Compile(GL_VERTEX_SHADER,vertex);fs:=Compile(GL_FRAGMENT_SHADER,fragment);
  particleProgram:=glCreateProgram();
  glAttachShader(particleProgram,vs);glAttachShader(particleProgram,fs);
  glLinkProgram(particleProgram);glDeleteShader(vs);glDeleteShader(fs);
  glGetProgramiv(particleProgram,GL_LINK_STATUS,@ok);
  if ok=0 then begin glDeleteProgram(particleProgram);particleProgram:=0;Exit end;
  glGetIntegerv(GL_ARRAY_BUFFER_BINDING,@oldBuffer);
  glGenBuffers(1,@particleVBO);glBindBuffer(GL_ARRAY_BUFFER,particleVBO);
  glBufferData(GL_ARRAY_BUFFER,SizeOf(drops),@drops[0],GL_STATIC_DRAW);
  bytes:=0;glGetBufferParameteriv(GL_ARRAY_BUFFER,GL_BUFFER_SIZE,@bytes);
  if bytes=SizeOf(drops) then glGenVertexArrays(1,@particleVAO);
  if particleVAO=0 then begin
    glBindBuffer(GL_ARRAY_BUFFER,oldBuffer);
    glDeleteBuffers(1,@particleVBO);glDeleteProgram(particleProgram);particleProgram:=0;Exit
  end;
  glBindVertexArray(particleVAO);
  glVertexAttribPointer(0,4,GL_FLOAT,False,SizeOf(drops[0]),nil);
  glVertexAttribPointer(1,2,GL_FLOAT,False,SizeOf(drops[0]),Pointer(4*SizeOf(Single)));
  glVertexAttribDivisor(0,1);glVertexAttribDivisor(1,1);
  glEnableVertexAttribArray(0);glEnableVertexAttribArray(1);
  glBindBuffer(GL_ARRAY_BUFFER,oldBuffer);
  locBasis:=glGetUniformLocation(particleProgram,'basis');
  locMotion:=glGetUniformLocation(particleProgram,'motion');
  locWind:=glGetUniformLocation(particleProgram,'wind');
  locSnow:=glGetUniformLocation(particleProgram,'snow');
  locFlurry:=glGetUniformLocation(particleProgram,'flurry');
  locHead:=glGetUniformLocation(particleProgram,'head');
  locAim:=glGetUniformLocation(particleProgram,'aim');
  glUseProgram(particleProgram);
  glUniform1i(glGetUniformLocation(particleProgram,'flakeTex'),0);
  particleFailed:=False;Result:=True
end;

function DrawParticleField(const m:array of Single;useBasis:Boolean;speed,day,t:Single):Boolean;
const defaultAxes:array[0..8] of Single=(1,0,0,0,0,-1,0,1,0);
var oldVAO:GLint;axis:array[0..8] of Single;i:Integer;offset,gain,shutter,tail,flakeSize,drift:Single;
  procedure Field(mode:GLenum;vertices,n:Integer);
  begin
    glUniform4f(locAim,lampDir[0],lampDir[1],lampDir[2],0);
    glDrawArraysInstanced(mode,0,vertices,n);
    if offset=0 then Exit;
    if mode=GL_LINES then n:=Min(n,BaseParticleCount) else n:=Min(n,SnowFieldCount);
    // Continue the periodic field in front of the light, not over the
    // foreground. Same seeds, shutter, travel and clock on both sides.
    glUniform4f(locAim,lampDir[0],lampDir[1],lampDir[2],offset);
    glDrawArraysInstanced(mode,0,vertices,n)
  end;
begin
  Result:=False;
  if particleFailed or not Assigned(glBindVertexArray) then Exit;
  glGetIntegerv(GL_VERTEX_ARRAY_BINDING,@oldVAO);
  try
    if not ParticleReady then Exit;
    glBindVertexArray(particleVAO);
    glUseProgram(particleProgram);
    if useBasis then begin
      for i:=0 to 2 do Move(m[i*4],axis[i*3],3*SizeOf(Single));
      glUniformMatrix3fv(locBasis,1,False,@axis[0])
    end else glUniformMatrix3fv(locBasis,1,False,@defaultAxes[0]);
    glUniform4f(locMotion,t,travel,speed,0.32+0.68*day);
    glUniform4f(locHead,lampOrigin[0],lampOrigin[1],lampOrigin[2],lampPower*(1-0.8*day));
    offset:=NextLightCell(m,useBasis);
    if RainAmount>=0.001 then begin
      // Snow supplies its own wind vector before its draw below.
      RainOptics(speed,day,gain,shutter,tail);
      glUniform4f(locWind,gain,shutter,BaseParticleCount,tail);
      glUniform1i(locSnow,0);
      Field(GL_LINES,2,ParticleCount(False))
    end;
    if SnowAmount>=0.001 then begin
      SnowTexture;glUniform1i(locSnow,1);
      SnowOptics(day,flakeSize,gain,drift);
      glUniform3f(locFlurry,SnowFieldCount,flakeSize,gain);
      glUniform4f(locWind,drift*0.38*Cos(t*1.6),drift*0.38*Sin(t*1.6),-drift*0.25*Sin(t*1.3),drift*0.25*Cos(t*1.3));
      Field(GL_TRIANGLE_STRIP,4,ParticleCount(True))
    end;
    Result:=True
  finally
    glBindVertexArray(oldVAO);glUseProgram(0)
  end
end;
