function PRoot:string; begin Result:=ExtractFilePath(ParamStr(0))+'ra3\pbr\' end;
type TPBRMaterial=record
  base,normal,orm:GLuint;
end;
var
  mats:array[1..14] of TPBRMaterial;
  trainProg,probeProg,probeTex,historyTex,sceneTex,probeFB:GLuint;
  probeTick:Cardinal;
  attempted,renderPBR,diagnose:Boolean;
  oldProg,oldUnit:GLint;
  savedBindings:array[0..5] of GLint;
  sceneW,sceneH,pFrame,pDraws:Integer;
procedure PLog(const msg:AnsiString);
begin NewCabLog('PBR '+msg) end;

function PShader(const path:string;kind:GLenum;clearPane:Boolean=False):GLuint;
var data:TStringList; s:AnsiString; p:PAnsiChar; ok:GLint; buf:array[0..2047] of AnsiChar;
begin
 data:=TStringList.Create;
 try data.LoadFromFile(PRoot+path);s:=data.Text finally data.Free end;
 if path='glass.frag.glsl' then begin
   if clearPane then begin
     if Pos('#ifdef CLEAR_PANE',s)=0 then raise Exception.Create('No direct glass variant');
     Insert('#define CLEAR_PANE'+#10,s,Pos(#10,s)+1)
   end else s:=StringReplace(s,'#include "WindowWater"',WindowWaterShader,[])
 end;
 p:=PAnsiChar(s); Result:=glCreateShader(kind);
 glShaderSource(Result,1,@p,nil);glCompileShader(Result);
 glGetShaderiv(Result,GL_COMPILE_STATUS,@ok);
 if ok=0 then begin
   glGetShaderInfoLog(Result,SizeOf(buf),nil,@buf[0]);glDeleteShader(Result);
   raise Exception.Create(path+' '+string(PAnsiChar(@buf[0])));
 end
end;
function PProgram(const name:string;clearPane:Boolean=False):GLuint;
var vs,fs:GLuint;ok:GLint;buf:array[0..2047] of AnsiChar;
begin
 vs:=PShader(name+'.vert.glsl',GL_VERTEX_SHADER);
 try fs:=PShader(name+'.frag.glsl',GL_FRAGMENT_SHADER,clearPane);
 try
  Result:=glCreateProgram();glAttachShader(Result,vs);glAttachShader(Result,fs);
  glLinkProgram(Result);glGetProgramiv(Result,GL_LINK_STATUS,@ok);
  if ok=0 then begin
    glGetProgramInfoLog(Result,SizeOf(buf),nil,@buf[0]);glDeleteProgram(Result);
    raise Exception.Create(name+' '+string(PAnsiChar(@buf[0])))
  end
 finally glDeleteShader(fs) end
 finally glDeleteShader(vs) end
end;
procedure PU(prog:GLuint;key:PAnsiChar;i:Integer);
begin glUniform1i(glGetUniformLocation(prog,key),i) end;

procedure PBind(slot:Integer;id:GLuint);
begin glActiveTexture(GL_TEXTURE0+slot);glBindTexture(GL_TEXTURE_2D,id) end;

procedure PAlloc(var tex:GLuint;w,h:Integer);
begin
 if tex=0 then glGenTextures(1,@tex);
 PBind(0,tex);
 if w=512 then glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA16F,w,h,0,GL_RGBA,GL_FLOAT,nil)
 else glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,w,h,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR_MIPMAP_LINEAR);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
end;

type TViewMatrix=array[0..15] of Single;
 TProbePart=record id:Integer;texture:GLuint;matrix:TViewMatrix end;
var captureProg,beamProg,glowProg,cubeFB,cubeMap,shadowFB,shadowMap,depthRB,sceneDepth:GLuint;
    previousView:TViewMatrix;
    parts:array[0..255] of TProbePart;
    partCount,oldCube,depthW,depthH:Integer;
    recordParts,cabPass,tailPass,middlePass,InnerHead,cabView:Boolean;
    bufferMode,bufferPattern,frontFlags,rearFlags:Integer;
    sunX,sunY,skyLevel:Single;
    zoneLocation,shakeLocation:GLint;
    CabShakeX,CabShakeY:Single;
    lighting:array[0..3] of Single;
procedure DepthBuffer(var tex:GLuint;w,h:Integer);
begin
 if tex=0 then glGenTextures(1,@tex);
 PBind(5,tex);
 glTexImage2D(GL_TEXTURE_2D,0,GL_DEPTH_COMPONENT24,w,h,0,GL_DEPTH_COMPONENT,GL_UNSIGNED_INT,nil);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
 glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE)
end;
var nextFace,dirtyFaces,previousCount:Integer;
    shadowDirty:Boolean;
    shadowSunX,shadowSunY:Single;
    reflectionTick,shadowTick:Cardinal;
{$I RouteCube.inc}
procedure LightingInit;
var i,oldRB,oldBind,oldC:GLint;
begin
 captureProg:=PProgram('capture');beamProg:=PProgram('beam');glowProg:=PProgram('glow');
 glUseProgram(beamProg);PU(beamProg,'depthTex',5);PU(beamProg,'road',4);
 glUseProgram(trainProg);PU(trainProg,'shadowMap',5);PU(trainProg,'cabin',6);PU(trainProg,'outsideMap',7);
 glGetIntegerv(GL_RENDERBUFFER_BINDING,@oldRB);
 glActiveTexture(GL_TEXTURE5);glGetIntegerv(GL_TEXTURE_BINDING_2D,@oldBind);
 glGetIntegerv(GL_TEXTURE_BINDING_CUBE_MAP,@oldC);
 try
  DepthBuffer(shadowMap,1024,1024);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_COMPARE_MODE,GL_COMPARE_R_TO_TEXTURE);
  glGenFramebuffers(1,@shadowFB);glBindFramebuffer(GL_DRAW_FRAMEBUFFER,shadowFB);
  glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER,GL_DEPTH_ATTACHMENT,GL_TEXTURE_2D,shadowMap,0);
  glDrawBuffer(GL_NONE);
  if glCheckFramebufferStatus(GL_DRAW_FRAMEBUFFER)<>GL_FRAMEBUFFER_COMPLETE then raise Exception.Create('shadow FBO');
  glGenTextures(1,@worldCube);glBindTexture(GL_TEXTURE_CUBE_MAP,worldCube);
  for i:=0 to 5 do glTexImage2D(GL_TEXTURE_CUBE_MAP_POSITIVE_X+i,0,GL_RGBA8,256,256,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_MIN_FILTER,GL_LINEAR_MIPMAP_LINEAR);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_R,GL_CLAMP_TO_EDGE);
  glGenTextures(1,@cubeMap);glBindTexture(GL_TEXTURE_CUBE_MAP,cubeMap);
  for i:=0 to 5 do glTexImage2D(GL_TEXTURE_CUBE_MAP_POSITIVE_X+i,0,GL_RGBA8,256,256,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_MIN_FILTER,GL_LINEAR_MIPMAP_LINEAR);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_CUBE_MAP,GL_TEXTURE_WRAP_R,GL_CLAMP_TO_EDGE);
  glGenFramebuffers(1,@cubeFB);glBindFramebuffer(GL_DRAW_FRAMEBUFFER,cubeFB);
  glGenRenderbuffers(1,@depthRB);glBindRenderbuffer(GL_RENDERBUFFER,depthRB);
  glRenderbufferStorage(GL_RENDERBUFFER,GL_DEPTH_COMPONENT24,256,256);
  glFramebufferRenderbuffer(GL_DRAW_FRAMEBUFFER,GL_DEPTH_ATTACHMENT,GL_RENDERBUFFER,depthRB);
  glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_TEXTURE_CUBE_MAP_POSITIVE_X,cubeMap,0);
  if glCheckFramebufferStatus(GL_DRAW_FRAMEBUFFER)<>GL_FRAMEBUFFER_COMPLETE then raise Exception.Create('cube FBO')
 finally
  glBindRenderbuffer(GL_RENDERBUFFER,oldRB);glBindTexture(GL_TEXTURE_CUBE_MAP,oldC);PBind(5,oldBind);glActiveTexture(GL_TEXTURE0)
 end
end;
procedure SunState;
var m,rise,fall:Integer;phase,az,tilt:Double;
begin
 m:=GetCurrentHour*60+PInteger(Pointer($00400000+$8C08038))^;
 if SolarSkyActive then begin rise:=GetMegaRealismSunrise;fall:=GetMegaRealismSunset end
 else if PByte(Pointer($00400000+$349968))^=1 then begin rise:=465;fall:=1080 end
 else begin rise:=330;fall:=1215 end;
 if fall<=rise then begin rise:=360;fall:=1200 end;
 phase:=(m-rise)/(fall-rise);
 if phase< -0.5 then phase:=-0.5;
 if phase>1.5 then phase:=1.5;
 skyLevel:=(Sin(phase*Pi)+0.19)/0.67;
 if skyLevel<0 then skyLevel:=0 else if skyLevel>1 then skyLevel:=1;
 skyLevel:=skyLevel*skyLevel*(3-2*skyLevel);
 if SolarSkyActive then skyLevel:=CurrentSolarState.Light;
 az:=PDouble(_addrLocoAngZ)^*Pi/180-phase*Pi;
 tilt:=2.2-1.55*Sin(phase*Pi);
 sunX:=Cos(az)*tilt;sunY:=Sin(az)*tilt
end;
procedure RenderParts;
var face,i,mode:Integer; tick:Cardinal; refreshCube,refreshShadow,refreshWorld:Boolean;
begin
 // Reflections and cab shadows can be reused between frames. Advance faces
 // independently of frame number to avoid starving some at steady FPS.
 tick:=GetTickCount;
 refreshWorld:=False;
 refreshCube:=(pFrame<=2) or (Cardinal(tick-reflectionTick)>=24);
 if (partCount<>previousCount) or (pFrame<=2) then begin
   dirtyFaces:=6;shadowDirty:=True;previousCount:=partCount
 end;
 refreshShadow:=(pFrame<=2) or ((Cardinal(tick-shadowTick)>=33) and
   (shadowDirty or (sunX<>shadowSunX) or (sunY<>shadowSunY)));
 if refreshCube then reflectionTick:=tick;
 if refreshShadow then begin
   shadowTick:=tick;shadowSunX:=sunX;shadowSunY:=sunY;shadowDirty:=False
 end;
 if refreshCube or refreshShadow then begin
 glGetIntegerv(GL_MATRIX_MODE,@mode);glMatrixMode(GL_MODELVIEW);glPushMatrix;
 try
  glUseProgram(captureProg);glUniform2f(glGetUniformLocation(captureProg,'slope'),sunX,sunY);glUniformMatrix4fv(glGetUniformLocation(captureProg,'previous'),1,False,@previousView[0]);
  glEnable(GL_DEPTH_TEST);glDepthMask(True);glDepthFunc(GL_LESS);glClearDepth(1);
  glClearColor(0,0,0,0);
  glActiveTexture(GL_TEXTURE0);
  for face:=0 to 6 do begin
   if (face<6) and (not refreshCube or (dirtyFaces=0) or ((pFrame>2) and (nextFace<>face))) then Continue;
   if (face=6) and not refreshShadow then Continue;
   if face=6 then begin
    glBindFramebuffer(GL_DRAW_FRAMEBUFFER,shadowFB);
    glViewport(0,0,1024,1024);glClear(GL_DEPTH_BUFFER_BIT);
   end else begin
    glBindFramebuffer(GL_DRAW_FRAMEBUFFER,cubeFB);
    glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_TEXTURE_CUBE_MAP_POSITIVE_X+face,cubeMap,0);
    glViewport(0,0,256,256);glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT)
   end;
   PU(captureProg,'face',face);
   for i:=0 to partCount-1 do begin
    glLoadMatrixf(@parts[i].matrix[0]);
    if face<6 then glBindTexture(GL_TEXTURE_2D,parts[i].texture);
    DrawModel(parts[i].id,0,False)
   end
  end;
  if refreshCube then begin refreshWorld:=RouteFaces;nextFace:=(nextFace+1) mod 6 end;
  if (pFrame=90) or (pFrame=450) then PLog(Format('cab cube + shadow parts=%d beam=%.1f light=%.1f',[partCount,lighting[0],lighting[1]]));
 finally glPopMatrix;glMatrixMode(mode) end;
 end;
 partCount:=0;
 // PEnd restores the host bindings after every frame. Reuse the two maps
 // between captures, but always bind both for the train shader.
 glActiveTexture(GL_TEXTURE7);glBindTexture(GL_TEXTURE_CUBE_MAP,worldCube);
 if refreshWorld then glGenerateMipmap(GL_TEXTURE_CUBE_MAP);
 glActiveTexture(GL_TEXTURE6);glBindTexture(GL_TEXTURE_CUBE_MAP,cubeMap);
 if refreshCube and (dirtyFaces>0) then begin
   glGenerateMipmap(GL_TEXTURE_CUBE_MAP);
   if pFrame<=2 then dirtyFaces:=0 else Dec(dirtyFaces)
 end;
 PBind(5,shadowMap)
end;
procedure ProjectBeam(var weatherDepth:GLuint);
var vp:array[0..3] of GLint;rf,df:GLint;
begin
 if (lighting[0]<=0) or not MainSceneTarget then Exit;
 // The current modelview belongs to the active head, including reverse cabs.
 SetWeatherHeadlight(9.73,4.28,-0.073,lighting[0]);
 if (depthW<>sceneW) or (depthH<>sceneH) then begin
  depthW:=sceneW;depthH:=sceneH;DepthBuffer(sceneDepth,depthW,depthH);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST);
  PAlloc(sceneTex,depthW,depthH);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR)
 end;
 glGetIntegerv(GL_VIEWPORT,@vp[0]);
 glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@rf);
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@df);
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,df);
 PBind(4,sceneTex);
 glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],depthW,depthH);
 PBind(5,sceneDepth);
 glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],depthW,depthH);
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,rf);
 weatherDepth:=sceneDepth;
 glPushAttrib(GL_ENABLE_BIT or GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
 try
  glDisable(GL_DEPTH_TEST);glDisable(GL_CULL_FACE);glDisable(GL_ALPHA_TEST);
  glDepthMask(False);glEnable(GL_BLEND);glBlendFunc(GL_ONE,GL_ONE);
  glUseProgram(beamProg);glUniform1f(glGetUniformLocation(beamProg,'daylight'),skyLevel);glUniform1f(glGetUniformLocation(beamProg,'strength'),lighting[0]);
  glUniform1f(glGetUniformLocation(beamProg,'moisture'),Max(RainAmount,SnowAmount));
  glBegin(GL_QUADS);glVertex2f(0,0);glVertex2f(1,0);glVertex2f(1,1);glVertex2f(0,1);glEnd;
 finally glPopAttrib end
end;

function PInit:Boolean;
var fbo,pr,unit0,tex:GLint; i:Integer;path:string;
begin
 Result:=False;
 if attempted or not RA3NumberSelected then Exit;
 attempted:=True;
 if not FileExists(PRoot+'train.frag.glsl') or FileExists(PRoot+'disabled.txt') then Exit;
 if not (Assigned(glCreateShader) and Assigned(glBindFramebuffer) and Assigned(glGenerateMipmap)) then Exit;
 glGetIntegerv(GL_CURRENT_PROGRAM,@pr);glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@fbo);
 glGetIntegerv(GL_ACTIVE_TEXTURE,@unit0);glActiveTexture(GL_TEXTURE0);
 glGetIntegerv(GL_TEXTURE_BINDING_2D,@tex);
 try
 try
  diagnose:=FileExists(PRoot+'capture.txt');
  trainProg:=PProgram('train');
  glUseProgram(trainProg);PU(trainProg,'baseTex',0);PU(trainProg,'normTex',1);
  PU(trainProg,'ormTex',2);
  for i:=1 to 11 do begin
    path:=PRoot+IntToStr(i);
    if i=9 then path:=path+'.bmp' else path:=path+'.jpg';
    if not FileExists(path) or not FileExists(PRoot+IntToStr(i)+'_Normal.jpg') or
       not FileExists(PRoot+IntToStr(i)+'_ORM.jpg') then raise Exception.Create('missing '+path);
  end;
  LightingInit;LoadRouteProbe;zoneLocation:=glGetUniformLocation(trainProg,'zone');shakeLocation:=glGetUniformLocation(trainProg,'shake');
  renderPBR:=True;Result:=True;PLog('shaders linked, probe ready')
 except on E:Exception do PLog('fallback '+E.Message) end
 finally
  glBindFramebuffer(GL_DRAW_FRAMEBUFFER,fbo);glUseProgram(pr);
  PBind(0,tex);glActiveTexture(unit0)
 end
end;

function NormalDetail(index:Integer):Byte;
const DedicatedVideoMemoryNV= $9047; // GL_GPU_MEMORY_INFO_DEDICATED_VIDMEM_NVX, KiB
var mem:GLint; ext:PAnsiChar;
begin
 Result:=0;
 if not (index in [1,9,13]) then Exit;
 ext:=PAnsiChar(glGetString(GL_EXTENSIONS));
 if (ext=nil) or (Pos('GL_NVX_gpu_memory_info',string(ext))=0) then Exit;
 mem:=0;
 glGetIntegerv(DedicatedVideoMemoryNV,@mem);
 if (mem>0) and (mem<=4*1024*1024) then begin
   Result:=1;
   PLog(Format('normal %d half resolution (%d MiB)',[index,mem div 1024]))
 end
end;
function PLoad(const path:string;detail:Byte;key:Integer):GLuint;
var fname,prefix,ext:string;i:Integer;
begin
 if not attempted then PInit;
 if renderPBR then begin
  fname:=LowerCase(ExtractFileName(path));
  for i:=1 to 14 do begin
   
   if Pos('\wagon\',LowerCase(path))>0 then begin
     if (i<>6) and (i<>7) then Continue;
     if fname<>'ra3_'+IntToStr(i+4)+'_rgba.bmp' then Continue
   end else if (fname<>'ra3_'+IntToStr(i)+'_rgba.bmp') and
     not ((i>=10) and (fname='ra3_'+IntToStr(i+11)+'_rgba.bmp')) then Continue;
   if mats[i].base=0 then begin
    prefix:=PRoot+IntToStr(i);
    if i=9 then ext:='.bmp' else ext:='.jpg';
    if i in [12,14] then mats[i].normal:=LoadTextureFromFile(PRoot+'flat.bmp',0,-1) else mats[i].normal:=LoadTextureFromFile(prefix+'_Normal.jpg',NormalDetail(i),-1);
    mats[i].orm:=LoadTextureFromFile(prefix+'_ORM.jpg',0,-1);
    if (mats[i].normal<>0) and (mats[i].orm<>0) then
      mats[i].base:=LoadTextureFromFile(prefix+ext,0,-1);
    PLog(Format('material %d base=%d normal=%d orm=%d',[i,mats[i].base,mats[i].normal,mats[i].orm]));
   end;
   if mats[i].base<>0 then begin Result:=mats[i].base;Exit end;
   Break
  end
 end;
 Result:=LoadTextureFromFile(path,detail,key)
end;

procedure PCapture(id:GLuint;w,h:Integer;const kind:string);
var data:Pointer;stream:TFileStream;
begin
 if not diagnose or not (((kind='scene') and ((pFrame=2) or (pFrame=90))) or (pFrame=450) or (pFrame=1800) or (pFrame=3600) or (pFrame=6000)) then Exit;
 GetMem(data,w*h*4);
 try
  if id=0 then glReadPixels(0,0,w,h,GL_RGBA,GL_UNSIGNED_BYTE,data) else begin PBind(0,id);glGetTexImage(GL_TEXTURE_2D,0,GL_RGBA,GL_UNSIGNED_BYTE,data) end;
  try
   stream:=TFileStream.Create(PRoot+kind+IntToStr(pFrame)+'.rgba',fmCreate);
   try stream.WriteBuffer(data^,w*h*4) finally stream.Free end
  except on E:Exception do PLog(E.Message) end
 finally FreeMem(data) end
end;
var AssistLamp,TruckLamp,MirrorMist:Single;SignPower:Boolean;
procedure LocateActiveHead;
begin
 glRotatef(ParentAdjust,1,0,0);
 Position3D(TailX,TailY,TailZ);RotateZ(TailHeading);RotateX(TailGrade);RotateZ(180)
end;
procedure PBegin;
var weatherDepth:GLuint;vp:array[0..3] of GLint;fbo:GLint;i:Integer;swap,nowTick:Cardinal;dt,powerSaved:Single;mv:array[0..15] of Single;
begin
 if not renderPBR then Exit;
 Inc(pFrame);pDraws:=0;SunState;powerSaved:=lighting[0];
 glGetIntegerv(GL_VIEWPORT,@vp[0]);glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@fbo);
 glGetIntegerv(GL_CURRENT_PROGRAM,@oldProg);glGetIntegerv(GL_ACTIVE_TEXTURE,@oldUnit);
 glGetFloatv(GL_MODELVIEW_MATRIX,@mv[0]);
 glActiveTexture(GL_TEXTURE7);glGetIntegerv(GL_TEXTURE_BINDING_CUBE_MAP,@oldWorld);
 glActiveTexture(GL_TEXTURE6);glGetIntegerv(GL_TEXTURE_BINDING_CUBE_MAP,@oldCube);
 for i:=0 to 5 do begin
   glActiveTexture(GL_TEXTURE0+i);glGetIntegerv(GL_TEXTURE_BINDING_2D,@savedBindings[i])
 end;
 if (sceneW<>vp[2]) or (sceneH<>vp[3]) then begin
   sceneW:=vp[2];sceneH:=vp[3];
   PLog(Format('scene %dx%d FBO=%d',[sceneW,sceneH,fbo]))
 end;
 if diagnose and (pFrame=1800) then lighting[0]:=1;
 if lighting[0]>0 then PCapture(0,sceneW,sceneH,'prebeam');
 weatherDepth:=0;
 if Network.CabIndex=0 then ProjectBeam(weatherDepth)
 else if TailKnown and (lighting[0]>0) then begin
   glPushMatrix;
   try
     LocateActiveHead;
     ProjectBeam(weatherDepth)
   finally glPopMatrix end
 end;
 if diagnose then PCapture(0,sceneW,sceneH,'scene');
 lighting[0]:=powerSaved;
 // The road colour used for the beam must not contain alpha-blended
 // precipitation. Its depth belongs to the route, not to the drops.
 WeatherOutside(ReadSpeedKPH/3.6,weatherDepth);
 glPushAttrib(GL_ENABLE_BIT or GL_DEPTH_BUFFER_BIT or GL_VIEWPORT_BIT or GL_COLOR_BUFFER_BIT or GL_POLYGON_BIT);
 try
  glDisable(GL_BLEND);glDisable(GL_DEPTH_TEST);glDisable(GL_SCISSOR_TEST);glDisable(GL_CULL_FACE);
  glDisable(GL_ALPHA_TEST);glDisable(GL_STENCIL_TEST);glDisable(GL_FOG);
  glColorMask(True,True,True,True);
  RenderParts;
  Move(mv[0],previousView[0],SizeOf(previousView));
 finally glBindFramebuffer(GL_DRAW_FRAMEBUFFER,fbo);glPopAttrib end;
 glUseProgram(trainProg);
 glUniformMatrix4fv(glGetUniformLocation(trainProg,'view'),1,False,@mv[0]);
 if (Network.CabIndex<>0) and TailKnown then begin
   glPushMatrix;
   try LocateActiveHead;glGetFloatv(GL_MODELVIEW_MATRIX,@mv[0]) finally glPopMatrix end
 end;
 cabView:=(Abs(mv[0]*mv[12]+mv[1]*mv[13]+mv[2]*mv[14])<1.6) and
   (Abs(9.8+mv[4]*mv[12]+mv[5]*mv[13]+mv[6]*mv[14])<1.8) and
   (Abs(2.9+mv[8]*mv[12]+mv[9]*mv[13]+mv[10]*mv[14])<1.4);
 glUniformMatrix4fv(glGetUniformLocation(trainProg,'activeCab'),1,False,@mv[0]);
 glUniform2f(glGetUniformLocation(trainProg,'serviceLamps'),AssistLamp,TruckLamp);
 glUniform1f(glGetUniformLocation(trainProg,'mirrorMist'),MirrorMist);
 if Network.CabIndex=0 then glUniform2i(glGetUniformLocation(trainProg,'markers'),frontFlags,rearFlags)
 else glUniform2i(glGetUniformLocation(trainProg,'markers'),rearFlags,frontFlags);
 glUniform4f(glGetUniformLocation(trainProg,'lamps'),lighting[0],lighting[1],lighting[2],lighting[3]);
 glUniform2f(glGetUniformLocation(trainProg,'slope'),sunX,sunY);
 glUniform1f(glGetUniformLocation(trainProg,'skyLevel'),skyLevel);
 glUniform1f(glGetUniformLocation(trainProg,'soil'),DirtBody);
 CabShakeX:=ActivePulse*Min(1.0,PackRPM(1+Ord(Network.CabIndex>0))/800);
 CabShakeY:=Min(1.0,Abs(ReadSpeedKPH)/65)*Sin(WeatherSeconds*43);
 glUniform2f(shakeLocation,CabShakeX,CabShakeY);
 PU(trainProg,'night',Ord(IsBoosterRenderNight));
 PU(trainProg,'fogged',Ord(glIsEnabled(GL_FOG)));
 glUseProgram(oldProg);PBind(0,savedBindings[0]);
end;
procedure SaveCabPasses;
var buf:Pointer;stream:TFileStream;
begin
 GetMem(buf,1024*1024);
 try
  glGetTexImage(GL_TEXTURE_CUBE_MAP_NEGATIVE_Y,0,GL_RGBA,GL_UNSIGNED_BYTE,buf);
  stream:=TFileStream.Create(PRoot+'rear.rgba',fmCreate);
  try stream.WriteBuffer(buf^,256*256*4) finally stream.Free end;
  glActiveTexture(GL_TEXTURE7);glBindTexture(GL_TEXTURE_CUBE_MAP,worldCube);
  glGetTexImage(GL_TEXTURE_CUBE_MAP_NEGATIVE_Y,0,GL_RGBA,GL_UNSIGNED_BYTE,buf);
  stream:=TFileStream.Create(PRoot+'worldRear.rgba',fmCreate);
  try stream.WriteBuffer(buf^,256*256*4) finally stream.Free end;
  PBind(5,shadowMap);
  glGetTexImage(GL_TEXTURE_2D,0,GL_DEPTH_COMPONENT,GL_UNSIGNED_BYTE,buf);
  stream:=TFileStream.Create(PRoot+'shadow.gray',fmCreate);
  try stream.WriteBuffer(buf^,1024*1024) finally stream.Free end;
 finally FreeMem(buf) end
end;
procedure PEnd;
var i:Integer;
begin
 if not renderPBR then Exit;
 PCapture(0,sceneW,sceneH,'train');
 if pFrame>=6000 then diagnose:=False;
 if diagnose and (pFrame=1800) then begin
  glActiveTexture(GL_TEXTURE6);glBindTexture(GL_TEXTURE_CUBE_MAP,cubeMap);
  SaveCabPasses;
 end;
 if (pFrame=2) or (pFrame=90) or (pFrame=450) then PLog(Format('frame=%d draws=%d',[pFrame,pDraws]));
 glActiveTexture(GL_TEXTURE7);glBindTexture(GL_TEXTURE_CUBE_MAP,oldWorld);
 glActiveTexture(GL_TEXTURE6);glBindTexture(GL_TEXTURE_CUBE_MAP,oldCube);
 for i:=5 downto 0 do PBind(i,savedBindings[i]);
 glActiveTexture(oldUnit);glUseProgram(oldProg)
end;

procedure PDraw(modelID,frame:Integer;smooth:Boolean);
var i:Integer;tex,prev:GLint;localControl:Boolean;pose:TViewMatrix;
begin
 if renderPBR and (pFrame>0) then begin
  glGetIntegerv(GL_TEXTURE_BINDING_2D,@tex);
  for i:=1 to 14 do if (tex<>0) and (GLuint(tex)=mats[i].base) then begin
   if recordParts and (partCount<Length(parts)) then begin
    glGetFloatv(GL_MODELVIEW_MATRIX,@pose[0]);
    with parts[partCount] do begin
     if (id<>modelID) or (texture<>GLuint(tex)) or
        not CompareMem(@pose[0],@matrix[0],SizeOf(pose)) then begin
       dirtyFaces:=6;shadowDirty:=True;
       id:=modelID;texture:=tex;matrix:=pose
     end
    end;
    Inc(partCount)
   end;
   // Keep every part for the reflection and shadow views, including
   // controls outside the driver's view. Only skip their main material pass.
   if cabView and (frame=0) and not smooth and ModelOutsideView(modelID) then Exit;
   glGetIntegerv(GL_CURRENT_PROGRAM,@prev);
   PBind(1,mats[i].normal);PBind(2,mats[i].orm);glActiveTexture(GL_TEXTURE0);
   glUseProgram(trainProg);
   if cabPass then begin
    if i=12 then glUniform1i(zoneLocation,6) else if i=10 then glUniform1i(zoneLocation,7) else glUniform1i(zoneLocation,1)
   end
   else if (i=1) and (RenderCar=Network.CabIndex) and ((modelID=KuzovVneshModelID) or (modelID=MotionShell)) then glUniform1i(zoneLocation,8)
   else if i in [3,5] then begin
    glUniform1i(zoneLocation,2);PU(trainProg,'midCar',Ord(middlePass)+2*Ord((not middlePass) and (RenderCar<>Network.CabIndex)))
   end
   else if (modelID=NumberDecalID) and (modelID<>0) then glUniform1i(zoneLocation,9)
   else if i=10 then begin
    if middlePass or InnerHead then glUniform1i(zoneLocation,5)
    else glUniform1i(zoneLocation,3+Ord(RenderCar<>Network.CabIndex))
   end else glUniform1i(zoneLocation,0);
   // The pick mesh and hover layer share the rigid cab transform.
   // Do not displace only the underlying control with the desk shader.
   localControl:=cabPass and (recordParts or (modelID=ControllerModelID)
     or (modelID=ControllerBrakingModelID) or (modelID=ButtonRBModelID)
     or (modelID=ButtonRBPModelID) or (modelID=ButtonRBSModelID));
   localControl:=localControl and ((CabShakeX<>0) or (CabShakeY<>0));
   if localControl then glUniform2f(shakeLocation,0,0);
   try DrawModel(modelID,frame,smooth);Inc(pDraws)
   finally
     if localControl then glUniform2f(shakeLocation,CabShakeX,CabShakeY);
     glUseProgram(prev)
   end;
   Exit
  end
 end;
 DrawModel(modelID,frame,smooth)
end;


procedure LampGlows(flags:Integer;beam:Single);
var pr:GLint;
 procedure Lamp(x,y,z,r,red,green,blue:Single);
 begin
  glUniform4f(glGetUniformLocation(glowProg,'lamp'),x,y,z,r);
  glUniform3f(glGetUniformLocation(glowProg,'radiance'),red,green,blue);
  glBegin(GL_QUADS);glVertex2f(-1,-1);glVertex2f(1,-1);
  glVertex2f(1,1);glVertex2f(-1,1);glEnd
 end;
begin
 if not renderPBR or ((flags=0) and (beam=0)) then Exit;
 glGetIntegerv(GL_CURRENT_PROGRAM,@pr);
 glPushAttrib(GL_ENABLE_BIT or GL_DEPTH_BUFFER_BIT or GL_COLOR_BUFFER_BIT);
 try
  glEnable(GL_DEPTH_TEST);glDepthMask(False);glDisable(GL_CULL_FACE);glDisable(GL_ALPHA_TEST);
  glEnable(GL_BLEND);glBlendFunc(GL_ONE,GL_ONE);glUseProgram(glowProg);
  if beam>0 then Lamp(0,9.73,4.28,1.04,beam,beam*0.95,beam*0.84);
  if (flags and 1)<>0 then Lamp(-0.76,11.44,1.97,0.54,0.62,0.58,0.51);
  if (flags and 2)<>0 then Lamp(0.76,11.44,1.97,0.54,0.62,0.58,0.51);
  if (flags and 4)<>0 then Lamp(-0.76,11.44,1.97,0.48,0.55,0.015,0.002);
  if (flags and 8)<>0 then begin
    Lamp(-0.975,10.37,3.825,0.36,0.65,0.015,0.002);
    Lamp(0.975,10.37,3.825,0.36,0.65,0.015,0.002)
  end
 finally glUseProgram(pr);glPopAttrib end
end;
