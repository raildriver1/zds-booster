// Optional off-screen inspection. No time, traction or ALS state is modified.
procedure InspectLight;
const W=1280;H=720;
var fb,c,d:GLuint;oldFB,oldRead,oldRB,mode,i,pr,unit0,prevTex:GLint;
 keepF,keepR:Integer;keepBeam:Single;
 view:TViewMatrix;buf:Pointer;stream:TFileStream;name:string;
begin
 if not renderPBR then Exit;
 if not (diagnose and (pFrame=450)) then begin
   if (pFrame mod 90<>0) or (AirTraceInterval<>100) or not FileExists(PRoot+'inspect_motion.txt') then Exit;
   if not SysUtils.DeleteFile(PRoot+'inspect_motion.txt') then Exit
 end;
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@oldFB);glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@oldRead);
 glGetIntegerv(GL_RENDERBUFFER_BINDING,@oldRB);glGetIntegerv(GL_CURRENT_PROGRAM,@pr);
 glGetIntegerv(GL_ACTIVE_TEXTURE,@unit0);glActiveTexture(GL_TEXTURE0);glGetIntegerv(GL_TEXTURE_BINDING_2D,@prevTex);
 glGetIntegerv(GL_MATRIX_MODE,@mode);glPushAttrib(GL_ALL_ATTRIB_BITS);
 glMatrixMode(GL_PROJECTION);glPushMatrix;glLoadIdentity;glOrtho(-37,37,-5.78,5.78,0.1,150);
 glMatrixMode(GL_MODELVIEW);glPushMatrix;glLoadIdentity;
 gluLookAt(52,-23.325,7,0,-23.325,2.4,0,0,1);
 glGetFloatv(GL_MODELVIEW_MATRIX,@view[0]);
 glGenFramebuffers(1,@fb);glBindFramebuffer(GL_FRAMEBUFFER,fb);
 glGenRenderbuffers(1,@c);glGenRenderbuffers(1,@d);
 GetMem(buf,W*H*4);
 try
  glBindRenderbuffer(GL_RENDERBUFFER,c);
  glRenderbufferStorage(GL_RENDERBUFFER,GL_RGBA8,W,H);
  glFramebufferRenderbuffer(GL_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_RENDERBUFFER,c);
  glBindRenderbuffer(GL_RENDERBUFFER,d);glRenderbufferStorage(GL_RENDERBUFFER,GL_DEPTH_COMPONENT24,W,H);
  glFramebufferRenderbuffer(GL_FRAMEBUFFER,GL_DEPTH_ATTACHMENT,GL_RENDERBUFFER,d);
  if glCheckFramebufferStatus(GL_FRAMEBUFFER)<>GL_FRAMEBUFFER_COMPLETE then Exit;
  glViewport(0,0,W,H);glDisable(GL_SCISSOR_TEST);glEnable(GL_DEPTH_TEST);
  glDepthMask(True);glDisable(GL_BLEND);glDisable(GL_FOG);glColor4f(1,1,1,1);
  glUseProgram(trainProg);PU(trainProg,'fogged',0);
  glUniformMatrix4fv(glGetUniformLocation(trainProg,'view'),1,False,@view[0]);
  keepF:=frontFlags;keepR:=rearFlags;keepBeam:=lighting[0];
  try
  for i:=0 to 20 do begin
   glMatrixMode(GL_PROJECTION);glLoadIdentity;
   gluPerspective(41,W/H,0.02,120);
   glMatrixMode(GL_MODELVIEW);glLoadIdentity;
   case i of
    0..2:gluLookAt(10,-2,2.38,0,0,2.4,0,0,1);
    3:gluLookAt(11,-23.32,2.4,0,-23.32,2.42,0,0,1);
    4:gluLookAt(4,17,3.8,0,10.5,2.5,0,0,1);
    5:gluLookAt(4,-63.65,3.8,0,-57.15,2.5,0,0,1);
    6:gluLookAt(4,17,3.8,0,10.5,2.5,0,0,1);
    7:gluLookAt(0,3.0,2.83,0,7,2.75,0,0,1);
    8:gluLookAt(0,-7.3,2.83,0,-11,2.75,0,0,1);
    9:gluLookAt(3.1,9.12,3.01,1.56,8.48,2.99,0,0,1);
    10:gluLookAt(0,9.84,2.91,0,8.3,2.88,0,0,1);
    11:gluLookAt(4.65,7.88,1.10,0,7.28,0.82,0,0,1);
    12:gluLookAt(0,12.10,3.84,0,10.32,3.82,0,0,1);
    13:gluLookAt(1.015,10.532,2.724,1.052,10.620,2.664,0,0,1);
    14:gluLookAt(-0.043,9.999,2.536,-0.043,10.145,2.480,0,0,1);
    15:gluLookAt(-0.846,9.155,2.842,-0.846,8.99,2.842,0,0,1);
    16:gluLookAt(0,13.7,3.8,0,11.1,2.96,0,0,1);
    17:gluLookAt(3.55,9.13,2.68,1.52,8.80,2.58,0,0,1);
    18:gluLookAt(0,5.42,6.42,0,5.42,4.89,0,1,0);
    19:gluLookAt(0,-8.7,2.58,0,-11.2,2.58,0,0,1);
    20:gluLookAt(3.2,7.44,2.57,1.52,7.5,2.54,0,0,1)
   end;
   glGetFloatv(GL_MODELVIEW_MATRIX,@view[0]);
   glClearColor(0.025,0.027,0.04,1);glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
   name:='test'+IntToStr(i);
   glUseProgram(trainProg);
   glUniformMatrix4fv(glGetUniformLocation(trainProg,'view'),1,False,@view[0]);
   glUniform1f(glGetUniformLocation(trainProg,'skyLevel'),Ord(i>=9));
   PU(trainProg,'night',Ord(i<9));
   if i=6 then frontFlags:=6 else frontFlags:=3;
   rearFlags:=12;lighting[0]:=Ord(i=4);
   if i=6 then glUniform2i(glGetUniformLocation(trainProg,'markers'),6,12)
   else glUniform2i(glGetUniformLocation(trainProg,'markers'),3,12);
   glUniform4f(glGetUniformLocation(trainProg,'lamps'),Ord(i=4),0,0,0.5*Ord(i>=1)+0.5*Ord(i>=2));
   glUseProgram(0);
   cabPass:=True;
   RenderCar:=0;
   if i=13 then begin InspectPick('buttonindicator_mirror_heating');InspectPick('toggle_parking_brake') end;
   if i=14 then begin InspectPick('toggle_cabin_lighting');InspectPick('toggle_remote_control_lighting_M');InspectPick('dimmer_brightness_M') end;
   try DrawNewCabRA3 finally PickPreview:=-1;cabPass:=False end;
   DrawLocoRA3;DrawTelega;DrawWheels;DrawWagonRA3;RenderCar:=0;
   glReadPixels(0,0,W,H,GL_RGBA,GL_UNSIGNED_BYTE,buf);
   stream:=TFileStream.Create(PRoot+'consist_'+name+'.rgba',fmCreate);
   try stream.WriteBuffer(buf^,W*H*4) finally stream.Free end
  end
  finally RenderCar:=0;frontFlags:=keepF;rearFlags:=keepR;lighting[0]:=keepBeam end
 finally
  FreeMem(buf);glBindFramebuffer(GL_DRAW_FRAMEBUFFER,oldFB);glBindFramebuffer(GL_READ_FRAMEBUFFER,oldRead);
  glBindRenderbuffer(GL_RENDERBUFFER,oldRB);glDeleteRenderbuffers(1,@c);glDeleteRenderbuffers(1,@d);glDeleteFramebuffers(1,@fb);
  glPopMatrix;glMatrixMode(GL_PROJECTION);glPopMatrix;glMatrixMode(mode);glPopAttrib;
  glUseProgram(pr);PBind(0,prevTex);glActiveTexture(unit0)
 end
end;

