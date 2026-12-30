// Optional off-screen inspection. No time, traction or ALS state is modified.
procedure InspectConsist;
const W=1536;H=240;
var fb,c,d:GLuint;oldFB,oldRead,oldRB,mode,i,pr,unit0,prevTex:GLint;
 view:TViewMatrix;buf:Pointer;stream:TFileStream;name:string;
begin
 if not diagnose or not ((pFrame=450) or (pFrame=1800)) then Exit;
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@oldFB);glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@oldRead);
 glGetIntegerv(GL_RENDERBUFFER_BINDING,@oldRB);glGetIntegerv(GL_CURRENT_PROGRAM,@pr);
 glGetIntegerv(GL_ACTIVE_TEXTURE,@unit0);glActiveTexture(GL_TEXTURE0);glGetIntegerv(GL_TEXTURE_BINDING_2D,@prevTex);
 glGetIntegerv(GL_MATRIX_MODE,@mode);glPushAttrib(GL_ALL_ATTRIB_BITS);
 glMatrixMode(GL_PROJECTION);glPushMatrix;glLoadIdentity;if pFrame=450 then glOrtho(-37,37,-5.78,5.78,0.1,150) else glOrtho(-9,9,-2.8,2.8,0.1,150);
 glMatrixMode(GL_MODELVIEW);glPushMatrix;glLoadIdentity;
 if pFrame=1800 then gluLookAt(24,3.8,3,0,3.8,1.9,0,0,1) else gluLookAt(52,-23.325,7,0,-23.325,2.4,0,0,1);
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
  for i:=0 to 1 do begin
   if i=0 then begin glClearColor(0.37,0.45,0.5,1);name:='day' end
   else begin glClearColor(0.024,0.024,0.036,1);name:='night' end;
   if pFrame=1800 then name:='gear_'+name;
   glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
   glUseProgram(trainProg);PU(trainProg,'night',i);glUseProgram(0);
   DrawLocoRA3;DrawTelega;DrawWheels;DrawWagonRA3;
   glReadPixels(0,0,W,H,GL_RGBA,GL_UNSIGNED_BYTE,buf);
   stream:=TFileStream.Create(PRoot+'consist_'+name+'.rgba',fmCreate);
   try stream.WriteBuffer(buf^,W*H*4) finally stream.Free end
  end
 finally
  FreeMem(buf);glBindFramebuffer(GL_DRAW_FRAMEBUFFER,oldFB);glBindFramebuffer(GL_READ_FRAMEBUFFER,oldRead);
  glBindRenderbuffer(GL_RENDERBUFFER,oldRB);glDeleteRenderbuffers(1,@c);glDeleteRenderbuffers(1,@d);glDeleteFramebuffers(1,@fb);
  glPopMatrix;glMatrixMode(GL_PROJECTION);glPopMatrix;glMatrixMode(mode);glPopAttrib;
  glUseProgram(pr);PBind(0,prevTex);glActiveTexture(unit0)
 end
end;

