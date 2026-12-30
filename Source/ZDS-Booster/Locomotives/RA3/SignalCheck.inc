procedure CheckSignalModels;
const labels:array[0..7] of string=('W','R','RY','Y','G1','G2','G3','G4');
var i,j,k,fb,pr,mode,unit0,tex,n,pass:Integer;
    pix:array[0..63,0..63,0..3] of Byte;
    sheet:array[0..127,0..511,0..3] of Byte;
    name:string;stream:TFileStream;u,v:Integer;
begin
 if not diagnose or (pFrame<>90) then Exit;
 FillChar(sheet,SizeOf(sheet),0);pass:=0;
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@fb);glGetIntegerv(GL_CURRENT_PROGRAM,@pr);
 glGetIntegerv(GL_MATRIX_MODE,@mode);glGetIntegerv(GL_ACTIVE_TEXTURE,@unit0);
 glActiveTexture(GL_TEXTURE0);glGetIntegerv(GL_TEXTURE_BINDING_2D,@tex);
 glPushAttrib(GL_ALL_ATTRIB_BITS);glBindFramebuffer(GL_FRAMEBUFFER,cubeFB);
 glMatrixMode(GL_PROJECTION);glPushMatrix;glLoadIdentity;glOrtho(-0.018,0.018,-0.009,0.009,-1,1);
 glMatrixMode(GL_MODELVIEW);glPushMatrix;glLoadIdentity;glRotatef(-58,1,0,0);
 try
  glUseProgram(0);glViewport(0,0,64,64);glDisable(GL_DEPTH_TEST);glDisable(GL_BLEND);
  glDisable(GL_LIGHTING);glDisable(GL_FOG);glDisable(GL_SCISSOR_TEST);glDisable(GL_CULL_FACE);glDisable(GL_ALPHA_TEST);
  glColor4f(1,1,1,1);glClearColor(0,0,0,0);glEnable(GL_TEXTURE_2D);
  for k:=0 to 1 do for j:=0 to 7 do begin
   name:='indicator_LS_'+labels[j]+'_M';if k=1 then name:=name+'P';
   glClear(GL_COLOR_BUFFER_BIT);
   for i:=0 to High(NewCabItems) do if (NewCabItems[i].Name=name) and (NewCabItems[i].ModelID<>0) then begin
    glBindTexture(GL_TEXTURE_2D,NewCabItems[i].TextureID);
    DrawModel(NewCabItems[i].ModelID,0,False);Break
   end;
   glReadPixels(0,0,64,64,GL_RGBA,GL_UNSIGNED_BYTE,@pix);
   n:=0;
   for v:=0 to 63 do for u:=0 to 63 do begin
    Move(pix[v,u,0],sheet[64*k+v,64*j+u,0],4);
    if (pix[v,u,0]>100) or (pix[v,u,1]>100) or (pix[v,u,2]>100) then Inc(n)
   end;
   if n>5 then Inc(pass);
   PLog('test '+name+' lit pixels='+IntToStr(n))
  end;
  PLog('signal renders '+IntToStr(pass)+'/16');
  stream:=TFileStream.Create(PRoot+'signals.rgba',fmCreate);
  try stream.WriteBuffer(sheet,SizeOf(sheet)) finally stream.Free end
 finally
  glPopMatrix;glMatrixMode(GL_PROJECTION);glPopMatrix;glMatrixMode(mode);
  glBindFramebuffer(GL_FRAMEBUFFER,fb);glPopAttrib;glUseProgram(pr);PBind(0,tex);glActiveTexture(unit0)
 end
end;

