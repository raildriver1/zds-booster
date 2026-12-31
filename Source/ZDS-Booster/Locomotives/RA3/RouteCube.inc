type TRouteRef=record modelPath,texPath:string;model,tex:Integer end;
 TRouteItem=record x,y,z,rx,ry,rz:Single;ref:Integer end;
var locations:array of TRouteItem;
 refs:array of TRouteRef;
 nearItems:array[0..255] of Integer;
 nearCount,refCount:Integer;
 lastScan:Cardinal;
 worldCube:GLuint;
 oldWorld:GLint;
procedure LoadRouteProbe;
var names,row,settings:TStringList;map:TextFile;root,line,key:string;
 i,j,n:Integer;fs:TFormatSettings;
 function num(k:Integer):Single;
 begin Result:=StrToFloatDef(row[k],0,fs) end;
begin
 names:=TStringList.Create;row:=TStringList.Create;settings:=TStringList.Create;
 try
  try
   settings.LoadFromFile('settings.ini');
   root:=ExpandFileName('routes\'+Trim(settings.Values['RoutePath']))+'\';
   if not FileExists(root+'objects.ref') or not FileExists(root+'route1.map') then Exit;
   names.Sorted:=True;row.StrictDelimiter:=False;row.Delimiter:=#9;
   AssignFile(map,root+'objects.ref');Reset(map);
   try
    while not Eof(map) do begin
     ReadLn(map,line);line:=Trim(line);
     if (line='') or (line[1] in [';','[']) then Continue;
     row.DelimitedText:=line;if row.Count<3 then Continue;
     key:=row[0];if names.IndexOf(key)>=0 then Continue;
     n:=Length(refs);SetLength(refs,n+1);
     refs[n].modelPath:=ExpandFileName(root+row[1]);refs[n].texPath:=ExpandFileName(root+row[2]);
     if (Pos(AnsiLowerCase(root),AnsiLowerCase(refs[n].modelPath))<>1) or
        (Pos(AnsiLowerCase(root),AnsiLowerCase(refs[n].texPath))<>1) then Continue;
     names.AddObject(key,TObject(n+1))
    end
   finally CloseFile(map) end;
   GetLocaleFormatSettings(LOCALE_USER_DEFAULT,fs);fs.DecimalSeparator:='.';
   row.Delimiter:=',';row.StrictDelimiter:=True;
   AssignFile(map,root+'route1.map');Reset(map);n:=0;
   try
    while not Eof(map) do begin
     ReadLn(map,line);i:=Pos(',',line);if i<2 then Continue;
     j:=names.IndexOf(Trim(Copy(line,1,i-1)));if j<0 then Continue;
     row.DelimitedText:=StringReplace(line,';','',[]);
     if row.Count<7 then Continue;
     if n=Length(locations) then SetLength(locations,n+4096);
     with locations[n] do begin
      ref:=Integer(names.Objects[j])-1;x:=num(1);y:=num(2);z:=num(3);rx:=num(4);ry:=num(5);rz:=num(6)
     end;
     Inc(n)
    end
   finally CloseFile(map);SetLength(locations,n) end;
   PLog('route objects='+IntToStr(n))
  except on e:Exception do PLog('route probe '+e.Message) end
 finally row.Free;settings.Free;names.Free end
end;
var worldStamp:array[0..5] of record
   x,y,z,azimuth:Double;
   ready,night:Boolean
 end;
function RouteFaces:Boolean;
var i,j,k,face:Integer;p:Cardinal;px,py,pz,heading:Double;nowTick:Cardinal;
begin
 Result:=False;
 p:=PCardinal(_addrLocSecPtrSlot)^;if p=0 then Exit;
 px:=PDouble(p+24)^;py:=PDouble(p+32)^;pz:=PDouble(p+40)^;
 heading:=PDouble(_addrLocoAngZ)^;
 // Static route props depend on the train pose and the day/night palette.
 // Moving the observer alone does not move this train-local reflection.
 with worldStamp[nextFace] do
   if (pFrame>2) and ready and (night=IsBoosterRenderNight) and
      (Abs(x-px)<0.002) and (Abs(y-py)<0.002) and (Abs(z-pz)<0.002) and
      (Abs(azimuth-heading)<0.001) then Exit;
 Result:=True;
 nowTick:=GetTickCount;
 if (lastScan=0) or (nowTick-lastScan>350) then begin
  nearCount:=0;lastScan:=nowTick;
  for i:=0 to High(locations) do with locations[i] do begin
   if (Abs(y-py)>190) or (Abs(x-px)>190) then Continue;
   if (refs[ref].model=0) and (refCount<48) then with refs[ref] do begin
    model:=-1;
    if FileExists(modelPath) and FileExists(texPath) and SameText(ExtractFileExt(modelPath),'.dmd') and
       (Pos(LowerCase(ExtractFileExt(texPath)),'.bmp.jpg.tga')>0) then begin
     Inc(refCount);model:=LoadModel(modelPath,0,False);
     if model=0 then model:=-1;
     for j:=0 to High(refs) do if (refs[j].tex>0) and SameText(texPath,refs[j].texPath) then begin tex:=refs[j].tex;Break end;
     if tex=0 then tex:=LoadTextureFromFile(texPath,0,-1)
    end
   end;
   if (refs[ref].model<=0) or (refs[ref].tex=0) then Continue;
   nearItems[nearCount]:=i;Inc(nearCount);if nearCount=Length(nearItems) then Break
  end
 end;
 if pFrame=450 then PLog(Format('route cube nearby=%d resources=%d location=%.1f %.1f angle=%.1f',[nearCount,refCount,px,py,heading]));
 glBindFramebuffer(GL_DRAW_FRAMEBUFFER,cubeFB);
 glViewport(0,0,256,256);glActiveTexture(GL_TEXTURE0);
 glUseProgram(captureProg);PU(captureProg,'outside',1);
 PU(captureProg,'night',Ord(IsBoosterRenderNight));
 for face:=0 to 5 do begin
  if (pFrame>2) and (face<>nextFace) then Continue;
  worldStamp[face].x:=px;worldStamp[face].y:=py;worldStamp[face].z:=pz;
  worldStamp[face].azimuth:=heading;worldStamp[face].night:=IsBoosterRenderNight;
  worldStamp[face].ready:=True;
  glFramebufferTexture2D(GL_DRAW_FRAMEBUFFER,GL_COLOR_ATTACHMENT0,GL_TEXTURE_CUBE_MAP_POSITIVE_X+face,worldCube,0);
  glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
  PU(captureProg,'face',face);
  for k:=0 to nearCount-1 do with locations[nearItems[k]] do begin
   glLoadIdentity;glRotatef(heading,0,0,1);glTranslatef(x-px,y-py,z-pz-2.7);
   if rz<>0 then glRotatef(rz,0,0,1);if ry<>0 then glRotatef(ry,0,1,0);if rx<>0 then glRotatef(rx,1,0,0);
   glBindTexture(GL_TEXTURE_2D,refs[ref].tex);
   DrawModel(refs[ref].model,0,False)
  end
 end;
 PU(captureProg,'outside',0)
end;
