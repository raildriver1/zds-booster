var DestList:TStringList;
    DestIndex:Integer;
    DestTexture:GLuint;
    PaintedDest:string;

procedure ReleaseFrontSign;
begin
 FreeAndNil(DestList);
 if DestTexture<>0 then glDeleteTextures(1,@DestTexture);
 DestTexture:=0;PaintedDest:=''
end;

procedure LoadDestinations;
var lines:TStringList; route,s:string; i,j,start,first,last:Integer;
 function PopNumber(var line:string):Integer;
 var k:Integer;
 begin
  line:=Trim(line);k:=Length(line);
  while (k>0) and (line[k]>' ') do Dec(k);
  Result:=StrToIntDef(Copy(line,k+1,MaxInt),-1);
  line:=Trim(Copy(line,1,k-1))
 end;
begin
 DestList:=TStringList.Create;
 DestList.Add('ÐÀ3 '+Copy(FleetNo,1,3));DestIndex:=0;
 lines:=TStringList.Create;
 try
  if not FileExists('settings.ini') then Exit;
  lines.LoadFromFile('settings.ini');
  route:='routes\'+Trim(lines.Values['RoutePath'])+'\start_kilometers.dat';
  start:=StrToIntDef(lines.Values['StartMeter'],0);
  if not FileExists(route) then Exit;
  lines.LoadFromFile(route);first:=-1;last:=-1;
  for i:=0 to lines.Count-1 do begin
   s:=lines[i];j:=PopNumber(s);if j<0 then Continue;
   j:=PopNumber(s);if (j<0) or (s='') then Continue;
   if first<0 then first:=j;
   last:=j;
   s:=StringReplace(s,'_',' ',[rfReplaceAll]);
   if DestList.IndexOf(s)<0 then DestList.Add(s)
  end;
  if DestList.Count>1 then begin
   if Abs(start-first)<Abs(start-last) then DestIndex:=DestList.Count-1 else DestIndex:=1
  end
 finally lines.Free end
end;

// One list and selected index for the menu, keyboard and both signs.
function RA3DestinationCount:Integer;
begin
  Result:=0;
  if not RA3NumberSelected then Exit;
  if DestList=nil then LoadDestinations;
  Result:=DestList.Count
end;
function RA3DestinationName(index:Integer):string;
begin
  Result:='';
  if (index>=0) and (index<RA3DestinationCount) then Result:=DestList[index]
end;
function RA3DestinationIndex:Integer;
begin
  if RA3DestinationCount>0 then Result:=DestIndex else Result:=-1
end;
procedure RA3SelectDestination(index:Integer);
begin
  if (index>=0) and (index<RA3DestinationCount) then DestIndex:=index
end;

procedure UpdateFrontSign;
const W=576;H=80;
var bi:TBitmapInfo;dc:HDC;bmp,oldBmp:HBITMAP;font,oldFont:HFONT;
    bits:Pointer;s:string;r:TRect;stride,prev:Integer;
begin
 if DestList=nil then LoadDestinations;
 if Edge(Char(189)) then DestIndex:=(DestIndex+DestList.Count-1) mod DestList.Count;
 if Edge(Char(187)) then DestIndex:=(DestIndex+1) mod DestList.Count;
 if BoardOn then s:=DestList[DestIndex] else s:='';
 if (DestTexture<>0) and (PaintedDest=s) then Exit;
 FillChar(bi,SizeOf(bi),0);
 with bi.bmiHeader do begin biSize:=SizeOf(TBitmapInfoHeader);biWidth:=W;biHeight:=H;biPlanes:=1;biBitCount:=24 end;
 dc:=CreateCompatibleDC(0);if dc=0 then Exit;
 bmp:=CreateDIBSection(dc,bi,DIB_RGB_COLORS,bits,0,0);
 if bmp=0 then begin DeleteDC(dc);Exit end;
 oldBmp:=SelectObject(dc,bmp);
 try
  FillChar(bits^,W*H*3,5);
  if s<>'' then begin
   stride:=Min(64,900 div Max(1,Length(s)));
   font:=CreateFont(-stride,0,0,0,FW_BOLD,0,0,0,RUSSIAN_CHARSET,0,0,ANTIALIASED_QUALITY,0,'Arial');
   oldFont:=SelectObject(dc,font);
   SetBkMode(dc,TRANSPARENT);SetTextColor(dc,RGB(191,255,63));SetRect(r,4,0,W-4,H);
   Windows.DrawText(dc,PChar(s),Length(s),r,DT_CENTER or DT_VCENTER or DT_SINGLELINE or DT_NOPREFIX);
   GdiFlush;SelectObject(dc,oldFont);DeleteObject(font)
  end;
  glGetIntegerv(GL_TEXTURE_BINDING_2D,@prev);
  if DestTexture=0 then glGenTextures(1,@DestTexture);
  glBindTexture(GL_TEXTURE_2D,DestTexture);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
  glTexImage2D(GL_TEXTURE_2D,0,GL_RGB,W,H,0,GL_BGR,GL_UNSIGNED_BYTE,bits);
  glBindTexture(GL_TEXTURE_2D,prev);PaintedDest:=s;
  NewCabLog('RA3 destination '+s)
 finally SelectObject(dc,oldBmp);DeleteObject(bmp);DeleteDC(dc) end
end;

procedure DrawFrontSign;
var prev:GLint;
begin
 if DestTexture=0 then Exit;
 glPushAttrib(GL_ENABLE_BIT or GL_TEXTURE_BIT or GL_CURRENT_BIT);
 glGetIntegerv(GL_CURRENT_PROGRAM,@prev);glUseProgram(0);
 glDisable(GL_LIGHTING);glDisable(GL_CULL_FACE);glDisable(GL_BLEND);glEnable(GL_TEXTURE_2D);
 glBindTexture(GL_TEXTURE_2D,DestTexture);glColor4f(1,1,1,1);
 glBegin(GL_QUADS);
 glTexCoord2f(0,0);glVertex3f(0.71985,10.32868,3.71748);
 glTexCoord2f(1,0);glVertex3f(-0.71985,10.32868,3.71748);
 glTexCoord2f(1,1);glVertex3f(-0.71985,10.32868,3.91697);
 glTexCoord2f(0,1);glVertex3f(0.71985,10.32868,3.91697);
 glEnd;
 glUseProgram(prev);glPopAttrib
end;