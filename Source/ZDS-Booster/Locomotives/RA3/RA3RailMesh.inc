// Visible single-track sections can have finer chords than route*.trk.
// Read their paired rail heads once. Unsupported/ambiguous meshes keep
// the simulator's active path (in particular, switches and crossings).
type
  TRailLine=record A,B:TRailPoint;DX,DY,LengthXY:Double end;
  TRailTemplate=record
    Loaded:Boolean;
    Points:array of TRailPoint;
  end;
var
  RailShapes:array of TRailTemplate;
  NearbyLines:array of TRailLine;
  RailCount,MeshAxles:Integer;
  CacheX,CacheY,CacheRadius:Double;

procedure ReadRailShape(index:Integer);
type TSection=record
  Lo,Hi,LoY,HiY,PlanY,Level:Double;
end;
var
  sections:array[0..255] of TSection;
  f:TextFile;path:string;i,j,n,rows,faces:Integer;x,y,z:Double;
  temp:TSection;
begin
  RailShapes[index].Loaded:=True;
  path:=refs[index].modelPath;
  if (Pos('track',LowerCase(ExtractFileName(path)))=0) or not FileExists(path) then Exit;
  n:=0;
  try
    AssignFile(f,path);Reset(f);
    try
      ReadLn(f);ReadLn(f);ReadLn(f);ReadLn(f,rows,faces);ReadLn(f);
      if (rows<8) or (rows>50000) or (faces<1) then Exit;
      for i:=1 to rows do begin
        ReadLn(f,x,y,z);
        if (Abs(z-RailHeadZ)>0.001) or (Abs(x)>60) or (Abs(y)>550) then Continue;
        j:=0;
        while (j<n) and (Abs(sections[j].PlanY-y)>0.5) do Inc(j);
        if j=n then begin
          if n=Length(sections) then Exit;
          with sections[n] do begin Lo:=x;Hi:=x;LoY:=y;HiY:=y;PlanY:=y;Level:=z end;
          Inc(n)
        end else with sections[j] do begin
          if x<Lo then begin Lo:=x;LoY:=y end;
          if x>Hi then begin Hi:=x;HiY:=y end
        end
      end
    finally CloseFile(f) end;
    for i:=1 to n-1 do begin
      temp:=sections[i];j:=i;
      while (j>0) and (sections[j-1].PlanY>temp.PlanY) do begin
        sections[j]:=sections[j-1];Dec(j)
      end;
      sections[j]:=temp
    end;
    // At 1520 mm gauge the two outer edges are about 1680 mm apart.
    // Use the midpoint of the extreme vertices (the end caps are narrower).
    j:=0;
    for i:=0 to n-1 do with sections[i] do begin
      if (Hi-Lo<1.62) or (Hi-Lo>1.72) then Continue;
      if Abs(Hypot(Hi-Lo,HiY-LoY)-1.68)>0.035 then Continue;
      if j<>i then sections[j]:=sections[i];
      Inc(j)
    end;
    if j<2 then Exit;
    SetLength(RailShapes[index].Points,j);
    for i:=0 to j-1 do with RailShapes[index].Points[i] do begin
      X:=(sections[i].Lo+sections[i].Hi)/2;
      Y:=(sections[i].LoY+sections[i].HiY)/2;
      Z:=sections[i].Level
    end
  except
    on E:Exception do SetLength(RailShapes[index].Points,0)
  end
end;

procedure RefreshRailLines(wx,wy:Double;last:Integer);
var i,j:Integer;cs,sn,cg,sg,u,v:Double;a,b:TRailPoint;
begin
  MeshAxles:=0;
  if (Length(locations)=0) or (Length(refs)=0) then Exit;
  if (CacheRadius>=650+24*last) and (Abs(wx-CacheX)<60) and (Abs(wy-CacheY)<60) then Exit;
  CacheX:=wx;CacheY:=wy;CacheRadius:=650+24*last;RailCount:=0;
  SetLength(RailShapes,Length(refs));
  for i:=0 to High(locations) do with locations[i] do begin
    if (Abs(X-wx)>CacheRadius) or (Abs(Y-wy)>CacheRadius) or (Abs(ry)>0.01) then Continue;
    if not RailShapes[ref].Loaded then ReadRailShape(ref);
    if Length(RailShapes[ref].Points)<2 then Continue;
    cs:=Cos(rz*Pi/180);sn:=Sin(rz*Pi/180);
    cg:=Cos(rx*Pi/180);sg:=Sin(rx*Pi/180);
    for j:=0 to High(RailShapes[ref].Points) do begin
      u:=RailShapes[ref].Points[j].X;
      v:=RailShapes[ref].Points[j].Y*cg+RailShapes[ref].Points[j].Z*sg;
      b.X:=X+cs*u+sn*v;b.Y:=Y-sn*u+cs*v;
      b.Z:=Z-sg*RailShapes[ref].Points[j].Y+cg*RailShapes[ref].Points[j].Z;
      if j>0 then begin
        if RailCount=Length(NearbyLines) then SetLength(NearbyLines,RailCount+256);
        NearbyLines[RailCount].A:=a;NearbyLines[RailCount].B:=b;
        with NearbyLines[RailCount] do begin
          DX:=B.X-A.X;DY:=B.Y-A.Y;LengthXY:=Hypot(DX,DY);
          if LengthXY>0.5 then Inc(RailCount)
        end
      end;
      a:=b
    end
  end
end;

procedure MatchRailHead(var point:TRailPoint;ux,uy:Double);
var i:Integer;dx0,dy0,t,delta,across,score,best:Double;candidate:TRailPoint;found:Boolean;
begin
  point.Z:=point.Z+RailHeadZ;
  best:=0.22;found:=False;
  for i:=0 to RailCount-1 do with NearbyLines[i] do begin
    dx0:=point.X-A.X;dy0:=point.Y-A.Y;
    if (Abs(dx0)>Abs(DX)+0.4) or (Abs(dy0)>Abs(DY)+0.4) then Continue;
    if Abs(DX*ux+DY*uy)<0.995*LengthXY then Continue;
    t:=(dx0*DX+dy0*DY)/LengthXY;
    if (t< -0.02) or (t>LengthXY+0.02) then Continue;
    t:=t/LengthXY;
    across:=Abs(dx0*DY-dy0*DX)/LengthXY;
    delta:=A.Z+t*(B.Z-A.Z)-point.Z;
    score:=across+2*Abs(delta);
    if (score>=best) or (Abs(delta)>0.06) then Continue;
    best:=score;found:=True;
    candidate.X:=A.X+t*DX;candidate.Y:=A.Y+t*DY;candidate.Z:=point.Z+delta
  end;
  if found then begin point:=candidate;Inc(MeshAxles) end
end;
