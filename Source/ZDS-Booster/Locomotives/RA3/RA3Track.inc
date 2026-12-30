type TTrackPiece=record X,Y,Z0,DX,DY,StartM,Len,Grade,Curve:Double end;
var Pieces:array of TTrackPiece;
    ProfileName:string;
    GradePicket:Integer=-1;
    GradeForward:Boolean;
    TrackM,TrackError:Double;

procedure LoadTrainTrack;
var rows,fields:TStringList; i,j,code:Integer; path,s:string;
    a:array[0..5] of Double; r,d:Double;
begin
  ProfileName:=KlubData.GetRoutePathFromMemory;
  if (ProfileName='') or (ExtractFileName(ProfileName)<>ProfileName) then Exit;
  GradeForward:=KlubData.GetDirection;
  path:=ExtractFilePath(ParamStr(0))+'routes\'+ProfileName+'\route'+IntToStr(2-Ord(GradeForward))+'.trk';
  rows:=TStringList.Create; fields:=TStringList.Create;
  try
    try
      rows.LoadFromFile(path);
      fields.StrictDelimiter:=True; fields.Delimiter:=',';
      SetLength(Pieces,rows.Count);d:=0;
      for i:=0 to rows.Count-1 do with Pieces[i] do begin
        fields.DelimitedText:=Trim(rows[i]);
        if fields.Count<9 then raise EConvertError.Create('track columns');
        for j:=0 to 5 do begin
          Val(Trim(fields[j]),a[j],code);
          if code<>0 then raise EConvertError.Create('track coordinate')
        end;
        Z0:=a[2];X:=a[0];Y:=a[1];DX:=a[3]-X;DY:=a[4]-Y;
        Len:=Max(0.001,Hypot(DX,DY));StartM:=d;d:=d+Len;
        Grade:=EnsureRange(1000*(a[5]-a[2])/Len,-100.0,100.0);
        Curve:=0;
        s:=Trim(fields[8]);Val(s,r,code);
        if (code=0) and (Abs(r)>=50) then Curve:=1/r
      end;
      // Switches and older routes sometimes omit the radius.
      for i:=1 to High(Pieces)-1 do if Pieces[i].Curve=0 then with Pieces[i] do begin
        if Len>50 then Continue;
        r:=ArcTan2(Pieces[i-1].DX*Pieces[i+1].DY-Pieces[i-1].DY*Pieces[i+1].DX,
                   Pieces[i-1].DX*Pieces[i+1].DX+Pieces[i-1].DY*Pieces[i+1].DY);
        Curve:=EnsureRange(r/(Len+0.5*(Pieces[i-1].Len+Pieces[i+1].Len)),-0.01,0.01)
      end;
      NewCabLog(Format('RA3 track %s segments=%d',[path,Length(Pieces)]))
    except
      on E:Exception do begin SetLength(Pieces,0);NewCabLog('RA3 track: '+E.Message) end
    end
  finally fields.Free;rows.Free end
end;

function PieceAt(m:Double):Integer;
var lo,hi,mid:Integer;
begin
  lo:=0;hi:=High(Pieces);
  while lo<hi do begin
    mid:=(lo+hi+1) div 2;
    if Pieces[mid].StartM<=m then lo:=mid else hi:=mid-1
  end;
  Result:=lo
end;

{$I RA3RailMesh.inc}
// ZDS 55.008 moves along 1-based route segments. The two link fields
// can change at a switch. Use the live chain, not file row adjacency.
type
  TZDSRailSegment=packed record
    X,Y,Z,X2,Y2,Z2:Single;
    Reserved:Integer;
    Next,Prev:Integer;
    Attributes:array[0..15] of Byte;
    Heading,PlanLength,Length3D:Single;
    Extra:array[0..11] of Byte
  end;
  PZDSRailSegment=^TZDSRailSegment;
var
  LiveBase:Cardinal;
  LiveCount,LiveIndex:Integer;
  LiveDistance,OriginX,OriginY,RenderX,RenderY,RenderZ:Double;

function Segment(i:Integer):PZDSRailSegment;
begin
  Result:=PZDSRailSegment(LiveBase+Cardinal(i)*SizeOf(TZDSRailSegment))
end;

procedure BindRailPath(base:Cardinal;wx,wy:Double);
var path:Integer;ux,uy:Double;
begin
  LiveIndex:=0;LiveCount:=0;
  OriginX:=wx-PDouble(base+24)^;OriginY:=wy-PDouble(base+32)^;
  RenderX:=PDouble(base+8)^+OriginX;RenderY:=PDouble(base+16)^+OriginY;
  RenderZ:=PDouble(base+40)^;
  if not RouteReady or (ZDSVersion<>55) or (PCardinal($74B708)^<>$0538D928) then Exit;
  path:=PInteger($749818)^;
  if (path<1) or (path>2) then Exit;
  LiveIndex:=PInteger($749A0C)^;
  LiveBase:=PCardinal($0538D928+4*Cardinal(path-1))^;
  if LiveBase=0 then Exit;
  // Delphi dynamic array length includes the unused record at index 0.
  LiveCount:=PInteger(LiveBase-4)^;
  if (LiveCount<2) or (LiveCount>1000000) or (LiveIndex<1) or (LiveIndex>=LiveCount) then begin
    LiveCount:=0;Exit
  end;
  with Segment(LiveIndex)^ do begin
    ux:=X2-X;uy:=Y2-Y;
    if (PlanLength<0.001) or (Abs(Hypot(ux,uy)-PlanLength)>0.1) then begin LiveCount:=0;Exit end;
    LiveDistance:=((wx-OriginX-X)*ux+(wy-OriginY-Y)*uy)/PlanLength;
    if (Abs((wx-OriginX-X)*uy-(wy-OriginY-Y)*ux)>PlanLength*0.5)
      or (LiveDistance< -0.5) or (LiveDistance>PlanLength+0.5) then LiveCount:=0
    else begin
      // The visible train trails the simulation coordinate while moving.
      // Project that display origin along the track, not across the rails.
      LiveDistance:=LiveDistance+((RenderX-wx)*ux+(RenderY-wy)*uy)/PlanLength
    end
  end
end;

function PathPoint(offset:Double;out pt:TRailPoint;out ux,uy:Double):Boolean;
var idx,k:Integer;d,t:Double;seg:PZDSRailSegment;
begin
  Result:=False;
  if LiveCount=0 then Exit;
  idx:=LiveIndex;d:=LiveDistance+offset;
  for k:=0 to Min(2048,LiveCount) do begin
    if (idx<1) or (idx>=LiveCount) then Exit;
    seg:=Segment(idx);
    if seg.PlanLength<0.001 then Exit;
    if d>seg.PlanLength then begin
      d:=d-seg.PlanLength;idx:=seg.Next;Continue
    end;
    if d<0 then begin
      idx:=seg.Prev;
      if (idx<1) or (idx>=LiveCount) then Exit;
      d:=d+Segment(idx).PlanLength;Continue
    end;
    t:=d/seg.PlanLength;
    ux:=(seg.X2-seg.X)/seg.PlanLength;uy:=(seg.Y2-seg.Y)/seg.PlanLength;
    pt.X:=OriginX+seg.X+d*ux;pt.Y:=OriginY+seg.Y+d*uy;
    pt.Z:=seg.Z+t*(seg.Z2-seg.Z);
    Result:=True;Exit
  end
end;

procedure FitToRails(j,last,step:Integer;posM,span:Double);
var cs,sn,angle,centre,yaw,pitch,m,tx,ty,tz,chord:Double;
    x,y,z:array[0..1] of Double;
    b:Integer;
  procedure Sample(s:Double;out pt:TRailPoint);
  var d,u,v:Double;
  begin
    if not PathPoint(s-TrackM,pt,u,v) then with Pieces[PieceAt(s)] do begin
      d:=s-StartM;u:=DX/Len;v:=DY/Len;
      pt.X:=X+d*u;pt.Y:=Y+d*v;pt.Z:=Z0+Grade*d/1000
    end;
    MatchRailHead(pt,u,v);
    u:=pt.X-RenderX;v:=pt.Y-RenderY;
    pt.X:=cs*u+sn*v;pt.Y:=-sn*u+cs*v;
    pt.Z:=pt.Z-RenderZ+TreadRadius
  end;
begin
  if _addrLocoAngZ=0 then Exit;
  angle:=PDouble(_addrLocoAngZ)^*Pi/180;
  cs:=Cos(angle);sn:=-Sin(angle);
  centre:=TruckCentreOffset(j,last);
  with RailFit[j] do begin
    CheckMM:=0;
    for b:=0 to 1 do with Bogie[b] do begin
      m:=posM+step*(centre+(0.5-b)*span);
      Sample(m+step*1.075,Axle[0]);
      Sample(m-step*1.075,Axle[1]);
      tx:=Axle[0].X-Axle[1].X;ty:=Axle[0].Y-Axle[1].Y;tz:=Axle[0].Z-Axle[1].Z;
      chord:=Hypot(tx,ty);
      if (chord<2.0) or (chord>2.3) then Exit;
      Heading:=ArcTan2(tx,ty)*180/Pi;
      Slope:=-ArcTan2(tz,chord)*180/Pi;
      Origin.X:=(Axle[0].X+Axle[1].X)*0.5;
      Origin.Y:=(Axle[0].Y+Axle[1].Y)*0.5;
      Origin.Z:=(Axle[0].Z+Axle[1].Z)*0.5;
      x[b]:=Origin.X;y[b]:=Origin.Y;z[b]:=Origin.Z-RailHeadZ-TreadRadius;
      CheckMM:=Max(CheckMM,1000*Abs(Hypot(chord,tz)-2.15))
    end;
    chord:=Hypot(x[0]-x[1],y[0]-y[1]);
    if (Abs(chord-span)>0.25) or ((j=0) and (y[0]-y[1]<0.95*span)) then Exit;
    yaw:=ArcTan2(x[0]-x[1],y[0]-y[1]);
    pitch:=ArcTan2(z[0]-z[1],chord);
    Lateral:=(x[0]+x[1])*0.5-centre*Sin(yaw)*Cos(pitch);
    Along:=(y[0]+y[1])*0.5-centre*Cos(yaw)*Cos(pitch);
    Height:=(z[0]+z[1])*0.5-centre*Sin(pitch);
    Heading:=yaw*180/Pi;Slope:=-pitch*180/Pi;
    Valid:=True
  end
end;

procedure UpdateRouteGrade;
var i,j,last,step,b,q:Integer; base:Cardinal;
    wx,wy,dist,f,offset,lenCar,span,posM,side:Double;
begin
  FillChar(RailFit,SizeOf(RailFit),0);MeshAxles:=0;
  GradePicket:=KlubData.GetRoutePicket;
  if RouteReady and (ZDSVersion=55) and (PInteger($749A0C)^>0) then
    GradePicket:=PInteger($749A0C)^;
  if ProfileName='' then LoadTrainTrack;
  if (Length(Pieces)=0) or (GradePicket<0) or (_addrLocSecPtrSlot=0) then Exit;
  base:=PCardinal(_addrLocSecPtrSlot)^;
  if base=0 then Exit;
  wx:=PDouble(base+24)^;wy:=PDouble(base+32)^;
  // ZDS rebases world coordinates in kilometre increments as scenery loads.
  // The host segment index stays absolute. Recover the local origin first.
  i:=EnsureRange(GradePicket-1,0,High(Pieces));
  wx:=wx+1000*Round((Pieces[i].X-wx)/1000);
  wy:=wy+1000*Round((Pieces[i].Y-wy)/1000);
  TrackError:=1E20;
  for i:=Max(0,GradePicket-9) to Min(High(Pieces),GradePicket+7) do with Pieces[i] do begin
    f:=EnsureRange(((wx-X)*DX+(wy-Y)*DY)/Sqr(Len),0.0,1.0);
    dist:=Sqr(wx-X-f*DX)+Sqr(wy-Y-f*DY);
    if dist<TrackError then begin TrackError:=dist;TrackM:=StartM+f*Len end
  end;
  BindRailPath(base,wx,wy);
  if (LiveCount=0) and (TrackError>400) then begin
    FillChar(CarGrade,SizeOf(CarGrade),0);FillChar(CarCurve,SizeOf(CarCurve),0);FillChar(TruckYaw,SizeOf(TruckYaw),0);
    RouteGrade:=0;Exit
  end;
  // Sample track under each bogie and integrate curvature over the
  // half wheelbase. Direction is relative to the leading cab.
  last:=RA3Cars;
  if (last<1) or (last>64) then last:=2;
  RefreshRailLines(wx,wy,last);
  offset:=0;
  step:=1;
  if not GradeForward then step:=-1;
  if LiveCount>0 then step:=3-2*PInteger($749818)^;
  RouteGrade:=0;
  for j:=0 to last do begin
    lenCar:=23.03;
    span:=14.580225;
    if MotorIndex(j,last)<>0 then begin lenCar:=23.62; span:=15.00953 end;
    posM:=TrackM-step*(offset+lenCar*0.5-11.81);
    if TrainLast=last then posM:=posM+step*(CarState[j].Travel-CarState[0].Travel);
    CarGrade[j]:=0;CarCurve[j]:=0;
    for b:=0 to 1 do begin
      side:=(0.5-b)*span;
      i:=PieceAt(posM+step*side);
      CarCurve[j]:=CarCurve[j]+0.5*step*Pieces[i].Curve;
      CarGrade[j]:=CarGrade[j]+0.5*step*Pieces[i].Grade;
      TruckYaw[j,b]:=0;
      for q:=0 to 7 do begin
        i:=PieceAt(posM+step*side*(q+0.5)/8);
        TruckYaw[j,b]:=TruckYaw[j,b]+step*side*Pieces[i].Curve*180/(Pi*8)
      end
    end;
    if ((LiveCount>0) or (TrackError<0.25)) and ((j=0) or RailFit[0].Valid) then
      FitToRails(j,last,step,posM,span);
    RouteGrade:=RouteGrade+CarGrade[j]/(last+1);
    offset:=offset+lenCar
  end;
end;

