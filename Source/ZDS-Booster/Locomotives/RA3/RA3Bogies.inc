type
  TRailPoint=record X,Y,Z:Double end;
  TTruckOnRail=record
    Origin:TRailPoint;
    Heading,Slope:Double;
    Axle:array[0..1] of TRailPoint;
  end;
var
  TruckFrame:array[0..1,0..1] of Integer;
  TruckYaw:array[0..64,0..1] of Double;

  RailFit:array[0..64] of record
    Valid:Boolean;
    Bogie:array[0..1] of TTruckOnRail;
    CheckMM,Lateral,Along,Height,Heading,Slope:Double
  end;
procedure LoadTruckFrames(kind:Integer;const root:string);
var i:Integer; path:string;
begin
  for i:=0 to 1 do begin
    path:=root+'6_'+IntToStr(20+i)+'.dmd';
    TruckFrame[kind,i]:=0;
    if FileExists(path) then TruckFrame[kind,i]:=LoadModel(path,0,False)
  end;
  NewCabLog(Format('RA3 bogies kind=%d frames=%d/%d',[kind,TruckFrame[kind,0],TruckFrame[kind,1]]))
end;
function SplitFrame(kind:Integer):Boolean;
begin Result:=(TruckFrame[kind,0]<>0) and (TruckFrame[kind,1]<>0) end;
// RRS tread radius at the rail head is 435 mm (the flange is larger).
const AxleZ=0.710448; RailHeadZ=0.31145; TreadRadius=0.435;
// The parent uses the smoothed locomotive heading. Return to that level
// coordinate system before positioning a bogie, including the reversed car.
procedure TruckOrigin(b,axle:Integer);
var point:TRailPoint;
begin
  with RailFit[RenderCar] do begin
    if tailPass then RotateZ(-180);
    if RenderCar=0 then RotateX(-RA3ParentPitch)
    else begin
      RotateX(-Slope);RotateZ(-Heading);
      glTranslatef(-Lateral,-Along,-Height)
    end;
    if axle<0 then point:=Bogie[b].Origin
    else point:=Bogie[b].Axle[axle xor Ord(tailPass)];
    glTranslatef(point.X,point.Y,point.Z);
    RotateZ(Bogie[b].Heading);RotateX(Bogie[b].Slope);
    if tailPass then RotateZ(180)
  end
end;

procedure PivotTruck(kind,i:Integer);
var y:Double;b:Integer;
begin
  if kind=0 then y:=7.28529-15.00953*i else y:=7.32857-14.580225*i;
  b:=i xor Ord((kind=0) and tailPass);
  if RailFit[RenderCar].Valid then TruckOrigin(b,-1)
  else begin
    glTranslatef(0,y,RailHeadZ+TreadRadius);
    if SplitFrame(kind) then RotateZ(TruckYaw[RenderCar,b])
  end;
  glTranslatef(0,-y,-AxleZ)
end;


procedure PositionAxle(kind,i:Integer;x,y,z:Single);
begin
  if RailFit[RenderCar].Valid then
    TruckOrigin((i div 2) xor Ord(tailPass),i mod 2)
  else begin
    PivotTruck(kind,i div 2);
    glTranslatef(x,y,z)
  end;
end;
{$I RA3Motion.inc}
procedure DrawTruckFrames(kind,tex:Integer);
var i:Integer;
begin
  for i:=0 to 1 do begin
    glPushMatrix;
    PivotTruck(kind,i);
    if RenderCar<=TrainLast then glTranslatef(0,0,CarState[RenderCar].Primary[i xor Ord(tailPass)].X);
    if tex<>0 then SetTexture(tex);
    DrawMotion(20+kind*2+i,TruckFrame[kind,i]);
    glPopMatrix
  end
end;
function CarRotation(i:Integer):Single;
begin
  Result:=WheelRotation;
  if (RenderCar<=TrainLast) and IndependentDMU then begin
    if tailPass then i:=3-i;
    // RotateX uses the negative X axis. Positive line speed is local +Y.
    Result:=360*CarState[RenderCar].Axle[i].Angle;
    if tailPass then Result:=-Result
  end
end;
procedure BodyPose;
var dir:Double;id:Integer;
begin
  if not IndependentDMU or (RenderCar>TrainLast) then Exit;
  dir:=1;
  if tailPass then dir:=-1;
  id:=MotorIndex(RenderCar,TrainLast);
  if id>0 then glTranslatef(0,0,0.00042*Sin(DieselPhase[id])*Min(1.0,PackRPM(id)/800));
  with CarState[RenderCar] do begin
    glTranslatef(dir*Sway.X,0,Heave.X+1.6);
    glRotatef(dir*Roll.X*180/Pi,0,1,0);
    glRotatef(dir*Pitch.X*180/Pi,1,0,0);
    glTranslatef(0,0,-1.6)
  end
end;