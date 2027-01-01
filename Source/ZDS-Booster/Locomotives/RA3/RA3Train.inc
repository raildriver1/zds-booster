// Relative travel in metres, speed in m/s, forces in kN, masses in tonnes.
// RRS JointCouplingSA3::calc_force and cfg/devices/joint-SA3-SA3.xml.
function SA3Force(ds,dv:Double):Double;
var x,x0,xc,r:Double;
begin
  x:=ds-EnsureRange(ds,-0.011,0.0);
  if x=0 then begin Result:=0; Exit end;
  x0:=EnsureRange(x,-0.000025,0.000025);
  x:=x-x0;
  xc:=EnsureRange(x,-0.18,0.18);
  x:=x-xc;
  r:=Tanh(100*dv);
  Result:=200000*(x0+x)+20000*xc+r*(12000*Abs(xc)+100000*Abs(x))
end;

procedure ResetTrain(last:Integer; speed:Double);
var j,i:Integer;
begin
  TrainLast:=last;FirstBreak:=-1;
  ResetBlockMotion(speed);
  FillChar(CarState,SizeOf(CarState),0);
  for j:=0 to last do with CarState[j] do begin
    V:=speed;
    for i:=0 to 3 do begin Axle[i].Rim:=speed;Axle[i].Grip:=1 end;
    if MotorIndex(j,last)>0 then Mass:=50.5 else Mass:=39.4;
    Inertia:=Mass+0.4/Sqr(0.43)
  end
end;

// Console commands are in km/h. Preserve chainage, joint compression,
// wheel phases, pneumatic state and normal traction/safety control.
var SpeedPending:Boolean;
    ConsoleKPH:Integer;
procedure RequestRA3Speed(kph:Integer);
begin
  ConsoleKPH:=kph;
  SpeedPending:=True
end;
procedure SetTrainVelocity(last:Integer;speed:Double);
var j,i:Integer;
begin
  RailV:=speed;
  ResetBlockMotion(speed);
  for j:=0 to last do with CarState[j] do begin
    V:=speed;Accel:=0;
    for i:=0 to 3 do with Axle[i] do begin
      Rim:=speed;Slip:=0;Contact:=0
    end
  end
end;

{$I RA3Dynamics.inc}
// Each powered axle takes its drive from its own power pack.
procedure ApplyRailForce(dt:Double);
var p:PDouble; j,s,n,last:Integer;
    h,f:Double;
begin
  p:=LineSpeed;
  if (p=nil) or (dt<=0) then Exit;
  // Accept the initial route speed once. Never reseed axle or joint state
  // from the native integrator during the trip.
  if not Integrating and not (Abs(p^)<80) then Exit;
  last:=RA3Cars;
  if (last<1) or (last>64) then last:=2;
  if not Integrating or (TrainLast<>last) then begin
    if not Integrating then begin
      if Air.Active and Air.Parked then RailV:=0 else RailV:=p^
    end;
    ResetTrain(last,RailV);
    Integrating:=True
  end;
  if SpeedPending then begin
    SpeedPending:=False;
    SetTrainVelocity(last,ConsoleKPH/3.6)
  end;
  PeakSlip:=0;
  n:=Max(1,Ceil(dt/0.001));
  h:=dt/n;
  for s:=1 to n do begin
    FillChar(RailReport,SizeOf(RailReport),0);
    for j:=0 to last do with CarState[j] do begin
      RailReport.Mass:=RailReport.Mass+Mass;
      Force:=-Mass*GRAVITY*CarGrade[j]/1000;
      RailReport.Profile:=RailReport.Profile+Force;


    end;
    for j:=0 to last-1 do begin
      f:=SA3Force(CarState[j].Travel-CarState[j+1].Travel,
                  CarState[j].V-CarState[j+1].V);
      // A ruptured joint can transmit compression on recontact only.
      if (f>JointLimitKN) and not CarState[j].Broken then begin
        CarState[j].Broken:=True;
        if FirstBreak<0 then FirstBreak:=j;
        Air.Emergency:=True
      end;
      if CarState[j].Broken then f:=Min(f,0.0);
      CarState[j].Joint:=f;
      if Abs(f)>Abs(RailReport.Tension) then RailReport.Tension:=f;
      CarState[j].Force:=CarState[j].Force-f;
      CarState[j+1].Force:=CarState[j+1].Force+f
    end;
    NetContact:=0;
    for j:=0 to last do begin
      AdvanceVehicle(j,h);
      RailReport.Resultant:=RailReport.Resultant+CarState[j].Mass*CarState[j].Accel
    end;
    RailReport.Acceleration:=RailReport.Resultant/Max(1.0,RailReport.Mass);
    // At rest rolling resistance balances any contact/profile remainder.
    if (Abs(RailReport.Acceleration)<0.0001) and (Abs(CarState[0].V)<0.001) then begin
      RailReport.Rolling:=RailReport.Profile+NetContact;
      RailReport.Resultant:=0
    end;
  end;
  RailV:=CarState[0].V;
  SampleBlockMotion(RailV,dt);
  ProfileTravel:=CarState[0].Travel;
  p^:=RailV;
  {$IFNDEF TRAIN_TEST}
  PDouble(PCardinal($0074B504)^)^:=Abs(RailV);
  {$ENDIF}
end;

