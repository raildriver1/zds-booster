program TrainTest;
{$APPTYPE CONSOLE}
{$C+}
uses Math, RA3Air in '..\RA3Air.pas';
{$I ..\RA3TrainTypes.inc}
    RA3Cars:Integer=2;
    RailV,ProfileTravel,host:Double;
    Integrating:Boolean;
    IndependentDMU:Boolean=True;
const GRAVITY=9.81;
function LineSpeed:PDouble;
begin Result:=@host end;
{$DEFINE TRAIN_TEST}
{$I ..\RA3Train.inc}
var i:Integer; x:Double;
begin
  Assert(SA3Force(-0.005,2)=0);
  Assert(Abs(SA3Force(0.000025,0)-5)<0.00001);
  Assert(Abs(SA3Force(-0.012,0)+SA3Force(0.001,0))<0.00001);
  Assert(SA3Force(0.001,0.1)>SA3Force(0.001,-0.1));
  ResetAir;
  DriveKN[1]:=50;
  for i:=1 to 200 do ApplyRailForce(0.01);
  Assert((CarState[0].Joint>CarState[1].Joint) and (CarState[1].Joint>0));
  Assert(CarState[0].Travel>CarState[2].Travel);
  DriveKN[1]:=0;Air.Emergency:=True;
  for i:=1 to 500 do begin AdvanceAir(0.01,0,0,0,False,False);ApplyRailForce(0.01) end;
  for i:=0 to 2 do Assert(Abs(CarState[i].V)<0.001);
  ResetAir; Integrating:=False;
  CarGrade[2]:=-12;
  x:=0;
  for i:=1 to 400 do begin
    ApplyRailForce(0.01);
    x:=x+CarState[1].Joint*0.01
  end;
  // With slack, instantaneous force can be zero. Check transmitted impulse.
  Assert((CarState[0].V>0) and (x<0));
  x:=CarState[0].Travel;
  for i:=1 to 400 do ApplyRailForce(0.01);
  Assert(CarState[0].Travel>x);
  FillChar(CarGrade,SizeOf(CarGrade),0);ResetAir;
  host:=0;RailV:=0;ResetTrain(2,0);
  CarState[0].Axle[0].Grip:=0.08;
  DriveKN[1]:=40;
  for i:=1 to 12 do ApplyRailForce(0.01);
  Assert(CarState[0].Axle[0].Slip>1);
  Assert(Abs(CarState[0].Axle[1].Slip)<0.01);
  Assert(CarState[0].Axle[0].Angle<>CarState[0].Axle[1].Angle);
  Assert(FirstBreak<0);
  ResetTrain(2,0);host:=0;RailV:=0;
  CarState[0].Travel:=0.14;
  ApplyRailForce(0.001);
  Assert(CarState[0].Broken and Air.Emergency and (FirstBreak=0));
  Assert(CarState[0].Joint=0);
  CarState[0].Travel:=-0.012;
  ApplyRailForce(0.001);
  Assert(CarState[0].Broken and (CarState[0].Joint<0));
  DriveKN[1]:=0;ResetAir;ResetTrain(2,16);
  host:=16;RailV:=16;CarCurve[0]:=0.001;
  for i:=1 to 200 do ApplyRailForce(0.01);
  Assert((CarState[0].Roll.X>0.001) and (CarState[1].Roll.X<0.001));
  CarCurve[0]:=0;
  for i:=1 to 200 do ApplyRailForce(0.01);
  Assert(Abs(CarState[0].Roll.X)<0.0015);
  ResetAir;host:=0;RailV:=0;ResetTrain(2,0);
  Air.FrontTC:=1.5;Air.RearTC:=1.5;Air.MiddleTC:=1.5;
  Air.MotorFrontTC:=1.5;Air.MotorRearTC:=1.5;
  for i:=0 to 2 do CarGrade[i]:=-6.41;
  for i:=1 to 1000 do ApplyRailForce(0.01);
  for i:=0 to 2 do Assert(CarState[i].Travel=0);
  ResetAir;
  for i:=1 to 100 do ApplyRailForce(0.01);
  Assert(CarState[0].V>0);
  writeln('PASS static holding and release on 6.41 permille');
  ResetAir;Air.Active:=True;Air.Parked:=True;BrakeCarCount:=3;
  Integrating:=False;host:=0.002;
  for i:=0 to 2 do begin CarGrade[i]:=-9;Nodes[i].ParkPipe:=0 end;
  for i:=1 to 200 do ApplyRailForce(0.01);
  Assert((Abs(host)<0.00001) and (RailReport.Mass>140) and (RailReport.Mass<145));
  Assert((RailReport.Profile>12) and (RailReport.Braking>9) and (Abs(RailReport.Resultant)<0.001));
  Air.Parked:=False;
  for i:=0 to 2 do Nodes[i].ParkPipe:=FullParkPressure;
  for i:=1 to 1000 do ApplyRailForce(0.01);
  Assert((host>0.5) and (RailReport.Acceleration>0));
  Air.WagonBrakeFault:=True;
  for i:=1 to 1200 do begin AdvanceAir(0.01,0,0,0,False,False);ApplyRailForce(0.01) end;
  Assert((Nodes[0].TC[0]<0.1) and (Nodes[1].TC[0]>2) and (Nodes[2].TC[0]>2));
  Assert(Abs(host)<0.01);
  Air.WagonBrakeFault:=False;
  for i:=1 to 2000 do begin AdvanceAir(0.01,0,0,0,False,False);ApplyRailForce(0.01) end;
  Assert((Nodes[1].TC[0]<0.1) and (Nodes[2].TC[0]<0.1) and (host>0.1));
  Integrating:=False;host:=12;ApplyRailForce(0.001);
  Assert(Abs(host-12)<0.01);
  x:=CarState[0].Travel;
  RequestRA3Speed(100);ApplyRailForce(0.001);
  Assert((CarState[0].Travel>x) and (Abs(host*3.6-100)<0.1));
  for i:=0 to TrainLast do Assert(Abs(CarState[i].Axle[3].Rim-host)<0.1);
  Assert(not SpeedPending);
  RequestRA3Speed(-30);ApplyRailForce(0.001);Assert(Abs(host*3.6+30)<0.1);
  RequestRA3Speed(0);ApplyRailForce(0.001);Assert(Abs(host)<0.01);
  ResetAir;Air.Active:=True;BrakeCarCount:=3;RA3Cars:=2;
  for i:=0 to 2 do begin CarGrade[i]:=-8;CarCurve[i]:=0 end;
  FillChar(DriveKN,SizeOf(DriveKN),0);
  Integrating:=False;host:=60/3.6;
  for i:=1 to 1500 do begin
    ApplyRailForce(0.01);
    if i=100 then x:=RailV
  end;
  Assert(Abs(RailReport.Mass-140.4)<0.00001);
  Assert(Abs((RailV-x)/14-0.04381)<0.0001);
  for i:=0 to 2 do CarCurve[i]:=-1/500;
  Integrating:=False;host:=60/3.6;
  for i:=1 to 1500 do begin
    ApplyRailForce(0.01);
    if i=100 then x:=RailV
  end;
  Assert(Abs((RailV-x)/14-0.03079)<0.0001);
  Assert((RailReport.Braking=0) and (RailReport.Traction=0));
  writeln('PASS mass 140.4 t, coast -8 permille, straight and R500');
  writeln('PASS speed 100/-30/0, preserve travel, synchronize axles');
  writeln('PASS parked start, HUD, instructor 30, release, running start');
  writeln('PASS SA3, independent traction, braking, rear-only descent, axle slip, rupture, roll')
end.