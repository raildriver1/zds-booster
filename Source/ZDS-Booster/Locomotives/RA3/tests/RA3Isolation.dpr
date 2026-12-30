program RA3Isolation;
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
var reference:Double;
function Trial(delta:Double):Double;
var i:Integer;
begin
 ResetAir; Integrating:=False;host:=10;RailV:=10;
 FillChar(DriveKN,SizeOf(DriveKN),0);
 FillChar(CarGrade,SizeOf(CarGrade),0);
 for i:=1 to 100 do begin
  if i=50 then host:=host+delta;
  ApplyRailForce(0.01)
 end;
 Result:=host
end;
procedure step(pss,rb:Boolean;speed:Double;ticks:integer);
var i:integer;
begin
 for i:=1 to ticks do BlockSupervision(True,True,pss,rb,60,speed,0.01)
end;
begin
 reference:=Trial(0);
 Assert(Abs(reference-Trial(0.76))<1e-8);
 Assert(Abs(reference-Trial(-14.0))<1e-8);
 Assert(Abs(reference-Trial(120.0))<1e-8);
 writeln('PASS native speed changes ignored: ',reference:0:6);
 ResetAir;
 step(False,False,30,1);step(True,False,30,100);Assert(Network.VigilancePending);
 step(True,True,30,1);step(True,False,30,800);Assert(not Network.EPKLatched);
 step(False,True,30,10);step(True,True,30,610);Assert(Network.EPKLatched);
 UpdateEPK(True,False,True,5);Assert(Network.EPKLatched);
 UpdateEPK(True,False,True,0);Assert(not Network.EPKLatched);
 ResetAir;step(False,False,61,250);Assert(not Network.EPKLatched);
 step(False,True,61,60);Assert(Network.EPKLatched);
 ResetAir;step(False,False,65,125);step(False,False,50,5);step(False,False,65,225);
 Assert(not Network.EPKLatched);
 UpdateEPK(True,False,True,0);UpdateEPK(False,False,True,10);
 Assert(Network.EPKLatched);
 writeln('PASS vigilance, held RB, overspeed, reset, valve off')
end.
