program InstrumentTest;
{$APPTYPE CONSOLE}
{$C+}
uses Math, RA3Air in '..\RA3Air.pas';
var n,i:Integer;
procedure CheckLimit(code,track,upcoming,stock,d,ds,expected:Integer);
begin
  UpdateBlockLimits(True,code,track,upcoming,stock,d,ds);
  Assert(CabMeters.Valid and (CabMeters.Limit=expected))
end;
begin
  ResetAir;
  for n:=10 to 150 do begin
    ResetBlockMotion(0);
    for i:=1 to n do SampleBlockMotion(0.7*i/n,1/n);
    Assert(Abs(CabMeters.Acceleration-0.7)<1E-5);
    ResetBlockMotion(-20);
    for i:=1 to n do SampleBlockMotion(-20+0.6*i/n,1/n);
    Assert(Abs(CabMeters.Acceleration+0.6)<1E-5);
    SampleBlockMotion(0,0.01);Assert(CabMeters.Acceleration=0)
  end;
  // Quadratic speed law, derivative 0.4 m/s2 at t=0.2.
  ResetBlockMotion(0);SampleBlockMotion(0.01,0.1);SampleBlockMotion(0.04,0.1);
  Assert(Abs(CabMeters.Acceleration-0.4)<1E-6);
  BrakeCarCount:=3;Air.Active:=True;
  Assert(BrakesReleased(True) and BrakesReleased(False));
  Nodes[0].TC[0]:=1;Nodes[0].TC[1]:=2;
  Nodes[2].TC[0]:=3;Nodes[2].TC[1]:=0;
  Assert((CabBogieTC(0)=1) and (CabBogieTC(1)=2));
  Assert(not BrakesReleased(False) and BrakesReleased(True));
  Network.CabIndex:=2;
  Assert((CabBogieTC(0)=0) and (CabBogieTC(1)=3));
  Assert(not BrakesReleased(True));
  Nodes[2].TC[0]:=0;Nodes[0].TC[1]:=0;
  Assert(BrakesReleased(False));
  Nodes[1].TC[1]:=0.41;Assert(not BrakesReleased(False));
  Nodes[1].TC[1]:=0.40;Assert(BrakesReleased(False));
  ResetAir;
  ResetBlockMotion(20);
  CheckLimit(5,200,200,160,50,1000,121);
  CheckLimit(5,70,100,160,500,700,73);
  CheckLimit(5,97,92,160,8000,900,100);
  Assert(CabMeters.Target=95);
  CheckLimit(5,117,97,160,5000,1000,120);
  CheckLimit(5,40,60,160,500,700,43);
  CheckLimit(5,100,60,160,100,700,76);
  CheckLimit(5,100,60,160,0,700,63);
  CheckLimit(4,120,0,160,-1,50,68);
  CheckLimit(3,120,0,160,-1,25,21);
  CheckLimit(3,120,0,160,-1,0,0);
  CheckLimit(5,0,0,45,-1,300,45);
  CheckLimit(5,0,0,160,-1,300,121);
  CheckLimit(1,120,0,160,-1,300,77);
  SampleBlockMotion(20,2.6);
  CheckLimit(1,120,0,160,-1,300,76);
  CheckLimit(2,120,0,160,-1,300,0);
  UpdateBlockLimits(False,4,70,40,160,500,0);Assert(CabMeters.Limit=120);
  WriteLn('PASS cab acceleration 10..150 Hz, speed step, route and signal limits')
end.
