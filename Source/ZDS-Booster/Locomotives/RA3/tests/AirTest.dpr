program AirTest;
{$APPTYPE CONSOLE}
{$C+}
uses Math, RA3Air in '..\RA3Air.pas';
var i,n:integer; v:double;
begin
 for n:=10 to 150 do begin
  ResetAir;BrakeCarCount:=3;
  Air.Handle:=2;
  for i:=1 to n*2 do AdvanceAir(1/n,0,0,0,False,False);
  assert(abs(Air.Equalizer-4.34)<0.001);
  assert((Air.Tail>Air.Pipe) and (CylinderMin<CylinderMax));
  assert((BrakeForce(-10,0)>0) and (BrakeForce(10,0)<0) and (BrakeForce(0,0)=0));
  Air.Handle:=1;v:=Air.Equalizer;
  for i:=1 to n*5 do AdvanceAir(1/n,0,0,0,False,False);
  assert((Air.Equalizer=v) and (Abs(Air.Pipe-v)<0.01));
  Air.Handle:=2;
  for i:=1 to n*13 do AdvanceAir(1/n,0,0,0,False,False);
  assert((Air.Pipe<0.01) and (abs(Air.MotorFrontTC*0.0980665-0.38)<0.01) and (abs(Air.FrontTC*0.0980665-0.38)<0.01));
  Air.Handle:=0;
  for i:=1 to n*6 do AdvanceAir(1/n,0,0,0,False,False);
  assert((CylinderMax<=0.4) and (Air.Tail>=5.0));
  for i:=1 to n*3 do AdvanceAir(1/n,0.5,0.5,0.5,False,False);
  assert(abs(CylinderMax*0.0980665-0.19)<0.004);
  for i:=1 to n*3 do AdvanceAir(1/n,1,1,1,False,False);
  // RD-304 inlet 0.006 m3/s. At 3 s the relay is still charging.
  assert((CylinderMin>3.20) and (CylinderMax<3.28));
  for i:=1 to n*15 do AdvanceAir(1/n,1,1,1,False,False);
  assert((CylinderMin*0.0980665>0.376) and (CylinderMax<=FullCylinderPressure));
  Nodes[0].SlideRatio[0]:=0.25;
  AdvanceAir(0.25,1,1,1,False,False);
  assert((Air.MotorFrontTC<2.8) and (Air.FrontTC*0.0980665>0.376));
  Nodes[0].SlideRatio[0]:=0;
  for i:=1 to n*4 do AdvanceAir(1/n,0,0,0,False,False);
  assert((CylinderMax<ContactPressure) and (CylinderKN(40,CylinderMax)=0));
  for i:=1 to n*8 do AdvanceAir(1/n,0,0,0,False,False);
  assert(CylinderMax<0.01);
  Air.Emergency:=True;
  for i:=1 to n*3 do AdvanceAir(1/n,0,0,0,False,False);
  assert((CylinderMin>2.59) and (CylinderMax<2.66) and (Air.Tail<0.01));
  for i:=1 to n*16 do AdvanceAir(1/n,0,0,0,False,False);
  assert((CylinderMin*0.0980665>0.378) and (CylinderMax<=FullCylinderPressure));
  Air.Parked:=True;AdvanceAir(2,0,0,0,False,False);
  assert(Abs(ParkingEffort(1)-(1-Exp(-0.006*2/0.02)))<1E-5);
  AdvanceAir(15,0,0,0,False,False);assert(ParkingEffort(1)>0.99);
  Air.Parked:=False;AdvanceAir(12,0,0,0,False,False);assert(not ParkingApplied);
  UpdateEPK(True,False,True,10);UpdateEPK(False,False,True,10);assert(Network.EPKLatched);
  UpdateEPK(True,False,True,10);assert(Network.EPKLatched);
  UpdateEPK(True,True,True,0);assert(Network.EPKLatched);
  UpdateEPK(True,False,True,0);assert(not Network.EPKLatched)
 end;
 writeln('PASS 10..150 Hz');
end.