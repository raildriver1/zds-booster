program NetworkTest;
{$APPTYPE CONSOLE}
{$C+}
uses Math, RA3Air in '..\RA3Air.pas';
var i:Integer;
procedure Run(n:Integer);
var k:Integer;
begin
  for k:=1 to n do AdvanceAir(0.01,0,0,0,False,False)
end;
begin
  ResetAir;BrakeCarCount:=5;Network.Configured:=True;Network.Board:=True;
  Nodes[4].Running:=True;Nodes[2].Running:=True;
  for i:=0 to 4 do Nodes[i].Main:=6.4;
  Run(200);
  Assert(Nodes[4].Pump and not Nodes[0].Pump);
  Assert((Nodes[0].I110>0) and (Nodes[1].I110<0));
  Assert((Nodes[1].U24=0) and (Nodes[0].U24>20));
  AdvanceAir(3.0,1,1,0.5,True,False);
  Assert((Nodes[0].TC[0]=0) and (Nodes[0].TC[1]>Nodes[1].TC[0]));
  Run(1200);Air.Handle:=2;Run(100);
  Assert((Nodes[0].BP<Nodes[1].BP) and (Nodes[1].BP<Nodes[2].BP));
  Assert(Nodes[0].TC[0]>Nodes[4].TC[0]);
  Nodes[1].Split:=True;Run(100);
  Assert(Nodes[1].Control and not Nodes[2].Control);
  Assert((Nodes[2].BP<Nodes[4].BP) and not Nodes[4].Pump);
  Run(2000);
  Assert(Nodes[4].TC[1]>2.69);
  ResetAir;BrakeCarCount:=4;Network.Configured:=True;Network.Board:=True;
  Network.Request380:=True;Nodes[1].Running:=True;Run(250);
  Assert(Nodes[0].Backup380 and Nodes[0].PhaseOK and not Nodes[2].PhaseOK and not Nodes[3].PhaseOK);
  ResetAir;BrakeCarCount:=65;Air.Emergency:=True;Run(500);
  for i:=0 to 64 do Assert((Nodes[i].BP>=0) and (Nodes[i].Main>=0) and (Nodes[i].Reserve>=0));
  writeln('PASS compressor, buses, EPB, pipe propagation, split and bounds')
end.
