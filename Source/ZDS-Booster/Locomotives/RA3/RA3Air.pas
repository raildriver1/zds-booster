unit RA3Air;
interface
// BTO-092 pressure reducer (both head and trailer). The air network
// uses kgf/cm2. The brake force curve reaches Kmax at 0.40 MPa.
const FullCylinderPressure = 0.38 / 0.0980665;
      FullParkPressure = 0.40 / 0.0980665;
      ContactPressure = 0.04 / 0.0980665;
function AxleBrakeKN(speed,tc,parkRatio:Double):Double;
function CabBogieTC(b:Integer):Double;
function BrakesReleased(tailOnly:Boolean):Boolean;
function CylinderKN(speed,tc:Double):Double;
type
  TAirCircuit = record
    Active, Pump, Powered, Emergency, Parked, WagonBrakeFault: Boolean;
    Handle: Integer;
    Main, Equalizer, Pipe, Tail, FrontTC, RearTC, MiddleTC, MotorFrontTC, MotorRearTC: Double; // kgf/cm2
  end;
  TCarNetwork=record
    Main,Reserve,BP,Volume,GenV,PumpV,Soc24,Soc110,U24,U110,I24,I110:Double;
    TC,SlideRatio,DumpTime:array[0..1] of Double;
    PilotBP,PilotEP:Double;
    ParkPipe,MotorDemand:Double;
    BlendActive,ReleaseMotor,ObstructL,ObstructR:Boolean;
    PhaseTime,SupplyV,PhaseA,PhaseB,PhaseC,DriveKW,LoadW:Double;
    SalonDemand,CabDemand,GenVA,GenAmps,LoadVar:Double;
    EPKTrip:Boolean;
    Fail110,Fail24,FailGen,Backup110,Backup380,LinkLost,SpareFault,OnSpare:Boolean;
    FailTime,LoadFactor:Double;
    Donor:Integer;
    ExportA,ImportA:Double;
    SocketAmps:Double;
    PreheaterPump:Boolean;
    Battery110,Battery24,StarterRelay,Priming,FuelPump,PhaseOK,Converter24,BatteryFan,GeneratorRelay:Boolean;
    ExternalPlug,Feed380,Feed110,OilTrip,OilLow,CoolantLow,HotTrip,MTUTrip,LinkFault,PhaseFault:Boolean;
    Split,Connected,Control,Running,Cranking,Converter,Pump:Boolean
  end;
var CabMeters:record
      PreviousSpeed,SampleSpeed,LastSpeed,Elapsed,Acceleration,LostDistance:Double;
      LastAspect,LostCap,Limit,Target:Integer;
      HavePrevious,LostCode,Valid:Boolean
    end;
    Nodes:array[0..64] of TCarNetwork;
    Network:record
      EPBOff:Boolean;
      CabAux110,CabAux24:Double; // auxiliary currents, estimated in A
      VigilanceTime, OverspeedTime: Double;
      BlockPower,BlockArmed,BlockPSS,BlockRB:Boolean;BlockLimit:Integer;
      VigilancePending, OverspeedWarn, LastPSS, LastRB, Watching, EPKWasOn,EPKLatched:Boolean;CabIndex:Integer;Direct,Request110,Request380,Bypass:Boolean;Configured,Board,Gen,HighBus,LowBus,Controls,Fuel,Starter,Purge,CabHVAC,SalonHVAC,Lighting:Boolean end;
    Air: TAirCircuit;
    BrakeCarCount:Integer=3;
function MaxBrakeKN(speed:Double):Double;
function MotorCount(cars:Integer):Integer;
function MotorIndex(car,last:Integer):Integer;
function MotorCar(id,last:Integer):Integer;
function MotorBogie(id:Integer):Integer;
function CarCentreOffset(car,last:Integer):Double;
function CarHalfLength(car,last:Integer):Double;
function TruckCentreOffset(car,last:Integer):Double;
function ParkingEffort(car:Integer):Double;
function ParkingApplied:Boolean;
procedure BlockSupervision(powered,armed,pss,rb:Boolean;limit,speed,dt:Double);
procedure UpdateEPK(selected,trip,neutral:Boolean;speed:Double);
procedure ResetAir;
procedure AdvanceAir(dt, front, rear, middle: Double; releaseFront, releaseRear:Boolean);
function CylinderMax: Double;
function CylinderMin: Double;
function BrakeForce(speed, drive: Double): Double;
procedure ResetBlockMotion(v:Double);
procedure SampleBlockMotion(v,dt:Double);
procedure UpdateBlockLimits(armed:Boolean;aspect,track,next,native:Integer;
                           toChange,toSignal:Double);
implementation
uses Math;
{$I RA3Instruments.inc}
// Heads 1 and 2 are the outer cabs. 4=2+2, 5=3+2, 6=3+3.
function MotorCount(cars:Integer):Integer;
begin if cars in [4..6] then Result:=4 else Result:=2 end;
function MotorCar(id,last:Integer):Integer;
begin
 case id of
  1:Result:=0;
  2:Result:=last;
  3:Result:=1+Ord(last>=4);
  4:Result:=2+Ord(last>=4);
  else Result:=-1
 end
end;
function MotorIndex(car,last:Integer):Integer;
begin
 Result:=0;
 if car=0 then Result:=1 else if car=last then Result:=2
 else if last in [3..5] then begin
   if car=MotorCar(3,last) then Result:=3 else if car=MotorCar(4,last) then Result:=4
 end
end;
function CarHalfLength(car,last:Integer):Double;
begin if MotorIndex(car,last)>0 then Result:=11.81 else Result:=11.515 end;
function CarCentreOffset(car,last:Integer):Double;
var id,k:Integer;
begin
  Result:=23.03*car;
  for id:=1 to MotorCount(last+1) do begin
    k:=MotorCar(id,last);
    if k<car then Result:=Result+0.59 else if k=car then Result:=Result+0.295
  end;
  Result:=Result-0.295
end;
function TruckCentreOffset(car,last:Integer):Double;
begin
  case MotorIndex(car,last) of
    1,4:Result:=-0.219475;
    2,3:Result:=0.219475;
    else Result:=0.0384575
  end
end;
function MotorBogie(id:Integer):Integer;
begin Result:=Ord(id in [2,3]) end;
function ParkingEffort(car:Integer):Double;
begin
 Result:=EnsureRange(1-Nodes[car].ParkPipe/FullParkPressure,0.0,1.0);
 if not Air.Active and Air.Parked then Result:=1
end;
function ParkingApplied:Boolean;
var j:Integer;
begin
 Result:=Air.Parked;
 if Air.Active then for j:=0 to BrakeCarCount-1 do
   if ParkingEffort(j)>0.001 then begin Result:=True;Exit end
end;
// Simulator response times. A held button cannot acknowledge a new request.
// Overspeed is independent of vigilance acknowledgement.
procedure BlockSupervision(powered,armed,pss,rb:Boolean;limit,speed,dt:Double);
const ResponseTime=6.0; OverTime=3.0;
var active:Boolean;
begin
 with Network do begin
  speed:=Abs(speed);
  active:=powered and armed and not EPKLatched;
  if not active then begin
    VigilancePending:=False; OverspeedWarn:=False;
    VigilanceTime:=0; OverspeedTime:=0
  end else begin
    if pss and (not Watching or not LastPSS) then VigilancePending:=True;
    if rb and not LastRB and VigilancePending and (VigilanceTime>0) then VigilancePending:=False;
    if VigilancePending then VigilanceTime:=VigilanceTime+dt else VigilanceTime:=0;
    OverspeedWarn:=((limit>0) or (CabMeters.Valid and (CabMeters.LastAspect in [2,3]))) and (limit<=300) and (speed>limit+0.5);
    if OverspeedWarn then OverspeedTime:=OverspeedTime+dt else OverspeedTime:=0;
    if ((speed>0.05) and (VigilanceTime>=ResponseTime)) or (OverspeedTime>=OverTime) then EPKLatched:=True
  end;
  Watching:=active;LastPSS:=pss; LastRB:=rb
 end
end;
procedure UpdateEPK(selected,trip,neutral:Boolean;speed:Double);
begin
  if trip or (Network.EPKWasOn and not selected and (Abs(speed)>0.05)) then Network.EPKLatched:=True
  else if selected and neutral and (Abs(speed)<=0.05) then Network.EPKLatched:=False;
  Network.EPKWasOn:=selected
end;
function PartnerCar(car,last:Integer):Integer;
begin
 Result:=last-car;
 if last in [3..5] then case MotorIndex(car,last) of
   1:Result:=MotorCar(3,last);
   2:Result:=MotorCar(4,last);
   3:Result:=0;
   4:Result:=last
 end
end;
procedure ResetAir;
var j:Integer;
begin
  FillChar(CabMeters,SizeOf(CabMeters),0);
  FillChar(Air,SizeOf(Air),0);
  FillChar(Network,SizeOf(Network),0);
  Network.Gen:=True;Network.HighBus:=True;Network.LowBus:=True;Network.Controls:=True;
  FillChar(Nodes,SizeOf(Nodes),0);for j:=0 to High(Nodes) do Nodes[j].LoadFactor:=1;
  for j:=0 to High(Nodes) do with Nodes[j] do begin
    Main:=8.0;Reserve:=8.0;BP:=5.1;ParkPipe:=FullParkPressure;Soc110:=1;Soc24:=1
  end;
  Air.Main:=8.0;
  Air.Equalizer:=5.1;
  Air.Pipe:=5.1;
  Air.Tail:=5.1;
end;

function Approach(x,target,rate: Double): Double;
begin
  Result:=x+EnsureRange(target-x,-rate,rate);
end;

function CylinderMax: Double;
var j:Integer;
begin
  Result:=Max(Max(Air.FrontTC,Air.RearTC),Max(Air.MotorFrontTC,Air.MotorRearTC));
  if BrakeCarCount>2 then Result:=Max(Result,Air.MiddleTC);
  if Air.Active then for j:=1 to BrakeCarCount-2 do Result:=Max(Result,Max(Nodes[j].TC[0],Nodes[j].TC[1]))
end;
function CylinderMin: Double;
var j:Integer;
begin
  Result:=Min(Min(Air.FrontTC,Air.RearTC),Min(Air.MotorFrontTC,Air.MotorRearTC));
  if BrakeCarCount>2 then Result:=Min(Result,Air.MiddleTC);
  if Air.Active then for j:=1 to BrakeCarCount-2 do Result:=Min(Result,Min(Nodes[j].TC[0],Nodes[j].TC[1]))
end;

procedure Battery(var soc,u,current:Double; connected:Boolean;
  charge,capacity,emax,r,load,starter,h:Double);
var emf,limit:Double;
begin
  emf:=emax*(0.875+0.125*soc);
  u:=0;current:=0;
  if connected and (soc>0) then begin
    u:=Max(0.0,(emf-r*starter)/(1+r/load));
    current:=u/load+starter
  end;
  if charge>emf then begin
    // MBTR.435311.001/.002, table 2: 100 A out, 17 A max charge.
    limit:=Min(100.0,IfThen(emax>50,12000.0,4000.0)/Max(1.0,charge));
    current:=current-Min(limit,current+Min(17.0,Min((charge-emf)/(0.4+r),Max(0.0,1-soc)*capacity*10)));
    if connected then u:=Max(0.0,emf-r*current)
  end;
  soc:=EnsureRange(soc-current*h/(3600*capacity),0.0,1.0)
end;

function SameUnit(a,b,last:Integer):Boolean;
begin
 Result:=True;
 if last in [3..5] then Result:=(a<MotorCar(4,last))=(b<MotorCar(4,last))
end;
// All local bogie numbers run from the active cab towards the tail.
function CabBogieTC(b:Integer):Double;
var j:Integer;
begin
  j:=EnsureRange(Network.CabIndex,0,BrakeCarCount-1);
  if not Air.Active then begin Result:=0; Exit end;
  if j>0 then b:=1-b;
  Result:=Nodes[j].TC[b]
end;

function BrakesReleased(tailOnly:Boolean):Boolean;
var j,b,tail,outer:Integer;
begin
  tail:=BrakeCarCount-1;outer:=1;
  if Network.CabIndex>0 then begin tail:=0;outer:=0 end;
  Result:=False;
  if tailOnly then begin Result:=Nodes[tail].TC[outer]<ContactPressure;Exit end;
  for j:=0 to BrakeCarCount-1 do
    for b:=0 to 1 do
      if ((j<>tail) or (b<>outer)) and (Nodes[j].TC[b]>=ContactPressure) then Exit;
  Result:=True
end;

// BTO-092: pneumatic and EPB pilots feed a common selector. Pressures
// are kgf/cm2. The two 1-litre chambers use the ZPK direct-flow option.
function PilotPressure(var car:TCarNetwork; cmd,h:Double):Double;
const PilotVolume=0.001;
      HalfBand=0.002/0.0980665;
var head,d,old:Double;
begin
  with car do begin
    head:=Min(Reserve,FullCylinderPressure);
    d:=(0.47*PilotBP+BP)*0.0980665-0.49;
    old:=PilotBP;
    if d<0 then PilotBP:=PilotBP+Max(0.0,head-PilotBP)*Min(1.0,-1000*d)*0.002*h/PilotVolume
    else PilotBP:=PilotBP*(1-Min(1.0,1000*d)*0.001*h/PilotVolume);
    Reserve:=Reserve-Max(0.0,PilotBP-old)*PilotVolume/0.1;
    d:=FullCylinderPressure*EnsureRange(cmd,0.0,1.0)-PilotEP;
    old:=PilotEP;
    if d>=HalfBand then PilotEP:=PilotEP+Max(0.0,head-PilotEP)*0.001*h/PilotVolume
    else if (d<=-HalfBand) or (cmd<=0) then PilotEP:=PilotEP*(1-0.002*h/PilotVolume);
    Reserve:=Reserve-Max(0.0,PilotEP-old)*PilotVolume/0.1;
    Result:=Max(PilotBP,PilotEP)
  end
end;

// RD-304 relay and four cylinders per bogie. Integrate the open branch
// exactly over one step, limiting the exchanged mass at pilot balance.
procedure StepCylinder(var p,reserve:Double; target,h:Double; dumping:Boolean);
const Volume=0.001+Pi*0.19*0.19*0.132;
      SupplyVolume=0.1;
      Inlet=0.006;Outlet=0.01;
var source,dp,k,d:Double;
begin
  p:=Max(0.0,p-h*1E-6*p/Volume);
  d:=(target-p)*0.0980665;
  if (d< -0.001) or dumping then begin
    k:=Min(Outlet,5*(-d-0.001));
    if dumping then k:=0.04;
    p:=Max(target,p*Exp(-k*h/Volume))
  end else if (d>0.001) and (reserve>p) then begin
    source:=Min(FullCylinderPressure,reserve);
    k:=Min(Inlet,5*(d-0.001));
    dp:=Min(target-p,(source-p)*(1-Exp(-k*h/Volume)));
    dp:=Max(0.0,Min(dp,(reserve-p)/(1+Volume/SupplyVolume)));
    p:=p+dp;
    reserve:=reserve-dp*Volume/SupplyVolume
  end;
  if (target<0.001) and (p*0.0980665<0.0015) then p:=0
end;

procedure NetworkStep(h,front,rear,middle:Double;releaseFront,releaseRear:Boolean);
const ParkVolume=2*2*0.005; // two accumulators on each of two bogies
      SupplyVolume=0.1;
var j,b,last:Integer; head,linked,live:Boolean;
    cmd,target,q,flow,old,source,starter,charge,auxLoad,acLoad,hvac,dc,shared,sharedQ,amps,online:Double;
    db,dm:array[0..64] of Double;
begin
  last:=BrakeCarCount-1;
  linked:=True;
  for j:=0 to last do with Nodes[j] do begin
    if j>0 then linked:=linked and not Nodes[j-1].Split;
    if LinkFault and Network.Board then FailTime:=Min(1.0,FailTime+h) else FailTime:=0;
    OnSpare:=not SpareFault and (Network.Bypass or (FailTime>=0.35));
    LinkLost:=LinkFault and not OnSpare;
    if not Network.Board then LoadFactor:=1;
    q:=0;for b:=0 to last do if SameUnit(b,j,last) then q:=Max(q,Nodes[b].GenVA);
    if q>70000 then LoadFactor:=Max(0.1,LoadFactor-h*0.55)
    else if q<65000 then LoadFactor:=Min(1.0,LoadFactor+h*0.08);
    Connected:=linked;
    if Network.CabIndex=last then begin
      Connected:=True;
      for b:=j to last-1 do if Nodes[b].Split then Connected:=False
    end;
    Backup380:=False;Backup110:=False;ExportA:=0;ImportA:=0;Donor:=-1;
    head:=MotorIndex(j,last)>0;
    live:=Connected and Network.Board;
    Battery110:=live and Network.HighBus;
    Battery24:=head and live and Network.LowBus;
    FuelPump:=Battery24 and Network.Fuel and Priming;
    StarterRelay:=Battery24 and Network.Starter and Cranking;
    source:=0;
    if live and Network.Gen and Running and not FailGen and head and Battery110 and (Soc110>0) and not ExternalPlug then source:=400;
    GenV:=GenV+(source-GenV)*(1-Exp(-h/0.55));
    GeneratorRelay:=(source>0) and (GenV>340);
    SupplyV:=GenV*Ord(GeneratorRelay);
    if ExternalPlug and live and not Running then SupplyV:=380
  end;
  for j:=0 to last do with Nodes[j] do begin
    head:=MotorIndex(j,last)>0;
    live:=Connected and Network.Board;
    Backup380:=head and live and (Network.Request380 or Feed380) and not GeneratorRelay
      and Nodes[PartnerCar(j,last)].GeneratorRelay and Nodes[PartnerCar(j,last)].Connected and not ExternalPlug;
    if live and ((not head) or Backup380) and not ExternalPlug then begin
      for b:=0 to last do if SameUnit(b,j,last) and Nodes[b].GeneratorRelay then SupplyV:=Max(SupplyV,Nodes[b].GenV)
    end;
    if live and (SupplyV>=318) and (SupplyV<=430) and not PhaseFault then
      PhaseTime:=Min(1.0,PhaseTime+h)
    else PhaseTime:=0;
    PhaseOK:=PhaseTime>=0.45;
    Converter:=PhaseOK and Battery110 and not Fail110;
    Converter24:=PhaseOK and Battery24 and not Fail24;
  end;
  // Close the tie only to a live independent rectifier, never to another receiver.
  for j:=0 to last do with Nodes[j] do
    if Battery110 and not Converter and (Network.Request110 or Feed110) then begin
      for b:=0 to last do if SameUnit(b,j,last) and Nodes[b].Converter and (Nodes[b].ExportA<50) then begin
        Donor:=b;Backup110:=True;
        ImportA:=Min(45.0,108/22+2.5*Ord(PreheaterPump)+5*Ord(Network.Lighting)
          +Ord(Network.SalonHVAC)*IfThen(PhaseOK,2400.0,1300.0)/110+
          Ord((j=Network.CabIndex) and Network.CabHVAC)*3.65+Min(8.0,Max(0.0,1-Soc110)*1700));
        Nodes[b].ExportA:=Nodes[b].ExportA+ImportA;Break
      end
    end;
  for j:=0 to last do with Nodes[j] do begin
    head:=MotorIndex(j,last)>0;
    live:=Connected and Network.Board;
    BatteryFan:=Converter or Converter24;
    PumpV:=SupplyV*Ord(PhaseOK and head and (Converter or Backup110));
    charge:=115*Ord(Converter);
    auxLoad:=2.5*Ord(PreheaterPump)+3*Ord(Network.Purge)+5*Ord(Network.Lighting)+1.2*Ord(BatteryFan);
    // SOM.TSG-46 / TSP-56 and TK-6 table 1. Rated maxima; demand is estimated.
    hvac:=0;dc:=0;
    if PhaseOK then begin
      if Network.SalonHVAC then begin
        hvac:=LoadFactor*Abs(SalonDemand)*IfThen(SalonDemand<0,26000.0,IfThen(head,24000.0,27000.0));
        dc:=2400
      end;
      if (j=Network.CabIndex) and Network.CabHVAC then begin
        hvac:=hvac+3000*Abs(CabDemand);dc:=dc+400
      end
    end else if live and Network.Controls then begin
      if Network.SalonHVAC and not Network.Purge then dc:=1300;
      if (j=Network.CabIndex) and Network.CabHVAC then dc:=dc+300
    end;
    auxLoad:=auxLoad+dc/110+ExportA-ImportA;
    if (j=Network.CabIndex) and live then auxLoad:=auxLoad+Network.CabAux110;
    Battery(Soc110,U110,I110,Battery110,charge,170,108,0.03,22,auxLoad,h);
    if head then begin
      starter:=250*Ord(StarterRelay)+8*Ord(FuelPump);
      if (j=Network.CabIndex) and live then starter:=starter+Network.CabAux24;
      Battery(Soc24,U24,I24,Battery24,27*Ord(Converter24),200,24,0.003,4.16,starter,h)
    end;
    Control:=(U110>77) and (Network.Controls or Network.Direct) and Connected and (not head or (U24>16));

    if (PumpV<330) or (Main*0.0980665>=0.8) then Pump:=False
    else if Main*0.0980665<=0.65 then Pump:=True;
    // Both IP converters and both SOM systems have ABC input. Use the
    // specified efficiency floor, approximate PF for non-compressor loads.
    acLoad:=0;
    if PhaseOK then begin
      if Converter then acLoad:=U110*Max(0.0,auxLoad+U110/22-I110)/0.90;
      if Converter24 then acLoad:=acLoad+U24*Max(0.0,U24/4.16+starter-I24)/0.90;
      acLoad:=acLoad+hvac
    end;
    LoadW:=acLoad;
    LoadVar:=acLoad*Sqrt(1/Sqr(0.86)-1);
    if Pump then begin
      // Knorr 8.121.2.321.226.9, VV120-T: 14.6 A at 380 V, PF 0.74.
      acLoad:=Sqrt(3)*380*14.6;
      LoadW:=LoadW+acLoad*0.74;
      LoadVar:=LoadVar+acLoad*Sqrt(1-Sqr(0.74))
    end;
    amps:=Sqrt(Sqr(LoadW)+Sqr(LoadVar))/(Sqrt(3)*Max(1.0,SupplyV));
    PhaseA:=amps;PhaseB:=amps;PhaseC:=amps;
    DriveKW:=0;
    if Pump then Main:=Main+0.18*h;
    q:=0.05*Max(0.0,Main-Reserve)*h;
    Reserve:=Reserve+q/0.1;
    Main:=Main-q/0.3;
    Volume:=IfThen(head,23.62,23.03)*Pi*Sqr(0.0343)/4;
    db[j]:=-3E-6*BP*h;
    dm[j]:=0
  end;
  // Trailer feed is shared only by online generators.
  for j:=0 to last do begin Nodes[j].GenVA:=0;Nodes[j].GenAmps:=0 end;
  for j:=0 to last do with Nodes[j] do
    if GeneratorRelay then begin
      shared:=0;sharedQ:=0;online:=0;
      for b:=0 to last do if SameUnit(j,b,last) then begin
        if Nodes[b].GeneratorRelay then online:=online+1
        else if not Nodes[b].ExternalPlug then begin
          shared:=shared+Nodes[b].LoadW;sharedQ:=sharedQ+Nodes[b].LoadVar
        end
      end;
      shared:=shared/online;sharedQ:=sharedQ/online;
      DriveKW:=(LoadW+shared)/820;
      GenVA:=Sqrt(Sqr(LoadW+shared)+Sqr(LoadVar+sharedQ));
      GenAmps:=GenVA/(Sqrt(3)*Max(1.0,GenV))
    end;
  // Pressure-volume exchange across coupled hoses, evaluated simultaneously.
  for j:=0 to last-1 do with Nodes[j] do begin
    if Split then begin
      db[j]:=db[j]-Volume*BP*2*h;
      db[j+1]:=db[j+1]-Nodes[j+1].Volume*Nodes[j+1].BP*2*h;
      dm[j]:=dm[j]-0.3*Main*h;
      dm[j+1]:=dm[j+1]-0.3*Nodes[j+1].Main*h
    end else begin
      flow:=0.32*(BP-Nodes[j+1].BP)*h;
      db[j]:=db[j]-flow;db[j+1]:=db[j+1]+flow;
      flow:=0.45*(Main-Nodes[j+1].Main)*h;
      dm[j]:=dm[j]-flow;dm[j+1]:=dm[j+1]+flow
    end
  end;
  for j:=0 to last do with Nodes[j] do begin
    BP:=Max(0.0,BP+db[j]/Volume);
    Main:=Max(0.0,Main+dm[j]/0.3)
  end;
  with Nodes[Network.CabIndex] do begin
    if Air.Emergency then Air.Equalizer:=0
    else case Air.Handle of
      0:Air.Equalizer:=Approach(Air.Equalizer,Min(5.1,Max(Air.Equalizer,Main)),4.0*h);
      2:Air.Equalizer:=Max(0.0,Air.Equalizer-0.38*h)
    end;
    old:=BP;
    target:=Min(Air.Equalizer,Max(BP,Main));
    BP:=Approach(BP,target,IfThen(Air.Emergency,8.4,IfThen(Air.Handle=0,8.0,1.65))*h);
    Main:=Max(0.0,Main-Max(0.0,BP-old)*Volume/0.3)
  end;
  Air.Pump:=False;
  for j:=0 to last do with Nodes[j] do begin
    Air.Pump:=Air.Pump or Pump;
    // Distributed emergency vent and finite spring-brake chamber travel.
    if Air.Emergency then BP:=Approach(BP,0,6.0*h);
    if Air.Parked then ParkPipe:=ParkPipe*Exp(-0.006*h/ParkVolume)
    else if (Reserve>ParkPipe) and (ParkPipe<FullParkPressure) then begin
      flow:=Min(FullParkPressure-ParkPipe,(Reserve-ParkPipe)*(1-Exp(-0.003*h/ParkVolume)));
      ParkPipe:=ParkPipe+flow;
      Reserve:=Reserve-flow*ParkVolume/SupplyVolume
    end;
    cmd:=middle;
    if j=0 then cmd:=front;
    if j=last then cmd:=rear;
    if BlendActive then cmd:=MotorDemand;
    if Network.EPBOff or not Control or not Nodes[Network.CabIndex].Control then cmd:=0;
    if Air.Emergency and Control and not Network.EPBOff then cmd:=1;
    if not Connected then cmd:=0;
    source:=PilotPressure(Nodes[j],cmd,h);
    for b:=0 to 1 do begin
      q:=FullCylinderPressure;
      target:=source;
      // KEB vents just the motor bogie under powered hydraulic braking.
      if not Air.Emergency and Connected and Control and (U110>=99) and
         ((BlendActive and ReleaseMotor and (b=MotorBogie(MotorIndex(j,last)))) or
          ((j=0) and releaseFront and (b=0)) or ((j=last) and releaseRear and (b=1))) then target:=0;
      // Instructor 30 acts through the individual car distributors, even
      // without electrical control. Leave the driver's car under local control.
      if Air.WagonBrakeFault and (j<>Network.CabIndex) then target:=q;
      // Per-bogie wheel slide valve. Hysteresis prevents rapid cycling.
      if (SlideRatio[b]>0.14) and (TC[b]>0.12) then DumpTime[b]:=0.12;
      DumpTime[b]:=Max(0.0,DumpTime[b]-h);
      if DumpTime[b]>0 then target:=0
      else if SlideRatio[b]>0.06 then target:=Min(target,TC[b]);
      StepCylinder(TC[b],Reserve,target,h,DumpTime[b]>0)
    end
  end
end;

procedure AdvanceAir(dt, front, rear, middle: Double; releaseFront, releaseRear:Boolean);
var h:Double;last,j:Integer;
begin
  BrakeCarCount:=EnsureRange(BrakeCarCount,2,65);
  last:=BrakeCarCount-1;
  if not Network.Configured then begin
    Network.Board:=True;
    Nodes[0].Running:=Air.Powered;Nodes[last].Running:=Air.Powered
  end;
  if Network.CabIndex>last then Network.CabIndex:=0;
  Air.Active:=True;
  while dt>0 do begin
    h:=Min(dt,0.01);
    NetworkStep(h,front,rear,middle,releaseFront,releaseRear);
    dt:=dt-h
  end;
  Air.Main:=Nodes[Network.CabIndex].Main;Air.Pipe:=Nodes[Network.CabIndex].BP;Air.Tail:=Nodes[last-Network.CabIndex].BP;
  Air.MotorFrontTC:=Nodes[0].TC[0];Air.FrontTC:=Nodes[0].TC[1];
  Air.MotorRearTC:=Nodes[last].TC[1];Air.RearTC:=Nodes[last].TC[0];
  Air.MiddleTC:=0;
  for j:=1 to last-1 do Air.MiddleTC:=Air.MiddleTC+0.5*(Nodes[j].TC[0]+Nodes[j].TC[1])/(last-1)
end;

function ShoeForceKN(speed,K:Double):Double;
begin
  speed:=Abs(speed);
  Result:=8*9.81*K*0.44*(K+20)*(speed+150)/((4*K+20)*(2*speed+150))
end;
function MaxBrakeKN(speed:Double):Double;
begin Result:=CylinderKN(speed,FullCylinderPressure) end;
function CylinderKN(speed,tc:Double):Double;
begin
  // RRS brake-mech: the piston takes up clearance before shoe contact.
  Result:=ShoeForceKN(speed,1.45*EnsureRange((tc*0.0980665-0.04)/0.36,0.0,1.0))
end;
function AxleBrakeKN(speed,tc,parkRatio:Double):Double;
var k,k2:Double;
begin
  k:=1.45*EnsureRange((tc*0.0980665-0.04)/0.36,0.0,1.0);
  k2:=Min(1.45,k+1.45*EnsureRange(parkRatio,0.0,1.0));
  Result:=(ShoeForceKN(speed,k)+ShoeForceKN(speed,k2))/8
end;
function BrakeForce(speed,drive: Double): Double;
var effort: Double;j:Integer;
begin
  effort:=0.5*(CylinderKN(speed,Air.FrontTC)+CylinderKN(speed,Air.RearTC)
    +CylinderKN(speed,Air.MotorFrontTC)+CylinderKN(speed,Air.MotorRearTC))
    +Max(0,BrakeCarCount-2)*CylinderKN(speed,Air.MiddleTC);
  if Air.Active then begin
    effort:=0;
    for j:=0 to BrakeCarCount-1 do
      effort:=effort+2*(AxleBrakeKN(speed,Nodes[j].TC[0],ParkingEffort(j))
        +AxleBrakeKN(speed,Nodes[j].TC[1],ParkingEffort(j)))
  end else if Air.Parked then effort:=Max(effort,4*BrakeCarCount*AxleBrakeKN(speed,0,1));
  if effort<=0.05 then begin Result:=drive; Exit end;
  effort:=Min(Abs(speed)*200,Min(225.0,effort+Max(0.0,-Sign(speed)*drive)));
  Result:=-Sign(speed)*effort;
end;
initialization
  ResetAir;
end.