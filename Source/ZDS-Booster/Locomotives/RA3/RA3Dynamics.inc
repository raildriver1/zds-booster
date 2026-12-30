// Modal suspension, displacement in metres or radians. Parameters are
// estimates, not measured RA3 spring constants. Excitation follows distance.
procedure Spring(var a:TSpring;target,omega,zeta,h:Double);
begin
  a.D:=a.D+h*(Sqr(omega)*(target-a.X)-2*zeta*omega*a.D);
  a.X:=a.X+h*a.D
end;

procedure Suspension(j:Integer;h:Double);
var x,y,a,half,lat:Double; b:Integer;
begin
  with CarState[j] do begin
    half:=7.504765;
    if MotorIndex(j,TrainLast)=0 then half:=7.290113;
    x:=Travel-CarCentreOffset(j,TrainLast)+TruckCentreOffset(j,TrainLast);
    lat:=EnsureRange(Sqr(V)*CarCurve[j],-3.0,3.0);
    for b:=0 to 1 do begin
      y:=x+(1-2*b)*half;
      a:=0.0015*Sin(y*0.34)+0.0007*Sin(y*1.23)+0.00032*Sin(y*2.7);
      Spring(Primary[b],a,38,0.42,h)
    end;
    Spring(Heave,(Primary[0].X+Primary[1].X)*0.5,7.8,0.29,h);
    Spring(Pitch,(Primary[0].X-Primary[1].X)/(2*half)+0.00085*Accel,8.6,0.36,h);
    Spring(Sway,lat*0.012+0.0014*Sin(x*0.29),5.6,0.34,h);
    Spring(Roll,lat*0.013+0.0009*Sin(x*0.49),6.2,0.32,h)
  end
end;

// Rim velocity = omega*r. J/r^2 is the equivalent rotating mass in tonnes.
// Project wheel and body velocities onto rolling contact subject to the
// RRS slip-dependent adhesion limit. Equal and opposite impulses conserve
// momentum. The car mass excludes the separately integrated wheel inertia.
procedure AdvanceVehicle(j:Integer;h:Double);
const mw=0.1/(0.43*0.43);
var i,b,pass,id:Integer;
  speed,oldV,psi,drag,tc,br,drive,cap,imp,old,transfer,delta,holding:Double;
  canHold:Boolean;
  limits,brakes,used:array[0..3] of Double;
begin
  with CarState[j] do begin
    id:=MotorIndex(j,TrainLast);
    Nodes[j].SlideRatio[0]:=0;Nodes[j].SlideRatio[1]:=0;
    oldV:=V;
    speed:=Abs(V)*3.6;
    psi:=(0.118+5/(27.5+speed))*AdhesionScale;
    drag:=Mass*GRAVITY*(1.9+0.008*speed+0.00025*Sqr(speed))/1000;
    V:=V+Force*h/Mass;
    RailReport.Rolling:=RailReport.Rolling+EnsureRange(V*Mass/h,-drag,drag);
    V:=V-EnsureRange(V,-drag*h/Mass,drag*h/Mass);
    holding:=0;canHold:=Abs(oldV)<0.001;
    transfer:=EnsureRange(15*Pitch.X,-0.12,0.12);
    for i:=0 to 3 do with Axle[i] do begin
      b:=i div 2;
      tc:=Air.MiddleTC;
      if j=0 then tc:=IfThen(b=0,Air.MotorFrontTC,Air.FrontTC);
      if j=TrainLast then tc:=IfThen(b=1,Air.MotorRearTC,Air.RearTC);
      if Air.Active and (TrainLast=BrakeCarCount-1) then tc:=Nodes[j].TC[b];
      br:=CylinderKN(Abs(Rim)*3.6,tc)*0.25;
      br:=Max(br,17.5*ParkingEffort(j)/(TrainLast+1));
      drive:=0;
      if (FirstBreak<0) and (id>0) and (b=MotorBogie(id)) then drive:=DriveKN[id]*0.5;
      Load:=Mass*GRAVITY*0.25*(1+(2*b-1)*transfer+(2*(i mod 2)-1)*0.04*Primary[b].D);
      cap:=Load*psi*Grip/(1+Tanh(Abs(Rim-oldV)));
      if (id>0) and (b=MotorBogie(id)) then cap:=cap*SandScale;
      holding:=holding+Min(br,cap);
      canHold:=canHold and (Abs(Rim)<0.001) and (Abs(drive)<0.00001);
      limits[i]:=cap*h;
      brakes[i]:=br*h;
      used[i]:=0;Contact:=0;
      Rim:=Rim+drive*h/mw
    end;
    // Solve static brake equilibrium directly instead of accumulating
    // residual velocity from the finite iteration count on gradients.
    if canHold and (holding>0) and (Abs(Force)<=holding+drag) then begin
      V:=0;Accel:=0;
      for i:=0 to 3 do with Axle[i] do begin
        Contact:=(EnsureRange(Force,-drag,drag)-Force)*Min(brakes[i],limits[i])/(h*holding);
        NetContact:=NetContact+Contact;RailReport.Braking:=RailReport.Braking+Abs(Contact);
        Rim:=0;Slip:=0
      end;
      Suspension(j,h);
      Exit
    end;
    for pass:=1 to 4 do
      for i:=0 to 3 do with Axle[i] do begin
        old:=used[i];
        used[i]:=EnsureRange(old+Rim*mw,-brakes[i],brakes[i]);
        Rim:=Rim-(used[i]-old)/mw;
        imp:=EnsureRange(Contact+(Rim-V)/(1/mw+1/Mass),-limits[i],limits[i]);
        delta:=imp-Contact;Contact:=imp;
        V:=V+delta/Mass;
        Rim:=Rim-delta/mw
      end;
    if (Abs(V)<1E-8) and (Abs(oldV)<0.001) then V:=0;
    for i:=0 to 3 do with Axle[i] do begin
      Contact:=Contact/h;
      NetContact:=NetContact+Contact;
      if (Contact*oldV<0) and ((Abs(used[i])>1E-8) or ((id>0) and (b=MotorBogie(id)) and (DriveKN[id]*oldV<0))) then
        RailReport.Braking:=RailReport.Braking+Abs(Contact)
      else if (id>0) and (b=MotorBogie(id)) and (Abs(DriveKN[id])>0.001) then
        RailReport.Traction:=RailReport.Traction+Abs(Contact);
      if (V=0) and (Abs(Rim)<1E-8) then Rim:=0;
      Slip:=Rim-V;
      if Abs(V)>1.0 then Nodes[j].SlideRatio[i div 2]:=Max(Nodes[j].SlideRatio[i div 2],
         EnsureRange(1-Rim/V,0.0,1.0));
      PeakSlip:=Max(PeakSlip,Abs(Slip));
      Angle:=Frac(Angle+(Rim*h)/(2*Pi*0.43))
    end;
    Accel:=EnsureRange((V-oldV)/h,-4.0,4.0);
    Travel:=Travel+0.5*(oldV+V)*h;
    Suspension(j,h)
  end
end;

