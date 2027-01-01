// 753.00.00.00.000 RE pp. 49-54. Power in kW, heat capacity in kJ/K.
// Effective masses, conductances and oil limits are estimates, not MTU maps.
procedure StepFluids(var engine:TPowerPack; dt,speed:Double);
var spin,circ,heat,exchange,radFlow,airFlow,target,pressureRef,viscosity,heatIn,load,warnC,tripC,gbExchange,gbTarget,net:Double;
begin
  with engine do begin
    spin:=omega_eng*30/Pi/800;
    circ:=Clamp(spin,0,1.8);
    if DieselState=dsRunning then begin
      RunSeconds:=RunSeconds+dt;
      ShaftKW:=Max(0.0,M_d*omega_eng*0.001)
    end else begin RunSeconds:=0;ShaftKW:=0 end;
    // RE p26 fuel anchors, 0.835 kg/l. Mechanical friction is internal.
    net:=Clamp(ShaftKW-300*omega_eng*0.001,0,360);
    FlowLph:=0;
    if DieselState=dsRunning then begin
      if net<=216 then FlowLph:=(1.89+(43.2-1.89)*net/216)/0.835
      else FlowLph:=(43.2+(75.6-43.2)*(net-216)/144)/0.835;
      FlowLph:=FlowLph*(1+0.15*Clamp((70-OilC)/80,0,1)+0.08*Wear);
      Wear:=Min(1.0,Wear+dt*(1+Sqr(net/180)+6*Ord(OilC<40)+12*Ord(GBTemp>105))/36000000)
    end;
    if dt>0 then FlowLph:=Min(FlowLph,FuelLitres*3600/dt);
    UsedLitres:=UsedLitres+FlowLph*dt/3600;
    TankA:=Max(0.0,TankA-FlowLph*dt/7200);
    TankB:=Max(0.0,TankB-FlowLph*dt/7200);
    FuelLitres:=TankA+TankB;
    if FuelLitres<1E-8 then FuelLitres:=0;
    gbTarget:=Min(1.12,spin*0.86)*Clamp(1.0+(85-GBTemp)*0.004,0.55,1.25)*(1-0.16*Wear);
    GBPressure:=GBPressure+(gbTarget-GBPressure)*(1-Exp(-dt/0.65));
    gbExchange:=(GBTemp-WaterC)*(0.04+circ*(0.62+6*Clamp((GBTemp-90)/15,0,1)));
    GBTemp:=GBTemp+dt*(GBHeat+2*circ-gbExchange-0.03*(GBTemp-AmbientC))/265;
    OilLevel:=Max(0.0,OilLevel-dt*OilLeak*circ/60);
    WaterLevel:=Max(0.0,WaterLevel-dt*WaterLeak/60);
    // MTU MA15595/00E p37: 2 bar low idle, 3..6 bar working.
    // MA30520/01 p107: 4571800601 pump, 5411800715 relief 6.5 bar.
    // Interpolate pressure, not a measured displacement or Q/p curve.
    viscosity:=Clamp(Exp((95-OilC)*0.012),0.4,3.5);
    pressureRef:=0.20*spin*viscosity*(1-0.1*Wear);
    if (OilC>=70) and (OilC<=115) and (spin>=1.625) then
      pressureRef:=Clamp(pressureRef,0.30,0.60);
    pressureRef:=Min(0.65,pressureRef)*Clamp((OilLevel-0.18)/0.42,0,1);
    if PumpFailed then pressureRef:=0;
    oil_pressure:=oil_pressure+(pressureRef-oil_pressure)*(1-Exp(-dt/0.55));
    OilHot:=OilC>115;
    OilWarn:=(RunSeconds>2) and (oil_pressure<0.14*Min(2.0,spin));
    if (RunSeconds>2) and (oil_pressure<0.09*Min(2.0,spin)) then
      LowTime:=LowTime+dt else LowTime:=0;
    if LowTime>=1 then PressureTrip:=True;
    if (DieselState=dsOff) and not PumpFailed and (OilLevel>=0.60) and (spin<0.05) then PressureTrip:=False;

    if (FuelLitres<=0) or not Preheat or (WaterC>=85) or (DieselState<>dsOff) then Burner:=False
    else if WaterC<=70 then Burner:=True;
    heatIn:=32*Ord(Burner);
    if Preheat and (DieselState=dsOff) then circ:=Max(circ,0.45);
    circ:=circ*Clamp(WaterLevel/0.75,0,1)*Ord(not WaterPumpFailed);
    Thermostat:=Clamp((WaterC-75)/13,0,1);
    target:=Clamp(0.068+0.00135*ShaftKW+0.084*(WaterC-96),0,1)*Min(1.0,spin);
    if FanFailed then target:=0;
    FanDuty:=FanDuty+(target-FanDuty)*(1-Exp(-dt/1.6));
    airFlow:=0.035+0.010*Abs(speed)+8.0*FanDuty;
    radFlow:=Thermostat*circ*14*(WaterC-RadiatorC);
    exchange:=(OilC-WaterC)*(0.09+2.25*circ)*Ord(not PumpFailed);
    load:=Clamp(ShaftKW/500,0,1);
    heat:=12*Ord(DieselState=dsRunning)+(0.56-0.08*load)*ShaftKW;
    OilC:=OilC+dt*(0.14*heat-exchange-0.022*(OilC-AmbientC))/(82+48*0.87*2*OilLevel);
    WaterC:=WaterC+dt*(0.86*heat+heatIn+exchange+gbExchange-radFlow-0.085*(WaterC-AmbientC))/(350+60*3.8*WaterLevel);
    RadiatorC:=RadiatorC+dt*(radFlow-airFlow*(RadiatorC-AmbientC))/92;
    warnC:=106;tripC:=110;
    if MTUProfile then begin warnC:=98;tripC:=106 end;
    if WaterC>=tripC then Overheat:=True else if WaterC<tripC-4 then Overheat:=False;
    if WaterC>=warnC then WarningHot:=True else if WaterC<warnC-2 then WarningHot:=False
  end
end;
