// Auxiliary circuits. Loads and thermal time constants are simulation estimates.
var
  HeatLevel:Integer;
  BearingC:array[0..5,0..3] of Double;
  HotInput,FireInput,HotCar:array[0..5] of Boolean;
  TFTemp:array[1..2] of Double;
  TFOn:array[1..2] of Boolean;
  MirrorWet:array[0..1] of Double;
  MirrorTemp:array[0..1] of Double;
  AxleAlarm,FireAlarm,SocketLive,RadioLive,QuartzLive,AuxLive:Boolean;
  AuxStamp:Cardinal;
  AuxStarted:Boolean;

procedure ResetAux;
begin
  HeatLevel:=0;AuxStarted:=False;AuxStamp:=0;AxleAlarm:=False;FireAlarm:=False;
  FillChar(HotCar,SizeOf(HotCar),0);FillChar(HotInput,SizeOf(HotInput),0);
  FillChar(FireInput,SizeOf(FireInput),0);FillChar(MirrorWet,SizeOf(MirrorWet),0);
  FillChar(TFOn,SizeOf(TFOn),0);MirrorMist:=0
end;
procedure AuxTick;
var j,b,i:Integer;now:Cardinal;dt,ambient,target,speed,tc,slip,dc,low,wet:Double;
    live,heater,bad:Boolean;
begin
  now:=GetTickCount;
  dt:=Min(0.10,Cardinal(now-AuxStamp)*0.001);AuxStamp:=now;
  ambient:=Packs[1].AmbientC;if SnowAmount>0.01 then ambient:=Min(-2.0,ambient);
  if not AuxStarted then begin
    for j:=0 to 5 do for b:=0 to 3 do BearingC[j,b]:=ambient;
    for i:=1 to 2 do TFTemp[i]:=ambient;
    for i:=0 to 1 do MirrorTemp[i]:=ambient;
    AuxStarted:=True;dt:=0
  end;
  live:=BoardOn and Breakers[11] and (Nodes[Network.CabIndex].U110>77);
  Network.EPBOff:=not Breakers[10];
  QuartzLive:=live and Breakers[16];
  RadioLive:=live and Breakers[23];
  AuxLive:=live and Breakers[24];
  SocketLive:=BoardOn and Breakers[14] and Breakers[27] and (Nodes[Network.CabIndex].U24>16);
  dc:=0;low:=0;
  if live then begin
    dc:=0.34*Ord(Breakers[10])+0.21*Ord(QuartzLive)+0.27*Ord(Breakers[17])+
        0.27*Ord(Breakers[18])+0.32*Ord(RadioLive)+0.24*Ord(AuxLive)+
        0.18*Ord(Breakers[29])+0.55*Ord(PAOnAir or PAPlaying);
    for i:=1 to 2 do begin
      if TFTemp[i]>12 then TFOn[i]:=False
      else if TFTemp[i]<5 then TFOn[i]:=True;
      TFOn[i]:=TFOn[i] and Breakers[i];
      if TFOn[i] then dc:=dc+1.6
    end
  end else FillChar(TFOn,SizeOf(TFOn),0);
  if SocketLive then low:=Nodes[Network.CabIndex].SocketAmps;
  for i:=1 to 2 do
    TFTemp[i]:=TFTemp[i]+(ambient+24*Ord(TFOn[i])-TFTemp[i])*dt/120;
  speed:=Min(1.2,Abs(ReadSpeedKPH)/120);
  wet:=Max(RainAmount,0.86*SnowAmount);
  for i:=0 to 1 do begin
    heater:=live and (i=Ord(Network.CabIndex<>0)) and MirrorHeat and Breakers[25];
    if heater then dc:=dc+0.78;
    MirrorTemp[i]:=MirrorTemp[i]+(ambient+32*Ord(heater)-MirrorTemp[i])*dt*(0.059+speed*0.018);
    target:=Max(wet,0.6*EnsureRange((-2-ambient)/12,0.0,1.0));
    target:=target*EnsureRange(1-(MirrorTemp[i]-ambient)/20,0.0,1.0);
    MirrorWet[i]:=MirrorWet[i]+(target-MirrorWet[i])*dt*IfThen(heater,0.26,0.08)
  end;
  MirrorMist:=MirrorWet[Ord(Network.CabIndex<>0)];
  Network.CabAux110:=dc;Network.CabAux24:=low;
  AxleAlarm:=False;FireAlarm:=False;
  for j:=0 to Min(5,BrakeCarCount-1) do begin
    bad:=False;
    for b:=0 to 3 do begin
      tc:=Nodes[j].TC[b div 2];slip:=Min(1.0,Abs(CarState[j].Axle[b].Slip)*0.10);
      target:=ambient+speed*(24+5*tc+55*slip);
      BearingC[j,b]:=BearingC[j,b]+(target-BearingC[j,b])*dt/420;
      bad:=bad or (BearingC[j,b]>=85) or (HotCar[j] and (BearingC[j,b]>72))
    end;
    HotCar[j]:=bad or HotInput[j];
    if live and Nodes[j].Connected then begin
      AxleAlarm:=AxleAlarm or HotCar[j];
      FireAlarm:=FireAlarm or (Breakers[29] and FireInput[j])
    end
  end
end;
procedure AuxFaults;
begin
  CheckFault(10,Network.EPBOff,'АЗВ 10. Нет электрического управления торможением');
  CheckFault(11,not QuartzLive,'КВАРЦ. Нет питания');
  CheckFault(12,not Breakers[17],'ЦИК-П. Нет питания');
  CheckFault(13,not Breakers[18],'ЦИК-Л. Нет питания');
  CheckFault(14,not RadioLive,'Радиостанция. Нет питания');
  CheckFault(15,not AuxLive,'Дополнительное оборудование отключено');
  CheckFault(16,not Breakers[29],'АСОТП. Нет питания');
  CheckFault(185,AxleAlarm,'Перегрев буксы');
  CheckFault(186,FireAlarm,'АСОТП. Пожар');
  CheckFault(187,not Breakers[1],'Подогрев ТФ1 отключён');
  CheckFault(188,not Breakers[2],'Подогрев ТФ2 отключён');
  CheckFault(189,not SocketLive,'Розетка 24 В. Нет питания')
end;