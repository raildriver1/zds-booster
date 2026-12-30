var
  PanelPage, PackChoice: Integer;
  MPFault: string;
  LogIndex,LogTop:Integer;
  History:array of record
    Stamp,Day,Text:string;
    FaultID:Integer;
    Active:Boolean;
  end;
  FaultRows:array[1..192] of Integer;
  WasControlAlive:Boolean;
  SalonMode,ClimateEdit,EngineTab,PVUColumn,PVUPending:Integer;
  PVUOpen,PVUEditing:Boolean;
  SalonOffset:Double;
  SalonTemp:array[0..5] of Double;
  SalonInitialized:array[0..5] of Boolean;

  PomLight: Single = 1;
  Climate, Vent, Heat: Boolean;
  ClimateTarget:Double=21;
  TempCab: Double = 25.1;
  LastClimate: Cardinal;

procedure ResetJournal;
begin
  SetLength(History,0);FillChar(FaultRows,SizeOf(FaultRows),0);
  LogIndex:=0;LogTop:=0
end;

procedure EventMP(const msg:string;code:Integer=0);
var i:Integer;
begin
  if not ControlAlive then Exit;
  i:=Length(History);SetLength(History,i+1);
  with History[i] do begin
    Stamp:=GetCurrentTime;Day:=FormatDateTime('dd.mm.yyyy',Date);
    Text:=msg;FaultID:=code;Active:=code<>0
  end;
  if code<>0 then FaultRows[code]:=i+1;
  NewCabLog('MPSU '+msg)
end;

procedure CheckFault(code:Integer;bad:Boolean;const msg:string);
begin
  if bad then begin
    if FaultRows[code]=0 then EventMP(msg,code)
  end else if FaultRows[code]>0 then begin
    History[FaultRows[code]-1].Active:=False;FaultRows[code]:=0
  end
end;

procedure MoveLog(delta:Integer);
begin
  if Length(History)=0 then Exit;
  LogIndex:=EnsureRange(LogIndex+delta,0,High(History));
  LogTop:=EnsureRange(LogTop,Max(0,LogIndex-15),LogIndex);
  NewCabLog('MFDU journal='+IntToStr(LogIndex))
end;

function PackName: string;
begin
  if PackChoice=0 then begin if MotorCount(BrakeCarCount)>2 then Result:='Все дизели' else Result:='Оба дизеля' end
  else Result:='Дизель '+IntToStr(PackChoice);
end;

procedure SetPage(n:Integer);
begin
  if not DisplayPower then Exit;
  if (n<0) or (n>9) then Exit;
  ReservePage:=False;FuelPage:=False;PanelPage:=n;ClimateEdit:=0;EngineTab:=1;PVUOpen:=False;PVUEditing:=False;
  if n=9 then begin LogIndex:=Max(0,High(History));LogTop:=Max(0,LogIndex-15) end;
  NewCabLog('MFDU page='+IntToStr(n));
end;

procedure SelectPack(n:Integer);
begin
  PackChoice:=n;
  ConfirmUntil:=0;
  NotifyCab(PackName);
  EventMP('Выбор управления   '+PackName);
end;

function CanStart: Boolean;
var id:Integer;
begin
  Result:=False;
  for id:=1 to MotorCount(BrakeCarCount) do if ((PackChoice=0) or (PackChoice=id)) and
    (Packs[id].FuelLitres>0) and (Packs[id].DieselState=dsOff) and (PackRPM(id)<45) then Result:=True;
end;

procedure RunSelected(start:Boolean);
begin
  if PackChoice=0 then RequestDiesel(start) else CommandPack(PackChoice,start);
  if start then EventMP('Пуск   '+PackName) else EventMP('Стоп   '+PackName);
end;

{$I RA3Skif.inc}
procedure PanelStep(delta:Integer);
begin
  if PanelPage=9 then MoveLog(delta)
  else if PanelPage=7 then begin
    if ClimateEdit=1 then SalonMode:=(SalonMode+delta+4) mod 4
    else if ClimateEdit=2 then SalonOffset:=EnsureRange(SalonOffset-delta*0.5,-3.5,3.5)
  end
end;

procedure PVUSelect;
begin
  if not PVUEditing then begin
    PVUEditing:=True;PVUPending:=PackChoice;PVUColumn:=1
  end else if PVUPending=0 then PVUPending:=3-PVUColumn
  else if PVUPending<>PVUColumn then PVUPending:=0
  else NotifyCab('Оставьте один ДВС в управлении')
end;

procedure PVUCommit;
begin
  if PVUEditing then begin SelectPack(PVUPending);PVUEditing:=False end
end;

procedure PanelKey(k:Integer);
begin
  if (PanelPage=8) and (k=8) then ReservePage:=not ReservePage
  else if (PanelPage=8) and ReservePage and (k in [1..6]) then ReserveCommand(k)
  else if (PanelPage=3) and (k=7) then FuelPage:=not FuelPage
  else if (PanelPage=7) and (k in [1,2]) then ClimateEdit:=k
  else if (PanelPage=5) and (k=2) then begin
    PVUOpen:=True;PVUEditing:=False;PVUPending:=PackChoice;NewCabLog('MFDU PVU')
  end else if (PanelPage=3) and (EngineTab=2) and (k in [4,5]) then TogglePJD(k-3)
  else if (PanelPage=3) and (k in [1,2,3]) then begin
    FuelPage:=False;EngineTab:=k;NewCabLog('MFDU engine='+IntToStr(k))
  end else SetPage(k)
end;

procedure UpdateMP;
var k:Integer;reason:string; t:Cardinal; dt,target:Double;
begin
  ReadSkifInputs;TransferTick;AuxTick;
  SignPower:=BoardOn and Breakers[17] and Breakers[18] and (Nodes[Network.CabIndex].U110>77);
  ControlAlive:=BoardOn and (Breakers[20] or EmergencyKey) and Breakers[11] and Breakers[14] and Nodes[Network.CabIndex].Control;
  if not EmergencyKey then SkifTick;
  MonitorCommands;
  if ControlAlive and not EmergencyKey and not WasControlAlive then begin
    ResetJournal;EventMP('Включение бортовой сети')
  end;
  WasControlAlive:=ControlAlive;
  if ControlAlive and not EmergencyKey then begin
    CheckFault(1,Emergency or Air.Emergency,'Экстренное торможение');
    CheckFault(2,not Breakers[3],'Отключено управление МТУ');
    CheckFault(3,not Breakers[4],'Нет питания гидропередачи');
    CheckFault(4,not Breakers[28],'Нет контроля дверей');
    CheckFault(5,not EPKSelected,'ЭПК выключен');
    CheckFault(6,not Breakers[15],'Нет питания БЛОК-М');
    CheckFault(7,not Breakers[5],'АЗВ 5 стартера');
    CheckFault(8,not Breakers[7],'АЗВ 7 топливного насоса');
    CheckFault(9,not Breakers[13],'АЗВ 13 МФДУ');
    MonitorNodes;AuxFaults;
    if StartBlock<>'' then begin ConfirmUntil:=0;CancelStarting end
  end;
  if not ControlAlive then begin
    for k:=1 to MotorCount(BrakeCarCount) do begin
      HeatRequest[k]:=False;Packs[k].Preheat:=False;
      Nodes[MotorCar(k,Max(1,BrakeCarCount-1))].PreheaterPump:=False
    end;
    RequestDiesel(False); ConfirmUntil:=0 end;
  DisplayPower:=ControlAlive and Breakers[13];
  if not DisplayPower then begin PVUOpen:=False;PVUEditing:=False;PanelPage:=0; if not ControlAlive then PackChoice:=0 end;
  reason:='';
  if not ControlAlive then reason:='Нет питания МПСУ'
  else if ChangingEnds then reason:='Переход'
  else if Network.EPBOff then reason:='АЗВ 10. Нет управления ЭПТ'
  else if (SkifStage<>skReady) and not EmergencyKey then reason:='Нет идентификации'
  else if not EmergencyKey and (BusFault<>'') then reason:=BusFault
  else if Emergency or Air.Emergency then reason:='Экстренное торможение'
  else if not Breakers[3] then reason:='Отключено управление МТУ'
  else if not Breakers[4] then reason:='Нет питания гидропередачи'
  else if not EmergencyKey and not Breakers[28] then reason:='Нет контроля дверей'
  else if LeftDoorsOpen or RightDoorsOpen or (DoorL>0) or (DoorR>0) then reason:='Двери открыты'
  else if Parked then reason:='Стояночный тормоз'
  else if DieselState<>dsRunning then reason:='Нет работающих дизелей'
  else if not EPKSelected then reason:='Включите ЭПК [Shift+N]'
  else if CabDir=0 then reason:='Не задано направление';
  if reason<>MPFault then begin
    MPFault:=reason;
    if reason='' then EventMP('Цепи тяги в норме');
  end;
  CabTractionLock:=reason<>'';
  SetPoint:=SpeedSetting;
  if CabTractionLock then HoldSpeed:=False;
  AnalogSignal[SIGNAL_SPEED_HOLD]:=Ord(HoldSpeed);
  t:=GetTickCount;
  dt:=(t-LastClimate)/1000;
  LastClimate:=t;
  if dt>0.1 then dt:=0.1;
  for k:=0 to Min(5,BrakeCarCount-1) do begin
    if not SalonInitialized[k] then begin SalonTemp[k]:=Packs[1].AmbientC;SalonInitialized[k]:=True end;
    target:=Packs[1].AmbientC;
    if ControlAlive and Nodes[k].Converter then case SalonMode of
      0:target:=21+SalonOffset;
      1:target:=18+SalonOffset;
      2:target:=24+SalonOffset
    end;
    Nodes[k].SalonDemand:=EnsureRange((SalonTemp[k]-target)/3,-1.0,1.0);
    if (SalonMode=1) and (Nodes[k].SalonDemand<0) or (SalonMode=2) and (Nodes[k].SalonDemand>0) then Nodes[k].SalonDemand:=0;
    if not Network.SalonHVAC or not Nodes[k].PhaseOK or not Nodes[k].Converter or (SalonMode=3) then Nodes[k].SalonDemand:=0;
    if Nodes[k].SalonDemand=0 then target:=Packs[1].AmbientC;
    SalonTemp[k]:=SalonTemp[k]+(target-SalonTemp[k])*dt*IfThen(target=Packs[1].AmbientC,1/1200,Nodes[k].LoadFactor/240)
  end;
  target:=Packs[1].AmbientC;
  if ControlAlive and Nodes[Network.CabIndex].PhaseOK then begin
    if Vent then target:=23;
    if Heat then target:=Max(TempCab,IfThen(HeatLevel=1,22.0,30.0));
    if Climate then target:=ClimateTarget
  end;
  Nodes[Network.CabIndex].CabDemand:=0;
  if ControlAlive and Nodes[Network.CabIndex].PhaseOK and (Heat or Climate) then Nodes[Network.CabIndex].CabDemand:=EnsureRange((TempCab-target)/3,-1.0,1.0);
  if Heat and not Climate and (HeatLevel=1) then
    Nodes[Network.CabIndex].CabDemand:=Nodes[Network.CabIndex].CabDemand*0.5;
  TempCab:=TempCab+(target-TempCab)*dt/IfThen(target=Packs[1].AmbientC,600.0,IfThen(Heat and not Climate and (HeatLevel=1),130.0,65.0));
end;

// Project the two triangles of display_MFDU.dmd to the cab viewport.
function PanelHit(var x,y:Integer):Boolean;
var m,p:array[0..15] of Double; vp:array[0..3] of GLint;
    u,v,det,px,py,ax,ay,bx,by,cx,cy:Double;
  // The display is a planar rectangle. Invert the two clip-space equations
  // at the cursor, including w, without rounding four projected corners.
  procedure Point(dx,dy,dz:Double;var sx,sy:Double);
  var a,b,c,d,w:Double;
  begin
    dx:=dx+0.104505;dy:=dy+10.702808;dz:=dz+2.722994;
    a:=m[0]*dx+m[4]*dy+m[8]*dz+m[12];
    b:=m[1]*dx+m[5]*dy+m[9]*dz+m[13];
    c:=m[2]*dx+m[6]*dy+m[10]*dz+m[14];
    d:=m[3]*dx+m[7]*dy+m[11]*dz+m[15];
    w:=p[3]*a+p[7]*b+p[11]*c+p[15]*d;
    sx:=p[0]*a+p[4]*b+p[8]*c+p[12]*d-w*px;
    sy:=p[1]*a+p[5]*b+p[9]*c+p[13]*d-w*py
  end;
begin
  Result:=False;
  glGetIntegerv(GL_VIEWPORT,@vp[0]);
  if (vp[2]<=0) or (vp[3]<=0) then Exit;
  glGetDoublev(GL_MODELVIEW_MATRIX,@m[0]);glGetDoublev(GL_PROJECTION_MATRIX,@p[0]);
  px:=2*(MoveXcoord+0.5-vp[0])/vp[2]-1;
  py:=1-2*(MoveYcoord+0.5-vp[1])/vp[3];
  Point(-0.119087,0.010376,0.066579,ax,ay);
  Point(0.095110,0.068587,0.070501,bx,by);
  Point(-0.095110,-0.068588,-0.070501,cx,cy);
  bx:=bx-ax;by:=by-ay;cx:=cx-ax;cy:=cy-ay;
  det:=bx*cy-by*cx;
  if Abs(det)<1E-9 then Exit;
  u:=(cx*ay-cy*ax)/det;v:=(by*ax-bx*ay)/det;
  if (u<0) or (u>=1) or (v<0) or (v>=1) then Exit;
  if (m[2]*(0.104505-0.119087+0.214197*u+0.023977*v)+
      m[6]*(10.702808+0.010376+0.058211*u-0.078964*v)+
      m[10]*(2.722994+0.066579+0.003922*u-0.137080*v)+m[14])>=0 then Exit;
  x:=Trunc(800*u); y:=Trunc(588*v);
  Result:=True
end;
