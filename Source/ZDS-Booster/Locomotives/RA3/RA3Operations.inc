var LastSeatMove:Cardinal;
    ChangingEnds,TransferStopped,TakeHeld,GlassHeat,BackupMode,PrevKey:Boolean;
    TransferTime,TakeTime,WasherUntil:Cardinal;
    FollowX,FollowY,FollowZ,FollowYaw:Single;
    SeatOffsetX,SeatOffsetY,SeatOffsetZ:Single;
    WasDetached:Boolean;

procedure SkifReject(const why:string);forward;

function CabSign:Integer;
begin if Network.CabIndex=0 then Result:=1 else Result:=-1 end;

function TieStatus(ac:Boolean):string;
var j:Integer;
begin
 Result:='ОТКЛ';
 if ac and Network.Request380 or not ac and Network.Request110 then Result:='ОЖИДАНИЕ';
 for j:=0 to BrakeCarCount-1 do with Nodes[j] do
  if (ac and Backup380) or (not ac and Backup110) then begin
    Result:=VehicleNo(j);
    if not ac and (Donor>=0) then Result:=VehicleNo(Donor)+' > '+Result;
    Exit
  end
end;

procedure SetViewEnd(reset:Boolean);
var a,x,y,z,yaw,g,p,dy,dz:Single;
begin
 if (ZDSVersion=54) or (ADDR_CAM_X=0) then Exit;
 x:=CAM_INIT_X;y:=CAM_INIT_Y;z:=CAM_INIT_Z;yaw:=0;
 if CabSign<0 then begin
   // RotateZ and RotateX in DrawFunc3D use the negative axes.
   a:=-TailHeading*Pi/180;g:=-TailGrade*Pi/180;p:=ParentAdjust*Pi/180;
   dy:=-CAM_INIT_Y*Cos(g)-CAM_INIT_Z*Sin(g);
   dz:=TailZ-CAM_INIT_Y*Sin(g)+CAM_INIT_Z*Cos(g);
   x:=TailX-CAM_INIT_X*Cos(a)-dy*Sin(a);
   y:=TailY-CAM_INIT_X*Sin(a)+dy*Cos(a);
   z:=dz*Cos(p)+y*Sin(p);
   y:=y*Cos(p)-dz*Sin(p);
   yaw:=180+TailHeading
 end;
 if reset then begin
   SeatOffsetX:=0;SeatOffsetY:=0;SeatOffsetZ:=0;WasDetached:=False;
   PSingle(ADDR_CAM_X)^:=x;PSingle(ADDR_CAM_Y)^:=y;PSingle(ADDR_CAM_Z)^:=z;
   PSingle($9004398)^:=yaw;PSingle($900439C)^:=-15;
   NewCabLog(Format('transfer view %.3f %.3f %.3f yaw %.2f',[x,y,z,yaw]))
 end else if not FreecamEnabled then begin
   if not WasDetached then begin
     SeatOffsetX:=PSingle(ADDR_CAM_X)^-FollowX;
     SeatOffsetY:=PSingle(ADDR_CAM_Y)^-FollowY;
     SeatOffsetZ:=PSingle(ADDR_CAM_Z)^-FollowZ
   end;
   PSingle(ADDR_CAM_X)^:=x+SeatOffsetX;
   PSingle(ADDR_CAM_Y)^:=y+SeatOffsetY;
   PSingle(ADDR_CAM_Z)^:=z+SeatOffsetZ;
   PSingle($9004398)^:=PSingle($9004398)^+(yaw-FollowYaw)
 end;
 WasDetached:=FreecamEnabled;
 FollowX:=x;FollowY:=y;FollowZ:=z;FollowYaw:=yaw
end;

procedure UpdateRA3Seat;
var t:Cardinal;dt,dy,origin,dir:Single;
begin
  t:=GetTickCount;
  dt:=Min(0.05,Cardinal(t-LastSeatMove)*0.001);
  LastSeatMove:=t;
  if not Config_MainCamera or FreecamEnabled or not CabFocused or
     not IsKeyDownEx(VK_SHIFT) or (ZDSVersion=54) then Exit;
  dy:=Ord(IsKeyDownEx(VK_UP))-Ord(IsKeyDownEx(VK_DOWN));
  if dy=0 then Exit;
  dir:=CabSign;
  origin:=CAM_INIT_Y;
  if dir<0 then origin:=FollowY;
  dy:=(PSingle(ADDR_CAM_Y)^-origin)*dir+dy*dt*EnsureRange(stepforward*6,0.15,2.0);
  PSingle(ADDR_CAM_Y)^:=origin+dir*EnsureRange(dy,-1.2,0.49)
end;

procedure CabPose;
begin
 RenderCar:=Network.CabIndex;
 if CabSign<0 then begin
   glRotatef(ParentAdjust,1,0,0);
   Position3D(TailX,TailY,TailZ);RotateZ(TailHeading);RotateX(TailGrade);RotateZ(180);
   tailPass:=True
 end;
 BodyPose;
 tailPass:=False;
 RenderCar:=0
end;

type TDeskState=record
    Saved:Boolean;
    Detent:array of Integer;
    Latched:array of Boolean;
    Mirror,Window:Boolean;
    Valve:Integer
end;
var Desks:array[0..1] of TDeskState;

procedure SwapDesk;
var fromID,toID,j:Integer;n:string;
begin
 fromID:=Ord(Network.CabIndex<>0);toID:=1-fromID;
 with Desks[fromID] do begin
   Saved:=True;Mirror:=MirrorHeat;Window:=WindowOpen;Valve:=BrakeControllerPos;
   SetLength(Detent,Length(NewCabItems));SetLength(Latched,Length(NewCabItems))
 end;
 for j:=0 to High(NewCabItems) do begin
   n:=NewCabItems[j].Name;
   if (n='toggle_parking_brake') or (n='toggle_direction_of_movement') or
      (n='toggle_lighting_salon') or (n='toggle_climate_control_salon') or
      (n='toggle_reserve') or (n='toggle_PZD') then Continue;
   if (Pos('toggle_',n)<>1) and (Pos('dimmer_',n)<>1) and (Pos('cap_',n)<>1) then Continue;
   Desks[fromID].Detent[j]:=Toggle3State[j];
   Desks[fromID].Latched[j]:=NewCabItems[j].Toggled;
   if Desks[toID].Saved and (j<Length(Desks[toID].Detent)) then begin
     Toggle3State[j]:=Desks[toID].Detent[j];NewCabItems[j].Toggled:=Desks[toID].Latched[j]
   end else begin
     NewCabItems[j].Toggled:=False;Toggle3State[j]:=0;
     if Pos('dimmer_',n)=1 then Toggle3State[j]:=100;
     if n='dimmer_temperature_cabin' then Toggle3State[j]:=36
   end
 end;
 MirrorHeat:=Desks[toID].Saved and Desks[toID].Mirror;
 StoredSlide[fromID]:=WindowSlide;
 WindowSlide:=StoredSlide[toID];
 for j:=0 to 1 do begin
   StoredService[fromID,j]:=ServiceAngle[j];StoredOpen[fromID,j]:=ServiceOpen[j];
   ServiceAngle[j]:=StoredService[toID,j];ServiceOpen[j]:=StoredOpen[toID,j]
 end;
 WindowOpen:=Desks[toID].Saved and Desks[toID].Window;
 if Desks[toID].Saved then BrakeControllerPos:=Desks[toID].Valve else BrakeControllerPos:=0;
 EPKSelected:=False;BladePhase:=0;BladeAngle:=0;WasherUntil:=0
end;

procedure ReserveCommand(k:Integer);
var i:Integer;why:string;
begin
 if ChangingEnds or ((SkifStage<>skReady) and not (EmergencyKey and (k in [4,5]))) then Exit;
 if EmergencyKey and not (k in [4,5]) then begin SkifReject('СКИФ-РА отключён');Exit end;
 case k of
  1:begin
    why:='';
    if EmergencyKey or BackupMode then why:='Аварийное управление'
    else if Abs(ReadSpeedKPH)>0.04 then why:='Остановите поезд'
    else if Network.Request380 or Network.Request110 then why:='Отключите подпитку'
    else if (CabDir<>0) or (GetRRSHandlePos<>0) then why:='Реверсор и КМ в ноль'
    else if (Packs[1].DieselState in [dsPriming,dsCranking]) or (Packs[2].DieselState in [dsPriming,dsCranking]) then why:='Дождитесь пуска ДВС'
    else if not Parked then why:='Включите стояночный тормоз'
    else if not TailKnown or (FirstBreak>=0) then why:='Нет второй кабины'
    else why:=BusFault;
    if why<>'' then begin SkifReject(why);Exit end;
    ChangingEnds:=True;TransferTime:=GetTickCount;TakeTime:=0;TransferStopped:=False;
    ConfirmUntil:=0;HoldSpeed:=False;CabTractionLock:=True;PanelPage:=0;
    SwapDesk;Network.CabIndex:=BrakeCarCount-1-Network.CabIndex;DiagCar:=Network.CabIndex;
    SetViewEnd(True);EventMP('Переход в '+VehicleNo(Network.CabIndex))
  end;
  2:begin
    Network.Request380:=not Network.Request380;
    if Network.Request380 then EventMP('Подпитка 380 запрос') else EventMP('Подпитка 380 отключена')
  end;
  3:begin
    Network.Request110:=not Network.Request110;
    if Network.Request110 then EventMP('Подпитка 110 запрос') else EventMP('Подпитка 110 отключена')
  end;
  4,5:begin
    if (Abs(ReadSpeedKPH)>0.04) or (GetRRSHandlePos<>0) or (CabDir<>0) then begin
      SkifReject('Остановка, КМ и реверсор в ноль');Exit
    end;
    for i:=0 to High(NewCabItems) do
      if ((k=4) and (NewCabItems[i].Name='key_emergency_management')) or
         ((k=5) and (NewCabItems[i].Name='toggle_parking_brake')) then
        NewCabItems[i].Toggled:=not NewCabItems[i].Toggled
  end;
  6:begin
    BackupMode:=not BackupMode;
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_reserve' then NewCabItems[i].Toggled:=BackupMode;
    if BackupMode then EventMP('Резерв управления включён') else EventMP('Основное управление')
  end
 end
end;

procedure TransferTick;
var age,held:Cardinal;down:Boolean;j:Integer;
begin
 if Network.CabIndex>=BrakeCarCount then begin Network.CabIndex:=0;ChangingEnds:=False;SetViewEnd(True) end;
 if not BoardOn then begin
   ChangingEnds:=False;Network.Request380:=False;Network.Request110:=False;BackupMode:=False
 end;
 if EmergencyKey<>PrevKey then begin
   PrevKey:=EmergencyKey;
   if EmergencyKey and (SkifStage=skShutdown) then SkifStage:=skReady;
   if EmergencyKey then begin
     for j:=0 to High(NewCabItems) do if NewCabItems[j].Name='toggle_reserve' then NewCabItems[j].Toggled:=False
   end;
   StartDown:=0;StopDown:=0;OffDown:=0;PanelHold:=0;PanelPage:=0;
   PVUOpen:=False;PVUEditing:=False;ReservePage:=False;
   NewCabLog('BUDO key='+IntToStr(Ord(EmergencyKey)));ConfirmUntil:=0;HoldSpeed:=False;
   if EmergencyKey then EventMP('Аварийное управление БУДо') else EventMP('Управление СКИФ-РА')
 end;
 Network.Direct:=EmergencyKey and BoardOn;
 Network.Bypass:=BackupMode and not EmergencyKey;
 if EmergencyKey then begin
   Network.Request380:=False;Network.Request110:=False;
   HoldSpeed:=False;BackupMode:=False;PackChoice:=0;
 end;
 if not ChangingEnds then Exit;
 age:=GetTickCount-TransferTime;
 if (age>=180000) and not TransferStopped then begin
   TransferStopped:=True;RequestDiesel(False);EventMP('Переход 180 с. Стоп ДВС')
 end;
 if age>=300000 then begin BoardOn:=False;ChangingEnds:=False;EventMP('Переход 300 с. Бортсеть откл');Exit end;
 if not CabFocused then begin TakeTime:=0;Exit end;
 down:=TakeHeld or IsKeyDownEx(Ord('U'));
 if down and (TakeTime=0) then TakeTime:=GetTickCount;
 if not down and (TakeTime<>0) then begin
   held:=GetTickCount-TakeTime;TakeTime:=0;
   if (held>=1000) and (held<=2000) and Nodes[Network.CabIndex].Control and Parked and
     (CabDir=0) and (Abs(ReadSpeedKPH)<0.04) and (GetRRSHandlePos=0) then begin
     ChangingEnds:=False;PanelPage:=0;EventMP('Активная кабина '+VehicleNo(Network.CabIndex))
   end else NotifyCab('Стояночный тормоз, ноль, U на 1-2 с')
 end
end;

