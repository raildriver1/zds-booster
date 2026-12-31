// SKIF-RA operator sequence, 753.00.00.00.000 RE sections 4.7 / 4.8.
type TSkifStage=(skOff,skBoot,skPassword,skMode,skCount,skNumbers,skScan,skReady,skShutdown);
var SkifStage:TSkifStage;
    SkifSince,StartDown,StopDown,OffDown:Cardinal;
    Entry,SkifError:string;
    Editing,ManualMode,EmergencyKey,StartHeld,StopHeld,OffHeld:Boolean;
    CarCursor,EnteredCount,AcceptedCount,DiagCar,PanelHold:Integer;
    Numbers:array[0..5] of string;
    Reversed:array[0..5] of Boolean;
    PrevRunning,PrevConverter:array[1..4] of Boolean;

function VehicleNo(j:Integer):string;
begin
  if j=0 then Result:=FleetNo
  else begin
    if j=BrakeCarCount-1 then Result:=Copy(FleetNo,1,3)+'02'
    else Result:=Copy(FleetNo,1,3)+Format('%.2d',[j+2]);
    if Result=FleetNo then Result:=Copy(FleetNo,1,3)+'01'
  end
end;

function BusFault:string;
var j:Integer;
begin
  Result:='';
  if (BrakeCarCount<2) or (BrakeCarCount>6) or
     (RA3Cars+1<>BrakeCarCount) then begin Result:='Не определена составность';Exit end;
  for j:=0 to BrakeCarCount-1 do begin
    if not Nodes[j].Connected or Nodes[j].LinkLost then Result:='Нет связи с вагоном '+VehicleNo(j)
    else if not Nodes[j].Control then Result:='Нет питания управления '+VehicleNo(j);
    if Result<>'' then Exit
  end
end;

{$I RA3Operations.inc}
{$I RA3Aux.inc}
procedure SetSkif(s:TSkifStage);
begin
  SkifStage:=s;SkifSince:=GetTickCount;Entry:='';Editing:=False;SkifError:='';
  ConfirmUntil:=0;PanelPage:=0;PanelHold:=0;DiagCar:=0;
  if s<>skReady then begin HoldSpeed:=False;CabTractionLock:=True end;
  NewCabLog('SKIF stage='+IntToStr(Ord(s))+' cars='+IntToStr(BrakeCarCount))
end;

procedure SkifReject(const why:string);
begin
  SkifError:=why;NotifyCab(why);NewCabLog('SKIF reject '+why)
end;

function BootTip:string;
begin
  case SkifStage of
    skBoot:Result:='СКИФ-РА   Проверка питания и связи';
    skPassword:if Editing then Result:='Введите 3112 на NumPad и нажмите Enter. C очистит ввод'
      else Result:='МФДУ   ВЫБ [V], код 3112, ВВОД [Enter]';
    skMode:Result:='Выбор режима стрелками. ВВОД [Enter]';
    skCount:Result:='ВЫБ [V], число вагонов, ВВОД [Enter]';
    skNumbers:Result:='Выберите вагон. V, номер, ориентация вверх/вниз, Enter';
    skScan:Result:='Идентификация состава';
    skShutdown:Result:='Отключение бортсети через '+IntToStr(Max(0,15-Integer(GetTickCount-SkifSince) div 1000))+' с';
    else Result:=''
  end
end;

procedure SkifKey(key:Integer);
var i,n:Integer;
begin
  if not (SkifStage in [skPassword,skMode,skCount,skNumbers]) then Exit;
  SkifError:='';
  if key=12 then begin
    if SkifStage=skMode then SetSkif(skPassword)
    else if Editing then Entry:='' else if SkifStage in [skCount,skNumbers] then SetSkif(skMode);
    Exit
  end;
  case SkifStage of
    skMode:begin
      if key=13 then ManualMode:=False;
      if key=14 then ManualMode:=True;
      if key=11 then begin
        if ManualMode then SetSkif(skCount) else SetSkif(skScan)
      end;
      Exit
    end;
    skNumbers:begin
      if not Editing and (key in [13,14]) then begin
        CarCursor:=EnsureRange(CarCursor+2*Ord(key=14)-1,0,EnteredCount-1);Exit
      end;
      if key=15 then begin Reversed[CarCursor]:=not Reversed[CarCursor];Exit end
    end
  end;
  if key=10 then begin Editing:=True;Entry:='';Exit end;
  if not Editing then begin
    if (key=11) and (SkifStage=skNumbers) then SetSkif(skScan)
    else SkifReject('Сначала нажмите ВЫБ [V]');
    Exit
  end;
  n:=4;if SkifStage=skCount then n:=1 else if SkifStage=skNumbers then n:=5;
  if (key>=0) and (key<=9) and (Length(Entry)<n) then Entry:=Entry+IntToStr(key);
  if key<>11 then Exit;
  case SkifStage of
    skPassword:if Entry='3112' then begin ManualMode:=False;SetSkif(skMode) end
      else begin Entry:='';SkifReject('Неверный пароль') end;
    skCount:begin
      EnteredCount:=StrToIntDef(Entry,0);
      if (EnteredCount<1) or (EnteredCount>6) or (EnteredCount<>BrakeCarCount) then begin
        Entry:='';SkifReject('Количество вагонов не совпадает');Exit
      end;
      for i:=0 to 5 do begin Numbers[i]:='';Reversed[i]:=False end;
      CarCursor:=0;SetSkif(skNumbers)
    end;
    skNumbers:begin
      if Length(Entry)<>5 then begin SkifReject('Нужно пять цифр');Exit end;
      Numbers[CarCursor]:=Entry;Editing:=False;Entry:='';
      for i:=0 to EnteredCount-1 do if Numbers[i]='' then begin CarCursor:=i;Exit end;
      SetSkif(skScan)
    end
  end
end;

procedure SkifInput(mouse,back:Boolean;x,y:Integer);
var i:Integer;
begin
  if Edge('V') then SkifKey(10);
  if Edge('C') then SkifKey(12);
  if Edge(Char(VK_LEFT)) then SkifKey(13);
  if Edge(Char(VK_RIGHT)) then SkifKey(14);
  if not IsKeyDownEx(VK_SHIFT) and (Edge(Char(VK_UP)) or Edge(Char(VK_DOWN))) then SkifKey(15);
  for i:=0 to 9 do if Edge(Char(VK_NUMPAD0+i)) or Edge(Char(48+i)) then SkifKey(i);
  if Edge(Char(VK_RETURN)) then SkifKey(11);
  if not mouse then Exit;
  if back then SkifKey(12)
  else if y>=525 then begin
    if x<160 then SkifKey(10) else if x<320 then SkifKey(11)
    else if x<400 then SkifKey(13) else if x<480 then SkifKey(14)
    else if x<640 then SkifKey(15) else SkifKey(12)
  end else if (SkifStage<>skMode) and (y>=446) and (y<510) then SkifKey(x div 80)
  else if (SkifStage=skMode) and (y>=194) and (y<=286) then ManualMode:=x>=400
  else if (SkifStage=skNumbers) and not Editing and (y>=87) and (y<142) then
    CarCursor:=Min(EnteredCount-1,x*EnteredCount div 800)
end;

procedure SkifTick;
var i:Integer;age:Cardinal;why:string;
begin
  if not ControlAlive then begin
    if SkifStage<>skOff then SetSkif(skOff);
    Exit
  end;
  age:=GetTickCount-SkifSince;
  case SkifStage of
    skOff:begin ManualMode:=False;AcceptedCount:=0;SetSkif(skBoot) end;
    skBoot:if age>=3000 then begin
      if BusFault<>'' then EventMP(BusFault) else EventMP('Самопроверка завершена');
      SetSkif(skPassword)
    end;
    skScan:if age>=1200 then begin
      why:=BusFault;
      if ManualMode and (why='') then begin
        if EnteredCount<>BrakeCarCount then why:='Изменилась составность'
        else for i:=0 to EnteredCount-1 do
          if (Numbers[i]<>VehicleNo(i)) or (Reversed[i]<>(i=EnteredCount-1)) then begin
            CarCursor:=i;SetSkif(skNumbers);SkifReject('Проверьте номер и ориентацию вагона '+IntToStr(i+1));Exit
          end
      end;
      if why<>'' then begin SetSkif(skMode);SkifReject(why);Exit end;
      AcceptedCount:=BrakeCarCount;
      SetSkif(skReady);EventMP('Состав идентифицирован');
      for i:=0 to BrakeCarCount-1 do NewCabLog('SKIF car '+VehicleNo(i)+' reversed='+IntToStr(Ord(i=BrakeCarCount-1)))
    end;
    skReady:if AcceptedCount<>BrakeCarCount then begin
      CancelStarting;SetSkif(skMode);SkifReject('Состав изменён')
    end;
    skShutdown:if age>=15000 then begin
      BoardOn:=False;ControlAlive:=False;SetSkif(skOff)
    end
  end
end;

function StartBlock:string;
var id,k:Integer;
begin
  Result:='';
  if not ControlAlive then Result:='Нет питания СКИФ-РА'
  else if ChangingEnds then Result:='Переход'
  else if (SkifStage<>skReady) and not EmergencyKey then Result:='Состав не идентифицирован'
  else if Emergency or Air.Emergency then Result:='Экстренное торможение'
  else if GetRRSHandlePos<>0 then Result:='Установите КМ в ноль'
  else if not Breakers[3] then Result:='АЗВ 3 управления МТУ'
  else if not Breakers[5] then Result:='АЗВ 5 стартера'
  else if not Breakers[7] then Result:='АЗВ 7 топливного насоса'
  else if not EmergencyKey then Result:=BusFault;
  if Result<>'' then Exit;
  for id:=1 to MotorCount(BrakeCarCount) do if (PackChoice=0) or (PackChoice=id) then begin
    k:=MotorCar(id,BrakeCarCount-1);
    with Nodes[k] do begin
      if Packs[id].FuelLitres<=0 then Result:='Нет топлива'
        else if Packs[id].Overheat then Result:='Перегрев ОЖ'
      else if Packs[id].PressureTrip then Result:='Аварийное давление масла'
      else if Packs[id].WaterLevel<0.55 then Result:='Аварийный уровень ОЖ'
      else if Packs[id].OilLevel<0.55 then Result:='Аварийный уровень масла'
      else if ExternalPlug then Result:='Подключён ВИП'
      else if Backup380 or Feed380 then Result:='Подпитка 380 В'
      else if Backup110 or Feed110 then Result:='Подпитка 110 В'
      else if CoolantLow then Result:='Аварийный уровень ОЖ'
      else if OilLow then Result:='Аварийный уровень масла'
      else if OilTrip then Result:='Аварийное давление масла'
      else if HotTrip then Result:='Перегрев ОЖ'
      else if MTUTrip then Result:='Тревога МТУ'
      else if U24<16 then Result:='Низкое напряжение АКБ 24 В'
    end;
    if Result<>'' then begin Result:=VehicleNo(k)+'   '+Result;Exit end
  end
end;

// RE 4.8.4. The wired start circuit is independent of the SKIF train bus.
function DirectReady(id:Integer):Boolean;
begin
 with Nodes[MotorCar(id,BrakeCarCount-1)] do
   Result:=Connected and Control and Battery24 and (U24>=16) and
      not MTUTrip and (Packs[id].FuelLitres>0) and not Packs[id].Overheat and not Packs[id].PressureTrip
end;

procedure DirectCommands(now:Cardinal);
var elapsed:Cardinal;id:Integer;started:Boolean;
begin
 if OffHeld then begin
   if OffDown=0 then begin NewCabLog('BUDO board off blocked');NotifyCab('Отключение запрещено. Аварийный ключ');OffDown:=now end
 end else OffDown:=0;
 if StopHeld then begin
   if StopDown=0 then StopDown:=now
   else if (StopDown<>1) and (now-StopDown>=1000) then begin
     RequestDiesel(False);StopDown:=1;NewCabLog('BUDO stop all')
   end
 end else StopDown:=0;
 if not ControlAlive or not Breakers[3] or Emergency then begin
   RequestDiesel(False);ConfirmUntil:=0;StartDown:=0;Exit
 end;
 for id:=1 to MotorCount(BrakeCarCount) do if not DirectReady(id) then CommandPack(id,False);
 if StartHeld then begin
   if StartDown=0 then StartDown:=now
 end else if StartDown<>0 then begin
   elapsed:=now-StartDown;StartDown:=0;
   if (elapsed<1000) or (elapsed>2000) or not Breakers[5] or not Breakers[7] then begin
     ConfirmUntil:=0;NotifyCab('БУДо. Проверьте АЗВ 5, 7 и длительность пуска');Exit
   end;
   if ConfirmUntil=0 then begin
     ConfirmUntil:=now+5000;NotifyCab('БУДо. Повторите ПУСК в течение 5 с');Exit
   end;
   ConfirmUntil:=0;started:=False;
   for id:=1 to MotorCount(BrakeCarCount) do if DirectReady(id) and (Packs[id].DieselState=dsOff) and (PackRPM(id)<45) then begin
     CommandPack(id,True);started:=True;NewCabLog('BUDO start '+IntToStr(id))
   end;
   if not started then NotifyCab('БУДо. Нет готовых ДВС')
 end
end;

procedure MonitorCommands;
var now,elapsed:Cardinal;why:string;
begin
  now:=GetTickCount;
  if ChangingEnds then begin StartDown:=0;StopDown:=0;OffDown:=0;Exit end;
  if not CabFocused then begin
    StartDown:=0;StopDown:=0;OffDown:=0;ConfirmUntil:=0;PanelHold:=0;Exit
  end;
  if not IsKeyDownEx(VK_LBUTTON) then PanelHold:=0;
  StartHeld:=StartHeld or (PanelHold=1) or IsKeyDownEx(Ord('P'));
  StopHeld:=StopHeld or (PanelHold=2) or IsKeyDownEx(Ord('O'));
  OffHeld:=OffHeld or IsKeyDownEx(Ord('I'));
  if (ConfirmUntil<>0) and (Integer(ConfirmUntil-now)<=0) then ConfirmUntil:=0;
  if StopHeld or OffHeld then begin ConfirmUntil:=0;StartHeld:=False;StartDown:=0 end;
  if EmergencyKey then begin DirectCommands(now);Exit end;
  if StopHeld then begin
    if StopDown=0 then StopDown:=now
    else if (StopDown<>1) and (now-StopDown>=1000) then begin
      RunSelected(False);StopDown:=1
    end
  end else StopDown:=0;
  if OffHeld and BoardOn and (SkifStage<>skShutdown) then begin
    if OffDown=0 then OffDown:=now
    else if (OffDown<>1) and (now-OffDown>=2000) then begin
      OffDown:=1;
      if EmergencyKey or (DieselState<>dsOff) or (GetDieselRPM>45) then SkifReject('Отключение запрещено. Проверьте ДВС и аварийный ключ')
      else if ControlAlive then SetSkif(skShutdown) else BoardOn:=False
    end
  end else OffDown:=0;
  if StartHeld then begin
    if StartDown=0 then StartDown:=now
  end else if StartDown<>0 then begin
    elapsed:=now-StartDown;StartDown:=0;why:=StartBlock;
    if (why='') and not CanStart then why:='Проверьте выбор и обороты ДВС';
    if (why='') and ((elapsed<1000) or (elapsed>2000)) then why:='Удерживайте ПУСК 1-2 с';
    if why<>'' then begin ConfirmUntil:=0;SkifReject(why);Exit end;
    if ConfirmUntil=0 then begin
      ConfirmUntil:=now+5000;NotifyCab('Повторите ПУСК в течение 5 с');NewCabLog('SKIF start armed')
    end else begin
      ConfirmUntil:=0;MessageUntil:=0;RunSelected(True)
    end
  end
end;

// Optional simulator inputs for channels without a physical transducer in ZDS.
var LastInputPoll:Cardinal;
    HeatRequest:array[1..4] of Boolean;
procedure TogglePJD(id:Integer);
begin
  if (id<1) or (id>2) then Exit;
  HeatRequest[id]:=not HeatRequest[id];
  if HeatRequest[id] then EventMP('ПЖД запрос '+IntToStr(id)) else EventMP('ПЖД отключён '+IntToStr(id))
end;
procedure SelectPJD(pos:Integer);
var id:Integer;
begin
  for id:=1 to 2 do begin
    HeatRequest[id]:=BoardOn and (Packs[id].DieselState=dsOff) and
      ((pos=2) or ((pos=1) and (id=1+Ord(Network.CabIndex<>0))));
    if HeatRequest[id] and not Breakers[7+id] then NotifyCab('ПЖД. Проверьте АЗВ '+IntToStr(7+id))
  end
end;
procedure ReadSkifInputs;
var j:Integer;path,section:string;
  function Signal(const name:string):Boolean;
  begin Result:=GetPrivateProfileInt(PChar(section),PChar(name),0,PChar(path))<>0 end;
begin
  if GetTickCount-LastInputPoll<750 then Exit;
  LastInputPoll:=GetTickCount;
  path:=RA3Root+'skif-inputs.ini';
  for j:=0 to Min(5,BrakeCarCount-1) do with Nodes[j] do begin
    section:=VehicleNo(j);
    ObstructL:=Signal('DoorObstacleL');ObstructR:=Signal('DoorObstacleR');EPKTrip:=Signal('EPKTrip');
    Fail110:=Signal('Converter110Fault');Fail24:=Signal('Converter24Fault');FailGen:=Signal('GeneratorFault');
    SpareFault:=Signal('SpareFault');LinkFault:=Signal('LinkFault');PhaseFault:=Signal('PhaseFault');
    ExternalPlug:=Signal('ExternalPlug');Feed380:=Signal('Feed380');Feed110:=Signal('Feed110');
    OilLow:=Signal('OilLow');OilTrip:=Signal('OilTrip');HotTrip:=Signal('HotTrip');
    CoolantLow:=Signal('CoolantLow');MTUTrip:=Signal('MTUTrip');
    HotInput[j]:=Signal('HotAxle');FireInput[j]:=Signal('FireAlarm');
    SocketAmps:=EnsureRange(Integer(GetPrivateProfileInt(PChar(section),'SocketLoadMA',0,PChar(path))),0,5000)*0.001;
    if MotorIndex(j,BrakeCarCount-1)>0 then with Packs[MotorIndex(j,BrakeCarCount-1)] do begin
      PumpFailed:=Signal('OilPumpFault');FanFailed:=Signal('FanFault');
      WaterPumpFailed:=Signal('CoolantPumpFault');
      OilLeak:=Min(100,GetPrivateProfileInt(PChar(section),'OilLeakPctMin',0,PChar(path)))*0.01;
      WaterLeak:=Min(100,GetPrivateProfileInt(PChar(section),'CoolantLeakPctMin',0,PChar(path)))*0.01
    end
  end
end;

procedure MonitorNodes;
var k,j,id:Integer;tag:string;
begin
  for k:=0 to Min(5,BrakeCarCount-1) do with Nodes[k] do begin
    tag:=VehicleNo(k)+'  ';j:=17+12*k;
    CheckFault(j,Connected and not Control,tag+'Питание управления');
    CheckFault(j+1,PhaseFault and (SupplyV>0),tag+'Нет контроля фаз');
    CheckFault(j+2,ExternalPlug,tag+'Подключён ВИП');
    CheckFault(j+3,Feed380,tag+'Подпитка 380 В');
    CheckFault(j+4,Feed110,tag+'Подпитка 110 В');
    if MotorIndex(k,BrakeCarCount-1)>0 then begin
      id:=MotorIndex(k,BrakeCarCount-1);
      with Packs[id] do begin
        CheckFault(180+id,FuelLitres<=0,tag+'Нет топлива');
        if DieselState<>dsOff then HeatRequest[id]:=False;
        Preheat:=(id<=2) and HeatRequest[id] and Control and Breakers[Min(9,7+id)] and not WaterPumpFailed and (WaterLevel>=0.55) and not CoolantLow;
        PreheaterPump:=Preheat;
        CheckFault(150+id,WarningHot,tag+'Перегрев ОЖ');
        CheckFault(155+id,OilWarn,tag+'110029  Давление масла низкое');
        CheckFault(160+id,OilHot,tag+'110143  Масло выше 115 °C');
        CheckFault(165+id,(GenVA>70000) or (GenAmps>101),tag+'Перегрузка генератора');
        CheckFault(170+id,FanFailed and Running,tag+'Вентилятор радиатора');
        CheckFault(175+id,WaterPumpFailed and Running,tag+'Насос ОЖ')
      end
    end else id:=0;
    CheckFault(j+5,OilLow or ((id>0) and (Packs[id].OilLevel<0.55)),tag+'Уровень масла');
    CheckFault(j+6,OilTrip or ((id>0) and Packs[id].PressureTrip),tag+'110030  Давление масла');
    CheckFault(j+7,CoolantLow or ((id>0) and (Packs[id].WaterLevel<0.55)),tag+'Уровень ОЖ');
    CheckFault(j+8,HotTrip or ((id>0) and Packs[id].Overheat),tag+'Температура ОЖ');
    CheckFault(j+9,MTUTrip,tag+'Тревога МТУ');
    CheckFault(j+10,Running and not Breakers[6],tag+'Питание генератора');
    CheckFault(130+3*k,Fail110,tag+'ИП 110 отказ');
    CheckFault(131+3*k,Fail24,tag+'ИП 24 отказ');
    CheckFault(132+3*k,FailGen,tag+'Генератор отказ');
    CheckFault(113+k,OnSpare and LinkFault,tag+'Переход на резерв');
    CheckFault(119+k,SpareFault,tag+'Отказ резервного канала');
    CheckFault(j+11,not Connected or LinkLost,tag+'Нет связи');
    if MotorIndex(k,BrakeCarCount-1)>0 then begin
      id:=MotorIndex(k,BrakeCarCount-1);
      if Running<>PrevRunning[id] then begin
        PrevRunning[id]:=Running;
        if Running then EventMP(tag+'ДВС работает') else EventMP(tag+'ДВС остановлен')
      end;
      if Converter<>PrevConverter[id] then begin
        PrevConverter[id]:=Converter;
        if Converter then EventMP(tag+'Преобразователь включён') else EventMP(tag+'Преобразователь отключён')
      end;
      if not Control or MTUTrip or OilTrip or HotTrip or OilLow or CoolantLow then CommandPack(id,False)
    end
  end
end;


