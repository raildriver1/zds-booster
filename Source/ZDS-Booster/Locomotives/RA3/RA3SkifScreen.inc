  procedure StartupScreen;
  var i,w:Integer;labelText:string;
    procedure Choice(x,y,width:Integer;const name:string;chosen:Boolean);
    begin
      if chosen then Box(x,y,width,58,$897900) else Box(x,y,width,58,$454545);
      Frame(x,y,width,58,White);
      CaptionAt(x+width div 2,y+12,1,White,name)
    end;
  begin
    case SkifStage of
      skMode:begin
        CaptionAt(400,85,2,White,'Выбор режима идентификации состава');
        Choice(34,208,355,'Автоматический',not ManualMode);
        Choice(411,208,355,'Ручной',ManualMode)
      end;
      skPassword,skCount,skNumbers:begin
        if SkifStage=skNumbers then begin
          w:=800 div EnteredCount;
          for i:=0 to EnteredCount-1 do Choice(i*w+2,87,w-4,IntToStr(i+1),CarCursor=i);
          labelText:='Номер вагона '+IntToStr(CarCursor+1);
          if Reversed[CarCursor] then CaptionAt(400,305,1,Amber,'Обратная ориентация')
          else CaptionAt(400,305,1,White,'Прямая ориентация')
        end else if SkifStage=skPassword then labelText:='Ввод пароля'
        else labelText:='Количество вагонов';
        CaptionAt(400,165,2,$BDBDBD,labelText);
        if Editing then Frame(290,215,220,68,Cyan);
        labelText:=Entry;
        if not Editing and (SkifStage=skNumbers) then labelText:=Numbers[CarCursor];
        if labelText='' then case SkifStage of
          skPassword:labelText:='0000';skCount:labelText:='0';else labelText:='00000' end;
        CaptionAt(400,225,3,Cyan,labelText);
        for i:=0 to 9 do Choice(80*i+2,448,76,IntToStr(i),False)
      end;
      else begin CaptionAt(400,178,3,White,'СКИФ-РА');CaptionAt(400,250,1,Cyan,BootTip);Exit end
    end;
    CaptionAt(400,375,0,Red,SkifError);
    if SkifStage<>skMode then NavKey(0,160,'ВЫБ',Editing);
    NavKey(160,160,'ВВОД',False);
    if SkifStage in [skMode,skNumbers] then begin NavKey(320,80,'<',False);NavKey(400,80,'>',False) end;
    if SkifStage=skNumbers then NavKey(480,160,'Разворот',False);
    NavKey(640,160,'С',False)
  end;

  procedure ElectricalPage;
  var reason:string;
    function Status(b:Boolean):string;
    begin if b then Result:='ВКЛ' else Result:='ОТКЛ' end;
  begin
    DiagCar:=EnsureRange(DiagCar,0,BrakeCarCount-1);
    with Nodes[DiagCar] do begin
      Row(0,'Вагон   <   >',VehicleNo(DiagCar),Cyan);
      if not Connected then begin Row(1,'МПСУ','Нет связи',Red);Exit end;
      Row(1,'АКБ 110 В',Format('%.1f В   %.1f А',[U110,I110]),White);
      if Battery24 then Row(2,'АКБ 24 В',Format('%.1f В   %.1f А',[U24,I24]),White)
      else Flag(2,'Питание управления',Control);
      Row(3,'Генератор / шина / фазы',Format('%.0f В / %.0f В / ',[GenV,SupplyV])+Status(PhaseOK),Cyan);
      Row(4,'ПН 110 / ПН 24 / вент. АКБ',Status(Converter)+' / '+Status(Converter24)+' / '+Status(BatteryFan),White);
      if Battery24 then Row(5,'Насос / стартер / компрессор',Status(FuelPump)+' / '+Status(StarterRelay)+' / '+Status(Pump),White)
      else Flag(5,'Преобразователь',Converter);
      reason:=StartBlock;
      if reason<>'' then Row(6,'Запрет пуска',reason,Red)
      else if MPFault<>'' then Row(6,'Блокировка',MPFault,Amber)
      else if NeedNeutral then Row(6,'Блокировка','КМ в ноль',Amber)
      else Row(6,'Тяговая команда',IntToStr(level)+' %',Cyan)
    end
  end;
