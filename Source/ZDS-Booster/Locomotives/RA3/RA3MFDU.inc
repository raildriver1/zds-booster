// Top-down BGR DIB matches DrawPlane's v=0 at the upper edge.

const

  MW = 800; MH = 588;

  Cyan = $FFFF00; White = $EAEAEA; Green = $00DB00;

  Amber = $00FFFF; Grid = $878787; Red = $0000FF;

var

  ScreenTex, LastPaint: Cardinal;

  PanelDC: HDC;

  PanelBits: Pointer;

  PanelBitmap, OldBitmap: HBITMAP;

  Fonts: array[0..4] of HFONT;



function MFDUTexture: Cardinal;

begin

  Result := ScreenTex;

end;



procedure BindMFDU;

begin

  glColor4f(ScreenLight,ScreenLight,ScreenLight,1);

  SetTexture(ScreenTex);

end;



procedure ReleasePanel;

var i: Integer;

begin

  if PanelDC = 0 then Exit;

  SelectObject(PanelDC,OldBitmap);

  DeleteObject(PanelBitmap);

  DeleteDC(PanelDC);

  for i := 0 to 4 do DeleteObject(Fonts[i]);

  PanelDC := 0;

  PanelBits := nil;

end;



function InitPanel: Boolean;

const sizes: array[0..4] of Integer = (19,26,30,39,16);

var bi: TBitmapInfo; i: Integer;

begin

  Result := False;

  FillChar(bi,SizeOf(bi),0);

  with bi.bmiHeader do begin

    biSize := SizeOf(TBitmapInfoHeader);

    biWidth := MW; biHeight := -MH; biPlanes := 1; biBitCount := 24;

  end;

  PanelDC := CreateCompatibleDC(0);

  if PanelDC = 0 then Exit;

  PanelBitmap := CreateDIBSection(PanelDC,bi,DIB_RGB_COLORS,PanelBits,0,0);

  if PanelBitmap = 0 then begin ReleasePanel; Exit end;

  OldBitmap := SelectObject(PanelDC,PanelBitmap);

  SetBkMode(PanelDC,TRANSPARENT);

  for i := 0 to 4 do

    Fonts[i] := CreateFont(-sizes[i],0,0,0,FW_BOLD,0,0,0,RUSSIAN_CHARSET,

      0,0,ANTIALIASED_QUALITY,0,'Arial');

  Result := True;

end;



procedure Box(x,y,w,h: Integer; color: Cardinal);

var b: HBRUSH; r: TRect;

begin

  b := CreateSolidBrush(color);

  r := Rect(x,y,x+w,y+h);

  Windows.FillRect(PanelDC,r,b);

  DeleteObject(b);

end;



procedure CaptionAt(x,y,size: Integer; color: Cardinal; const txt: string);

var ext: TSize;

begin

  SelectObject(PanelDC,Fonts[size]);

  SetTextColor(PanelDC,color);

  GetTextExtentPoint32(PanelDC,PChar(txt),Length(txt),ext);

  Windows.TextOut(PanelDC,x-ext.cx div 2,y,PChar(txt),Length(txt));

end;



procedure PaintPanel;

const Titles:array[0..9] of string=('Основной экран','Диагностика','Двери','Основное ДВС','Давления 1','Вагонное оборудование','Токи','Климатическая система','Экран резервирования','Журнал');

var i,y,level,v,limit:Integer;

    c:Cardinal;

    msg,serial:string;

    a:Double;

  procedure Stroke(x1,y1,x2,y2,width:Integer; color:Cardinal);

  var pen,old:HPEN;

  begin

    pen:=CreatePen(PS_SOLID,width,color);

    old:=SelectObject(PanelDC,pen);

    MoveToEx(PanelDC,x1,y1,nil);

    LineTo(PanelDC,x2,y2);

    SelectObject(PanelDC,old);

    DeleteObject(pen);

  end;

  procedure Ring(x,y,r:Integer; col:Cardinal);

  var pen,old:HPEN; brush:HBRUSH;

  begin

    pen:=CreatePen(PS_SOLID,3,col);

    old:=SelectObject(PanelDC,pen);

    brush:=SelectObject(PanelDC,GetStockObject(NULL_BRUSH));

    Windows.Ellipse(PanelDC,x-r,y-r,x+r+1,y+r+1);

    SelectObject(PanelDC,brush);

    SelectObject(PanelDC,old);

    DeleteObject(pen);

  end;

  procedure Engine(x,y:Integer; col:Cardinal);

  begin

    Stroke(x-30,y,x-30,y+14,4,col);

    Stroke(x-30,y+7,x-24,y+7,4,col);

    Stroke(x-24,y-6,x-24,y+15,4,col);

    Stroke(x-24,y-6,x-14,y-6,4,col);

    Stroke(x-14,y-6,x-10,y-12,4,col);

    Stroke(x-10,y-12,x+14,y-12,4,col);

    Stroke(x+14,y-12,x+14,y-4,4,col);

    Stroke(x+14,y-4,x+21,y-4,4,col);

    Stroke(x+21,y-4,x+27,y-9,4,col);

    Stroke(x+27,y-9,x+27,y+13,4,col);

    Stroke(x+27,y+13,x+19,y+8,4,col);

    Stroke(x+19,y+8,x+13,y+16,4,col);

    Stroke(x+13,y+16,x-24,y+16,4,col);

    Stroke(x,y-12,x,y-19,4,col);

    Stroke(x-9,y-19,x+9,y-19,4,col);

    Box(x-10,y-4,4,11,col);

    Box(x-2,y-4,4,11,col);

    Box(x+6,y-4,4,11,col);

  end;

  procedure Frame(x,y,w,h:integer; col:Cardinal);

  begin

    Box(x,y,w,2,col); Box(x,y+h-2,w,2,col);

    Box(x,y,2,h,col); Box(x+w-2,y,2,h,col);

  end;

  procedure Motor(x,y:integer; col:Cardinal);

  begin

    Box(x-10,y-5,19,12,col);

    Box(x-6,y-8,11,4,col);

    Box(x+9,y-2,4,8,col);

    Box(x-13,y-3,3,7,col);

  end;

  procedure Car(x,y,num:integer; head:boolean);

  var unitIdx:Integer;col,dc:Cardinal; brush,old:HBRUSH; pen:HPEN;

  begin

    brush:=CreateSolidBrush($484848);

    old:=SelectObject(PanelDC,brush);

    pen:=SelectObject(PanelDC,GetStockObject(NULL_PEN));

    Windows.RoundRect(PanelDC,x,y,x+114,y+76,19,19);

    SelectObject(PanelDC,pen);SelectObject(PanelDC,old);DeleteObject(brush);

    Box(x-6,y+32,5,14,Grid); Box(x+115,y+32,5,14,Grid);

    unitIdx:=1;
    if num=1 then unitIdx:=0 else if num=2 then unitIdx:=BrakeCarCount-1;
    dc:=Green; if DoorMotion[unitIdx].r>0 then dc:=Amber;
    if not Nodes[unitIdx].Connected then dc:=Red;

    if head then Box(x+38,y,39,5,dc)

    else begin Box(x+16,y,38,5,dc); Box(x+60,y,38,5,dc) end;

    dc:=Green; if DoorMotion[unitIdx].l>0 then dc:=Amber;
    if not Nodes[unitIdx].Connected then dc:=Red;

    if head then Box(x+38,y+71,39,5,dc)

    else begin Box(x+16,y+71,38,5,dc); Box(x+60,y+71,38,5,dc) end;

    CaptionAt(x+25,y+3,4,White,Copy(serial,1,3));

    CaptionAt(x+25,y+17,4,White,Format('%.2d',[num]));

    CaptionAt(x+80,y+10,4,White,FormatFloat('0.0',SalonTemp[unitIdx])+'°C');

    col:=Green; if not Nodes[unitIdx].Control then col:=Red;

    Ring(x+22,y+52,15,col);

    Box(x+12,y+46,20,12,col);

    Box(x+15,y+48,5,4,$484848); Box(x+24,y+48,5,4,$484848);

    Box(x+15,y+59,4,3,col);Box(x+25,y+59,4,3,col);

    if head then begin

      col:=Red;

      if Packs[num].DieselState=dsRunning then col:=Green

      else if Packs[num].DieselState<>dsOff then col:=Amber;

      Ring(x+57,y+52,15,col); Motor(x+57,y+52,col);

    end;

    col:=Grid;
    if Max(Nodes[unitIdx].TC[0],Nodes[unitIdx].TC[1])>0.1 then col:=Amber;

    if Parked or Air.Emergency then col:=Red;

    Ring(x+92,y+52,15,col);Ring(x+92,y+52,10,col);Ring(x+92,y+52,3,col);

  end;

  procedure NavKey(left,w:Integer;const labelText:string;selected:Boolean);
  begin
    if selected then Box(left+1,525,w-2,61,$007400) else Box(left+1,525,w-2,61,$202020);
    Frame(left+1,525,w-2,61,$474747);
    CaptionAt(left+w div 2,545,0,White,labelText)
  end;

  procedure Footer;

  var x,y,j,h:integer; t:Double;

  begin

    if PanelPage=3 then begin
      NavKey(0,160,'1   Основное',(EngineTab=1) and not FuelPage);
      NavKey(160,160,'3   Диагностика',(EngineTab=3) and not FuelPage);
      NavKey(320,160,'2   Масло / ОЖ',EngineTab=2);
      if EngineTab<>2 then NavKey(480,240,'7   Силовая установка',FuelPage);
      if EngineTab=2 then begin
        NavKey(480,120,'4  ПЖД 1',HeatRequest[1]);NavKey(600,120,'5  ПЖД 2',HeatRequest[2])
      end;
      NavKey(720,80,'С',False);Exit
    end;
    if (PanelPage=5) and PVUOpen then begin
      NavKey(0,160,'ВЫБ',PVUEditing);NavKey(160,160,'ВВОД',False);NavKey(720,80,'С',False);Exit
    end;
    if PanelPage in [7,9] then begin
      if PanelPage=7 then begin
        NavKey(0,240,'1   Режим работы',ClimateEdit=1);
        NavKey(240,240,'2   Сдвиг уставки',ClimateEdit=2)
      end;
      NavKey(560,80,'',False);NavKey(640,80,'',False);NavKey(720,80,'С',False);
      for h:=0 to 17 do begin
        Box(600-h,545+h,2*h+1,1,Grid);Box(680-h,562-h,2*h+1,1,Grid)
      end;
      Exit
    end;
    y:=554;

    for j:=0 to 9 do begin

      x:=j*80+36;

      Frame(j*80+1,525,78,61,$474747);

      if j<9 then CaptionAt(x+31,565,4,Grid,IntToStr(j+1));

      case j of

      0:begin

        Stroke(x-16,y+15,x+13,y-14,6,Grid);

        Ring(x+12,y-11,6,Grid); Box(x+13,y-19,9,7,0);

        Stroke(x-14,y-14,x+15,y+15,6,Grid);

        Stroke(x-18,y-8,x-7,y-18,8,Grid);

      end;

      1:begin

        Box(x-18,y-16,16,33,Grid);Box(x+1,y-16,16,33,Grid);

        Box(x-15,y-13,10,15,0);Box(x+4,y-13,10,15,0);

      end;

      2:begin

        Frame(x-16,y-10,32,23,Grid);Motor(x,y,Grid);

        Box(x-21,y-6,4,16,Grid); Box(x+17,y-5,5,13,Grid);

        Box(x-8,y-15,16,3,Grid);

      end;

      3:begin Ring(x,y,17,Grid);Ring(x,y,11,Grid);Ring(x,y,5,Grid) end;

      4:begin

        Frame(x-22,y-11,44,23,Grid);

        for h:=0 to 4 do Box(x-18+h*8,y-7,5,13,Grid);

        Box(x-17,y+12,9,4,Grid);Box(x+8,y+12,9,4,Grid);

      end;

      5:begin

        Stroke(x+9,y-17,x-6,y+1,8,Grid);Stroke(x-7,y,x+7,y,6,Grid);

        Stroke(x+6,y,x-11,y+17,6,Grid);

      end;

      6:for h:=0 to 5 do begin

        t:=h*Pi/3;

        Stroke(x,y,x+Round(19*Sin(t)),y+Round(19*Cos(t)),2,Grid);

        Ring(x+Round(10*Sin(t)),y+Round(10*Cos(t)),3,Grid);

      end;

      7:begin Ring(x,y,19,Grid);CaptionAt(x,y-16,2,Grid,'Б') end;

      8:begin

        Box(x-21,y-13,42,27,Grid);

        Stroke(x-21,y-12,x,y+4,2,0);Stroke(x,y+4,x+21,y-12,2,0);

        Stroke(x-21,y+13,x-5,y,2,0);Stroke(x+21,y+13,x+5,y,2,0);

      end;

      9:CaptionAt(x+4,y-17,2,Grid,'С');

      end;

    end;

  end;

  procedure Dial;

  var j,r:integer; px,py:Double;

  begin

    for j:=0 to 140 do begin

      a:=(135+j*270/140)*Pi/180;

      px:=Cos(a);py:=Sin(a);

      if (j>=limit) and (limit>0) then

        Stroke(398+Round(121*px),280+Round(121*py),

               398+Round(130*px),280+Round(130*py),5,$0000B3);

      r:=129;

      if j mod 5=0 then r:=124;

      if j mod 10=0 then r:=119;

      Stroke(398+Round(r*px),280+Round(r*py),398+Round(136*px),280+Round(136*py),1,Grid);

      if j mod 10=0 then

        CaptionAt(398+Round(103*px),271+Round(103*py),4,$AAAAAA,IntToStr(j));

    end;

    CaptionAt(398,224,0,Grid,'V');

    CaptionAt(398,319,4,Grid,'км/ч');

    CaptionAt(398,346,1,Green,IntToStr(SpeedSetting));

    CaptionAt(398,380,1,White,'0.0'); // MFDU_S_WHITE_DIGIT in RRS

    i:=v; if i>140 then i:=140;

    a:=(135+i*270/140)*Pi/180;

    for j:=-1 to 1 do if j<>0 then

      Stroke(398+Round(27*Cos(a)-j*7*Sin(a)),280+Round(27*Sin(a)+j*7*Cos(a)),

             398+Round(132*Cos(a)),280+Round(132*Sin(a)),2,Red);

    Ring(398,280,27,Red);

    CaptionAt(398,263,2,White,IntToStr(v));

  end;

  function StateText(b:Boolean):string;

  begin if b then Result:='ВКЛ' else Result:='ВЫКЛ' end;

  function Phase(id:Integer):string;

  begin

    case Packs[id].DieselState of

      dsPriming:Result:='ПРОКАЧКА';

      dsCranking:Result:='СТАРТЕР';

      dsRunning:Result:='РАБОТА';

    else Result:='ОСТАНОВЛЕН' end;

  end;

  procedure Row(n:Integer;const name,value:string;clr:Cardinal);

  var top:Integer;

  begin

    top:=157+n*50;

    Box(15,top+40,770,1,$383838);

    CaptionAt(188,top+7,0,White,name);

    CaptionAt(570,top+7,0,clr,value);

  end;

  procedure Flag(n:Integer;const name:string;b:Boolean);

  var color:Cardinal;

  begin

    color:=Grid;if b then color:=Green;

    Row(n,name,StateText(b),color);

  end;

  procedure Journal;
  var j,k,top:Integer;color:Cardinal;
  begin
    CaptionAt(51,59,0,Grid,'Дата');CaptionAt(153,59,0,Grid,'Время');
    CaptionAt(226,59,0,Grid,'Тип');CaptionAt(521,59,0,Grid,'Описание сообщения');
    Box(0,80,800,2,Grid);Box(0,466,800,2,Grid);
    for j:=0 to 15 do begin
      k:=LogTop+j;if k>High(History) then Break;
      top:=82+24*j;color:=White;
      if k=LogIndex then begin Box(0,top,800,24,Grid);color:=0 end;
      with History[k] do begin
        CaptionAt(51,top+2,4,color,Day);CaptionAt(153,top+2,4,color,Stamp);
        if FaultID=0 then CaptionAt(226,top+2,4,color,'И') else CaptionAt(226,top+2,4,color,'А');
        CaptionAt(524,top+2,4,color,Text)
      end
    end;
    Box(102,57,1,409,Grid);Box(201,57,1,409,Grid);Box(249,57,1,409,Grid);
    if Length(History)>0 then with History[LogIndex] do begin
      CaptionAt(140,481,0,Grid,'Возникло');CaptionAt(250,481,0,Green,Stamp);
      CaptionAt(525,481,0,Grid,'Статус');
      if FaultID=0 then CaptionAt(667,481,0,Green,'СООБЩЕНИЕ')
      else if Active then CaptionAt(667,481,0,Red,'НЕ УСТРАНЁН')
      else CaptionAt(667,481,0,Green,'УСТРАНЁН')
    end;
    Footer
  end;

  procedure CarTable;
  const labels:array[4..6,0..5] of string=(
    ('Давления в ТЦ (КП1/КП2/КП3/КП4), МПа','Питательная магистраль, МПа','Тормозная магистраль, МПа','Запасный резервуар, МПа','Компрессор','Тормоз удержания'),
    ('Связь с вагоном','Цепи управления','Преобразователь','Освещение','Компрессор','Двери'),
    ('Ток заряда/разряда АКБ 24 В, А','Ток заряда/разряда АКБ 110 В, А','Напряжение АКБ 24 В, В','Напряжение АКБ 110 В, В','Ток фазы А, А','Ток фазы Б, А'));
  var k,r,xx,yy,n,w:Integer;value:string;ink:Cardinal;head:Boolean;
    procedure status(onState:Boolean);
    begin
      value:=StateText(onState);if onState then ink:=Green else ink:=Grid
    end;
  begin
    n:=EnsureRange(BrakeCarCount,1,3);w:=768 div n;
    for r:=0 to 5 do begin
      yy:=150+r*61;CaptionAt(400,yy,0,Grid,labels[PanelPage,r]);
      for k:=0 to n-1 do with Nodes[k] do begin
        xx:=16+w*k+w div 2;Frame(xx-w div 2+3,yy+22,w-6,31,$494949);
        head:=(k=0) or (k=n-1);ink:=White;value:='-';
        case PanelPage of
          4:case r of
            0:value:=Format('%.3f / %.3f / %.3f / %.3f',[TC[0]*0.0980665,TC[0]*0.0980665,TC[1]*0.0980665,TC[1]*0.0980665]);
            1:value:=FormatFloat('0.000',Main*0.0980665);
            2:value:=FormatFloat('0.000',BP*0.0980665);
            3:value:=FormatFloat('0.000',Reserve*0.0980665);
            4:status(Pump);
            5:status(HoldingBrake)
          end;
          5:case r of
            0:status(Connected);1:status(Control);2:status(Converter);
            3:status((AnalogSignal[SIGNAL_SALON_LIGHT]>0) and (U110>77));
            4:status(Pump);
            5:if DoorMotion[k].l+DoorMotion[k].r>0 then begin value:='ОТКРЫТЫ';ink:=Amber end
              else begin value:='ЗАКРЫТЫ';ink:=Green end
          end;
          6:case r of
            0:if head then value:=FormatFloat('0.00',I24);
            1:value:=FormatFloat('0.00',I110);
            2:if head then value:=FormatFloat('0.00',U24);
            3:value:=FormatFloat('0.00',U110);
            4:value:=FormatFloat('0.00',PhaseA);
            5:value:=FormatFloat('0.00',PhaseB)
          end
        end;
        if not Connected then begin value:='НЕТ СВЯЗИ';ink:=Red end;
        CaptionAt(xx,yy+27,4,ink,value)
      end
    end
  end;

  procedure DieselTable;
  const labels:array[0..6] of string=('Скорость двигателя, об/мин','Текущее значение ретардера, %',
    'Состояние ДВС','Задание частоты, об/мин','Наполнение ГДТ, %','Напряжение генератора, В','Давление масла, бар');
  var j,k,x,y:Integer;txt:string;col:Cardinal;
  begin
    for j:=0 to 6 do begin
      y:=118+57*j;
      CaptionAt(400,y,0,Grid,labels[j]);
      for k:=1 to 2 do begin
        x:=100+200*k;col:=White;
        case j of
          0:txt:=IntToStr(Round(PackRPM(k)));
          1:txt:=IntToStr(Round(100*Packs[k].y_gb));
          2:begin txt:=Phase(k);if Packs[k].DieselState=dsRunning then col:=Green end;
          3:txt:=IntToStr(Round(Packs[k].n_ref));
          4:txt:=IntToStr(Round(100*Packs[k].y_gt));
          5:txt:=FormatFloat('0.0',Nodes[(k-1)*(BrakeCarCount-1)].GenV);
          6:txt:=FormatFloat('0.0',10*Packs[k].oil_pressure)
        end;
        Frame(x-96,y+23,192,29,$494949);
        CaptionAt(x,y+27,4,col,txt)
      end
    end
  end;

  procedure PVUTable;
  var j,x,pick:Integer;clr:Cardinal;txt:string;
  begin
    pick:=PackChoice;if PVUEditing then pick:=PVUPending;
    CaptionAt(400,157,1,White,'ДВС');
    for j:=1 to 2 do begin
      x:=176+224*(j-1);
      clr:=Grid;txt:='ШТАТНО';
      if (pick<>0) and (pick<>j) then begin clr:=Red;txt:='ОТКЛЮЧЕН' end;
      Frame(x+6,205,212,80,clr);
      CaptionAt(x+112,233,0,clr,txt);
      if PVUEditing and (PVUColumn=j) then Frame(x+1,200,222,90,Cyan)
    end;
    CaptionAt(400,345,0,White,'ВЫБ   /   V         <   >         ВВОД   /   Enter');
    CaptionAt(400,399,0,Cyan,'Управление: '+PackName)
  end;

  {$I RA3SkifScreen.inc}
  procedure FluidTable;
  const labels:array[0..9] of string=('Моторное масло, °C','Давление масла, МПа','Уровень масла, %','ОЖ двигателя, °C','ОЖ радиатора, °C','Уровень ОЖ, %','Термостат / вентилятор, %','ПЖД','Мощность на валу, кВт','Состояние');
  var k,r,yy:Integer;v:string;ink:Cardinal;
  begin
    for k:=1 to 2 do CaptionAt(250+200*k,150,0,Cyan,VehicleNo((k-1)*(BrakeCarCount-1)));
    for r:=0 to 9 do begin
      yy:=183+33*r;
      Box(15,yy-5,770,1,$383838);
      CaptionAt(174,yy,0,Grid,labels[r]);
      for k:=1 to 2 do with Packs[k] do begin
        ink:=White;
        case r of
          0:v:=FormatFloat('0.0',OilC);
          1:begin v:=FormatFloat('0.000',oil_pressure);if OilWarn then ink:=Amber;if PressureTrip then ink:=Red end;
          2:begin v:=IntToStr(Round(100*OilLevel));if OilLevel<0.55 then ink:=Red end;
          3:begin v:=FormatFloat('0.0',WaterC);if WarningHot then ink:=Amber;if Overheat then ink:=Red end;
          4:v:=FormatFloat('0.0',RadiatorC);
          5:begin v:=IntToStr(Round(100*WaterLevel));if WaterLevel<0.55 then ink:=Red end;
          6:v:=Format('%d / %d',[Round(100*Thermostat),Round(100*FanDuty)]);
          7:if Burner then begin v:='НАГРЕВ';ink:=Green end else if Preheat then v:='ОЖИДАНИЕ'
            else if HeatRequest[k] then begin v:='БЛОКИРОВКА';ink:=Amber end else v:='ОТКЛ';
          8:v:=FormatFloat('0.0',ShaftKW);
          9:begin
            ink:=Red;
            if Overheat then v:='СТОП ОЖ' else if PressureTrip then v:='ДАВЛЕНИЕ'
            else if (OilLevel<0.55) or (WaterLevel<0.55) then v:='УРОВЕНЬ'
            else if WarningHot then begin v:='ПЕРЕГРЕВ';ink:=Amber end
            else begin v:=Phase(k);ink:=Cyan end
          end
        end;
        CaptionAt(250+200*k,yy,0,ink,v)
      end
    end
  end;

  procedure SubPage;

  var j,x:Integer; clr:Cardinal; txt:string;

  begin

    case PanelPage of

    1:begin

      ElectricalPage
    end;
    2:begin

      Flag(0,'Цепи управления дверями',Breakers[28]);

      Flag(1,'Подножки',StepsOn and Breakers[28]);

      for j:=0 to Min(2,BrakeCarCount-1) do begin
        txt:='Вагон '+Copy(serial,1,3);
        if j=0 then txt:=txt+'01' else if j=BrakeCarCount-1 then txt:=txt+'02' else txt:=txt+'03';
        if not Nodes[j].Connected then Row(2+j,txt,'НЕТ СВЯЗИ',Red)
        else if DoorMotion[j].l+DoorMotion[j].r>0 then
          Row(2+j,txt,Format('Л %d%%   П %d%%',[Round(100*DoorMotion[j].l),Round(100*DoorMotion[j].r)]),Amber)
        else Row(2+j,txt,'ЗАКРЫТО',Green)
      end;
      Flag(5,'Разрешение открытия',(Abs(ReadSpeedKPH)<0.5) and Breakers[28]);

      Row(6,'Управление','T / Y     Закрыть   Shift + T / Y',Cyan);

    end;

    3:begin

      if FuelPage then begin
        Row(0,'Остаток топлива, л',Format('%.1f    /    %.1f',[Packs[1].FuelLitres,Packs[2].FuelLitres]),Grid);
        Row(1,'Наддув, бар изб.',Format('%.2f    /    %.2f',[1.8*Packs[1].Boost,1.8*Packs[2].Boost]),Cyan);
        Row(2,'Расход, л/ч',Format('%.2f    /    %.2f',[Packs[1].FlowLph,Packs[2].FlowLph]),White);
        Row(3,'Израсходовано, л',Format('%.3f    /    %.3f',[Packs[1].UsedLitres,Packs[2].UsedLitres]),White);
        Row(4,'Масло ГП, °C',Format('%.1f    /    %.1f',[Packs[1].GBTemp,Packs[2].GBTemp]),Cyan);
        Row(5,'Масло ГП, МПа',Format('%.2f    /    %.2f',[Packs[1].GBPressure,Packs[2].GBPressure]),White);
        Row(6,'Износ, %',Format('%.5f    /    %.5f',[100*Packs[1].Wear,100*Packs[2].Wear]),White)
      end else if EngineTab=1 then DieselTable else if EngineTab=2 then FluidTable else begin
      for j:=0 to 2 do begin

        x:=135+j*265;

        clr:=Grid; if j=PackChoice then clr:=Green;

        Frame(x-129,154,257,236,clr);

        if j=0 then begin

          CaptionAt(x,175,0,clr,'ОБА ДИЗЕЛЯ');

          CaptionAt(x,224,4,White,'ВЫБОР ГРУППЫ');

          CaptionAt(x,260,1,Cyan,IntToStr(Ord(Packs[1].DieselState=dsRunning)+Ord(Packs[2].DieselState=dsRunning))+' / 2');

          CaptionAt(x,306,4,Grid,'В РАБОТЕ');

          CaptionAt(x,351,4,White,'Выбор   K');

        end else begin

          CaptionAt(x,175,0,clr,'МТУ   '+Copy(serial,1,3)+'0'+IntToStr(j));

          if Packs[j].DieselState=dsRunning then clr:=Green else clr:=Amber;

          CaptionAt(x,211,0,clr,Phase(j));

          CaptionAt(x,248,1,Cyan,IntToStr(Round(PackRPM(j)))+' об/мин');

          CaptionAt(x,298,0,White,'Масло   '+FormatFloat('0.000',Packs[j].oil_pressure)+' МПа');

          CaptionAt(x,341,0,White,'ГДТ   '+IntToStr(Round(Packs[j].y_gt*100))+' %');

        end;

      end;

      Frame(7,405,385,68,Green);Frame(406,405,385,68,Red);

      CaptionAt(200,424,1,Green,'ПУСК   P'); CaptionAt(600,424,1,Red,'СТОП   O');

      txt:=PackName;

      if (MessageUntil<>0) and (Integer(MessageUntil-GetTickCount)>0) then txt:=CabMessage;

      CaptionAt(400,485,0,Amber,txt);

    end;

    end;
    4..6:if (PanelPage=5) and PVUOpen then PVUTable else CarTable;
    7:begin
      case SalonMode of
        0:txt:='АВТО';1:txt:='ОХЛАЖДЕНИЕ';2:txt:='ОТОПЛЕНИЕ';else txt:='ВЕНТИЛЯЦИЯ'
      end;
      Row(0,'Режим работы салонов',txt,Cyan);
      Row(1,'Сдвиг уставки',FormatFloat('0.0',SalonOffset)+' °C',Cyan);
      for j:=0 to Min(2,BrakeCarCount-1) do begin
        if Nodes[j].Connected then Row(2+j,'Салон   '+IntToStr(j+1),FormatFloat('0.0',SalonTemp[j])+' °C',White)
        else Row(2+j,'Салон   '+IntToStr(j+1),'НЕТ СВЯЗИ',Red)
      end;
      Row(5,'Температура кабины',FormatFloat('0.0',TempCab)+' °C',Cyan);
      Row(6,'Уставка кабины',FormatFloat('0.0',ClimateTarget)+' °C',White)
    end;
    8:begin
      if ReservePage then begin
        Row(0,'1   Переход',VehicleNo(Network.CabIndex),Cyan);
        Row(1,'2   Подпитка 380 В',TieStatus(True),Green);
        Row(2,'3   Подпитка 110 В',TieStatus(False),Green);
        Flag(3,'4   Аварийное управление',EmergencyKey);
        Flag(4,'5   Стояночный тормоз',Parked);
        Flag(5,'6   Резерв управления',BackupMode);
        if (MessageUntil<>0) and (Integer(MessageUntil-GetTickCount)>0) then CaptionAt(400,469,0,Amber,CabMessage)
        else CaptionAt(400,469,0,Grid,'8   Вернуться к индикации')
      end else begin
      Dial;
      if RA3ENLabel<>'' then CaptionAt(151,172,0,Grid,'АЛС-ЕН   '+RA3ENLabel)
      else CaptionAt(151,172,0,Grid,'АЛС');
      txt:='НЕТ КОДА'; clr:=Grid;

      if LampCode='W' then begin txt:='БЕЛЫЙ'; clr:=White end;

      if LampCode='R' then begin txt:='КРАСНЫЙ'; clr:=Red end;

      if LampCode='RY' then begin txt:='КРАСНО-ЖЁЛТЫЙ'; clr:=Amber end;

      if LampCode='Y' then begin txt:='ЖЁЛТЫЙ'; clr:=Amber end;

      if Copy(LampCode,1,1)='G' then begin
        if (ENTable<>0) and (ENCount>0) then txt:=ENPattern else txt:='ЗЕЛЁНЫЙ';
        clr:=Green
      end;

      if not Breakers[15] then txt:='ОТКЛЮЧЕН';

      CaptionAt(151,203,0,clr,txt);
      CaptionAt(151,249,0,Red,'V доп.');
      CaptionAt(151,278,3,Red,IntToStr(limit));
      CaptionAt(151,353,0,Grid,'ЭПК');
      if EPKSelected then CaptionAt(151,381,1,Green,'ВКЛ') else CaptionAt(151,381,1,Red,'ВЫКЛ');
      CaptionAt(662,180,0,Grid,'Двери');
      for j:=0 to Min(2,BrakeCarCount-1) do begin
        x:=594+68*j;
        CaptionAt(x,211,0,White,IntToStr(j+1));
        clr:=Grid;if DoorMotion[j].l>0 then clr:=Amber;Box(x-24,241,22,32,clr);
        clr:=Grid;if DoorMotion[j].r>0 then clr:=Amber;Box(x+2,241,22,32,clr)
      end;
      if Air.Emergency then CaptionAt(660,311,0,Red,'ЭКСТРЕННОЕ');
      if CabTractionLock then CaptionAt(660,366,0,Red,'ЗАПРЕТ ТЯГИ');
      CaptionAt(666,393,4,Cyan,'8   Управление');
      Frame(12,420,776,89,Grid);
      CaptionAt(400,430,0,Grid,'ТМ                              ТЦ                              УР');
      CaptionAt(400,464,1,White,Format('%.3f             %.3f             %.3f',[Air.Pipe*0.0980665,CylinderMax*0.0980665,Air.Equalizer*0.0980665]))
    end;
    end;
    end;
    Footer;
    if (PanelPage in [3,7]) or ((PanelPage=5) and PVUOpen) then Exit;
    if PanelPage=5 then NavKey(80,80,'2 ПВУ',False);
    Frame((PanelPage-1)*80+1,525,78,61,Green);

  end;

begin

  Box(0,0,MW,MH,0);

  if not DisplayPower then Exit;
  if ChangingEnds then begin
    CaptionAt(400,135,3,Amber,'ПЕРЕХОД');
    CaptionAt(400,223,2,White,'Кабина '+VehicleNo(Network.CabIndex));
    CaptionAt(400,312,2,Cyan,IntToStr(Max(0,300-Integer(GetTickCount-TransferTime) div 1000))+' с');
    CaptionAt(400,441,0,White,'БОРТСЕТЬ ВКЛ   [U]   1-2 с');Exit
  end;
  if not EmergencyKey and (SkifStage<>skReady) then begin StartupScreen;Exit end;

  serial:=Copy(LocNum,Pos('-',LocNum)+1,5);

  serial:=VehicleNo(Network.CabIndex);

  if IndependentDMU and (TrainLast>=1) then v:=Round(Abs(CarState[Network.CabIndex].Axle[0].Rim)*3.6)
  else v:=Round(Abs(ReadSpeedKPH));

  level:=Round(GetRRSHandlePos*100);

  if level< -100 then level:=-100;

  limit:=GetLimitSpeedValue;

  if (limit<0) or (limit>121) or ((limit=0) and not CabMeters.Valid) then limit:=120;

  Box(0,55,800,2,Grid);

  Box(158,0,2,56,Grid); Box(640,0,2,56,Grid);

  CaptionAt(79,3,0,Grid,'№ ВАГОНА');

  CaptionAt(79,27,1,Grid,serial);

  if (PanelPage=3) and FuelPage then CaptionAt(399,13,1,Grid,'Силовая установка')
  else if (PanelPage=5) and PVUOpen then CaptionAt(399,13,1,Grid,'ПВУ')
  else if (PanelPage=3) and (EngineTab=3) then CaptionAt(399,13,1,Grid,'Диагностика ДВС')
  else CaptionAt(399,13,1,Grid,Titles[PanelPage]);

  CaptionAt(720,2,0,Grid,GetCurrentTime);

  CaptionAt(720,29,0,Grid,FormatDateTime('dd.mm.yyyy',Date));

  if PanelPage=9 then begin Journal;Exit end;
  if ((PanelPage=3) and (EngineTab=1)) or ((PanelPage=5) and PVUOpen) then begin
    for i:=1 to 2 do begin
      y:=100+i*200;Box(y-95,61,190,39,Grid);
      CaptionAt(y,69,0,0,Copy(serial,1,3)+'0'+IntToStr(i));
      Ring(y-63,106,6,Grid);Ring(y-45,106,6,Grid);Ring(y+63,106,6,Grid);Ring(y+45,106,6,Grid)
    end;
    SubPage;Exit
  end;
  Box(0,144,800,2,Grid);

  if PanelPage in [4,5,6,7] then begin
    for i:=0 to Min(2,BrakeCarCount-1) do begin
      y:=16+(768 div BrakeCarCount)*(2*i+1) div 2;
      if i=0 then msg:='01' else if i=BrakeCarCount-1 then msg:='02' else msg:='03';
      Box(y-100,79,200,40,Grid);
      CaptionAt(y,87,0,0,Copy(serial,1,3)+msg);
      Ring(y-70,127,7,Grid);Ring(y-50,127,7,Grid);Ring(y+70,127,7,Grid);Ring(y+50,127,7,Grid)
    end
  end else if BrakeCarCount=2 then begin Car(277,62,1,True);Car(409,62,2,True) end else begin
  Car(211,62,1,True);

  Car(343,62,3,False);

  Car(475,62,2,True);end;

  if PanelPage<>0 then begin SubPage; Exit end;

  Box(86,145,2,378,Grid);

  Box(53,161,33,352,$292929);

  if level>0 then Box(54,337-Round(1.76*level),31,Round(1.76*level),$005900)

  else if level<0 then Box(54,337,31,Round(-1.76*level),$006070);

  for i:=-50 to 50 do begin

    y:=337-Round(i*3.52);

    if i mod 10=0 then begin

      Box(39,y,14,2,Grid);

      CaptionAt(19,y-9,4,Grid,IntToStr(i*2));

    end else if i mod 5=0 then Box(43,y,10,1,Grid)

    else Box(47,y,6,1,Grid);

  end;

  if level>0 then CaptionAt(69,240,4,Green,IntToStr(level)+'%')

  else CaptionAt(69,240,4,Green,'0%');

  if level<0 then CaptionAt(69,417,4,Amber,IntToStr(-level)+'%')

  else CaptionAt(69,417,4,Amber,'0%');

  Dial;

  if CabDir=0 then CaptionAt(164,249,3,Cyan,'Н')

  else begin

    Stroke(164,238,164,293,5,Cyan);

    y:=266-28*CabDir;

    Stroke(164,y,148,y+CabDir*18,5,Cyan);

    Stroke(164,y,180,y+CabDir*18,5,Cyan);

  end;

  if not EPKSelected then begin

    Ring(670,181,24,Red); CaptionAt(670,169,0,Red,'ЭПК');

  end;

  if Parked then c:=Red else c:=White;

  Ring(215,365,21,c);

  Box(200,361,31,8,c); Box(199,354,5,21,c); Box(227,354,5,21,c);

  if Emergency or Air.Emergency then begin
    Ring(113,365,19,Red);CaptionAt(113,354,0,Red,'Э')
  end;
  if HoldingBrake or (CylinderMax>0.1) then begin

    Ring(163,365,18,Red); CaptionAt(163,350,2,Red,'С');

    Stroke(144,365,150,358,3,Red);Stroke(182,365,176,372,3,Red);

  end;

  if DieselState=dsRunning then c:=Green

  else if DieselState=dsOff then c:=Red else c:=Amber;

  Engine(756,388,c);
  if (Nodes[0].GenV>100) or (Nodes[BrakeCarCount-1].GenV>100) then begin
    Ring(711,293,18,Green);CaptionAt(711,280,1,Green,'Г')
  end;
  if LeftDoorsOpen or RightDoorsOpen then begin
    Frame(744,277,15,32,Amber);Frame(764,277,15,32,Amber)
  end;
  if Emergency or Air.Emergency then begin
    Frame(189,241,60,37,Red);CaptionAt(218,248,0,Red,'СТОП')
  end;

  if DieselState<>dsRunning then begin

    Frame(684,385,23,14,Red);

    Stroke(685,391,673,385,3,Red);

    Stroke(707,389,720,381,3,Red);

    Box(720,387,4,5,Red);Box(691,379,11,3,Red);

  end;

  Box(87,411,713,2,Grid); Box(227,412,2,110,Grid); Box(655,412,2,110,Grid);

  CaptionAt(121,414,4,White,'Рпм'); CaptionAt(188,414,4,White,'Ртм');

  CaptionAt(121,434,0,Cyan,FormatFloat('0.000',Nodes[Network.CabIndex].Main*0.0980665));

  CaptionAt(188,434,0,Cyan,FormatFloat('0.000',Nodes[Network.CabIndex].BP*0.0980665));

  CaptionAt(121,458,4,White,'ТЦ max'); CaptionAt(188,458,4,White,'ТЦ min');

  CaptionAt(121,478,0,Cyan,FormatFloat('0.000',CylinderMax*0.0980665));

  CaptionAt(188,478,0,Cyan,FormatFloat('0.000',CylinderMin*0.0980665));

  for i:=0 to 1 do begin

    CaptionAt(121+i*67,500,4,White,'МПа');

  end;

  CaptionAt(726,414,4,White,'Температура');

  CaptionAt(726,430,4,White,'кабины');

  // RRS displays signed battery currents.

  CaptionAt(705,445,0,Cyan,FormatFloat('0.0',TempCab));

  CaptionAt(690,466,4,White,'I акб 24');

  CaptionAt(761,466,4,White,'I акб 110');

  CaptionAt(690,482,0,Amber,FormatFloat('0.0',Nodes[Network.CabIndex].I24));

  CaptionAt(761,482,0,Amber,FormatFloat('0.0',Nodes[Network.CabIndex].I110));

  CaptionAt(690,503,4,White,'А'); CaptionAt(761,503,4,White,'А');

  if EmergencyKey then begin
    CaptionAt(670,217,0,Amber,'!  ВНИМАНИЕ');
    CaptionAt(635,279,0,Amber,'БУДо');
    CaptionAt(670,246,4,Amber,'СКИФ-РА ОТКЛ')
  end;
  if BackupMode then CaptionAt(668,354,0,Amber,'РЕЗЕРВ');
  if Network.Request380 then CaptionAt(678,273,4,Green,'380 В '+TieStatus(True));
  if Network.Request110 then CaptionAt(676,300,4,Green,'110 В '+TieStatus(False));
  msg:=MPFault;

  if NeedNeutral then msg:='КМ В НОЛЬ';

  if (MessageUntil<>0) and (Integer(MessageUntil-GetTickCount)>0) then msg:=CabMessage;

  if DieselState=dsPriming then msg:='ПОДАЧА ТОПЛИВА';

  if DieselState=dsCranking then msg:='ПУСК ДИЗЕЛЯ';

  if LeftDoorsOpen or RightDoorsOpen then msg:='ДВЕРИ ОТКРЫТЫ';

  if Parked then msg:='СТОЯНОЧНЫЙ ТОРМОЗ';

  if not Breakers[4] then msg:='НЕТ ПИТАНИЯ ГИДРОПЕРЕДАЧИ';

  if (DieselState=dsOff) and (StartBlock<>'') and (GetRRSHandlePos=0) then begin
    CaptionAt(441,426,0,Red,'ЗАПУСК ДВС ЗАПРЕЩЕН');
    msg:=StartBlock
  end;
  if Packs[1].OilWarn or Packs[2].OilWarn then msg:='110029   ДАВЛЕНИЕ МАСЛА';
  if Packs[1].OilHot or Packs[2].OilHot then msg:='110143   ТЕМПЕРАТУРА МАСЛА';
  if Packs[1].WarningHot or Packs[2].WarningHot then msg:='ПЕРЕГРЕВ ОЖ';
  if Packs[1].Overheat or Packs[2].Overheat then msg:='ПЕРЕГРЕВ ОЖ   ОСТАНОВ ДВС';
  if Packs[1].PressureTrip or Packs[2].PressureTrip then msg:='ДАВЛЕНИЕ МАСЛА   ОСТАНОВ ДВС';
  if v>limit then msg:='ПРЕВЫШЕНИЕ СКОРОСТИ';

  if Emergency or (RRS_mode_pos=-2) then msg:='ЭКСТРЕННОЕ ТОРМОЖЕНИЕ';

  if msg<>'' then begin

    Frame(231,416,420,102,Red);

    CaptionAt(441,453,0,Amber,msg);

  end;

  Footer;

end;



procedure UpdateMFDU;

var tick: Cardinal; prev: Integer; fresh: Boolean;

begin

  tick := GetTickCount;

  if (ScreenTex<>0) and (tick-LastPaint<100) then Exit;

  LastPaint := tick;

  if (PanelDC=0) and not InitPanel then Exit;

  PaintPanel;

  GdiFlush;
  if (AirTraceInterval=100) and DisplayPower and FileExists(PRoot+'inspect_mfdu.txt') then
    if SysUtils.DeleteFile(PRoot+'inspect_mfdu.txt') then
      with TFileStream.Create(PRoot+'mfdu'+IntToStr(PanelPage)+'.bgr',fmCreate) do
      try WriteBuffer(PanelBits^,MW*MH*3) finally Free end;

  glGetIntegerv(GL_TEXTURE_BINDING_2D,@prev);

  fresh := (ScreenTex=0) or (not glIsTexture(ScreenTex));

  if fresh then glGenTextures(1,@ScreenTex);

  if ScreenTex=0 then Exit;

  glBindTexture(GL_TEXTURE_2D,ScreenTex);

  if fresh then begin

    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);

    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);

    glTexImage2D(GL_TEXTURE_2D,0,GL_RGB,MW,MH,0,GL_BGR,GL_UNSIGNED_BYTE,PanelBits);

  end else glTexSubImage2D(GL_TEXTURE_2D,0,0,0,MW,MH,GL_BGR,GL_UNSIGNED_BYTE,PanelBits);

  // Rebuild only at the panel refresh rate, never per draw call.
  if Assigned(glGenerateMipmap) then begin
    glGenerateMipmap(GL_TEXTURE_2D);
    if fresh then begin
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR_MIPMAP_LINEAR);
      glTexParameterf(GL_TEXTURE_2D,GL_TEXTURE_LOD_BIAS,-0.35);
      if ActualMaxAniso>1 then
        glTexParameterf(GL_TEXTURE_2D,GL_TEXTURE_MAX_ANISOTROPY_EXT,ActualMaxAniso);
    end;
  end;
  glBindTexture(GL_TEXTURE_2D,prev);

end;

