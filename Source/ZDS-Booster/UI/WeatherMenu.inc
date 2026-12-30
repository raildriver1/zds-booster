// F12 / WORLD. Positions below are shared between rendering and input.
const
  WeatherTrackLeft = 32;
  WeatherTrackWidth = 246;
  WeatherRow = 51;
  WeatherPanelHeight = 251;
  WeatherCaptions:array[TLanguage,TWeatherChannel] of string=(
    ('Дождь','Снег','Туман','Температура'),
    ('Дощ','Сніг','Туман','Температура'),
    ('Rain','Snow','Fog','Temperature'));
  PrecipCaption:array[TLanguage] of string=('Осадки','Опади','Precipitation');
  WeatherReset:array[TLanguage] of string=('Убрать осадки','Прибрати опади','Clear precipitation');
  WeatherAutoCaption:array[TLanguage] of string=('Авто','Авто','Auto');
  DetachedCaption:array[TLanguage] of string=(
    'Без привязки к локомотиву','Без прив’язки до локомотива','Detach from locomotive');
var
  WeatherDragging:Boolean;
  WeatherDragChannel:TWeatherChannel;

function WeatherHeight:Integer;
begin
  Result:=Round(WeatherPanelHeight*Settings.WeatherSection.AnimProgress)
end;

procedure WeatherDragAt(X:Integer);
var v:Single;
begin
  v:=(X-WorldWindow.X-WeatherTrackLeft)/WeatherTrackWidth;
  if WeatherDragChannel=wcTemp then
    SetWeatherValue(wcTemp,WeatherMinC+Round((WeatherMaxC-WeatherMinC)*v))
  else SetWeatherValue(WeatherDragChannel,Round(v*100))
end;

procedure WeatherMouseDown(X,Y,Top:Integer);
var c:TWeatherChannel;localX,localY,start:Integer;
begin
  localX:=X-WorldWindow.X;localY:=Y-Top;
  if InRect(localX,localY,MARGIN,0,272,ITEM_HEIGHT) then begin
    Settings.WeatherSection.Expanded:=not Settings.WeatherSection.Expanded;
    if Settings.WeatherSection.Expanded then begin
      Settings.NewSkySection.Expanded:=False;
      Settings.MaxVisibleDistanceSection.Expanded:=False
    end;
    Exit
  end;
  if not Settings.WeatherSection.Expanded then Exit;
  Dec(localY,ITEM_HEIGHT+MARGIN);
  if (localY<0) or (localY>=WeatherHeight) then Exit;
  for c:=Low(TWeatherChannel) to High(TWeatherChannel) do begin
    start:=Ord(c)*WeatherRow;
    if (c in [wcFog,wcTemp]) and InRect(localX,localY,169,start+3,56,24) then begin
      ToggleWeatherAuto(c);Exit
    end;
    if InRect(localX,localY,WeatherTrackLeft-10,start+26,WeatherTrackWidth+20,23) then begin
      WeatherDragChannel:=c;
      WeatherDragging:=True;
      WeatherDragAt(X);
      Exit
    end
  end;
  if InRect(localX,localY,WeatherTrackLeft,210,WeatherTrackWidth,30) then ClearWeather
end;

procedure DrawWeatherSection(X,Y,Alpha:Integer;Scale:Single);
var c:TWeatherChannel;left,w,h,top,thumb,track,active,v,xAuto,yAuto:Integer;
    fg,bg:Cardinal;hover,amount:Single;s:string;auto:Boolean;
begin
  hover:=HoverFor(X+MARGIN,Y,272,ITEM_HEIGHT);
  if hover>0.01 then DrawRoundRect2D(X+12,Y,270,ITEM_HEIGHT,8,COLOR_ON_SURFACE,Round(Alpha*0.07*hover));
  DrawModernText(X+Round((MARGIN+4)*Scale),Y+6,PrecipCaption[CurrentLanguage],COLOR_ON_SURFACE,Alpha,0.75);
  DrawModernExpandButton(X+Round(250*Scale),Y+4,Settings.WeatherSection.Expanded,Alpha,hover);
  if WeatherHeight<2 then Exit;
  Inc(Y,Round((ITEM_HEIGHT+MARGIN)*Scale));
  h:=Round(WeatherHeight*Scale);
  DrawSectionPanel(X+Round(POSTFX_BG_X*Scale),Y,Round(POSTFX_BG_W*Scale),h,Alpha);
  if Scale<0.92 then Exit;
  left:=X+Round(WeatherTrackLeft*Scale);w:=Round(WeatherTrackWidth*Scale);
  for c:=Low(TWeatherChannel) to High(TWeatherChannel) do begin
    top:=Y+Round(Ord(c)*WeatherRow*Scale);
    if top+45>Y+h then Break;
    v:=WeatherValue(c);
    if c=wcTemp then begin
      amount:=(v-WeatherMinC)/(WeatherMaxC-WeatherMinC);
      s:=IntToStr(v)+' '+#176+'C';
      if v>0 then s:='+'+s
    end else begin
      amount:=v/100;
      s:=IntToStr(v)+' %'
    end;
    DrawModernText(left,top+6,WeatherCaptions[CurrentLanguage,c],COLOR_ON_SURFACE,Alpha,0.68);
    DrawModernText(left+w-GetTextWidth(0,s,0.65),top+7,s,COLOR_ON_SURFACE,Alpha,0.65);
    if c in [wcFog,wcTemp] then begin
      xAuto:=X+Round(169*Scale);yAuto:=top+4;
      auto:=WeatherAutomatic(c);
      if auto then begin bg:=COLOR_PRIMARY;fg:=COLOR_ON_PRIMARY end
      else begin bg:=COLOR_SURFACE_VARIANT;fg:=COLOR_SECONDARY_LABEL end;
      hover:=HoverFor(xAuto,yAuto,56,22);
      DrawPill2D(xAuto,yAuto,56,22,LerpColor(bg,COLOR_PRIMARY_HOVER,hover*0.45),Alpha);
      s:=WeatherAutoCaption[CurrentLanguage];
      DrawModernText(xAuto+28-GetTextWidth(0,s,0.60) div 2,yAuto+3,s,fg,Alpha,0.60)
    end;
    hover:=HoverFor(left-10,top+26,w+20,23);
    if WeatherDragging and (WeatherDragChannel=c) then hover:=1;
    track:=top+37;
    DrawPill2D(left,track-2,w,4,COLOR_SURFACE_VARIANT,Alpha);
    active:=Round(amount*w);
    if active>=4 then DrawPill2D(left,track-2,active,4,COLOR_PRIMARY,Alpha);
    thumb:=left+active;
    if hover>0.01 then DrawCircle2D_Fill(thumb,track,13,COLOR_PRIMARY,Round(Alpha*hover*0.3));
    DrawCircle2D_Fill(thumb,track,Round(7+2*hover),COLOR_ON_PRIMARY,Alpha)
  end;
  if h>=240 then begin
    hover:=HoverFor(left,Y+210,w,30);
    DrawRoundRect2D(left,Y+210,w,30,7,LerpColor(COLOR_SURFACE_VARIANT,COLOR_PRIMARY,hover*0.75),Alpha);
    s:=WeatherReset[CurrentLanguage];
    DrawModernText(left+(w-GetTextWidth(0,s,0.65)) div 2,Y+216,s,COLOR_ON_SURFACE,Alpha,0.65)
  end
end;
