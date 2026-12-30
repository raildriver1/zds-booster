// RailDriver+ runs outside the simulator. The menu only selects a device
// and renders the address and QR modules returned by its session.
const
  RDNames:array[0..RDCount-1] of string=(
    'БИЛ-ПОМ','БЛОК Free','БЛОК Pro','КЛУБ-У БИЛ-В Free','КЛУБ-У БИЛ-В Pro',
    'КЛУБ-У БИЛ-УТ Pro','САУТ-ЦМ/485','Манометры','Профиль пути');
var
  RDTab:Boolean=False;
  RDSelected:Integer=0;

function RDLabel(st:Integer):string;
begin
  case st of
    0:Result:='Прибор выключен';
    RDChecking:Result:='Проверка и запуск...';
    RDOnline:Result:='Подключите телефон к сети ПК';
    RDLocal:Result:='Нет локальной сети. Доступ с ПК';
    RDStopping:Result:='Остановка...';
    -1:Result:='Лицензия не найдена';
    -2:Result:='Не удалось проверить лицензию';
    -3:Result:='Порт занят или недоступен';
    -4:Result:='Проверка среды не пройдена';
    -5:Result:='RD+ не видит ZDSimulator';
    -7:Result:='Нет RD+ или RDSim.dll в booster';
    -8:Result:='Не удалось запустить RD+';
    else Result:='Сервер RD+ недоступен'
  end
end;

procedure RDTabs;
var a:Integer;
begin
  a:=Round(255*RenderWindow.Alpha);
  DrawModernLanguageButton(50,14,144,36,'ZDS Booster',a,not RDTab,HoverFor(50,14,144,36));
  DrawModernLanguageButton(202,14,162,36,'RailDriver+',a,RDTab,HoverFor(202,14,162,36))
end;

procedure RDPanel;
var x,y,i,r,st,ax,ay,n,m,bx,by,u,v,first,clr:Integer;
    p:PRDPacket; labelText:string;
  procedure Centered(yy:Integer;const s:string;color:Integer;sz:Single);
  begin
    DrawModernText(x+480-GetTextWidth(0,s,sz) div 2,y+yy,s,color,255,sz)
  end;
begin
  x:=(InitResX-656) div 2;y:=Max(58,(InitResY-460) div 2);
  DrawRectangle2D(0,0,InitResX,InitResY,COLOR_SHADOW,120,True);
  DrawSoftShadow2D(x,y,656,460,18,16,6,COLOR_SHADOW,130);
  DrawRoundRect2D(x,y,656,460,18,COLOR_BACKGROUND,255);
  DrawModernText(x+24,y+17,'RailDriver+',COLOR_ON_SURFACE,255,1.05);
  DrawModernText(x+24,y+51,'Приборы',COLOR_SECONDARY_LABEL,255,0.72);
  for i:=0 to RDCount-1 do begin
    r:=y+80+i*40;st:=RDState(i);
    if i=RDSelected then clr:=COLOR_PRIMARY else
      clr:=LerpColor(COLOR_SURFACE,COLOR_SURFACE_VARIANT,HoverFor(x+18,r,271,36));
    DrawRoundRect2D(x+18,r,271,36,8,clr,255);
    DrawModernText(x+30,r+8,RDNames[i],COLOR_ON_SURFACE,255,0.76);
    if st<>0 then begin
      if (st=RDOnline) or (st=RDLocal) then clr:=COLOR_SUCCESS
      else if st<0 then clr:=$5252FF else clr:=$45CBFF;
      DrawPill2D(x+263,r+13,10,10,clr,255)
    end
  end;
  DrawRoundRect2D(x+306,y+16,332,428,14,COLOR_SURFACE,255);
  st:=RDState(RDSelected);p:=RDData(RDSelected);
  Centered(36,RDNames[RDSelected],COLOR_ON_SURFACE,0.94);
  if st<0 then clr:=$7373FF else clr:=COLOR_SECONDARY_LABEL;
  Centered(73,RDLabel(st),clr,0.72);
  if (st=RDOnline) and (p<>nil) then begin
    n:=p^.Size;
    if (n>=21) and (n<=64) then begin
      m:=225 div (n+8);bx:=x+480-n*m div 2;by:=y+216-n*m div 2;
      DrawRectangle2D(bx-4*m,by-4*m,(n+8)*m,(n+8)*m,$FFFFFF,255,True);
      for v:=0 to n-1 do begin
        u:=0;
        while u<n do begin
          first:=u;
          while (u<n) and (p^.Modules[v*n+u]<>0) do Inc(u);
          if u>first then DrawRectangle2D(bx+first*m,by+v*m,(u-first)*m,m,0,255,True);
          Inc(u)
        end
      end
    end
  end else begin
    Centered(182,'RailDriver+',COLOR_LINK,1.2);
    if st=0 then Centered(226,'Включите прибор для получения QR',COLOR_ON_SURFACE,0.69)
    else if st=-1 then Centered(226,'Оформите лицензию на сайте',COLOR_ON_SURFACE,0.72)
    else if st=-3 then Centered(226,'Проверьте порт в настройках RD+',COLOR_ON_SURFACE,0.69)
  end;
  if (st=RDOnline) or (st=RDLocal) then begin
    Centered(332,RDAddress(RDSelected),COLOR_LINK,0.82);
    if (p<>nil) and (p^.Pro<>0) then Centered(359,'Лицензия подтверждена',COLOR_SUCCESS,0.68)
  end else Centered(332,'rail-driver.ru',COLOR_LINK,0.82);
  ax:=x+357;ay:=y+388;
  if st=RDChecking then labelText:='Отменить'
  else if st=RDStopping then labelText:='Остановка...'
  else if st>0 then labelText:='Выключить'
  else if st<0 then labelText:='Повторить' else labelText:='Включить';
  DrawModernLanguageButton(ax,ay,246,39,labelText,255,st<=0,HoverFor(ax,ay,246,39))
end;

procedure RDClick(mx,my:Integer);
var i,x,y:Integer;
begin
  x:=(InitResX-656) div 2;y:=Max(58,(InitResY-460) div 2);
  for i:=0 to RDCount-1 do
    if InRect(mx,my,x+18,y+80+i*40,271,36) then begin RDSelected:=i;Exit end;
  if InRect(mx,my,x+357,y+388,246,39) then begin RDToggle(RDSelected);Exit end;
end;

