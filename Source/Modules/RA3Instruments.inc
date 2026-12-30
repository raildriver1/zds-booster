// The simulator draws its own graphs in F1. Keep its units, margins and
// profile while feeding both numbers and bars from the RA3 contact model.
function RA3ForceValue(row:Integer):Double;
begin
  with RailReport do case row of
    0:Result:=Tension;
    1:Result:=Abs(Rolling);
    2:Result:=Profile;
    3:Result:=Traction;
    4:Result:=Braking;
    5:Result:=Resultant;
    else Result:=0
  end
end;

procedure AdjustRA3Line(var x1,x2:Integer;y:Integer);
var row,centre,len:Integer;
begin
  if not Air.Active or not IndependentDMU or (RailReport.Mass<=0) or
    (y<65) or (y>140) or ((y-65) mod 15<>0) then Exit;
  centre:=(InitResX*3) div 4;
  if Abs(x1-centre)>1 then Exit;
  row:=(y-65) div 15;
  len:=Round(RA3ForceValue(row)*Integer(InitResX)/1600);
  if len>centre-6 then len:=centre-6;
  if len<centre-Integer(InitResX)+6 then len:=centre-Integer(InitResX)+6;
  x2:=x1-len
end;

procedure RA3RouteLabel(x,y:Integer;var s:string);
const Prefix:array[0..5] of string=('Натяжение','Сопротивление','Сила профиля','Сила тяги','Тормозная сила','Результирующая сила');
var k,i:Integer;t:string;
begin
  if (Length(s)<5) or not Air.Active then Exit;
  if Pos('Нештатные ситуации:',s)=1 then begin
    t:=Copy(s,Length('Нештатные ситуации:')+1,255);
    k:=Pos('Неисправности:',t);
    if k>0 then Delete(t,k,Length(t));
    t:=','+StringReplace(t,' ','',[rfReplaceAll])+',';
    Air.WagonBrakeFault:=Pos(',30,',t)>0;
    Exit
  end;
  if not IndependentDMU or (RailReport.Mass<=0) then Exit;
  if (x=43) and (y=5) and (Pos('тонн',s)>0) then
    s:=Format('%.1f т',[RailReport.Mass])
  else if (x=43) and (y=20) and (Pos('вагон',s)>0) then
    s:=Format('%d ваг.',[TrainLast+1])
  else if (Pos('ВР лок-ва:',s)=1) or (Pos('ВР хвоста:',s)=1) then begin
    k:=0;t:='Головной';
    if Pos('ВР хвоста:',s)=1 then begin k:=BrakeCarCount-1;t:='Хвостовой' end;
    with Nodes[k] do s:=Format('%s  ТМ=%.2f  ЗР=%.2f  ТЦ1=%.2f  ТЦ2=%.2f  СТ=%.2f',[t,BP,Reserve,TC[0],TC[1],ParkPipe])
  end
  else if (x=0) and (Pos('Ускорение=',s)=1) then
    s:=Format('Ускорение= %.3fм/с^2',[RailReport.Acceleration])
  else if (x=0) and (Pos('Фактическая скорость=',s)=1) then
    s:=Format('Фактическая скорость= %dкм/ч',[Round(Abs(CarState[0].V)*3.6)])
  else if (Pos('UR=',s)=1) and (Pos('RPM=',s)>0) then
    s:=Format('UR=%.2f TM=%.2f KM=%d%% RPM=%d Fuel/Hour=%.1f',[Air.Equalizer,Air.Pipe,Round(GetRRSHandlePos*100),Round(PackRPM(1)),Packs[1].FlowLph])
  else if (x>Integer(InitResX) div 2) then begin
    for i:=0 to 5 do if Pos(Prefix[i]+'=',s)=1 then begin
      s:=Prefix[i]+'= '+IntToStr(Round(RA3ForceValue(i)))+'кН';
      Exit
    end
  end
end;
