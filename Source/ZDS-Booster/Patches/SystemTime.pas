unit SystemTime;
interface
uses Windows, Variables, SysUtils, EngineUtils;
procedure ApplySystemTimeOverride;
implementation
const
  ClockSlot55 = $34AEF0;  // RVA in Launcher 55.008
  Hour55 = $8C08034;
var
  Accepted: PDouble;
  LastWindows, LastWritten: Double;
  LastTick: Cardinal;

procedure ApplySystemTimeOverride;
var base:Cardinal;slot:PCardinal;clock:PDouble;st:TSystemTime;
    current,local,delta,shown:Double;h,m,s:Integer;
begin
  if not InitSystemTimeEnable then begin Accepted:=nil;Exit end;
  if ZDSVersion<>55 then Exit;
  base:=GetModuleHandle(nil);
  if (base=0) or (not SameText(ExtractFileName(ParamStr(0)),'Launcher.exe')) then Exit;
  slot:=PCardinal(base+ClockSlot55);
  if IsBadReadPtr(slot,SizeOf(Cardinal)) then Exit;
  clock:=PDouble(slot^);
  if (clock=nil) or IsBadWritePtr(clock,SizeOf(Double)) then Exit;
  current:=clock^;
  if not ((current>=0) and (current<86400.0*365)) then Exit;
  if clock<>Accepted then begin
    if IsBadReadPtr(Pointer(base+Hour55),12) then Exit;
    h:=PInteger(base+Hour55)^;m:=PInteger(base+Hour55+4)^;s:=PInteger(base+Hour55+8)^;
    if (h<0) or (m<0) or (m>59) or (s<0) or (s>59) then Exit;
    shown:=(h mod 24)*3600+m*60+s;
    delta:=Abs(current-Int(current/86400)*86400-shown);
    if (delta>2) and (delta<86398) then Exit;
  end;
  GetLocalTime(st);
  local:=st.wHour*3600.0+st.wMinute*60.0+st.wSecond+st.wMilliseconds*0.001;
  delta:=Int(current/86400)*86400;
  if (clock=Accepted) and (LastWindows>86340) and (local<60) and
     (Cardinal(GetTickCount-LastTick)<120000) and (current>=86400) and
     (Int(current/86400)=Int(LastWritten/86400)) then delta:=delta+86400;
  if slot^<>Cardinal(clock) then Exit;
  clock^:=delta+local;
  if Accepted<>clock then AddToLogFile('DGLEngine_Log.txt','SystemTime: Windows local time synchronized');
  Accepted:=clock;LastWritten:=delta+local;LastWindows:=local;LastTick:=GetTickCount
end;
end.
