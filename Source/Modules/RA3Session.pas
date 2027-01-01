unit RA3Session;
interface
// The 55.008 route simulator provides section, gauge and ALS services.
// Numeric liveries are scoped to this installation and the active RA-3 selection.
const RA3Type=180301;
      RA3Folder='ra-3';
function FleetNo:string;
function RA3Root:string;
function RA3Relative:string;
function SelectedRA3(id:Integer;const num:string):Boolean;
function IsRA3Session:Boolean;
procedure PrepareRA3;
function RoutePSS:Boolean;
procedure AdvanceProtection(dir:Integer;speed,dt:Double);
procedure InitializeRA3Route;
procedure PublishRA3;
function RouteReady:Boolean;
implementation
uses Windows,SysUtils,Classes,RA3Air,EngineUtils;
var
 ready,matched,lastRB,rbEdge:Boolean;
 protectionTime:Double;
    Number:string;
    CabLiteral:packed record
      refs,len:Integer;
      data:array[0..31] of AnsiChar
    end;
function FleetNo:string;
begin Result:=Number end;
function RA3Relative:string;
begin Result:='data\'+RA3Folder+'\'+Number+'\' end;
function RA3Root:string;
begin Result:=ExtractFilePath(ParamStr(0))+RA3Relative end;
function ValidNumber(const value:string):Boolean;
var i:Integer;dir:string;
begin
 Result:=False;
 if Length(value)<>5 then Exit;
 for i:=1 to 5 do if not (value[i] in ['0'..'9']) then Exit;
 dir:=ExtractFilePath(ParamStr(0))+'data\'+RA3Folder+'\'+value+'\';
 Result:=FileExists(dir+'newcab\objects_data.txt') and DirectoryExists(dir+'newmodel')
end;
// The stock menu leaves the previous type for custom entries. A named
// event lives only while the matching launcher has RA-3 selected.
function LauncherSelected:Boolean;
var ev:THandle;name:WideString;
begin
 name:='Local\ZDS_RA3_'+WideUpperCase(StringReplace(ExtractFilePath(ParamStr(0)),'\','/',[rfReplaceAll]));
 ev:=OpenEventW(SYNCHRONIZE,False,PWideChar(name));
 Result:=False;
 if ev<>0 then try Result:=WaitForSingleObject(ev,0)=WAIT_OBJECT_0 finally CloseHandle(ev) end
end;
const TrainTypeAddr=$0538D93C;
function MatchesGame:Boolean;
begin
 Result:=(GetModuleHandle(nil)=$00400000) and (not IsBadReadPtr(Pointer($74B290),4)) and
    (not IsBadReadPtr(Pointer(TrainTypeAddr),4)) and
    (PCardinal($0046B990)^=$83EC8B55) and (PCardinal($0046A7E8)^=$83EC8B55) and
    (PCardinal($0046AD34)^=$53EC8B55) and (PCardinal($0046AD99)^=$C25D5B5E) and
    (PCardinal($00496D4C)^=$83EC8B55) and (PCardinal($0074B290)^=TrainTypeAddr)
end;
procedure PrepareRA3;
var ini:TStringList;path,tmp,num:string;legacy:Boolean;
begin
 if matched or not SameText(ExtractFileName(ParamStr(0)),'Launcher.exe') then Exit;
 path:=ExtractFilePath(ParamStr(0))+'settings.ini';
 if not FileExists(path) or not MatchesGame then Exit;
 ini:=TStringList.Create;
 try
   ini.LoadFromFile(path);
   num:=Trim(ini.Values['LocNum']);
   legacy:=SameText(Copy(num,1,4),'RA3-');
   if legacy then Delete(num,1,4);
   if not ValidNumber(num) then Exit;
   if not legacy and (StrToIntDef(ini.Values['LocomotiveType'],0)=RA3Type) then begin
     Number:=num;matched:=True;Exit
   end;
   if not legacy and not LauncherSelected then Exit;
   Number:=num;
   ini.Values['LocomotiveType']:=IntToStr(RA3Type);
   ini.Values['LocNum']:=FleetNo;
   tmp:=path+'.ra3-'+IntToStr(GetCurrentProcessId)+'.tmp';
   if FileExists(tmp) then raise Exception.Create('RA3: temporary settings already exist');
   ini.SaveToFile(tmp);
   if not MoveFileEx(PChar(tmp),PChar(path),MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
     RaiseLastOSError;
   PInteger(TrainTypeAddr)^:=RA3Type;
   matched:=True
 finally ini.Free end
end;

const
 cabGauge=$0538C284;
 gauges=$09110D78;
 gaugeCount=$00749A20;
type TAddSwitch=procedure(id,state,key,positions,style,x,y:Integer;scale:Single;caption:Pointer); register;
     TSection=procedure(kind,enable,direction,maxTime,primary,secondary:Integer); register;
     TAddGauge=procedure(id:Integer;scale,value:Single);register;
function RouteReady:Boolean;
begin Result:=ready end;
procedure InitializeRA3Route;
var AddSwitch:TAddSwitch; AddGauge:TAddGauge;AddSection:TSection;id:Integer;cab:AnsiString;
begin
 if ready or not IsRA3Session then Exit;
 if not MatchesGame or (PInteger(TrainTypeAddr)^<>RA3Type) then
    raise Exception.Create('RA3: incompatible ZDS route interface');
 // 55.008 chooses models, sounds and safety equipment before loading the
 // cab. A custom type is absent from its KLUB list and falls back to 3SL2M.
 // Request the same electronic route interface as the KLUB-equipped stock.
 // RA3 still owns the BLOK display and the train protection limits.
 if (PCardinal($0074AEDC)^<>$007498A8) or (PCardinal($0074B378)^<>$007498AC) then
   raise Exception.Create('RA3: incompatible ZDS cab equipment interface');
 PByte($007498A8)^:=1;
 PByte($007498AC)^:=0;
 // Expose a stable Delphi 7 literal, never a heap string owned by the DLL.
 cab:=RA3Folder+'\'+Number;
 CabLiteral.refs:=-1;CabLiteral.len:=Length(cab);
 StrPLCopy(PAnsiChar(@CabLiteral.data[0]),cab,High(CabLiteral.data));
 if PPointer($091D5D24)^=nil then PPointer($091D5D24)^:=@CabLiteral.data[0];
 AddSwitch:=TAddSwitch($46B990);
 AddSwitch(1505,0,Ord('N'),1,0,0,0,1.0,nil);
 PByte(PCardinal($07D22254)^+52*PCardinal($7498E4)^+48)^:=1;
 // Register through the shared gauge constructor; ZDS owns / frees the array.
 id:=PInteger(cabGauge)^;
 
 if id=0 then begin id:=1; PInteger(cabGauge)^:=id end;
 if (id<1) or (id>4095) then raise Exception.Create('RA3: invalid pressure channel');
 AddGauge:=TAddGauge($0046AD34);
 if PInteger(gauges+4*id)^=0 then AddGauge(id,1.0,0.0);
 if PInteger(gauges+32)^=0 then AddGauge(8,1.0,8.0);
 if PShortInt($09110D38)^=0 then begin
   AddSection:=TSection($0046A7E8);
   AddSection(2,0,0,5760000,0,0);
 end;
 // One reference section for the route. RA3Train solves each car and bogie.
 PSingle($09110D3C)^:=23.33;
 PInteger($09110D48)^:=51;
 PSingle($09110678+420)^:=1;
 PSingle($74975C)^:=12;
 PSingle($09008028)^:=0.55; PSingle($0900802C)^:=9.8; PSingle($09008030)^:=2.9;
 PSingle($09004398)^:=-8.5; PSingle($0900439C)^:=-5;
 PDouble($7499F8)^:=0.05;
 ready:=True;
 AddToLogFile('DGLEngine_Log.txt',Format('RA3 native type=%d section=%d gauges=%d',
    [PInteger(TrainTypeAddr)^,PShortInt($09110D38)^,PInteger(gaugeCount)^]))
end;
procedure PublishRA3;
var id,idx:Integer;table:Cardinal;
begin
 if not ready then Exit;
 table:=PCardinal(gauges)^;id:=PInteger(cabGauge)^;
 if (table=0) or (id<1) or (id>4095) then Exit;
 idx:=PInteger(gauges+4*id)^;
 if (idx<1) or (idx>PInteger(gaugeCount)^) then Exit;
 PSingle(table+24*Cardinal(idx)+8)^:=Air.FrontTC
end;
function RoutePSS:Boolean;
begin Result:=ready and (PWord($7499D0)^=1) end;
// Shared route code decoder. It samples the in-game track code every 100 ms.
type TALS=procedure(armed,power,dir:Integer;speed:Single;rb,rbs:Integer;
                    pipe,main:Pointer;monitor,charge:Integer); register;
procedure AdvanceProtection(dir:Integer;speed,dt:Double);
var tick:TALS; main:Cardinal; rb,rbs:Integer;
begin
 if not ready then Exit;
 // Speed indicator and direction are outputs of the RA3 model.
 PSingle($0538C28C)^:=speed;
 if Network.BlockRB and not lastRB then rbEdge:=True;
 lastRB:=Network.BlockRB;
 PShortInt($0538BFD6)^:=dir;
 protectionTime:=protectionTime+dt;
 if protectionTime<0.1 then Exit;
 protectionTime:=protectionTime-0.1;
 if (PCardinal(gauges)^=0) or (PInteger(gauges+32)^<1) or
    (PInteger(gauges+32)^>PInteger(gaugeCount)^) then Exit;
 main:=PCardinal(gauges)^+24*PCardinal(gauges+32)^;
 PSingle(main+8)^:=Air.Main;
 PSingle($09110678+192)^:=Air.Pipe;
 rb:=Ord(rbEdge);rbs:=0;
 if rbEdge and (PByte($749910)^=1) then begin rb:=0;rbs:=1 end;
 rbEdge:=False;
 tick:=TALS($496D4C);
 tick(Ord(Network.BlockArmed and Network.BlockPower),1,dir,speed,rb,rbs,
   Pointer($09110678+184),Pointer(main),1,1);
end;
var known,selected:Boolean;
function SelectedRA3(id:Integer;const num:string):Boolean;
begin Result:=(id=RA3Type) and (Number<>'') and (Trim(num)=Number) end;
function IsRA3Session:Boolean;
var ini:TStringList;path:string;
begin
 if not known then begin
  PrepareRA3;
  path:=ExtractFilePath(ParamStr(0))+'settings.ini';
  ini:=TStringList.Create;
  try
   if FileExists(path) then begin
    ini.LoadFromFile(path);
    selected:=MatchesGame and SelectedRA3(StrToIntDef(Trim(ini.Values['LocomotiveType']),0),ini.Values['LocNum']);
    known:=True
   end
  finally ini.Free end
 end;
 Result:=selected
end;
end.
