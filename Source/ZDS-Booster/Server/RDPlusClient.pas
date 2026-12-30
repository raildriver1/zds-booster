unit RDPlusClient;
interface
uses Windows, SysUtils;
const
  RDCount=9;
  RDChecking=1; RDOnline=2; RDLocal=3; RDStopping=4;
type
  TRDPacket=packed record
    State,Stop,Size,Pro: Longint;
    Address:array[0..95] of AnsiChar;
    Modules:array[0..4095] of Byte;
  end;
  PRDPacket=^TRDPacket;
function RDState(I:Integer):Integer;
function RDData(I:Integer):PRDPacket;
function RDAddress(I:Integer):string;
procedure RDToggle(I:Integer);
implementation
type TRDSession=record
  Proc,Mapping:THandle;
  Data:PRDPacket;
  Error:Integer;
end;
var Sessions:array[0..RDCount-1] of TRDSession;
procedure ReleaseSession(var S:TRDSession);
begin
  if S.Data<>nil then begin
    InterlockedExchange(S.Data^.Stop,1);
    UnmapViewOfFile(S.Data);
    S.Data:=nil
  end;
  if S.Mapping<>0 then CloseHandle(S.Mapping);
  if S.Proc<>0 then CloseHandle(S.Proc);
  S.Mapping:=0;S.Proc:=0
end;
function RDState(I:Integer):Integer;
begin
  with Sessions[I] do begin
    Result:=Error;
    if Data=nil then Exit;
    Result:=InterlockedCompareExchange(Data^.State,0,0);
    if WaitForSingleObject(Proc,0)=WAIT_OBJECT_0 then begin
      if Data^.Stop<>0 then Result:=0 else if Result>=0 then Result:=-6;
      ReleaseSession(Sessions[I]);Error:=Result;Exit
    end;
    if Data^.Stop<>0 then Result:=RDStopping else if Result=0 then Result:=RDChecking
  end
end;
function RDData(I:Integer):PRDPacket;
begin Result:=Sessions[I].Data end;
function RDAddress(I:Integer):string;
var j:Integer;
begin
  Result:='';
  if not (RDState(I) in [RDOnline,RDLocal]) then Exit;
  with Sessions[I].Data^ do begin
    for j:=0 to High(Address) do begin
      if Address[j]=#0 then Break;
      Result:=Result+Address[j]
    end
  end
end;
procedure RDToggle(I:Integer);
var id:TGUID; key,dir,exe,cmd:string; si:TStartupInfo;pi:TProcessInformation;st:Integer;
begin
  st:=RDState(I);
  with Sessions[I] do begin
    if st>0 then begin InterlockedExchange(Data^.Stop,1);Exit end;
    ReleaseSession(Sessions[I]);
    Error:=-7;
    dir:=ExtractFilePath(ParamStr(0))+'booster\';
    exe:=dir+'RailDriverPlus.exe';
    if not FileExists(exe) or not FileExists(dir+'RDSim.dll') then Exit;
    Error:=-8;
    if CreateGUID(id)<>0 then Exit;
    key:=GUIDToString(id);
    Mapping:=CreateFileMapping(INVALID_HANDLE_VALUE,nil,PAGE_READWRITE,0,SizeOf(TRDPacket),PChar('Local\RailDriverPlus-'+key));
    if (Mapping=0) or (GetLastError=ERROR_ALREADY_EXISTS) then begin ReleaseSession(Sessions[I]);Exit end;
    Data:=MapViewOfFile(Mapping,FILE_MAP_WRITE,0,0,SizeOf(TRDPacket));
    if Data=nil then begin ReleaseSession(Sessions[I]);Exit end;
    FillChar(si,SizeOf(si),0);si.cb:=SizeOf(si);
    cmd:='"'+exe+'" --booster '+IntToStr(GetCurrentProcessId)+' '+IntToStr(I)+' '+key;
    UniqueString(cmd);
    if not CreateProcess(PChar(exe),PChar(cmd),nil,nil,False,CREATE_NO_WINDOW,nil,PChar(dir),si,pi) then
    begin ReleaseSession(Sessions[I]);Exit end;
    CloseHandle(pi.hThread);Proc:=pi.hProcess;Error:=0
  end
end;
procedure StopAll;
var i:Integer;
begin for i:=0 to High(Sessions) do ReleaseSession(Sessions[i]) end;
initialization
finalization
  StopAll;
end.
