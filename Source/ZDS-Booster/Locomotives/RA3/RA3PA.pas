unit RA3PA;
// Cab intercom. A dedicated worker owns capture. The game controls playback.
// The BASS callback consumes a bounded queue. No file or network output.
interface
uses Windows, SysUtils, Classes, Math, MMSystem, ActiveX;
var
  PAEnabled:Boolean;
  PADevice:string;
  PAArmed,PAOnAir,PAPlaying,PAWaiting:Boolean;
  PAStatus:string;
  PARecorded:Integer;
procedure PAEnumerate(names:TStrings);
function PADeviceOK(const name:string):Boolean;
procedure PAFrame(held,powered:Boolean;now:Cardinal;gain,pan:Single);
procedure PAReplay;
procedure PAArm;
procedure PAStop(clear:Boolean);
procedure PAShutdown;
procedure PAOutput(dst:Pointer;count:Integer);
{$IFDEF RA3QA}
var TestAudioIn,TestFail:Boolean;
    TestDelayMS,TestLimitMS:Cardinal;
    PAOpens,PACloses:Integer;
    PATestPeak,PATestChunks,PAReceived:Integer;
{$ENDIF}
implementation
const
  Rate=16000;
  Block=320; // 20 ms
  Buffers=16;
  MaxVoice=45*Rate;
  Mask=8191;
type
  TBlock=array[0..Block-1] of SmallInt;
  TStereo=array[0..1048575] of SmallInt;
  PStereo=^TStereo;
var
  Handle:HWAVEIN;
  Hdr:array[0..Buffers-1] of TWaveHdr;
  Data:array[0..Buffers-1] of TBlock;
  Prepared,Head:Integer;
  Clip:array of SmallInt;
  Cursor,SincePlay:Integer;
  Ring:array[0..Mask] of SmallInt;
  Put,Take,Prev,RoomPos:Integer;
  Room:array[0..831] of Single;
  Low,High,LP,Env,Last,GLeft,GRight:Single;
  Lock:TRTLCriticalSection;
  WasHeld,Started,Alternate:Boolean;
  DownAt,LastPoll:Cardinal;
  OpenName:string;
  // Worker owns WinMM and prepared buffers exclusively. Only the short
  // mailbox operations below may acquire InputLock. No driver calls under it.
  InputLock:TRTLCriticalSection;
  Wake,Worker:THandle;
  Quitting,Wanted:Boolean;
  Serial,Heartbeat,AudioPoll:Cardinal;
  Target,Failure:string;
  Raw:array[0..15] of record data:TBlock;n:Integer end;
  First,Pending:Integer;
  {$IFDEF RA3QA}
  OpenTick:Cardinal;
  {$ENDIF}

type
  TPAKey=packed record fmt:TGUID;pid:Cardinal end;
  TPAValue=packed record vt:Word;reserved:array[1..3] of Word;str:PWideChar;tail:Cardinal end;
  IPAStore=interface(IUnknown)
    function GetCount(out n:Cardinal):HRESULT;stdcall;
    function GetAt(idx:Cardinal;out key:TPAKey):HRESULT;stdcall;
    function GetValue(const key:TPAKey;out value:TPAValue):HRESULT;stdcall;
  end;
  IPAEndpoint=interface(IUnknown)
    function Activate(const iid:TGUID;ctx:Cardinal;opts:Pointer;out obj:IUnknown):HRESULT;stdcall;
    function OpenPropertyStore(mode:Cardinal;out store:IPAStore):HRESULT;stdcall;
  end;
  IPAEnum=interface(IUnknown)
    function EnumAudioEndpoints(flow,mask:Cardinal;out obj:IUnknown):HRESULT;stdcall;
    function GetDefaultAudioEndpoint(flow,role:Cardinal;out dev:IPAEndpoint):HRESULT;stdcall;
    function GetDevice(id:PWideChar;out dev:IPAEndpoint):HRESULT;stdcall;
  end;
const
  EnumClass:TGUID='{BCDE0395-E52F-467C-8E3D-C4579291692E}';
  EnumIntf:TGUID='{A95664D2-9614-4F35-A746-DE8DB63617E6}';
  NameKey:TGUID='{A45C254E-DF1C-4EFD-8020-67D146A850E0}';
function PAClearProp(var v:TPAValue):HRESULT;stdcall;external 'ole32.dll' name 'PropVariantClear';
function EndpointID(i:Integer):WideString;
var bytes:Cardinal;
begin
  Result:='';bytes:=0;
  if (waveInMessage(i,$0812,Cardinal(@bytes),0)<>0) or (bytes<4) or (bytes>8192) then Exit;
  SetLength(Result,bytes div 2);
  if waveInMessage(i,$0811,Cardinal(PWideChar(Result)),bytes)<>0 then Result:=''
  else Result:=PWideChar(Result)
end;
function LongName(i:Integer;const provider:IPAEnum):string;
var id:WideString;device:IPAEndpoint;props:IPAStore;key:TPAKey;v:TPAValue;
begin
  Result:='';if provider=nil then Exit;
  id:=EndpointID(i);if id='' then Exit;
  key.fmt:=NameKey;key.pid:=14;FillChar(v,SizeOf(v),0);
  if (provider.GetDevice(PWideChar(id),device)>=0) and
     (device.OpenPropertyStore(0,props)>=0) and (props.GetValue(key,v)>=0) then
    try if (v.vt=31) and (v.str<>nil) then Result:=Trim(string(WideString(v.str)))
    finally PAClearProp(v) end
end;
function EndPoint(i:Integer):string;
var caps:TWaveInCaps;
begin
  Result:='';
  if waveInGetDevCaps(i,@caps,SizeOf(caps))=0 then Result:=Trim(StrPas(caps.szPname))
end;
procedure PAEnumerate(names:TStrings);
var i,k:Integer;s,n:string;hr:HRESULT;provider:IPAEnum;
begin
  names.Clear;names.AddObject('',TObject(-1));
  hr:=CoInitialize(nil);
  try
   CoCreateInstance(EnumClass,nil,CLSCTX_INPROC_SERVER,EnumIntf,provider);
   for i:=0 to Integer(waveInGetNumDevs)-1 do begin
    s:=LongName(i,provider);if s='' then s:=EndPoint(i);if s='' then Continue;
    n:=s;k:=1;
    while names.IndexOf(n)>=0 do begin Inc(k);n:=s+' #'+IntToStr(k) end;
    names.AddObject(n,TObject(i))
   end
  finally provider:=nil;if hr>=0 then CoUninitialize end
end;
function FindDevice(const name:string;var dev:Cardinal):Boolean;
var list:TStringList;i:Integer;
begin
  dev:=WAVE_MAPPER;
  Result:=waveInGetNumDevs>0;
  if not Result or (name='') then Exit;
  list:=TStringList.Create;
  try
    PAEnumerate(list);i:=list.IndexOf(name);Result:=i>0;
    if Result then dev:=Cardinal(list.Objects[i])
  finally list.Free end
end;
procedure FormatVoice(var fmt:TWaveFormatEx);
begin
  FillChar(fmt,SizeOf(fmt),0);fmt.wFormatTag:=WAVE_FORMAT_PCM;
  fmt.nChannels:=1;fmt.wBitsPerSample:=16;fmt.nSamplesPerSec:=Rate;
  fmt.nBlockAlign:=2;fmt.nAvgBytesPerSec:=Rate*2
end;
function PADeviceOK(const name:string):Boolean;
var dev:Cardinal;fmt:TWaveFormatEx;
begin
  FormatVoice(fmt);
  Result:=FindDevice(name,dev) and (waveInOpen(nil,dev,@fmt,0,0,WAVE_FORMAT_QUERY)=0)
end;

procedure Drain;
begin
  EnterCriticalSection(Lock);
  try
    Take:=0;Put:=0;Prev:=0;Alternate:=False;RoomPos:=0;
    FillChar(Room,SizeOf(Room),0);FillChar(Ring,SizeOf(Ring),0)
  finally LeaveCriticalSection(Lock) end;
  Low:=0;High:=0;LP:=0;Last:=0;Env:=0
end;
procedure CloseInput;
var i:Integer;
begin
  if Handle<>0 then begin
    waveInReset(Handle);
    for i:=0 to Prepared-1 do waveInUnprepareHeader(Handle,@Hdr[i],SizeOf(TWaveHdr));
    waveInClose(Handle);Handle:=0;Prepared:=0
  end;
  FillChar(Data,SizeOf(Data),0)
end;
procedure CancelInput;
begin
  EnterCriticalSection(InputLock);
  try
    Inc(Serial);Wanted:=False;Target:='';Failure:='';
    Pending:=0;First:=0;FillChar(Raw,SizeOf(Raw),0)
  finally LeaveCriticalSection(InputLock) end;
  if Wake<>0 then SetEvent(Wake);
  PAOnAir:=False;PAWaiting:=False;OpenName:=''
end;

function ActiveRequest(id:Cardinal):Boolean;
begin
  EnterCriticalSection(InputLock);
  try
    Result:=Wanted and (id=Serial) and not Quitting;
    if Result then Result:=Cardinal(GetTickCount-Heartbeat)<1000
  finally LeaveCriticalSection(InputLock) end;
  {$IFNDEF RA3QA}
  // Do not continue to capture behind a modal window.
  if Result then Result:=(GetAsyncKeyState(VK_LBUTTON) and $8000)<>0;
  {$ENDIF}
end;
procedure Enqueue(id:Cardinal;const samples:TBlock;n:Integer);
var i:Integer;
begin
  EnterCriticalSection(InputLock);
  try
    if not Wanted or (id<>Serial) then Exit;
    if Pending=Length(Raw) then begin
      First:=(First+1) mod Length(Raw);Dec(Pending)
    end;
    i:=(First+Pending) mod Length(Raw);Raw[i].n:=n;
    Move(samples[0],Raw[i].data[0],2*n);Inc(Pending)
  finally LeaveCriticalSection(InputLock) end
end;

procedure PAStop(clear:Boolean);
begin
  CancelInput;PAStatus:='';
  PAWaiting:=False;WasHeld:=False;Started:=False;PAPlaying:=False;PAArmed:=False;
  Drain;
  if clear then begin
    if Length(Clip)>0 then FillChar(Clip[0],Length(Clip)*2,0);
    SetLength(Clip,0);PARecorded:=0;PAStatus:=''
  end
end;
function OpenInput(id:Cardinal;const name:string;var error:string):Boolean;
var dev:Cardinal;fmt:TWaveFormatEx;i:Integer;
begin
  Result:=False;
  {$IFDEF RA3QA}
  if TestAudioIn then begin
    if TestDelayMS>0 then Sleep(TestDelayMS);
    if TestFail then error:='Микрофон недоступен'
    else Result:=ActiveRequest(id);
    Exit
  end;
  {$ENDIF}
  if not FindDevice(name,dev) then begin error:='Микрофон не найден';Exit end;
  if not ActiveRequest(id) then Exit;
  FormatVoice(fmt);
  if waveInOpen(@Handle,dev,@fmt,0,0,CALLBACK_NULL)<>0 then begin
    Handle:=0;error:='Микрофон недоступен. Проверьте доступ Windows';Exit
  end;
  error:='Ошибка запуска микрофона';
  Head:=0;Prepared:=0;FillChar(Hdr,SizeOf(Hdr),0);
  for i:=0 to Buffers-1 do begin
    Hdr[i].lpData:=PChar(@Data[i,0]);Hdr[i].dwBufferLength:=SizeOf(TBlock);
    if waveInPrepareHeader(Handle,@Hdr[i],SizeOf(TWaveHdr))<>0 then Exit;
    Inc(Prepared);
    if waveInAddBuffer(Handle,@Hdr[i],SizeOf(TWaveHdr))<>0 then Exit
  end;
  if ActiveRequest(id) then Result:=waveInStart(Handle)=0
end;
procedure PAReplay;
begin
  if PAOnAir or PAWaiting then Exit;
  Drain;PAArmed:=False;
  if PAPlaying then begin PAPlaying:=False;PAStatus:='Повтор остановлен';Exit end;
  if PARecorded=0 then begin PAStatus:='Сначала запишите объявление';Exit end;
  Cursor:=0;SincePlay:=0;PAPlaying:=True;PAStatus:='Повтор объявления'
end;
procedure PAArm;
begin
  if PAOnAir or PAWaiting then Exit;
  PAPlaying:=False;Drain;PAArmed:=not PAArmed;
  if PAArmed then PAStatus:='Запись готова. Удерживайте микрофон'
  else PAStatus:='Запись отключена'
end;
procedure Push(const samples:array of SmallInt;n:Integer;offset:Integer=0);
var i:Integer;x,v,g:Single;
begin
  // Speech band, light compression and saturation of a carriage amplifier.
  EnterCriticalSection(Lock);
  try
    for i:=0 to n-1 do begin
      x:=samples[offset+i]/32768;
      High:=0.912*(High+x-Last);Last:=x;
      Low:=Low+0.74*(High-Low);LP:=LP+0.69*(Low-LP);
      Env:=Max(Abs(LP),0.99946*Env);
      g:=Min(4.0,0.42/(Env+0.024))*Min(1.0,Env*410);
      v:=LP*g;v:=v/(1+0.76*Abs(v));
      if ((Put+1) and Mask)=Take then Take:=(Take+1) and Mask;
      Ring[Put]:=Round(30000*v);Put:=(Put+1) and Mask
    end
  finally LeaveCriticalSection(Lock) end
end;
procedure Deliver(const samples:TBlock;n:Integer);
begin
  if PAArmed then begin
    n:=Min(n,MaxVoice-PARecorded);
    if n>0 then Move(samples[0],Clip[PARecorded],n*2);
    Inc(PARecorded,n)
  end;
  Push(samples,n)
end;
procedure PollInput(id,now:Cardinal;var error:string);
var i,n:Integer;
{$IFDEF RA3QA}
    sample:TBlock;
{$ENDIF}
begin
  {$IFDEF RA3QA}
  if TestAudioIn then begin
    for i:=0 to Block-1 do sample[i]:=Round(3600*Sin(2*Pi*650*i/Rate));
    while Cardinal(now-AudioPoll)>=20 do begin
      Enqueue(id,sample,Block);Inc(AudioPoll,20);Inc(PATestChunks)
    end;
    Exit
  end;
  {$ENDIF}
  for i:=1 to Buffers do begin
    if Hdr[Head].dwFlags and WHDR_DONE=0 then Break;
    n:=Min(Block,Integer(Hdr[Head].dwBytesRecorded div 2));
    if n>0 then begin
      {$IFDEF RA3QA} Inc(PAReceived,n); {$ENDIF}
      Enqueue(id,Data[Head],n);AudioPoll:=now
    end;
    Hdr[Head].dwBytesRecorded:=0;
    if waveInAddBuffer(Handle,@Hdr[Head],SizeOf(TWaveHdr))<>0 then begin
      error:='Микрофон отключён';Exit
    end;
    Head:=(Head+1) mod Buffers
  end;
  if Cardinal(now-AudioPoll)>4000 then error:='Нет данных с микрофона'
end;
procedure RunCapture(id:Cardinal;const name:string;var error:string);
begin
  if not ActiveRequest(id) then Exit;
  try
    if not OpenInput(id,name,error) then Exit;
    AudioPoll:=GetTickCount;
    {$IFDEF RA3QA}OpenTick:=AudioPoll;Inc(PAOpens);{$ENDIF}
    error:='';
    while ActiveRequest(id) do begin
      {$IFDEF RA3QA}
      if (TestLimitMS<>0) and (Cardinal(GetTickCount-OpenTick)>=TestLimitMS) then Break;
      {$ENDIF}
      PollInput(id,GetTickCount,error);
      if error<>'' then Break;
      WaitForSingleObject(Wake,5)
    end
  finally
    CloseInput;
    {$IFDEF RA3QA}Inc(PACloses);{$ENDIF}
  end
end;
function CaptureProc(param:Pointer):Integer;
var id:Cardinal;name,error:string;go:Boolean;
begin
  Result:=0;
  while True do begin
    EnterCriticalSection(InputLock);
    try
      if Quitting then Exit;
      go:=Wanted;id:=Serial;name:=Target
    finally LeaveCriticalSection(InputLock) end;
    if not go then begin WaitForSingleObject(Wake,INFINITE);Continue end;
    error:='';
    try
      RunCapture(id,name,error)
    except
      on E:Exception do error:='Ошибка драйвера микрофона'
    end;
    EnterCriticalSection(InputLock);
    try
      if Wanted and (id=Serial) then begin
        Wanted:=False;
        if error='' then error:='Микрофон выключен';
        Failure:=error
      end
    finally LeaveCriticalSection(InputLock) end
  end
end;

// Called on engine shutdown only. Releasing a button, pausing and opening
// settings cancel the current generation immediately without joining.
procedure PAShutdown;
begin
  PAStop(True);
  if Worker<>0 then begin
    EnterCriticalSection(InputLock);
    try Quitting:=True finally LeaveCriticalSection(InputLock) end;
    SetEvent(Wake);WaitForSingleObject(Worker,INFINITE);
    CloseHandle(Worker);Worker:=0;Quitting:=False
  end;
  if Wake<>0 then begin CloseHandle(Wake);Wake:=0 end
end;
procedure RequestInput;
var threadID:Cardinal;
begin
  Started:=True;
  if Wake=0 then Wake:=CreateEvent(nil,False,False,nil);
  if (Wake<>0) and (Worker=0) then
    Worker:=BeginThread(nil,0,@CaptureProc,nil,0,threadID);
  if Worker=0 then begin
    PAWaiting:=False;PAStatus:='Не удалось запустить микрофон';Exit
  end;
  OpenName:=PADevice;PAStatus:='Микрофон · подключение';
  EnterCriticalSection(InputLock);
  try
    Inc(Serial);Target:=OpenName;Failure:='';First:=0;Pending:=0;
    Heartbeat:=GetTickCount;Wanted:=True
  finally LeaveCriticalSection(InputLock) end;
  SetEvent(Wake)
end;
procedure ReceiveInput;
var i,n:Integer;chunk:TBlock;error:string;
begin
  for i:=1 to Length(Raw) do begin
    n:=0;
    EnterCriticalSection(InputLock);
    try
      Heartbeat:=GetTickCount;error:=Failure;
      if (Pending>0) and (error='') then begin
        n:=Raw[First].n;
        Move(Raw[First].data[0],chunk[0],2*n);
        FillChar(Raw[First],SizeOf(Raw[First]),0);
        First:=(First+1) mod Length(Raw);Dec(Pending)
      end
    finally LeaveCriticalSection(InputLock) end;
    if error<>'' then begin
      CancelInput;PAArmed:=False;PAStatus:=error;Drain;Exit
    end;
    if n=0 then Break;
    if not PAOnAir then begin
      PAWaiting:=False;PAOnAir:=True;PAStatus:='Микрофон · в эфире';
      if PAArmed then begin
        SetLength(Clip,MaxVoice);PARecorded:=0;PAStatus:='Идёт запись · до 45 с'
      end
    end;
    Deliver(chunk,n);
    if PAArmed and (PARecorded>=MaxVoice) then Break
  end
end;

procedure PAFrame(held,powered:Boolean;now:Cardinal;gain,pan:Single);
var n:Integer;
begin
  if not PAEnabled or not powered or (Started and (OpenName<>PADevice)) then begin
    if WasHeld or PAArmed or PAPlaying or PAOnAir or (not PAEnabled and (PARecorded>0)) or (GLeft<>0) then begin
      PAStop(not PAEnabled);GLeft:=0;GRight:=0
    end;
    Exit
  end;
  GLeft:=gain*(1-0.65*pan);GRight:=gain*(1+0.65*pan);
  if held and not WasHeld then begin
    PAPlaying:=False;Drain;DownAt:=now;PAWaiting:=True;Started:=False;
    PAStatus:='Микрофон · удерживайте 0,3 с'
  end;
  if held and not Started and (Cardinal(now-DownAt)>=300) then RequestInput;
  if held and Started and (PAWaiting or PAOnAir) then ReceiveInput;
  if PAOnAir and (not held or (PAArmed and (PARecorded>=MaxVoice))) then begin
    CancelInput;
    if PAArmed then begin
      PAArmed:=False;PAStatus:=Format('Записано %.1f с · кнопка «Повтор»',[PARecorded/Rate])
    end else PAStatus:='Микрофон выключен'
  end;
  if not held and WasHeld then begin
    if PAWaiting then begin CancelInput;PAStatus:='' end;
    Started:=False
  end;
  WasHeld:=held;
  if PAPlaying then begin
    if SincePlay=0 then begin LastPoll:=now;SincePlay:=1;n:=2*Block end
    else begin n:=Min(4096,Integer(Min(250,Integer(Cardinal(now-LastPoll))))*16);LastPoll:=now end;
    n:=Min(n,PARecorded-Cursor);
    if n>0 then Push(Clip,n,Cursor);
    Inc(Cursor,n);
    if Cursor>=PARecorded then begin PAPlaying:=False;PAStatus:='Повтор завершён' end
  end
end;
procedure PAOutput(dst:Pointer;count:Integer);
var i,k,x,y:Integer;v,echo:Single;data:PStereo;
begin
  if (count<=0) or (count>524288) then Exit;
  data:=dst;
  EnterCriticalSection(Lock);
  try
    if (Take=Put) and (Prev=0) and not Alternate then Exit;
    for i:=0 to count-1 do begin
      x:=0;
      if Take<>Put then x:=Ring[Take];
      if Alternate then begin
        if Take<>Put then Take:=(Take+1) and Mask;
        Prev:=x
      end else x:=(x+Prev) div 2;
      Alternate:=not Alternate;
      echo:=Room[RoomPos];Room[RoomPos]:=x;
      RoomPos:=(RoomPos+1) mod Length(Room);
      v:=x+0.16*echo;
      k:=2*i;y:=data^[k]+Round(v*GLeft);
      data^[k]:=EnsureRange(y,-32767,32767);
      {$IFDEF RA3QA}
      PATestPeak:=Max(PATestPeak,Abs(Round(v*GLeft)));
      {$ENDIF}
      y:=data^[k+1]+Round(v*GRight);
      data^[k+1]:=EnsureRange(y,-32767,32767)
    end
  finally LeaveCriticalSection(Lock) end
end;
initialization
  InitializeCriticalSection(Lock);InitializeCriticalSection(InputLock);
finalization
  PAShutdown;DeleteCriticalSection(InputLock);DeleteCriticalSection(Lock)
end.