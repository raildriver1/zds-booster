unit RA3Mix;
// Mono PCM sources -> one stereo stream. Only the producer touches simulator
// data. The BASS callback consumes a small snapshot, never opens files or logs.
interface
uses Windows,SysUtils,Classes,Math;
const
  MixRate=32000; LastBed=115; LastSlot=147;
  cIdle=1;cPower=2;cCrank=3;cStop=4;cPrime=5;cTurbo=6;cBlock=7;
  cPump=8;cFan=9;cSand=10;cEPK=11;cHorn=12;cWhistle=13;
  cKm=14;cRelay=15;cSwitch=16;cToggle=17;cDoor=18;cBeep=19;
  cFill=20;cDump=21;cEmergency=22;cPark=23;cWind=24;cShoe=25;
  cFlange=26;cDoorDrive=27;cRubber=28;cVent=29;cRailA=30;cRailB=31;
  cLatch=32;cWheel=33;cOutIdle=44;cOutPower=45;cHornOn=46;cWhistleOn=47;LastClip=47;
  ClipNames:array[1..LastClip] of string=(
    'disel-work-nominal','disel-work-high','disel-start','disel-stop',
    'fuel_pump','turbo','block','ra3_airmotor','ra3_fan','sand','epk',
    'tifon','svistok','km','relay','switcher','tumbler','passdoor',
    'blok_beep_3','395_2','395_5','395_vypusk','pb_brake','wind','shoe',
    'flange','slide','rubber','vent','joint0','joint1','latch',
    '5-10','10-20','20-30','30-40','40-45','50-60','60-70','70-80',
    '80-90','90-110','120-~','exterior-idle','exterior-load','horn-attack','whistle-attack');
type
  TMixCmd=record
    Clip,Token:Integer;
    Volume,Pan,Pitch,Filter,Attack,Release:Single;
  end;
  TMixFrame=array[0..LastSlot] of TMixCmd;
var
  Scene:TMixFrame;
function BuildBank(const folder,standard:string):Integer;
procedure ClearBank;
procedure OpenScene;
procedure PublishScene;
procedure Bed(slot,clip:Integer;level,pitch,pan,coef:Single;up:Single=0.075;down:Single=0.125);
procedure Strike(clip:Integer;level,pitch,pan,coef:Single);
procedure RenderPCM(dst:Pointer;count:Integer);
implementation
type
  TSample=record
    Data:array of SmallInt;
    Rate:Integer;
  end;
  TPlayState=record
    Id,Token:Integer;
    At:Double;
    Vol,Speed,Pan,Low,Coef:Single;
    Ended:Boolean;
  end;
  TSum=array[0..511] of Single;
  TPCM=array[0..511] of SmallInt;
  PPCM=^TPCM;
var
  Clips:array[1..LastClip] of TSample;
  Lock:TRTLCriticalSection;
  CopyScene:TMixFrame;
  Live:array[0..LastSlot] of TPlayState;
  Counter,NextHit:Integer;
  Locked:Boolean;

function LoadPCM(const path:string;var sample:TSample):Boolean;
var f:TFileStream;code,size,rate,bits:Cardinal;kind,nch,depth:Word;
    offset:Integer;
begin
  Result:=False;
  if not FileExists(path) then Exit;
  try
    f:=TFileStream.Create(path,fmOpenRead or fmShareDenyNone);
    try
      if (f.Size<44) or (f.Size>4194304) then Exit;
      f.ReadBuffer(code,4); if code<>$46464952 then Exit;
      f.Position:=8; f.ReadBuffer(code,4); if code<>$45564157 then Exit;
      rate:=0;
      while f.Position+8<=f.Size do begin
        f.ReadBuffer(code,4); f.ReadBuffer(size,4);
        if (size>4194304) or (f.Position+size>f.Size) then Exit;
        offset:=f.Position+size+(size and 1);
        if code=$20746D66 then begin
          if size<16 then Exit;
          f.ReadBuffer(kind,2); f.ReadBuffer(nch,2); f.ReadBuffer(rate,4);
          f.ReadBuffer(bits,4); f.ReadBuffer(bits,2); f.ReadBuffer(depth,2);
          if (kind<>1) or (nch<>1) or (depth<>16) or (rate<8000) or (rate>96000) then Exit
        end else if (code=$61746164) and (rate>0) and (size>512) and not Odd(size) then begin
          SetLength(sample.Data,size div 2);
          f.ReadBuffer(sample.Data[0],size);sample.Rate:=rate;Result:=True;Exit
        end;
        f.Position:=offset
      end
    finally f.Free end
  except
    SetLength(sample.Data,0)
  end
end;

function BuildBank(const folder,standard:string):Integer;
var i:Integer; suffix:string;
  function TrySource(const dir:string):Boolean;
  begin
    Result:=LoadPCM(dir+'ra3-mix\'+suffix,Clips[i]) or
            LoadPCM(dir+'ra3-head\'+suffix,Clips[i])
  end;
begin
  Result:=0;
  if not Locked then begin InitializeCriticalSection(Lock);Locked:=True end;
  FillChar(Scene,SizeOf(Scene),0);FillChar(CopyScene,SizeOf(CopyScene),0);
  FillChar(Live,SizeOf(Live),0);Counter:=0;NextHit:=LastBed;
  for i:=1 to LastClip do begin
    suffix:=ClipNames[i]+'.wav';
    if TrySource(folder) or (not SameText(folder,standard) and TrySource(standard)) then Inc(Result)
  end
end;
procedure ClearBank;
var i:Integer;
begin
  if Locked then begin DeleteCriticalSection(Lock);Locked:=False end;
  for i:=1 to LastClip do SetLength(Clips[i].Data,0)
end;
procedure OpenScene;
var i:Integer;
begin
  for i:=0 to LastBed do Scene[i].Volume:=0
end;
procedure PublishScene;
begin
  EnterCriticalSection(Lock);
  Move(Scene,CopyScene,SizeOf(Scene));
  LeaveCriticalSection(Lock)
end;
procedure Bed(slot,clip:Integer;level,pitch,pan,coef,up,down:Single);
begin
  if (slot<0) or (slot>LastBed) or (level<0.00005) then Exit;
  Scene[slot].Clip:=clip;Scene[slot].Volume:=level;Scene[slot].Pitch:=pitch;Scene[slot].Pan:=pan;
  Scene[slot].Filter:=coef;Scene[slot].Attack:=up;Scene[slot].Release:=down
end;
procedure Strike(clip:Integer;level,pitch,pan,coef:Single);
begin
  if level<0.0001 then Exit;
  Inc(NextHit);if NextHit>LastSlot then NextHit:=LastBed+1;
  Inc(Counter);
  Scene[NextHit].Clip:=clip;Scene[NextHit].Token:=Counter;
  Scene[NextHit].Volume:=level;Scene[NextHit].Pitch:=pitch;
  Scene[NextHit].Pan:=pan;Scene[NextHit].Filter:=coef;
  Scene[NextHit].Attack:=0.0003;Scene[NextHit].Release:=0.02
end;

procedure AddVoice(var sum:TSum;const cmd:TMixCmd;slot,frames:Integer);
var i,j,k,n:Integer;rate,dRate,volL,volR,dL,dR,t,endVol,endPan,goal,smp,fractional:Single;
    data:PSmallInt;once:Boolean;
begin
  if (cmd.Clip<1) or (cmd.Clip>LastClip) then Exit;
  n:=Length(Clips[cmd.Clip].Data);if n<2 then Exit;
  once:=(slot>LastBed) or (cmd.Clip=cCrank);
  with Live[slot] do begin
    if (cmd.Volume<0.00001) and (Vol<0.00002) then begin
      Id:=0;Vol:=0;Exit
    end;
    if (cmd.Clip<>Id) or (cmd.Token<>Token) then begin
      Id:=cmd.Clip;Token:=cmd.Token;Low:=0;Vol:=0;Ended:=False;
      Pan:=cmd.Pan;Speed:=cmd.Pitch;Coef:=cmd.Filter;At:=0;
      // Independent, repeatable offsets prevent identical axles summing in phase.
      if not once and (Id<>cHorn) and (Id<>cWhistle) then
        At:=Frac(slot*0.61803398875+Id*0.14159)*(n-1)
    end;
    if Ended then begin if cmd.Volume=0 then Id:=0;Exit end;
    t:=cmd.Release;if cmd.Volume>Vol then t:=cmd.Attack;
    endVol:=Vol+(cmd.Volume-Vol)*(1-Exp(-frames/(MixRate*t)));
    if slot>LastBed then begin endVol:=cmd.Volume;Vol:=endVol end;
    t:=1-Exp(-frames/(MixRate*0.031));
    endPan:=Pan+(cmd.Pan-Pan)*t;
    Coef:=Coef+(cmd.Filter-Coef)*t;
    volL:=Vol*Sqrt(1-Pan);volR:=Vol*Sqrt(1+Pan);
    dL:=(endVol*Sqrt(1-endPan)-volL)/frames;
    dR:=(endVol*Sqrt(1+endPan)-volR)/frames;
    goal:=Speed+(cmd.Pitch-Speed)*t;
    rate:=Speed*Clips[Id].Rate/MixRate;
    dRate:=(goal-Speed)*Clips[Id].Rate/(MixRate*frames);
    data:=@Clips[Id].Data[0];
    k:=0;
    for i:=1 to frames do begin
      j:=Trunc(At);fractional:=At-j;
      smp:=PSmallInt(Cardinal(data)+2*Cardinal(j))^;
      if j=n-1 then j:=-1;
      smp:=smp+(PSmallInt(Cardinal(data)+2*Cardinal(j+1))^-smp)*fractional;
      Low:=Low+Coef*(smp-Low);
      sum[k]:=sum[k]+Low*volL;sum[k+1]:=sum[k+1]+Low*volR;
      Inc(k,2);volL:=volL+dL;volR:=volR+dR;
      At:=At+rate;rate:=rate+dRate;
      if At>=n then begin
        if once then begin Ended:=True;Break end;
        At:=At-n
      end
    end;
    Vol:=endVol;Speed:=goal;Pan:=endPan
  end
end;
function Limit(x:Single):SmallInt;inline;
var a:Single;
begin
  a:=Abs(x)-23500;
  if a>0 then begin
    a:=23500+a/(1+a/8200);
    if x<0 then x:=-a else x:=a
  end;
  Result:=Round(x)
end;
procedure RenderPCM(dst:Pointer;count:Integer);
var frame:TMixFrame;sum:TSum;block,i:Integer;
begin
  EnterCriticalSection(Lock);
  Move(CopyScene,frame,SizeOf(frame));
  LeaveCriticalSection(Lock);
  while count>0 do begin
    block:=Min(count,256);
    FillChar(sum,block*2*SizeOf(Single),0);
    for i:=0 to LastSlot do if frame[i].Clip<>0 then AddVoice(sum,frame[i],i,block);
    for i:=0 to 2*block-1 do PPCM(dst)^[i]:=Limit(sum[i]*1.86);
    dst:=Pointer(Cardinal(dst)+Cardinal(4*block));Dec(count,block)
  end
end;
end.

