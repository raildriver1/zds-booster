unit BoosterTrafficRuntime;

interface

uses
  Classes, SysUtils, Windows, Math;

function GetSignalSequenceRuntime(AlsAddr: Cardinal): string;
procedure InitializeTrafficLightSystemRuntime(const ARouteName: string);
procedure FreeTrafficRuntime;

implementation

var
  s1, s2: TStringList;
  TrafficSystemInitialized: Boolean = False;
  CurrentAlsAddr: Cardinal = 0;
  CurrentRouteName: string = '';

function SignalColor(code: Integer): Char;
begin
  case code of
    0: Result := Char($D7);
    1: Result := Char($CA);
    2: Result := Char($C6);
    3: Result := Char($C7);
    else Result := '?';
  end;
end;

function LoadDataFile(filename: string): TStringList;
var
  f: TextFile;
  line: string;
  piketNum: Integer;
begin
  Result := TStringList.Create;
  if FileExists(filename) then
  begin
    try
      AssignFile(f, filename);
      Reset(f);
      while not Eof(f) do
      begin
        ReadLn(f, line);
        line := Trim(line);
        if line <> '' then
        begin
          piketNum := StrToInt(Copy(line, 1, Pos(#9, line + #9) - 1));
          Result.Add(IntToStr(piketNum));
        end;
      end;
      CloseFile(f);
    except
      // РРіРЅРѕСЂРёСЂСѓРµРј РѕС€РёР±РєРё
    end;
  end;
end;

function CompareStrings(List: TStringList; Index1, Index2: Integer): Integer;
begin
  Result := StrToInt(List[Index1]) - StrToInt(List[Index2]);
end;


// Р”РѕР±Р°РІР»СЏРµРј РЅРµРґРѕСЃС‚Р°СЋС‰СѓСЋ С„СѓРЅРєС†РёСЋ ArtificialSignalColor
function ArtificialSignalColor(code: Integer): string;
begin
  case code of
    0: Result := #$C2;
    1: Result := #$C1;
    2: Result := #$CA;
    3: Result := #$CA + #$C6;
    4: Result := #$C6;
    5: Result := #$C7;
    else Result := '?';
  end;
end;


const
  SignalBase=$900805C;
  SignalStride=$858;
type
  TSignalEntry=record
    Piket:Integer;
    Addr:Cardinal;
  end;
var
  SignalIndex:array of TSignalEntry;
  Layout:array of Integer;
  IndexValid,ForwardIndex:Boolean;

procedure EnsureIndex(ForwardDir:Boolean);
var i,n:Integer; addr:Cardinal; key:string; allowed,ordered:TStringList;
begin
  n:=s1.Count+s2.Count;
  // Validate the location table, never cache the changing signal aspects.
  if IndexValid and (ForwardIndex=ForwardDir) and (Length(Layout)=n) then begin
    i:=0;
    while i<n do begin
      if Layout[i]<>PInteger(SignalBase+Cardinal(i)*SignalStride)^ then Break;
      Inc(i);
    end;
    if i=n then Exit;
  end;
  IndexValid:=False;
  if ForwardDir then allowed:=s1 else allowed:=s2;
  SetLength(Layout,n);
  ordered:=TStringList.Create;
  try
    ordered.Sorted:=True;
    ordered.Duplicates:=dupIgnore;
    // The first address wins forward, the last one wins backward.
    for i:=0 to n-1 do begin
      addr:=SignalBase+Cardinal(i)*SignalStride;
      Layout[i]:=PInteger(addr)^;
    end;
    for i:=0 to n-1 do begin
      if ForwardDir then addr:=i else addr:=n-1-i;
      key:=IntToStr(Layout[addr]);
      if (allowed.IndexOf(key)>=0) and (ordered.IndexOf(key)<0) then
        ordered.AddObject(key,TObject(addr));
    end;
    ordered.Sorted:=False;
    ordered.CustomSort(CompareStrings);
    SetLength(SignalIndex,ordered.Count);
    for i:=0 to ordered.Count-1 do begin
      SignalIndex[i].Piket:=StrToInt(ordered[i]);
      SignalIndex[i].Addr:=SignalBase+Cardinal(ordered.Objects[i])*SignalStride;
    end;
    ForwardIndex:=ForwardDir;
    IndexValid:=True;
  finally
    ordered.Free;
  end;
end;

function GetSignalSequence:string;
var forwardDir:Boolean; current,lo,hi,mid,i,last,step,aspect:Integer;
begin
  Result:='';
  if not TrafficSystemInitialized then Exit;
  forwardDir:=PByte($749818)^=1;
  current:=PInteger($749A0C)^;
  EnsureIndex(forwardDir);
  lo:=0;hi:=Length(SignalIndex);
  while lo<hi do begin
    mid:=(lo+hi) div 2;
    if (SignalIndex[mid].Piket<current) or
       (forwardDir and (SignalIndex[mid].Piket=current)) then lo:=mid+1
    else hi:=mid;
  end;
  if forwardDir then begin
    if lo>High(SignalIndex) then Exit;
    i:=Max(0,lo-1);last:=Min(High(SignalIndex),lo+4);step:=1;
  end else begin
    Result:=ArtificialSignalColor(PByte(CurrentAlsAddr)^);
    if lo=0 then Exit;
    i:=lo-1;last:=Max(0,i-5);step:=-1;
  end;
  repeat
    aspect:=PInteger(SignalIndex[i].Addr+$70)^;
    Result:=Result+SignalColor(aspect);
    if (aspect=0) or (i=last) then Break;
    Inc(i,step);
  until False;
end;

procedure InitializeTrafficLightSystem;
var
  routeName: string;
  filePath1, filePath2: string;
begin
  if TrafficSystemInitialized then Exit;
  
  // РџРѕР»СѓС‡Р°РµРј РЅР°Р·РІР°РЅРёРµ РјР°СЂС€СЂСѓС‚Р°
  routeName := CurrentRouteName;
  
  // Р¤РѕСЂРјРёСЂСѓРµРј РїСѓС‚Рё Рє С„Р°Р№Р»Р°Рј
  if routeName <> '' then
  begin
    filePath1 := 'routes\' + routeName + '\svetofor1.dat';
    filePath2 := 'routes\' + routeName + '\svetofor2.dat';
  end
  else
  begin
    // Fallback РЅР° СЃС‚Р°РЅРґР°СЂС‚РЅС‹Рµ С„Р°Р№Р»С‹
    filePath1 := 'svetofor1.dat';
    filePath2 := 'svetofor2.dat';
  end;
  
  // РРЅРёС†РёР°Р»РёР·РёСЂСѓРµРј СЃРїРёСЃРєРё РїРёРєРµС‚РѕРІ
  if not Assigned(s1) then s1 := LoadDataFile(filePath1);
  if not Assigned(s2) then s2 := LoadDataFile(filePath2);
  
  //AddToLogFile(EngineLog, 'Р—Р°РіСЂСѓР¶РµРЅ С„Р°Р№Р» svetofor1: ' + filePath1);
  //AddToLogFile(EngineLog, 'Р—Р°РіСЂСѓР¶РµРЅ С„Р°Р№Р» svetofor2: ' + filePath2);
  
  s1.Sorted:=True; s2.Sorted:=True;
  TrafficSystemInitialized := True;
end;

// Р¤СѓРЅРєС†РёСЏ РґР»СЏ РїСЂРѕРІРµСЂРєРё, РЅСѓР¶РЅРѕ Р»Рё РїРѕРєР°Р·С‹РІР°С‚СЊ С†РёС„СЂСѓ float

function GetSignalSequenceRuntime(AlsAddr: Cardinal): string;
begin
  CurrentAlsAddr := AlsAddr;
  Result := GetSignalSequence;
end;

procedure InitializeTrafficLightSystemRuntime(const ARouteName: string);
begin
  if CurrentRouteName<>ARouteName then FreeTrafficRuntime;
  CurrentRouteName := ARouteName;
  InitializeTrafficLightSystem;
end;

procedure FreeTrafficRuntime;
begin
  IndexValid:=False; Layout:=nil; SignalIndex:=nil;
  FreeAndNil(s1);
  FreeAndNil(s2);
  TrafficSystemInitialized := False;
  CurrentRouteName := '';
  CurrentAlsAddr := 0;
end;

end.
