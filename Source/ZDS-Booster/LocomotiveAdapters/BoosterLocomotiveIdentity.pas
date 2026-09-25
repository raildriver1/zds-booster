unit BoosterLocomotiveIdentity;

interface

function ReadLocomotiveNumberFromSettings: string;
function ReadLocomotiveTypeFromSettings: Integer;
function ReadLocomotiveTypeFromMemory: Integer;

implementation

uses Windows, SysUtils, BoosterConfigText;

// settings.ini is queried from per-frame render hooks (HookKLUB asks for the
// locomotive type several times per frame). Parsing the file every call was
// real disk I/O on the render thread, so both values are cached and the
// file is re-parsed only when its write time / size changes. The stamp
// itself is re-checked at most every SETTINGS_RECHECK_MS.
const
  SETTINGS_FILE = 'settings.ini';
  SETTINGS_RECHECK_MS = 500;
  DEFAULT_LOC_NUM = '068';
  DEFAULT_LOC_TYPE = 822;

var
  CacheValid: Boolean = False;
  CacheStamp: Int64 = 0;
  CacheCheckTick: Cardinal = 0;
  CachedLocNum: string = DEFAULT_LOC_NUM;
  CachedLocType: Integer = DEFAULT_LOC_TYPE;

procedure ParseSettingsFile;
var
  F: TextFile;
  Line, Name, Value: string;
  P: Integer;
begin
  CachedLocNum := DEFAULT_LOC_NUM;
  CachedLocType := DEFAULT_LOC_TYPE;
  if not FileExists(SETTINGS_FILE) then Exit;
  try
    AssignFile(F, SETTINGS_FILE);
    Reset(F);
    while not Eof(F) do
    begin
      ReadLn(F, Line);
      Line := Trim(Line);
      if (Line = '') or (Line[1] = '#') or (Line[1] = ';') then Continue;
      P := Pos('=', Line);
      if P <= 0 then Continue;
      Name := LowerCase(Trim(Copy(Line, 1, P - 1)));
      Value := Trim(Copy(Line, P + 1, Length(Line)));
      if Name = 'locnum' then
        CachedLocNum := Value
      else if Name = 'locomotivetype' then
        CachedLocType := StrToIntDef(Value, CachedLocType);
    end;
    CloseFile(F);
  except
    try CloseFile(F); except end;
  end;
end;

procedure RefreshSettingsCache;
var
  NowTick: Cardinal;
  Stamp: Int64;
begin
  NowTick := GetTickCount;
  if CacheValid and (NowTick - CacheCheckTick < SETTINGS_RECHECK_MS) then Exit;
  CacheCheckTick := NowTick;
  Stamp := BoosterFileStamp(SETTINGS_FILE);
  if CacheValid and (Stamp = CacheStamp) then Exit;
  CacheStamp := Stamp;
  CacheValid := True;
  ParseSettingsFile;
end;

function ReadLocomotiveNumberFromSettings: string;
begin
  RefreshSettingsCache;
  Result := CachedLocNum;
end;

function ReadLocomotiveTypeFromSettings: Integer;
begin
  RefreshSettingsCache;
  Result := CachedLocType;
end;

function ReadLocomotiveTypeFromMemory: Integer;
begin
  try
    Result := PInteger(Pointer($00400000 + $4F8D93C))^;
  except
    Result := DEFAULT_LOC_TYPE;
  end;
end;

end.
