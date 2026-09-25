unit BoosterConfigText;

interface

function FormatBoosterFloat(Value: Single): string;
function BoosterLineHasKey(const Line, Key: string): Boolean;

// Cheap change-detection stamp for a file (last write time + size), without
// opening it. Returns 0 when the file does not exist. Used to re-parse
// config files only when they actually change instead of on a timer.
function BoosterFileStamp(const FileName: string): Int64;

implementation

uses Windows, SysUtils;

function BoosterFileStamp(const FileName: string): Int64;
var
  Data: TWin32FileAttributeData;
begin
  Result := 0;
  if GetFileAttributesEx(PChar(FileName), GetFileExInfoStandard, @Data) then
    Result := ((Int64(Data.ftLastWriteTime.dwHighDateTime) shl 32) or
               Int64(Data.ftLastWriteTime.dwLowDateTime)) +
              Int64(Data.nFileSizeLow);
end;

function FormatBoosterFloat(Value: Single): string;
var OldSeparator: Char;
begin
  OldSeparator := DecimalSeparator;
  try
    DecimalSeparator := '.';
    Result := Format('%.2f', [Value]);
  finally
    DecimalSeparator := OldSeparator;
  end;
end;

function BoosterLineHasKey(const Line, Key: string): Boolean;
var Trimmed: string; ColonPos: Integer;
begin
  Trimmed := Trim(Line);
  ColonPos := Pos(':', Trimmed);
  Result := (ColonPos > 0) and
    (Trim(Copy(Trimmed, 1, ColonPos - 1)) = Key);
end;

end.
