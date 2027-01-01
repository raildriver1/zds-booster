unit KlubData;
interface
uses
  SysUtils, Windows, Classes;

procedure ReadRA3Section(picket:Integer;forwardDir:Boolean;out current,upcoming,boundary:Integer);
function NativeSpeedLimit:Integer;
var BilBlock160: Boolean = False;

function GetSpeed: string;
function GetDistance: string;
function GetCurrentDate: string;
function SimulatorSecondsOfDay: Integer;
function GetCurrentTime: string;
function GetLimitSpeed: string;
function GetPressureTM: string;    // Давление ТМ
function GetPressureUR: string;    // Давление УР  
function GetPressureTC: string;    // Давление ТЦ
function GetTrackNumber: string;   // Номер пути
function GetCoordinatesFormatted: string;   // Координаты
function GetAcceleration: string;  // Ускорение
function GetTrafficLightsSequence: string;  // Последовательность светофоров
function GetLimitSpeedValue: integer;  // Последовательность светофоров
function GetSpeedValue2 : Single;
function NextStationByPicket(out StopName:string;out Meters:Integer):Boolean;
function GetCurrentStation: string;   // Текущая станция
function GetChannel: string;
function GetTrackWithDirection: string;
function GetTargetType: string;

// Новые функции интегрированные из Python кода
function GetSvetoforValue: string;  // Получение значения светофора
function GetDirection: Boolean;     // Определение направления (аналог tuda)
function GetSvetoforFileName: string; // Получение имени файла светофора
function GetRoutePicket: Integer;
function GetRoutePathFromMemory: string; // Получение пути маршрута из памяти

function GetSpeedValue: Integer;     // Скорость как число
function GetTargetSpeedValue: Integer;     // Целевая Скорость как число
function GetControllerED4M: Integer;
function GetWagonCount: Integer;

function GetDistanceValue: Integer; // Расстояние как число
function GetTrackNumberInt: Byte;   // Номер пути в байте

function GetALS: Byte;
function GetPressureTMf: Single;    // Давление ТМ
function GetPressureURf: Single;    // Давление УР
function GetPressureTCf: Single;    // Давление ТЦ 

function ReadSettingsValue(const ParamName: string): string;  // Универсальная функция чтения параметров из settings.ini
function GetRoutePathFromSettings: string;   // Чтение RoutePath из settings.ini
function GetSpeedLimitByTRACK: Integer;      // Получение ограничения скорости по треку
function GetSpeedTargetByTRACK_NextRange: Integer;

implementation

uses
  RA3Air, Variables, BoosterConfigText;

const
  BaseAddress: Cardinal = $00400000;

// Глобальные переменные для кеширования
var
  CachedSpeedData: TStringList = nil;
  CachedRoutePath: string = '';
  CachedRouteValue: string = '';
  CachedFileName: string = '';
  LastSettingsCheck: Cardinal = 0;

// Версионно-зависимые RVA-смещения
var
  _speedLimit,
  _speed,
  _targetSpeed,
  _targetDistance,
  _currentPiket,
  _frequency,
  _pathNumber,
  _pathDirection,
  _stationListPtr,
  _signalScanCurrentPiket,
  _routePath,
  _hour,
  _minute,
  _second,
  _pressureTm,
  _locoId,
  _pressureAltPtr,
  _pressureTcDirect,
  _pressureCommonPtr,
  _pressureChs4KvrPtr,
  _pressureDefaultPtr,
  _coordinate,
  _als,
  _acceleration,
  _controllerED4M,
  _wagonCountAbs,
  _signalScanBase,
  _trafficLightAddr,
  _chs8TrainPtr,
  _signalDirectionFlag: Cardinal;

// Структура для хранения диапазона скоростей
type
  TSpeedRange = record
    MinRange: Integer;
    MaxRange: Integer;
    SpeedLimit: Integer;
  end;


function GetWagonCount: Integer;
begin
  try
    Result := PByte(_wagonCountAbs)^;
  except
    Result := 0;
  end;
end;

procedure WriteToLog(const Message: string);
var
  F: TextFile;
  LogPath: string;
begin
  try
    // Пробуем записать в текущую директорию
    LogPath := ExtractFilePath(ParamStr(0)) + 'traffic_lights.log';
    
    AssignFile(F, LogPath);
    if FileExists(LogPath) then
      Append(F)
    else
      Rewrite(F);
    WriteLn(F, FormatDateTime('hh:nn:ss', Now) + ' - ' + Message);
    CloseFile(F);
  except
    on E: Exception do
    begin
      // Если не удалось - пробуем в корень диска
      try
        AssignFile(F, 'C:\traffic_lights.log');
        if FileExists('C:\traffic_lights.log') then
          Append(F)
        else
          Rewrite(F);
        WriteLn(F, FormatDateTime('hh:nn:ss', Now) + ' - ERROR in WriteToLog: ' + E.Message);
        WriteLn(F, FormatDateTime('hh:nn:ss', Now) + ' - ' + Message);
        CloseFile(F);
      except
        // Если и это не работает, игнорируем
      end;
    end;
  end;
end;

function BooleanToStr(Value: Boolean): string;
begin
  if Value then
    Result := 'True'
  else
    Result := 'False';
end;

function Max(A, B: Integer): Integer;
begin
  if A > B then Result := A else Result := B;
end;

function Min(A, B: Integer): Integer;
begin
  if A < B then Result := A else Result := B;
end;

function GetControllerED4M: Integer;
var
  Addr: Cardinal;
begin
  Result := 0;
  try
    Addr := BaseAddress + _controllerED4M;

    Result := PByte(Addr)^;

  except
    Result := 0;
  end;
end;

// Функция для чтения параметров из settings.ini.
// ZDS-Booster perf: файл парсится один раз и перечитывается только когда
// меняется его время записи/размер (BoosterFileStamp). Раньше каждый вызов
// открывал файл и писал строку в traffic_lights.log.
var
  SettingsCache: TStringList = nil;
  SettingsCacheStamp: Int64 = -1;

function ReadSettingsValue(const ParamName: string): string;
var
  IniFile: TextFile;
  Line: string;
  SettingsPath: string;
  EqualPos, Idx: Integer;
  Stamp: Int64;
begin
  Result := '';
  try
    SettingsPath := ExtractFilePath(ParamStr(0)) + 'settings.ini';
    Stamp := BoosterFileStamp(SettingsPath);
    if Stamp = 0 then
    begin
      if SettingsCacheStamp <> 0 then
        WriteToLog('Файл settings.ini не найден: ' + SettingsPath);
      SettingsCacheStamp := 0;
      if SettingsCache <> nil then SettingsCache.Clear;
      Exit;
    end;

    if SettingsCache = nil then
    begin
      SettingsCache := TStringList.Create;
      SettingsCache.CaseSensitive := False;
    end;

    if Stamp <> SettingsCacheStamp then
    begin
      SettingsCache.Clear;
      AssignFile(IniFile, SettingsPath);
      Reset(IniFile);
      try
        while not Eof(IniFile) do
        begin
          ReadLn(IniFile, Line);
          Line := Trim(Line);
          if (Line = '') or (Line[1] = ';') or (Line[1] = '#') then
            Continue;
          EqualPos := Pos('=', Line);
          // Первое вхождение ключа выигрывает — как в прежнем линейном поиске.
          if (EqualPos > 0) and
             (SettingsCache.IndexOfName(Trim(Copy(Line, 1, EqualPos - 1))) < 0) then
            SettingsCache.Add(Trim(Copy(Line, 1, EqualPos - 1)) + '=' +
              Trim(Copy(Line, EqualPos + 1, Length(Line))));
        end;
      finally
        CloseFile(IniFile);
      end;
      SettingsCacheStamp := Stamp;
    end;

    Idx := SettingsCache.IndexOfName(ParamName);
    if Idx >= 0 then
      Result := Copy(SettingsCache[Idx], Length(SettingsCache.Names[Idx]) + 2, MaxInt);
  except
    on E: Exception do
    begin
      SettingsCacheStamp := -1;
      WriteToLog('Ошибка при чтении settings.ini: ' + E.Message);
      Result := '';
    end;
  end;
end;

// Функция для чтения RoutePath из settings.ini (обертка для совместимости)
function GetRoutePathFromSettings: string;
begin
  Result := ReadSettingsValue('RoutePath');
end;

var
  SpeedRanges: array of TSpeedRange;
  RangesCount: Integer = 0;

// Быстрая загрузка настроек (с кешированием)
function GetCachedSettings: Boolean;
var
  CurrentTick: Cardinal;
  RoutePath, RouteValue: string;
begin
  Result := False;
  CurrentTick := GetTickCount;
  
  // Проверяем настройки только раз в секунду
  if (CurrentTick - LastSettingsCheck) < 1000 then
  begin
    Result := (CachedRoutePath <> '') and (CachedRouteValue <> '');
    Exit;
  end;
  
  LastSettingsCheck := CurrentTick;
  
  try
    RoutePath := ReadSettingsValue('RoutePath');
    RouteValue := ReadSettingsValue('Route');
    if RouteValue = '' then RouteValue := '1';
    
    // Проверяем, изменились ли настройки
    if (RoutePath = CachedRoutePath) and (RouteValue = CachedRouteValue) then
    begin
      Result := True;
      Exit;
    end;
    
    // Настройки изменились - сбрасываем кеш
    CachedRoutePath := RoutePath;
    CachedRouteValue := RouteValue;
    CachedFileName := '';
    RangesCount := 0;
    
    Result := (CachedRoutePath <> '');
  except
    Result := False;
  end;
end;

// Загрузка и парсинг файла скоростей в массив
procedure LoadSpeedRanges;
var
  SpeedFileName: string;
  SpeedFilePath: string;
  SpeedFile: TextFile;
  Line: string;
  Parts: TStringList;
  StartRange, EndRange, SpeedLimit: Integer;
  i, j: Integer;
  TempRange: TSpeedRange;
begin
  if not GetCachedSettings then Exit;
  
  // Определяем имя файла
  if CachedRouteValue = '2' then
    SpeedFileName := 'speeds2.dat'
  else
    SpeedFileName := 'speeds1.dat';
  
  // Если файл тот же - не перезагружаем
  if SpeedFileName = CachedFileName then Exit;
  
  CachedFileName := SpeedFileName;
  RangesCount := 0;
  
  SpeedFilePath := ExtractFilePath(ParamStr(0)) + 'routes\' + CachedRoutePath + '\' + SpeedFileName;
  
  if not FileExists(SpeedFilePath) then Exit;
  
  Parts := TStringList.Create;
  try
    AssignFile(SpeedFile, SpeedFilePath);
    Reset(SpeedFile);
    try
      // Предварительно выделяем память
      SetLength(SpeedRanges, 200);
      
      while not Eof(SpeedFile) do
      begin
        ReadLn(SpeedFile, Line);
        Line := Trim(Line);
        if Line = '' then Continue;
        
        Parts.Clear;
        Parts.Delimiter := #9;
        Parts.DelimitedText := Line;
        
        if Parts.Count < 3 then
        begin
          Parts.Clear;
          Parts.Delimiter := ' ';
          Parts.DelimitedText := Line;
        end;
        
        if Parts.Count >= 3 then
        begin
          try
            StartRange := StrToInt(Trim(Parts[0]));
            EndRange := StrToInt(Trim(Parts[1]));
            SpeedLimit := StrToInt(Trim(Parts[2]));
            
            // Увеличиваем массив при необходимости
            if RangesCount >= Length(SpeedRanges) then
              SetLength(SpeedRanges, Length(SpeedRanges) * 2);
            
            // Сохраняем отсортированный диапазон
            if StartRange <= EndRange then
            begin
              SpeedRanges[RangesCount].MinRange := StartRange;
              SpeedRanges[RangesCount].MaxRange := EndRange;
            end
            else
            begin
              SpeedRanges[RangesCount].MinRange := EndRange;
              SpeedRanges[RangesCount].MaxRange := StartRange;
            end;
            SpeedRanges[RangesCount].SpeedLimit := SpeedLimit;
            
            Inc(RangesCount);
          except
            Continue;
          end;
        end;
      end;
    finally
      CloseFile(SpeedFile);
    end;
    
    // Сортируем диапазоны по MinRange для быстрого поиска
    for i := 0 to RangesCount - 2 do
      for j := i + 1 to RangesCount - 1 do
        if SpeedRanges[i].MinRange > SpeedRanges[j].MinRange then
        begin
          TempRange := SpeedRanges[i];
          SpeedRanges[i] := SpeedRanges[j];
          SpeedRanges[j] := TempRange;
        end;
        
  finally
    Parts.Free;
  end;
end;

// Модифицированная функция GetSpeedLimitByTRACK с патчингом
function NativeSpeedLimit:Integer;
begin Result:=PWord(BaseAddress+_speedLimit)^ end;

procedure ReadRA3Section(picket:Integer;forwardDir:Boolean;out current,upcoming,boundary:Integer);
var lo,hi,i,k:Integer;
begin
  current:=0;upcoming:=0;boundary:=-1;
  if (picket<=0) or not GetCachedSettings then Exit;
  if CachedFileName='' then LoadSpeedRanges;
  lo:=0;hi:=RangesCount-1;
  while lo<=hi do begin
    i:=(lo+hi) div 2;
    if picket<SpeedRanges[i].MinRange then hi:=i-1
    else if picket>SpeedRanges[i].MaxRange then lo:=i+1
    else begin
      current:=SpeedRanges[i].SpeedLimit;
      k:=i;
      repeat
        if forwardDir then Inc(k) else Dec(k);
        if (k<0) or (k>=RangesCount) then Exit
      until SpeedRanges[k].SpeedLimit<>current;
      upcoming:=SpeedRanges[k].SpeedLimit;
      if forwardDir then boundary:=SpeedRanges[k].MinRange
      else boundary:=SpeedRanges[k].MaxRange;
      Exit
    end
  end
end;

function GetSpeedLimitByTRACK: Integer;
const
  PATCH_ADDRESS = $004970BE + 3; // Адрес где находятся байты A0 00
var
  CurrentTrackValue: Integer;
  i: Integer;
  SpeedLimit: Word;
  OldProtect: DWORD;
  BytesWritten: DWORD;
begin
  Result := 0;

  // Сначала получаем обычный результат
  Result := PWord(BaseAddress + _speedLimit)^;
  if GetALS <= 4 then
    Exit;

  try
    // Быстрое чтение из памяти
    CurrentTrackValue := PInteger(BaseAddress + _signalScanCurrentPiket)^;
    
    // Загружаем данные только при необходимости
    if RangesCount = 0 then
      LoadSpeedRanges;
    
    // Быстрый поиск в отсортированном массиве
    for i := 0 to RangesCount - 1 do
    begin
      // Если текущее значение меньше начала диапазона - дальше искать бесполезно
      if CurrentTrackValue < SpeedRanges[i].MinRange then
        Break;
        
      // Проверяем попадание в диапазон
      if (CurrentTrackValue >= SpeedRanges[i].MinRange) and 
         (CurrentTrackValue <= SpeedRanges[i].MaxRange) then
      begin
        Result := SpeedRanges[i].SpeedLimit + 3;
        
        // ПАТЧИМ БАЙТЫ В ЛАУНЧЕРЕ
        SpeedLimit := Word(Result);
        
        // Изменяем защиту памяти для записи
        if VirtualProtect(Pointer(PATCH_ADDRESS), 2, PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          try
            // Прямая запись в память
            PWord(PATCH_ADDRESS)^ := SpeedLimit;
            WriteToLog(Format('Патч применен: адрес %s, новое значение %.4X', 
              [IntToHex(PATCH_ADDRESS, 8), SpeedLimit]));
          finally
            // Восстанавливаем защиту памяти
            VirtualProtect(Pointer(PATCH_ADDRESS), 2, OldProtect, OldProtect);
          end;
        end
        else
        begin
          WriteToLog('Ошибка: не удалось изменить защиту памяти для патча');
        end;
        
        Exit;
      end;
    end;
    
  except
    on E: Exception do
    begin
      WriteToLog('Ошибка в GetSpeedLimitByTRACK: ' + E.Message);
      Result := 0;
    end;
  end;
end;

var
  LastTrackValue: Integer = -1;
  LastResult: Integer = 0;

function GetSpeedTargetByTRACK_NextRange: Integer;
var
  CurrentTrackValue: Integer;
  i, FoundIndex: Integer;
begin
  Result := 0;

  if GetALS <= 4 then
    Exit;

  CurrentTrackValue := PInteger(BaseAddress + _signalScanCurrentPiket)^;

if CurrentTrackValue = LastTrackValue then
begin
  Result := LastResult;
  Exit;
end;


  LastTrackValue := CurrentTrackValue;

  if RangesCount = 0 then
    LoadSpeedRanges;

  FoundIndex := -1;

  for i := 0 to RangesCount - 1 do
  begin
    if CurrentTrackValue < SpeedRanges[i].MinRange then
      Break;

    if (CurrentTrackValue >= SpeedRanges[i].MinRange) and
       (CurrentTrackValue <= SpeedRanges[i].MaxRange) then
    begin
      FoundIndex := i;
      Break;
    end;
  end;

  if (FoundIndex >= 0) and (FoundIndex + 1 < RangesCount) then
    Result := SpeedRanges[FoundIndex + 1].SpeedLimit + 3
  else
    Result := 0;

  LastResult := Result;
end;

// Новая функция: получение пути маршрута из памяти (аналог Python self.map_)
function GetRoutePicket: Integer;
begin
  Result:=-1;
  if _currentPiket=0 then Exit;
  try Result:=PWord(BaseAddress+_currentPiket)^ except Result:=-1 end
end;

function GetRoutePathFromMemory: string;
var
  MapAddr: Cardinal;
  PathStr: string;
  Buffer: array[0..255] of AnsiChar;
  i: Integer;
begin
  Result := '';
  try
    // Адрес карты для версии 55
    MapAddr := BaseAddress + _routePath;
    
    // Читаем строку из памяти
    FillChar(Buffer, SizeOf(Buffer), 0);
    for i := 0 to 254 do
    begin
      try
        Buffer[i] := PAnsiChar(MapAddr + i)^;
        if Buffer[i] = #0 then Break;
      except
        Break;
      end;
    end;
    
    PathStr := string(Buffer);
    if Pos('\', PathStr) > 0 then
    begin
      // Извлекаем первую часть пути до первого обратного слэша
      Result := Copy(PathStr, 1, Pos('\', PathStr) - 1);
    end;
  except
    Result := '';
  end;
end;

// Новая функция: определение направления (аналог Python tuda)
function GetDirection: Boolean;
var
  MapAddr: Cardinal;
  PathStr: string;
  Buffer: array[0..255] of AnsiChar;
  i: Integer;
begin
  Result := True; // По умолчанию
  try
    // Адрес карты для версии 55
    MapAddr := BaseAddress + _routePath;
    
    // Читаем строку из памяти
    FillChar(Buffer, SizeOf(Buffer), 0);
    for i := 0 to 254 do
    begin
      try
        Buffer[i] := PAnsiChar(MapAddr + i)^;
        if Buffer[i] = #0 then Break;
      except
        Break;
      end;
    end;
    
    PathStr := string(Buffer);
    // Ищем 'speeds1' во второй части пути
    if Pos('\speeds1', PathStr) > 0 then
      Result := True
    else
      Result := False;
  except
    Result := True;
  end;
end;

// Новая функция: получение имени файла светофора
function GetSvetoforFileName: string;
begin
  if GetDirection then
    Result := 'svetofor1.dat'
  else
    Result := 'svetofor2.dat';
end;

// Новая функция: поиск значения светофора по пикету (аналог find_value_by_picket)
function FindValueByPicket(const FilePath: string; Picket: Integer): string;
var
  F: TextFile;
  Line: string;
  Parts: TStringList;
  Intervals: array of record
    StartValue: Integer;
    Value: string;
  end;
  i, j: Integer;
  StartValue: Integer;
  Value: string;
  Direction: Boolean;
begin
  Result := '';
  
  if not FileExists(FilePath) then
    Exit;
    
  SetLength(Intervals, 0);
  Parts := TStringList.Create;
  try
    AssignFile(F, FilePath);
    Reset(F);
    try
      while not Eof(F) do
      begin
        ReadLn(F, Line);
        Line := Trim(Line);
        if Line = '' then Continue;
        
        Parts.Clear;
        Parts.Delimiter := ' ';
        Parts.DelimitedText := Line;
        
        if Parts.Count >= 3 then
        begin
          try
            StartValue := StrToInt(Parts[0]);
            Value := Parts[2];
            
            SetLength(Intervals, Length(Intervals) + 1);
            Intervals[High(Intervals)].StartValue := StartValue;
            Intervals[High(Intervals)].Value := Value;
          except
            // Пропускаем строки с ошибками
          end;
        end;
      end;
    finally
      CloseFile(F);
    end;
    
    // Сортировка интервалов по возрастанию значений пикетов
    for i := 0 to High(Intervals) - 1 do
      for j := i + 1 to High(Intervals) do
        if Intervals[i].StartValue > Intervals[j].StartValue then
        begin
          StartValue := Intervals[i].StartValue;
          Value := Intervals[i].Value;
          Intervals[i].StartValue := Intervals[j].StartValue;
          Intervals[i].Value := Intervals[j].Value;
          Intervals[j].StartValue := StartValue;
          Intervals[j].Value := Value;
        end;
    
    // Ищем значение для данного пикета
    Direction := GetDirection;
    for i := 0 to High(Intervals) do
    begin
      if Picket <= Intervals[i].StartValue then
      begin
        if i > 0 then
        begin
          if Direction then
            Result := Intervals[i].Value
          else
            Result := Intervals[i-1].Value;
        end
        else
          Result := Intervals[0].Value;
        Break;
      end;
    end;
    
    // Если пикет больше всех имеющихся, берем последний интервал
    if (Result = '') and (Length(Intervals) > 0) then
      Result := Intervals[High(Intervals)].Value;
      
  finally
    Parts.Free;
  end;
end;

// Новая функция: получение значения светофора
function GetSvetoforValue: string;
var
  CurrentPiket: Integer;
  RoutePath: string;
  SvetoforFile: string;
  FilePath: string;
begin
  Result := '';
  try
    // Получаем текущий пикет
    CurrentPiket := PWord(BaseAddress + _currentPiket)^;
    
    // Получаем путь маршрута из памяти
    RoutePath := GetRoutePathFromMemory;
    if RoutePath = '' then Exit;
    
    // Формируем путь к файлу светофора
    SvetoforFile := GetSvetoforFileName;
    FilePath := ExtractFilePath(ParamStr(0)) + 'routes\' + RoutePath + '\' + SvetoforFile;
    
    // Корректировка пикета в зависимости от направления
    if not GetDirection then
      CurrentPiket := CurrentPiket + 4;
    
    // Ищем значение по пикету
    Result := FindValueByPicket(FilePath, CurrentPiket);
    
    // Форматируем результат (выравнивание по правому краю на 8 символов)
    if Result <> '' then
    begin
      while Length(Result) < 8 do
        Result := ' ' + Result;
    end
    else
      Result := '        '; // 8 пробелов если не найдено
      
  except
    Result := '        ';
  end;
end;

function GetChannel: string;
begin
  try
    Result := IntToStr(PByte(BaseAddress + _frequency)^);
  except
    Result := 'Err';
  end;
end;

// Обновленная функция GetTargetType с интегрированной логикой из Python
function GetTargetType: string;
var
  CurrentPiket: Integer;
  RoutePath: string;
  BasePath: string;
  FileName: string;
  FilePath: string;
  ObjFile: TextFile;
  Line: string;
  Parts: TStringList;
  PicketStr: string;
  PicketNum: Integer;
  ObjectFile: string;
  Direction: Boolean;
  i: Integer;
begin
  Result := '';
  
  try
    // Получаем текущий пикет
    CurrentPiket := PWord(BaseAddress + _currentPiket)^;
    
    // Получаем путь маршрута из памяти
    RoutePath := GetRoutePathFromMemory;
    if RoutePath = '' then Exit;
    
    // Формируем базовый путь
    BasePath := ExtractFilePath(ParamStr(0)) + 'routes\' + RoutePath;
    
    // Определяем направление и файл
    Direction := GetDirection;
    if Direction then
      FileName := 'Info_Obj_Tuda.txt'
    else
      FileName := 'Info_Obj_Obratno.txt';
    
    FilePath := BasePath + '\' + FileName;
    
    // Ищем объекты в файле
    if not FileExists(FilePath) then
    begin
      // Пробуем альтернативный файл
      if Direction then
        FileName := 'Info_Obj_Obratno.txt'
      else
        FileName := 'Info_Obj_Tuda.txt';
      FilePath := BasePath + '\' + FileName;
      
      if not FileExists(FilePath) then
        Exit;
    end;
    
    Parts := TStringList.Create;
    try
      AssignFile(ObjFile, FilePath);
      Reset(ObjFile);
      try
        while not Eof(ObjFile) do
        begin
          ReadLn(ObjFile, Line);
          Line := Trim(Line);
          
          if Line = '' then
            Continue;
          
          // Парсим строку по пробелам
          Parts.Clear;
          Parts.Delimiter := ' ';
          Parts.DelimitedText := Line;
          
          if Parts.Count >= 2 then
          begin
            PicketStr := Parts[0];
            ObjectFile := LowerCase(Parts[1]);
            
            // Извлекаем только цифры из номера пикета
            PicketNum := 0;
            for i := 1 to Length(PicketStr) do
            begin
              if (PicketStr[i] >= '0') and (PicketStr[i] <= '9') then
              begin
                PicketNum := PicketNum * 10 + (Ord(PicketStr[i]) - Ord('0'));
              end;
            end;
            
            // Проверяем диапазон [PicketNum, PicketNum+2]
            if (CurrentPiket >= PicketNum) and (CurrentPiket <= PicketNum + 2) then
            begin
              if ObjectFile = 'station.mp3' then
                Result := 'Станция'
              else if ObjectFile = 'signal.mp3' then
                Result := 'Светофор'
              else if ObjectFile = 'platform.mp3' then
                Result := 'Платформа'
              else if (ObjectFile = 'pereezd.mp3') or (ObjectFile = 'peereezd.mp3') then
                Result := 'Переезд'
              else if ObjectFile = 'most.mp3' then
                Result := 'Мост'
              else if ObjectFile = 'puteprovod.mp3' then
                Result := 'Путепровод'
              else if ObjectFile = 'ktsm.mp3' then
                Result := 'КТСМ'
              else if ObjectFile = 'uksps.mp3' then
                Result := 'УКСПС'
              else if ObjectFile = 'neyt_vstavka.mp3' then
                Result := 'Нейтральная вставка'
              else if ObjectFile = 'perehod.mp3' then
                Result := 'Переход'
              else if ObjectFile = 'gazoprovod.mp3' then
                Result := 'Газопровод';
              
              if Result <> '' then
                Break; // Останавливаемся на первом найденном объекте
            end;
          end;
        end;
      finally
        CloseFile(ObjFile);
      end;
    finally
      Parts.Free;
    end;
    
  except
    Result := '';
  end;
end;

function GetTrackWithDirection: string;
var
  byte1: Byte;
  totalValue: Integer;
  checkValue: Byte;
  suffix: string;
begin
  try
    // Читаем первый байт по адресу BaseAddress + _pathNumber
    byte1 := PByte(BaseAddress + _pathNumber)^;
    
    // Складываем два байта
    totalValue := byte1;
    
    // Проверяем значение по адресу BaseAddress + _pathDirection
    checkValue := PByte(BaseAddress + _pathDirection)^;
    
    // Определяем суффикс
    if checkValue = 0 then
      suffix := 'НП'
    else
      suffix := 'ПР';
    
    // Формируем результирующую строку
    Result := IntToStr(totalValue) + suffix;
    
  except
    Result := 'Err';
  end;
end;

function NextStationByPicket(out StopName:string;out Meters:Integer):Boolean;
var base,addr:Cardinal; n,i,len,here,pk,delta,best:Integer; forwardRoute:Boolean;
begin
 Result:=False; StopName:='';Meters:=0;
 try
   here:=GetRoutePicket;
   if (here<0) or (_stationListPtr=0) then Exit;
   base:=PCardinal(BaseAddress+_stationListPtr)^;
   if base<65536 then Exit;
   n:=PByte(base-4)^;
   best:=MaxInt;forwardRoute:=GetDirection;
   for i:=0 to n-1 do begin
     pk:=PInteger(base+$48+i*$48)^;
     if (pk<0) or (pk>65535) then Continue;
     delta:=pk-here;
     if not forwardRoute then delta:=-delta;
     if (delta<=0) or (delta>=best) then Continue;
     addr:=base+$70+i*$48;
     len:=PByte(addr)^;
     if (len=0) or (len>31) then Continue;
     SetString(StopName,PAnsiChar(addr+1),len);
     best:=delta
   end;
   if best=MaxInt then Exit;
   Meters:=best*100;
   Result:=True
 except
   Result:=False
 end
end;

function GetCurrentStation: string;
var
  baseStationAddress: Cardinal;
  stationsCount: Byte;
  currentPiket: Integer;
  i: Integer;
  nameAddress, piketAddress: Cardinal;
  stationName: string;
  stationPiket: Integer;
  buffer: array[0..63] of Char;
  nameLength: Byte;
  minDistance, distance: Integer;
  bestMatch: string;
begin
  Result := '';
  
  try
    // Получаем текущий пикет
    currentPiket := PWord(BaseAddress + _currentPiket)^;
    
    // Получаем базовый адрес станций
    baseStationAddress := PCardinal(BaseAddress + _stationListPtr)^ - $04;
    stationsCount := PByte(Pointer(baseStationAddress))^;
    
    if stationsCount = 0 then Exit;
    
    minDistance := MaxInt;
    bestMatch := '';
    
    // Читаем все станции и ищем ближайшую
    for i := 0 to stationsCount - 1 do
    begin
      try
        // Читаем имя станции
        nameAddress := PCardinal(BaseAddress + _stationListPtr)^ + $70 + i * $48;
        
        // Читаем длину строки
        nameLength := PByte(Pointer(nameAddress))^;
        if nameLength > 63 then nameLength := 63;
        
        // Очищаем буфер
        FillChar(buffer, SizeOf(buffer), 0);
        
        // Читаем строку
        if nameLength > 0 then
          Move(Pointer(nameAddress + 1)^, buffer, nameLength);
        
        stationName := Trim(UpperCase(string(buffer)));
        
        // Читаем пикет станции
        piketAddress := PCardinal(BaseAddress + _stationListPtr)^ + $48 + i * $48;
        stationPiket := PInteger(Pointer(piketAddress))^;
        
        // Вычисляем расстояние
        distance := Abs(currentPiket - stationPiket);
        
        // Ищем станцию с погрешностью ±50 и минимальным расстоянием
        if (distance <= 50) and (distance < minDistance) and (stationName <> '') then
        begin
          minDistance := distance;
          bestMatch := stationName;
        end;
        
      except
        // Пропускаем ошибки чтения отдельных станций
        Continue;
      end;
    end;
    
    if bestMatch <> '' then
      Result := bestMatch;
      
  except
    Result := 'Err';
  end;
end;

function GetSpeed: string;
var
  val: Single;
  roundedSpeed: Integer;
begin
  try
    val := PSingle(BaseAddress + _speed)^;
    roundedSpeed := Round(Abs(val));  // Добавлена функция Abs()
    Result := IntToStr(roundedSpeed);
  except
    Result := 'Err';
  end;
end;

function GetLimitSpeed: string;
var
  val: Word;
begin
  try
    if Air.Active and CabMeters.Valid then val:=CabMeters.Limit
    else val := PWord(BaseAddress + _speedLimit)^;
    Result := IntToStr(val);
  except
    Result := 'Err';
  end;
end;

function GetSpeedValue: Integer;
begin
  try
    Result := Round(Abs(PSingle(BaseAddress + _speed)^));
  except
    Result := 0;
  end;
end;

function GetSpeedValue2: Single;
begin
  try
    Result := Round(Abs(PSingle(BaseAddress + _speed)^));
  except
    Result := 0;
  end;
end;

function GetDistanceValue: Integer;
begin
  try
    Result := Abs(PInteger(BaseAddress + _targetDistance)^);
  except
    Result := 0;
  end;
end;

function GetLimitSpeedValue: Integer;
begin
  try
    // Используй тот же адрес, что и в GetLimitSpeed, но возвращай число
    if Air.Active and CabMeters.Valid then begin Result:=CabMeters.Limit;Exit end;
    Result := PWord(BaseAddress + _speedLimit)^;
    Result := Abs(Result);
  except
    Result := 0;
  end;
end;

function GetTargetSpeedValue: Integer;
begin
  try
    if Air.Active and CabMeters.Valid then begin Result:=CabMeters.Target;Exit end;
    Result := PWord(BaseAddress + _targetSpeed)^;
    Result := Abs(Result);
  except
    Result := 0;
  end;
end;

function GetDistance: string;
var
  val: Integer;
begin
  try
    val := PInteger(BaseAddress + _targetDistance)^;
    Result := IntToStr(val);
  except
    Result := 'Err';
  end;
end;

function GetCurrentDate: string;
begin
  Result := FormatDateTime('dd.mm.yy', Now);
end;

function SimulatorSecondsOfDay: Integer;
var H,M,S: Integer;
begin
  Result := 43200;
  if (_hour=0) or (_minute=0) or (_second=0) then Exit;
  try
    H := PInteger(BaseAddress + _hour)^;
    M := PInteger(BaseAddress + _minute)^;
    S := PInteger(BaseAddress + _second)^;
    if (H>=0) and (M>=0) and (M<60) and (S>=0) and (S<=60) then
      Result := ((H mod 24)*3600 + M*60 + S) mod 86400;
  except
    Result := 43200;
  end;
end;

function GetCurrentTime: string;
var
  hour, minute, second: Byte;
begin
  try
    hour := PInteger(BaseAddress + _hour)^;
    minute := PInteger(BaseAddress + _minute)^;
    second := PInteger(BaseAddress + _second)^;
    Result := Format('%.2d:%.2d:%.2d', [hour, minute, second]);
  except
    Result := 'Err';
  end;
end;

function GetPressureTMf: Single;
begin
  if Air.Active then begin Result:=Air.Pipe; Exit end;
  try
    Result := PSingle(BaseAddress + _pressureTm)^;
  except
    Result := 0.0;
  end;
end;

function GetPressureURf: Single;
var
  addr: Cardinal;
  locType: Integer;
begin
  if Air.Active then begin Result:=Air.Equalizer; Exit end;
  Result := 0.0;

  try
    // тип локомотива
    locType := PInteger(Pointer(BaseAddress + _locoId))^;

    addr := PCardinal(BaseAddress + _pressureAltPtr)^;
    if addr = 0 then Exit;

    case locType of
      812: // ЧС8
        Result := PSingle(addr + $50)^;
    else
        Result := PSingle(addr + $20)^;
    end;

  except
    Result := 0.0;
  end;
end;

function GetPressureTM: string;
var
  val: Single;
  OldDecimalSeparator: Char;
begin
  if Air.Active then begin Result:=FormatFloat('0.00',Air.Pipe); Exit end;
  try
    OldDecimalSeparator := DecimalSeparator;
    DecimalSeparator := '.';
    try
      val := PSingle(BaseAddress + _pressureTm)^;
      Result := FormatFloat('0.00', val);
    finally
      DecimalSeparator := OldDecimalSeparator;
    end;
  except
    Result := 'Err';
  end;
end;


function GetPressureUR: string;
var
  val: Single;
  addr: Cardinal;
  OldDecimalSeparator: Char;
begin
  if Air.Active then begin Result:=FormatFloat('0.00',Air.Equalizer); Exit end;
  try
    OldDecimalSeparator := DecimalSeparator;
    DecimalSeparator := '.';
    try
      // Базовый адрес для большинства локомотивов
      addr := PCardinal(BaseAddress + _pressureAltPtr)^;
      if addr <> 0 then
      begin
        val := PSingle(addr + $20)^;
        Result := FormatFloat('0.00', val);
      end
      else
        Result := '0.00';
    finally
      DecimalSeparator := OldDecimalSeparator;
    end;
  except
    Result := 'Err';
  end;
end;

function GetPressureTCf: Single;
var
  locType: Integer;
  baseAddr: Cardinal;
  addr, tempAddr: Cardinal;

  // Вспомогательная функция для получения адреса через указатели (аналог GetPtrAddr из Python)
function GetPtrAddr(baseOffset: Cardinal; offsets: array of Cardinal): Cardinal;
var
  i: Integer;
  currentAddr: Cardinal;
begin
  Result := 0;
  try
    currentAddr := PCardinal(baseAddr + baseOffset)^;
    if currentAddr = 0 then Exit;
    
    // Просто прибавляем смещения, НЕ читаем по ним указатели
    for i := 0 to High(offsets) do
    begin
      currentAddr := currentAddr + offsets[i];  // УБРАТЬ PCardinal()^
    end;
    
    Result := currentAddr;
  except
    Result := 0;
  end;
end;

begin
  if Air.Active then begin Result:=CylinderMax; Exit end;
  Result := 0.0;
  baseAddr := $00400000;
  
  try
    // Определяем тип локомотива
    locType := PInteger(Pointer(baseAddr + _locoId))^;
    
    case locType of
      // Группа 1: ED9M, ED4M, 2M62 - используем float
      3159, // ЭД9М (ED9M)
      3154, // ЭД4М (ED4M)  
      1462: // М62 (2M62)
      begin
        try
          Result := PSingle(baseAddr + _pressureTcDirect)^;
        except
          Result := 0.0;
        end;
      end;
      
      // Группа 2: 2TE10U, TEP70BS, TEP70, TEM18DM, VL85, VL80T, VL82M - используем double
      21014, // 2ТЭ10У (2TE10U)
      2071,  // ТЭП70БС (TEP70BS)
      2070,  // ТЭП70 (TEP70)
      201318,// ТЭМ18ДМ (TEM18DM)
      885,   // ВЛ85 (VL85)
      880,   // ВЛ80Т (VL80T)
      882:   // ВЛ82М (VL82M)
      begin
        try
          addr := GetPtrAddr(_pressureCommonPtr, [$A8]);
          if addr <> 0 then
            Result := PDouble(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
      
      // Группа 3: VL11M, CHS2K, EP1M, 2ES5K - используем float
      811,   // ВЛ11М (VL11M)
      343,   // ЧС2К (CHS2K)  
      31714, // ЭП1М (EP1M)
      23152: // 2ЭС5К (2ES5K)
      begin
        try
          addr := GetPtrAddr(_pressureAltPtr, [$68]);
          if addr <> 0 then
            Result := PSingle(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
      
      // Группа 4: CHS7, CHS4T, CHS4 с правильными адресами памяти
      822: // ЧС7 (CHS7)
begin
  try
    tempAddr := PCardinal(baseAddr + _pressureCommonPtr)^;
    if tempAddr <> 0 then
    begin
      addr := tempAddr + $80;  // Просто прибавляем смещение
      Result := PDouble(addr)^;
    end;
  except
    Result := 0.0;
  end;
end;
812: // ЧС8 (вариант с другим адресом)
begin
  try
    tempAddr := PCardinal(baseAddr + _chs8TrainPtr)^;
    if tempAddr <> 0 then
    begin
      addr := tempAddr + $B8;
      Result := PSingle(addr)^;
    end;
  except
    Result := 0.0;
  end;
end;
      621: // ЧС4Т (CHS4T)
      begin
        try
          addr := GetPtrAddr(_pressureCommonPtr, [$58]);
          if addr <> 0 then
            Result := PDouble(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
      
      523: // ЧС4 (CHS4)
      begin
        // Для версии 55, CHS4 имеет значение 0.0
        Result := 0.0;
      end;
      
      // Группа 5: CHS4KVR - используем double
      524: // ЧС4КВР (CHS4KVR)
      begin
        try
          addr := GetPtrAddr(_pressureChs4KvrPtr, [$1C, $80]);
          if addr <> 0 then
            Result := PDouble(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
      
      // Остальные случаи (ЧС8, 2ЭС4К и др.)
         // ЧС8 (CHS8)
      23142: // 2ЭС4К (2ES4K)
      begin
        try
          addr := GetPtrAddr(_pressureDefaultPtr, [$28, $48]);
          if addr <> 0 then
            Result := PSingle(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
      
      else
      begin
        // Случай по умолчанию - используем подход из default case
        try
          addr := GetPtrAddr(_pressureDefaultPtr, [$28, $48]);
          if addr <> 0 then
            Result := PSingle(addr)^
          else
            Result := 0.0;
        except
          Result := 0.0;
        end;
      end;
    end;
    
    // Проверяем разумность значения (давление ТЦ обычно 0-10 кгс/см²)
    if (Result < 0) or (Result > 15) then
      Result := 0.0;
      
  except
    Result := 0.0;
  end;
end;

// Строковая версия для совместимости
function GetPressureTC: string;
var
  val: Single;
  OldDecimalSeparator: Char;
begin
  if Air.Active then begin Result:=FormatFloat('0.00',CylinderMax); Exit end;
  try
    OldDecimalSeparator := DecimalSeparator;
    DecimalSeparator := '.';
    try
      val := GetPressureTCf;
      Result := FormatFloat('0.00', val);
    finally
      DecimalSeparator := OldDecimalSeparator;
    end;
  except
    Result := 'Err';
  end;
end;

function GetTrackNumber: string;
var
  val: Byte;
begin
  try
    val := PInteger(BaseAddress + _pathNumber)^ and $FF;
    Result := IntToStr(val);
  except
    Result := 'Err';
  end;
end;

function GetTrackNumberInt: Byte;
begin
  try
    // Читаем байт по адресу BaseAddress + _pathNumber
    Result := PByte(BaseAddress + _pathNumber)^;
  except
    Result := 0; // или можно вернуть $FF, если нужно обозначить ошибку
  end;
end;


function ConvertToDistance(Value: Integer; AddMeters: Integer = 1101): string;
var
  MetersInKilometer: Integer;
  MetersInPk: Integer;
  TotalMeters: Integer;
  Kilometers: Integer;
  RemainingMeters: Integer;
  Pikets: Integer;
  Meters: Integer;
begin
  try
    MetersInKilometer := 1000;
    MetersInPk := 100;
    
    TotalMeters := Value + AddMeters;
    
    Kilometers := TotalMeters div MetersInKilometer;
    RemainingMeters := TotalMeters mod MetersInKilometer;
    Pikets := RemainingMeters div MetersInPk;
    Meters := RemainingMeters mod MetersInPk;
    
    Result := Format('%dкм%dпк%dм', [Kilometers, Pikets, Meters]);
  except
    Result := '0км 0пк0м';
  end;
end;

// Альтернативная версия, которая принимает строку и конвертирует в число
function ConvertToDistanceFromString(Value: string; AddMeters: Integer = 1101): string;
var
  IntValue: Integer;
begin
  try
    IntValue := StrToInt(Value);
    Result := ConvertToDistance(IntValue, AddMeters);
  except
    Result := '0км 0пк0м';
  end;
end;


function GetCoordinatesFormatted: string;
var
  val: Double;
  intVal: Int64;
begin
  try
    val := PDouble(BaseAddress + _coordinate)^;
    intVal := Round(Abs(val));
    Result := ConvertToDistance(intVal);
  except
    Result := '0км 0пк0м';
  end;
end;

function GetALS: Byte;
begin
  try
    Result := PByte(BaseAddress + _als)^;
  except
    Result := 0;
  end;
end;

function GetAcceleration: string;
var
  val: Double;
  OldDecimalSeparator: Char;
begin
  try
    OldDecimalSeparator := DecimalSeparator;
    DecimalSeparator := '.';
    try
      if Air.Active then val:=CabMeters.Acceleration
      else val := PDouble(BaseAddress + _acceleration)^;
      Result := FormatFloat('0.00', val);
    finally
      DecimalSeparator := OldDecimalSeparator;
    end;
  except
    Result := 'Err';
  end;
end;

function ArtificialSignalColor(Code: Byte): string;
begin
  case Code of
    0: Result := 'В';  // Выключен
    1: Result := 'Б';  // Белый
    2: Result := 'К';  // Красный
    3: Result := 'КЖ'; // Красно-желтый
    4: Result := 'Ж';  // Желтый
    5: Result := 'З';  // Зеленый
    else Result := '?';
  end;
end;

function GetTrafficLightsSequence: string;
var
  OneDirection: Boolean;
  TrafficLightState: Byte;
begin
  // ZDS-Booster perf: этот источник рендерится как кастомный 3D-текст каждый
  // кадр. Раньше функция на каждом вызове грузила svetofor1/2.dat и писала
  // ~15 строк в traffic_lights.log, хотя результат зависит только от флага
  // направления и состояния искусственного светофора (данные пикетов в
  // итоговую строку не попадали). Результат прежний, без дискового I/O.
  try
    try
      OneDirection := PByte(BaseAddress + _signalDirectionFlag)^ = 1;
    except
      OneDirection := True;
    end;
    if OneDirection then
      Result := 'ЗЖКЧ'
    else
    begin
      try
        TrafficLightState := PByte(BaseAddress + _als)^;
      except
        TrafficLightState := 2;
      end;
      Result := ArtificialSignalColor(TrafficLightState) + 'ЗЖКЧ';
    end;
  except
    Result := 'ERR';
  end;
end;


initialization
  if ZDSVersion = 54 then
  begin
    _speedLimit               := $32CA78;
    _speed                    := $04F6FCE0;
    _targetSpeed              := $32CA7C;
    _targetDistance            := $8BEB730;
    _currentPiket              := $0032CBFC;
    _frequency                 := $32CA98;
    _pathNumber                := $4F711D0;
    _pathDirection             := $32CA8C;
    _stationListPtr            := $003E74F0;
    _signalScanCurrentPiket    := $32CBFC;
    _routePath                 := $8DB7F2F;
    _hour                      := $8BEB8AC;
    _minute                    := $8BEB8B0;
    _second                    := $8BEB8B4;
    _pressureTm                := $8CF3FA8;
    _locoId                    := $4F711B4;
    _pressureAltPtr            := $8CF45D0;
    _pressureTcDirect          := $8CF4020;
    _pressureCommonPtr         := $4F7114C;
    _pressureChs4KvrPtr        := $32B46C;
    _pressureDefaultPtr        := $0375CE8;
    _coordinate                := $3E79A8;
    _als                       := $8BEB744;
    _acceleration              := $32CAAC;
    _controllerED4M            := 0; // не найдено
    _wagonCountAbs             := 0; // не найдено
    _signalScanBase            := $8BEB8D4;
    _trafficLightAddr          := $8BEB744;
    _chs8TrainPtr              := 0; // не найдено
    _signalDirectionFlag       := 0; // 54 не имеет этого поля
  end
  else
  begin
    _speedLimit               := $34987C;
    _speed                    := $04F8C28C;
    _targetSpeed              := $349880;
    _targetDistance            := $8C07EB8;
    _currentPiket              := $8C08054;
    _frequency                 := $3498A4;
    _pathNumber                := $4F8D958;
    _pathDirection             := $349890;
    _stationListPtr            := $403AEC;
    _signalScanCurrentPiket    := $349A0C;
    _routePath                 := $8DD46D7;
    _hour                      := $8C08034;
    _minute                    := $8C08038;
    _second                    := $8C0803C;
    _pressureTm                := $8D10738;
    _locoId                    := $4F8D93C;
    _pressureAltPtr            := $8D10D78;
    _pressureTcDirect          := $8D107B0;
    _pressureCommonPtr         := $4F8D8D4;
    _pressureChs4KvrPtr        := $34846C;
    _pressureDefaultPtr        := $04F8D8D4;
    _coordinate                := $403F50;
    _als                       := $8C07ECC;
    _acceleration              := $3498B8;
    _controllerED4M            := $08DD5B05;
    _wagonCountAbs             := $00749990;
    _signalScanBase            := $900805C;
    _trafficLightAddr          := $8C07ECC;
    _chs8TrainPtr              := $00348538;
    _signalDirectionFlag       := $349818;
  end;

end.
