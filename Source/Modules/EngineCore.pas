//----------------------------------------------------------------------------//
//DRON's OpenGl Engine V 1.0 http://dronprogs.mirgames.ru                     //
//                                                                            //
// EngineCore.pas V 1.1, 02.04.2008                                           //
//                                                                            //
// Simply main Engine routines.                                               //
//                                                                            //
// Copyright (C) 2005-2006 Korotkov Andrew aka DRON                           //
//                                                                            //
//This program is free software; you can redistribute it and/or               //
//modify it under the terms of the GNU General Public License                 //
//as published by the Free Software Foundation; either version 2              //
//of the License, or any later version.                                       //
//                                                                            //
//This program is distributed in the hope that it will be useful,             //
//but WITHOUT ANY WARRANTY; without even the implied warranty of              //
//MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the               //
//GNU General Public License (http://www.gnu.org/copyleft/gpl.html)           //
//for more details.                                                           //
//----------------------------------------------------------------------------//
unit EngineCore;

interface
uses SysUtils, Windows, Messages, Variables, OpenGl, DrawFunc2D, Textures,
EngineUtils, DrawFunc3D, DMD_MultyMesh, Console, Sound, DPC_packages, Advanced3D, Net,
IniFile, CheatMenu, DiscordRPC, FXAA, Bloom, PostFX, SystemTime, RA3Session, RA3Patches, RA3,
CameraResetPatch, CameraUnlock, FreecamWorldAnchor, WeatherFX;

{$R DGLEngine.res}
{$R Logo.res}

function  AddTimer(Interval : Cardinal; OnTimerProcedure : pointer) : Cardinal; stdcall;
function  MaxMultiTexturingLayers : byte; stdcall;
function  IsShadowMapsSupported : boolean; stdcall;
function  IsDOT3Supported : boolean; stdcall;
function  EngineProcessInterval : byte; stdcall;
procedure DisableTimer(Ident : Cardinal); stdcall;
procedure EnableTimer(Ident : Cardinal); stdcall;
procedure SetTimerInterval(Ident, Interval : Cardinal); stdcall;
procedure StartKeyboardTextInput; stdcall;
procedure TextureCompression(Enable : boolean); stdcall;
procedure TextureMipMapping(Enable : boolean); stdcall;
procedure TextureFiltering(Enable : boolean); stdcall;
function  IsLeftMouseButtonPressed : boolean; stdcall;
function  IsRightMouseButtonPressed : boolean; stdcall;
procedure SetCutingPlanes(ZNear, ZFar : single); stdcall;
procedure SetViewAngle(Angle : single); stdcall;
procedure SetZBufferDepth(DepthBits : byte); stdcall;
function  GetScreenResX : integer; stdcall;
function  GetScreenResY : integer; stdcall;
procedure EndKeyboardTextInput; stdcall;
procedure EnableStencilBuffer; stdcall;
procedure AutoPause(Enable : boolean); stdcall;
function  GetKeyboardText : string; stdcall;
function  GetFPS : integer; stdcall;
procedure ApplicationName(Name : PAnsiChar); stdcall;
procedure SetEngineInifileName(Name : string); stdcall;
procedure SetEngineInitParametrs(ResX,ResY,ColorDepth, DisplayFrequency : integer; Fullscreen, VSync, UseEngineSettingsIni : boolean; WriteLog : boolean = true); stdcall;
procedure SetGameProcessInterval(Interval : byte); stdcall;
function  GetMousePos : Tpoint; stdcall;
function  GetMouseButtonPressed : byte; stdcall;
procedure SetWindowPosition(Left, Top : integer); stdcall;
function  IsMouseMoveing : boolean; stdcall;
function  MouseWheelDelta : integer; stdcall;
procedure PleaseNoLogo; stdcall;
procedure RegProcedure(ID: WORD; ProcAdress: pointer); stdcall;
procedure UpdateRenderRect(NewWidth,NewHeight : integer); stdcall;
procedure EngineMainDraw; stdcall;
procedure FreePlugin(Name : string); stdcall;
procedure EngineProcessMessages(var Msg: tagMSG); stdcall;
procedure QuitEngine; stdcall;
function  GetPluginHandle(Name : string) : THandle;stdcall;
function  IsPluginLoaded(Name : string) : boolean; stdcall;
function  LoadPlugin(Filename : string; DGLE_DLL_Handle : THandle) : string; stdcall;
procedure StartEngine; stdcall;
procedure StartEngine_DrawToPanel(PanelHandle : HWND); stdcall;
function  IsKeyPressed(Key : integer) : boolean; stdcall;
function  EngineVersion:shortstring; stdcall;
function  IsVShadersSupported : boolean; stdcall;
function  IsPShadersSupported : boolean; stdcall;
function  IsTexCompressionSupported : boolean; stdcall;
function  IsVBOSupported : boolean; stdcall;
procedure UseVBO(Enable : boolean); stdcall;
function  GetWindowHandle : HWND; stdcall;
procedure SceneUseMaterial(Enable : boolean); stdcall;
function  IsFBOSupported : boolean; stdcall;
procedure UseFBO(Enable : boolean); stdcall;

procedure SetTextureLODBias(x : integer); stdcall;
procedure SetTextureDefaultFilteringParameters(x: integer; y: integer); stdcall;


function ConsoleKeyPressed(Key:Integer):Boolean;
implementation
uses BoosterBLOKRuntime;

type
  TVSyncMode = (vsmSync, vsmNoSync);
  TSub_4877F4 = procedure(A: Double; B, C, D, E: DWORD); stdcall;

var
MBRight, MBleft : boolean;
LogoA : cardinal = 360;
Time, Time_Delta, Time_Old : DWORD;
paused : boolean = false;
FPSCount : Integer = 0;
FpsSumm : LongInt = 0;
CiclesCount : integer = 0;

TextInput : boolean = false;
InputText : string;

success: boolean = false;

keys : Array[0..255] of Boolean;
WheelDelta : integer = 0;

MouseMove : boolean = false;

MouseButton : Integer = -1;
BlockMouseDown: Boolean;
Xcoord, Ycoord : Integer;

h_Instance : HINST;

LastConfigReadTime: DWORD = 0;

ZDSimPatched: Boolean = False;


procedure ApplyZDSimPatches;
var
  NOPs: array[0..4] of Byte;
  j: Integer;
  OldProtect: DWORD;
  EnginePatchAddr: Cardinal;
  
  // Переменные для CALL-инструкций
  Call1Addr: Cardinal;
  Call2Addr: Cardinal;
  Call3Addr: Cardinal;
  HookAddr: Cardinal;
  HookSkorostemerAddr: Cardinal;
  CallAddress: Cardinal;
  NewOffset: Integer;
  CallBytes: array[0..4] of Byte;
  
  // Переменные для проверки файла
  LocType: Integer;
  LocNum: Integer;
  LocFolder: string;
  FilePath: string;
  IniPath: string;
  F: TextFile;
  Line, Key, Value: string;
  EqPos: Integer;
  
  // Функция получения папки локомотива
  function GetLocomotiveFolder(locType: Integer): string;
  begin
    case locType of
      812: Result := 'chs8';
      822: Result := 'chs7';
      882: Result := 'vl82';
      880: Result := 'vl80t';
      523: Result := 'chs4';
      524: Result := 'chs4kvr';
      621: Result := 'chs4t';
      2070: Result := 'tep70';
      2071: Result := 'tep70bs';
      1462: Result := 'm62';
      21014: Result := '2te10u';
      3154: Result := 'ed4m';
      3159: Result := 'ed9m';
      23152: Result := '2es5k';
      23142: Result := '2es4k';
      343: Result := 'chs2k';
      31714: Result := 'ep1m';
      811: Result := 'vl11m';
      885: Result := 'vl85';
      201318: Result := 'tem18dm';
      else
        Result := 'chs7'; // по умолчанию
    end;
  end;
  
begin
  if ZDSimPatched or IsRA3Session then Exit;



  try
    AddToLogFile(EngineLog, 'Starting ZDSim patches - checking settings and file...');
    
    // Читаем настройки из settings.ini напрямую
    IniPath := ExtractFilePath(ParamStr(0)) + 'settings.ini';
    AddToLogFile(EngineLog, 'Reading settings from: ' + IniPath);
    
    // Устанавливаем значения по умолчанию
    LocType := 885;
    LocNum := 167;
    
    if FileExists(IniPath) then
    begin
      AssignFile(F, IniPath);
      Reset(F);
      try
        while not Eof(F) do
        begin
          ReadLn(F, Line);
          
          // Убираем пробелы в начале и конце
          while (Length(Line) > 0) and (Line[1] = ' ') do
            Delete(Line, 1, 1);
          while (Length(Line) > 0) and (Line[Length(Line)] = ' ') do
            Delete(Line, Length(Line), 1);
            
          if (Length(Line) > 0) and (Line[1] <> ';') and (Line[1] <> '[') then
          begin
            EqPos := Pos('=', Line);
            if EqPos > 0 then
            begin
              Key := Copy(Line, 1, EqPos - 1);
              Value := Copy(Line, EqPos + 1, Length(Line) - EqPos);
              
              // Убираем пробелы из ключа и значения
              while (Length(Key) > 0) and (Key[Length(Key)] = ' ') do
                Delete(Key, Length(Key), 1);
              while (Length(Value) > 0) and (Value[1] = ' ') do
                Delete(Value, 1, 1);
              
              if Key = 'LocomotiveType' then
                LocType := StrToIntDef(Value, 885)
              else if Key = 'LocNum' then
                LocNum := StrToIntDef(Value, 167);
            end;
          end;
        end;
      finally
        CloseFile(F);
      end;
    end
    else
      AddToLogFile(EngineLog, 'Settings file not found, using defaults');
    
    AddToLogFile(EngineLog, 'Read from settings.ini: LocomotiveType=' + IntToStr(LocType) + ', LocNum=' + IntToStr(LocNum));
    
    // Получаем папку локомотива
    LocFolder := GetLocomotiveFolder(LocType);
    AddToLogFile(EngineLog, 'Locomotive folder: ' + LocFolder);
    
    // Формируем путь к файлу _skor.dmd
    FilePath := ExtractFilePath(ParamStr(0)) + 'data\' + LocFolder + '\' + IntToStr(LocNum) + '\_skor.dmd';
    AddToLogFile(EngineLog, 'Checking file: ' + FilePath);
    
    // Проверяем существование файла
    if not FileExists(FilePath) then
    begin
      AddToLogFile(EngineLog, 'File _skor.dmd not found, skipping ZDSim patches');
      Exit;
    end;
    
    AddToLogFile(EngineLog, 'File _skor.dmd found, applying patches...');
    
    // Подготавливаем данные для патчинга
    for j := 0 to 4 do
      NOPs[j] := $90;
    
    // Определяем адрес для версии
    EnginePatchAddr := $0072ABA2;
    if ZDSVersion = 54 then
      EnginePatchAddr := $0070E4F7;

    // Патчим главную инструкцию: mov byte ptr [eax], 1 -> mov byte ptr [eax], 0
    // По адресу .text:EnginePatchAddr меняем байт 01 на 00
    AddToLogFile(EngineLog, 'Patching main instruction at $' + IntToHex(EnginePatchAddr, 8));
    
    if VirtualProtect(Pointer(EnginePatchAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      // Ищем байт 01 в инструкции mov byte ptr [eax], 1 (обычно C6 00 01)
      // и заменяем на 00 для mov byte ptr [eax], 0 (станет C6 00 00)
      if PByte(EnginePatchAddr + 2)^ = $01 then // Проверяем что это действительно mov [eax], 1
      begin
        PByte(EnginePatchAddr + 2)^ := $00; // Меняем 1 на 0
        AddToLogFile(EngineLog, 'Successfully patched main instruction: mov byte ptr [eax], 1 -> mov byte ptr [eax], 0');
      end
      else
      begin
        AddToLogFile(EngineLog, 'Warning: instruction pattern not found at expected offset');
        // Попробуем найти байт 01 в окрестности
        for j := 0 to 3 do
        begin
          if PByte($0072ABA2 + j)^ = $01 then
          begin
            PByte($0072ABA2 + j)^ := $00;
            AddToLogFile(EngineLog, 'Found and patched byte 01->00 at offset +' + IntToStr(j));
            Break;
          end;
        end;
      end;
      
      VirtualProtect(Pointer(EnginePatchAddr), 4, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Failed to patch main instruction at $' + IntToHex(EnginePatchAddr, 8) + ', error: ' + IntToStr(GetLastError()));
    
    // Патчим call'ы
    AddToLogFile(EngineLog, 'Patching CALL addresses...');
    
    // Определяем адреса для версии
    Call1Addr := $006C4151;
    Call2Addr := $006C41FE;
    Call3Addr := $006C2FBB;
    HookAddr := $00488374;
    if ZDSVersion = 54 then
    begin
      Call1Addr := $006BE3F1;
      Call2Addr := $006BE49E;
      Call3Addr := $006BD25B;
      HookAddr := $00489830;
    end;

    // ПЕРВЫЙ CALL - заменяем на CALL к hook
    AddToLogFile(EngineLog, 'Creating CALL to hook at $' + IntToHex(Call1Addr, 8));
    
    try
      CallAddress := Call1Addr;
      HookSkorostemerAddr := HookAddr;
      
      // Вычисляем относительное смещение для CALL
      NewOffset := Integer(HookSkorostemerAddr) - Integer(CallAddress + 5);
      
      AddToLogFile(EngineLog, 'Hook address: $' + IntToHex(HookSkorostemerAddr, 8));
      AddToLogFile(EngineLog, 'Call address: $' + IntToHex(CallAddress, 8));
      AddToLogFile(EngineLog, 'Calculated offset: $' + IntToHex(Cardinal(NewOffset), 8));
      
      // Формируем CALL-инструкцию
      CallBytes[0] := $E8; // CALL near
      PInteger(@CallBytes[1])^ := NewOffset; // 4 байта смещения
      
      if VirtualProtect(Pointer(Call1Addr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
      begin
        Move(CallBytes, Pointer(Call1Addr)^, 5);
        VirtualProtect(Pointer(Call1Addr), 5, OldProtect, OldProtect);
        AddToLogFile(EngineLog, 'Successfully created CALL to hook at $' + IntToHex(Call1Addr, 8));
      end
      else
        AddToLogFile(EngineLog, 'Failed to patch call at $' + IntToHex(Call1Addr, 8) + ', error: ' + IntToStr(GetLastError()));
        
    except
      on E: Exception do
      begin
        AddToLogFile(EngineLog, 'Exception while creating CALL to hook: ' + E.Message);
        // В случае ошибки - ставим NOPs как fallback
        if VirtualProtect(Pointer(Call1Addr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          Move(NOPs, Pointer(Call1Addr)^, 5);
          VirtualProtect(Pointer(Call1Addr), 5, OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Fallback: patched $' + IntToHex(Call1Addr, 8) + ' with NOPs due to CALL creation error');
        end;
      end;
    end;
      
    // Второй CALL - оставляем как NOP
    if VirtualProtect(Pointer(Call2Addr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      Move(NOPs, Pointer(Call2Addr)^, 5);
      VirtualProtect(Pointer(Call2Addr), 5, OldProtect, OldProtect);
      AddToLogFile(EngineLog, 'Successfully patched call at $' + IntToHex(Call2Addr, 8));
    end
    else
      AddToLogFile(EngineLog, 'Failed to patch call at $' + IntToHex(Call2Addr, 8) + ', error: ' + IntToStr(GetLastError()));
      
    // ТРЕТИЙ CALL - заменяем на CALL к HookSkorostemerViaKLUB
    AddToLogFile(EngineLog, 'Creating CALL to HookSkorostemerViaKLUB at $' + IntToHex(Call3Addr, 8));
    
    try
      // Получаем адрес функции HookSkorostemerViaKLUB
      HookSkorostemerAddr := Cardinal(@HookSkorostemerViaKLUB);
      CallAddress := Call3Addr;
      
      // Вычисляем относительное смещение для CALL
      NewOffset := Integer(HookSkorostemerAddr) - Integer(CallAddress + 5);
      
      AddToLogFile(EngineLog, 'HookSkorostemerViaKLUB address: $' + IntToHex(HookSkorostemerAddr, 8));
      AddToLogFile(EngineLog, 'Call address: $' + IntToHex(CallAddress, 8));
      AddToLogFile(EngineLog, 'Calculated offset: $' + IntToHex(Cardinal(NewOffset), 8));
      
      // Формируем CALL-инструкцию
      CallBytes[0] := $E8; // CALL near
      PInteger(@CallBytes[1])^ := NewOffset; // 4 байта смещения
      
      if VirtualProtect(Pointer(Call3Addr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
      begin
        Move(CallBytes, Pointer(Call3Addr)^, 5);
        VirtualProtect(Pointer(Call3Addr), 5, OldProtect, OldProtect);
        AddToLogFile(EngineLog, 'Successfully created CALL to HookSkorostemerViaKLUB at $' + IntToHex(Call3Addr, 8));
      end
      else
        AddToLogFile(EngineLog, 'Failed to patch call at $' + IntToHex(Call3Addr, 8) + ', error: ' + IntToStr(GetLastError()));
        
    except
      on E: Exception do
      begin
        AddToLogFile(EngineLog, 'Exception while creating CALL to HookSkorostemerViaKLUB: ' + E.Message);
        // В случае ошибки - ставим NOPs как fallback
        if VirtualProtect(Pointer(Call3Addr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          Move(NOPs, Pointer(Call3Addr)^, 5);
          VirtualProtect(Pointer(Call3Addr), 5, OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Fallback: patched $' + IntToHex(Call3Addr, 8) + ' with NOPs due to CALL creation error');
        end;
      end;
    end;

// Дополнительный патч для push инструкции
AddToLogFile(EngineLog, 'Applying Launcher push patch...');

// Вычисляем абсолютный адрес
CallAddress := Cardinal(GetModuleHandle(nil)) + $2C4136;
AddToLogFile(EngineLog, 'Launcher push patch address: $' + IntToHex(CallAddress, 8));

if VirtualProtect(Pointer(CallAddress), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
begin
  if (PByte(CallAddress)^ = $68) and (PCardinal(CallAddress + 1)^ = $4129EB85) then
  begin
    PCardinal(CallAddress + 1)^ := $412b851f;
    AddToLogFile(EngineLog, 'Successfully patched push: $4129EB85 -> $412b851f');
  end
  else
    AddToLogFile(EngineLog, 'Push patch: pattern not found');
    
  VirtualProtect(Pointer(CallAddress), 5, OldProtect, OldProtect);
end
else
  AddToLogFile(EngineLog, 'Failed to patch push instruction, error: ' + IntToStr(GetLastError()));

    ZDSimPatched := True;
    AddToLogFile(EngineLog, 'All ZDSim patches applied successfully!');
    
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Critical error in ApplyZDSimPatches: ' + E.Message);
    end;
  end;
end;

procedure SetTextureLODBias(x : integer); stdcall;
begin
  InitLODBias := x;
end;

procedure SetTextureDefaultFilteringParameters(x: integer; y: integer); stdcall;
begin
  DefaultTextureMinFilter := x;
  DefaultTextureMagFilter := y;
end;

{Timer-------------------------------------------------------------------------}
function AddTimer(Interval : Cardinal; OnTimerProcedure : pointer) : Cardinal; stdcall;
begin
SetLength(EngTimers,Length(EngTimers)+1);
EngTimers[Length(EngTimers)-1].Active:=true;
EngTimers[Length(EngTimers)-1].Interval:=Interval;
EngTimers[Length(EngTimers)-1].Tick:=0;
@EngTimers[Length(EngTimers)-1].OnTimer:=OnTimerProcedure;
result:=Length(EngTimers)-1;
end;
{------------------------------------------------------------------}
procedure DisableTimer(Ident : Cardinal); stdcall;
begin
EngTimers[Ident].Active:=false;
end;
{------------------------------------------------------------------}
procedure EnableTimer(Ident : Cardinal); stdcall;
begin
EngTimers[Ident].Active:=true;
end;
{------------------------------------------------------------------}
procedure SetTimerInterval(Ident, Interval : Cardinal); stdcall;
begin
EngTimers[Ident].Interval:=Interval;
end;
{System Parametrs--------------------------------------------------------------}
function EngineVersion:shortstring; stdcall;
begin
result:=VERSION;
end;
{------------------------------------------------------------------}
function GetWindowHandle : HWND; stdcall;
begin
  result:=h_Wnd;
end;
function MaxMultiTexturingLayers : byte; stdcall;
var i : integer;
begin
 if not GL_ARB_multitexture then result:=1 else
 begin
  glGetIntegerv(GL_MAX_TEXTURE_UNITS_ARB,@i);
  result:=i;
 end;
end;
{------------------------------------------------------------------}
function IsShadowMapsSupported : boolean; stdcall;
begin
if not GL_ARB_shadow or not GL_ARB_depth_texture then result:=false else result:=true;
end;
{------------------------------------------------------------------}
function IsVShadersSupported : boolean; stdcall;
begin
result:=GL_ARB_vertex_program;
end;
{------------------------------------------------------------------}
function IsPShadersSupported : boolean; stdcall;
begin
result:=GL_ARB_fragment_program;
end;
{------------------------------------------------------------------}
function IsFBOSupported : boolean; stdcall;
begin
result:=GL_EXT_framebuffer_object;
end;
{------------------------------------------------------------------}
function IsVBOSupported : boolean; stdcall;
begin
result:=GL_ARB_vertex_buffer_object;
end;
{------------------------------------------------------------------}
function IsTexCompressionSupported : boolean; stdcall;
begin
result:=GL_ARB_texture_compression;
end;
{------------------------------------------------------------------}
function IsDOT3Supported : boolean; stdcall;
begin
result:=GL_ARB_texture_env_dot3;
end;
{------------------------------------------------------------------}
function EngineProcessInterval : byte; stdcall;
begin
result:=PROCESS_INTERVAL;
end;
{------------------------------------------------------------------}
procedure UseFBO(Enable : boolean); stdcall;
begin
_UseFBO:=Enable;
end;
{------------------------------------------------------------------}
procedure UseVBO(Enable : boolean); stdcall;
begin
_UseVBO:=Enable;
end;
{------------------------------------------------------------------}
procedure TextureCompression(Enable : boolean); stdcall;
begin
_TextureCompression:=Enable;
end;
{------------------------------------------------------------------}
procedure TextureMipMapping(Enable : boolean); stdcall;
begin
MipMapping:=Enable;
end;
{------------------------------------------------------------------}
procedure SceneUseMaterial(Enable : boolean); stdcall;
begin
_SceneDontUseMat:=not Enable;
end;
{------------------------------------------------------------------}
procedure TextureFiltering(Enable : boolean); stdcall;
begin
_TextureFiltering:=Enable;
end;
{------------------------------------------------------------------}
procedure SetCutingPlanes(ZNear, ZFar : single); stdcall;
begin
initZNear:=ZNear;
initZFar:=6000;
end;
{------------------------------------------------------------------}
procedure SetViewAngle(Angle : single); stdcall;
begin
initAngle:=Angle;
end;
{------------------------------------------------------------------}
procedure SetZBufferDepth(DepthBits : byte); stdcall;
begin
InitZBuffer:=DepthBits;
end;
{------------------------------------------------------------------}
function GetScreenResX : integer; stdcall;
begin
result:=InitResX;
end;
{------------------------------------------------------------------}
function GetScreenResY : integer; stdcall;
begin
result:=InitResY;
end;
{------------------------------------------------------------------}
procedure EnableStencilBuffer; stdcall;
begin
INITStencil:=true;
end;
{------------------------------------------------------------------}
procedure AutoPause(Enable : boolean); stdcall;
begin
_AllowAutoPause:=Enable;
end;
{------------------------------------------------------------------}
function GetFPS : integer; stdcall;
begin
result:=ExtFPS;
end;
{------------------------------------------------------------------}
procedure ApplicationName(Name : PAnsiChar); stdcall;
begin
WND_TITLE:=Name;
SetWindowText(h_Wnd, PChar(WND_TITLE));
end;
{------------------------------------------------------------------}
procedure SetEngineInifileName(Name : string); stdcall;
begin
IniFileName:=Name;
end;
{------------------------------------------------------------------}
procedure SetEngineInitParametrs(ResX,ResY,ColorDepth, DisplayFrequency : integer; Fullscreen, VSync, UseEngineSettingsIni : boolean; WriteLog : boolean = true); stdcall;
begin
  UseSettingsIni:=UseEngineSettingsIni;
  InitFullscreen:=Fullscreen;
  InitVsync:=VSync;
  InitResX:=ResX;
  InitResY:=ResY;
  InitPDepth:=ColorDepth;
  ISWriteLog:=WriteLog;
  InitFREQUENCY:=DisplayFrequency;
end;
{------------------------------------------------------------------}
procedure SetGameProcessInterval(Interval : byte); stdcall;
begin
PROCESS_INTERVAL:=Interval;
end;
{------------------------------------------------------------------}
procedure SetWindowPosition(Left, Top : integer); stdcall;
begin
 WinX:=Left;
 WinY:=Top;
end;
{------------------------------------------------------------------}
procedure PleaseNoLogo; stdcall;
begin
 ShowLogo:=false;
end;
{------------------------------------------------------------------}
procedure RegProcedure(ID: WORD; ProcAdress: pointer); stdcall;
begin

 case ID of
 0: @glDraw := ProcAdress;
 1: @ProcessGame := ProcAdress;
 2: @LoadTextures:= ProcAdress;
 3: @DestroyAll:= ProcAdress;
 end;//Case

end;
{Input-------------------------------------------------------------------------}
procedure StartKeyboardTextInput; stdcall;
begin
 TextInput:=true;
 InputText:='';
end;
{------------------------------------------------------------------}
function IsLeftMouseButtonPressed : boolean; stdcall;
begin
result:=Mbleft and not RA3OwnsMouse(1);
end;
{------------------------------------------------------------------}
function IsRightMouseButtonPressed : boolean; stdcall;
begin
result:=MbRight and not RA3OwnsMouse(2);
end;
{------------------------------------------------------------------}
procedure EndKeyboardTextInput; stdcall;
begin
 TextInput:=false;
end;
{------------------------------------------------------------------}
function GetKeyboardText : string; stdcall;
begin
result:=InputText;
end;
{------------------------------------------------------------------}
function GetMousePos : Tpoint; stdcall;
begin
 result.X:=round(MoveXcoord);
 result.Y:=round(MoveYcoord);
end;
{------------------------------------------------------------------}
function GetMouseButtonPressed : byte; stdcall;
begin
//1-left 2-right 3-middle
result:=MouseButton; if (result in [1,2]) and RA3OwnsMouse(result) then result:=0;
end;
{------------------------------------------------------------------}

function ConsoleKeyPressed(Key:Integer):Boolean;
begin Result:=keys[Key] end;

function IsKeyPressed(Key : integer) : boolean; stdcall;
begin
result:=Keys[Key];
if RA3NumberSelected then Result:=RA3KeyForRoute(Key,Result);

end;
{------------------------------------------------------------------}
function IsMouseMoveing : boolean; stdcall;
begin
result:=MouseMove;
MouseMove := False;
end;
{------------------------------------------------------------------}
function MouseWheelDelta : integer; stdcall;
begin
 result:=0;
 if WheelDelta<0 then result:=-1;
 if WheelDelta>0 then result:=1;

 // When Unlock Camera owns the normal (non-Ctrl) wheel, the render-rate
 // camera routine consumes the mirrored CameraWheelDelta queue instead.
 // Suppress the game's copy so one wheel notch is not applied twice.
 if (result <> 0) and IsCameraZoomEnabled and
    ((GetAsyncKeyState(VK_CONTROL) and $8000) = 0) then
   result := 0;

 WheelDelta:=0;
end;

{------------------------------------------------------------------------------}
//////////////////////////////ENGINE CORE///////////////////////////////////////
{------------------------------------------------------------------------------}
procedure EngineMainProcess;
var i : integer;
CurrentTime: DWORD;
begin

CurrentTime := GetTimer;
  
  // Обновление модулей раз в 500 мс
  if (CurrentTime - LastConfigReadTime) >= 500 then
  begin
    ProcessAllModules;
    LastConfigReadTime := CurrentTime;
  end;

  //UpdateDiscordRPC; // Обновляем Discord Rich Presence

     if ShowLogo and (LogoA<>0) then LogoA:=LogoA-1;
     if @ProcessGame<>nil then ProcessGame;

     if length(Plugins)<>0 then
       for i:=0 to length(Plugins)-1 do
        if (Plugins[i].Loaded) and (@Plugins[i].Process<>nil) then Plugins[i].Process;

     if length(EngTimers)<>0 then
      for i:=0 to length(EngTimers)-1 do
       if EngTimers[i].Active then
       begin
       EngTimers[i].Tick:=EngTimers[i].Tick+PROCESS_INTERVAL;
        if EngTimers[i].Tick>=EngTimers[i].Interval then
        begin
        EngTimers[i].Tick:=0;
        EngTimers[i].OnTimer;
        end;
       end;
end;
{------------------------------------------------------------------}
procedure glResizeWnd(Width, Height : Integer);
begin
  if (Height = 0) then
    Height := 1;
  CurW := width;
  CurH := height;

  glViewport(0, 0, Width, Height);

  glMatrixMode(GL_PROJECTION);
  glLoadIdentity();
  gluPerspective(initAngle, Width/Height, InitZNear, InitZFar);

  glMatrixMode(GL_MODELVIEW);
  glLoadIdentity();

  ResizeFXAA(Width, Height);
  ResizeBloom(Width, Height);
  ResizePostFX(Width, Height);
end;
{------------------------------------------------------------------}
procedure UpdateRenderRect(NewWidth,NewHeight : integer); stdcall;
begin
 glResizeWnd(NewWidth,NewHeight);
end;
{------------------------------------------------------------------}

// Lightweight frame measurement for the first three minutes of a route.
// A pause invalidates the interval. No changes to render settings.
var
  SampleStart,SampleFrames,SampleCount:Cardinal;
  SubmittedModels,SkippedModels,DrawTicks,DrawStart,DrawStop,Hz:Int64;

  FrameBins:array[0..2000] of Cardinal;
  PreviousSwap:Int64;

procedure MeasureSwaps;
var tick,elapsed,bin,count:Cardinal; stamp,delta:Int64;
begin
  if SampleCount>=36 then Exit;
  tick:=GetTickCount;
  QueryPerformanceCounter(stamp);
  if Hz=0 then QueryPerformanceFrequency(Hz);
  delta:=stamp-PreviousSwap;
  PreviousSwap:=stamp;
  if paused or (SampleStart=0) then begin
    FillChar(FrameBins,SizeOf(FrameBins),0);
    SampleStart:=tick;
    DrawTicks:=0; SampleFrames:=0; SubmittedModels:=0; SkippedModels:=0;
    Exit;
  end;
  if delta>=Hz div 5 then bin:=High(FrameBins)
  else bin:=(delta*10000+Hz-1) div Hz;
  Inc(FrameBins[bin]);
  Inc(SampleFrames);
  Inc(SubmittedModels,MeshCalls);
  Inc(SkippedModels,MeshSkipped);
  elapsed:=tick-SampleStart;
  if elapsed<5000 then Exit;
  count:=0;
  for bin:=0 to High(FrameBins) do begin
    Inc(count,FrameBins[bin]);
    if count*100>=SampleFrames*99 then Break;
  end;
  FillChar(FrameBins,SizeOf(FrameBins),0);
  AddToLogFile(EngineLog,Format('ZDS active frames=%d ms=%d fps=%.1f models/frame=%.0f culled/frame=%.0f range=%d drawMS=%.2f p99MS=%.1f',
    [SampleFrames,elapsed,1000.0*SampleFrames/elapsed,SubmittedModels/SampleFrames,SkippedModels/SampleFrames,RouteRangeMeters,1000.0*DrawTicks/Hz/SampleFrames,bin/10.0]));
  Inc(SampleCount);
  DrawTicks:=0; SampleFrames:=0; SubmittedModels:=0; SkippedModels:=0;
  SampleStart:=tick;
end;



// In 55.008 DrawPrompting lays out the stock LocPromptingString.
// A native RA3 has no stock locomotive routine populating that string.
// Match the native mode gates and keep route warnings in their own slot.
procedure DrawRA3Prompting;
var font:Cardinal;msg:string;w,h,x,y:Integer;scale:Double;
begin
  if not RA3NumberSelected or not RouteReady or not RA3FrameDrawn or
     (ZDSVersion<>55) or (PInteger($749918)^<=0) or (PByte($791FC0)^<>0) or
     (PByte($803AD0)^<>0) or (PCardinal($90043B4)^<>0) then Exit;
  font:=PCardinal($803AE8)^;
  if (font>=Cardinal(Length(DGLFonts))) or not DGLFonts[font].Load then Exit;
  msg:=RA3Prompt;
  if msg='' then Exit;
  scale:=0.75;
  w:=GetTextWidth(font,msg,scale);
  if w>InitResX-24 then begin
    scale:=scale*(InitResX-24)/w;
    w:=GetTextWidth(font,msg,scale)
  end;
  h:=GetTextHeight(font,msg,scale);
  x:=InitResX-w-10;y:=InitResY-h-6;
  glPushAttrib(GL_ALL_ATTRIB_BITS);
  try
    Begin2D;
    try
      DrawRectangle2D(x-6,y-4,w+16,h+10,0,145,True);
      DrawText2D(font,x,y-Round(h*(1-scale)/2),msg,$EEFF9D,220,scale)
    finally End2D end
  finally glPopAttrib end
end;
procedure EngineMainDraw; stdcall;
var i : cardinal;
begin

      //PSingle($8CC9A4)^ := -2.0;

      // ZDS-Booster: tell PostFX a new frame is starting so the per-frame
      // Pre2D snapshot flag can be reset. Done before anything else draws
      // (and crucially before glClear) — only the first Begin2D in this
      // frame will then trigger the snapshot.
      if Assigned(PostFX_OnBeginFrame) then PostFX_OnBeginFrame();

      // ZDS-Booster: пишет системное время Windows в AbsoluteTime
      // симулятора (если включено в WORLD-вкладке). No-op при выключенной
      // настройке или если адрес ещё не валиден (раннее меню запуска).
      ApplySystemTimeOverride;

        ProcessFreecam;

      // ZDS-Booster: одно- и покадровые патчи RA-3. Идёт ПОСЛЕ
      // ProcessFreecam, чтобы наши значения camera-X/Y/Z перебивали
      // то, что туда мог записать freecam — это соблюдение "якорной"
      // позиции независимо от свободной камеры. Сам модуль no-op'ит
      // пока память невалидна, безопасно вызывать каждый кадр.
      if not paused then ApplyRA3PerFrame;
      if RA3NumberSelected then PublishRA3;

//        if not success then
//          begin
//            ApplyMaxVisibleDistance;
//            ProcessStepForwardConfig;
//            PatchDrawSkyCall;
//
//            success := True;
//          end;
        
        LoadSettingsAndCustomModels;

        //ProcessDayNightSystem;

        FPSCount:=FPSCount+1;

       BeginFXAAFrame;
       glClear(GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT);
       glLoadIdentity();

       _frustumcalculated:=false;

       Obj3DInfoCount := 0;
       MultyTexActive:=false;

       if length(Plugins)<>0 then
         for i:=0 to length(Plugins)-1 do
          if(Plugins[i].Loaded) and (@Plugins[i].DrawPre<>nil) then Plugins[i].DrawPre;

      // World-anchor применяется непосредственно перед glDraw, после всех
      // подготовительных writers и DrawPre-плагинов. Это минимизирует окно,
      // в котором simulation thread может обновить origin между чтением
      // world-трансформации и чтением камеры renderer-ом.
      

       // Unlock camera: consume the mirrored wheel queue at render rate,
       // then update the RMB look angles before the game draw.
       ApplyCameraWheelZoomFrame;
              ApplyCameraUnlockFrame;
       ApplyFreecamWorldAnchor;

       RA3FrameDrawn:=False;
       MeshCalls:=0;MeshSkipped:=0;
       QueryPerformanceCounter(DrawStart);
       
       BeginAlsEnFrame;
       BlockKeyboardRequested:=False;
       BlokMount.depth:=0; BlokMount.labels:=0;
       WeatherStart(paused); if @glDraw<>nil then glDraw; WeatherEnd;
       QueryPerformanceCounter(DrawStop);
       Inc(DrawTicks,DrawStop-DrawStart);

      // ZDS-Booster: подавление сброса камеры по ЛКМ-в-центре когда мышь
      // наведена на контроллер/кран/РБ/РБС/гизмо. Идёт СРАЗУ ПОСЛЕ glDraw
      // потому что DrawRA3.UpdateHover (источник HoveredController и
      // HoveredBrake) и UpdateGizmoFrameRA3 (источник HoveredGizmoAxis)
      // вызываются ВНУТРИ glDraw — нужно сначала прогнать их, потом
      // обновлять флаг для следующего вызова PROCESSKEYS.
      // Само инсталлирование патча в Launcher.exe — однократное при
      // первом вызове, последующие вызовы только обновляют флаг.
      UpdateCameraResetSuppress;

       if length(Plugins)<>0 then
         for i:=0 to length(Plugins)-1 do
          if(Plugins[i].Loaded) and (@Plugins[i].DrawPost<>nil) then Plugins[i].DrawPost;

       // ZDS-Booster: unified PostFX render-graph (PostFX.pas).
       // Замечание о порядке: пост-обработка идёт ДО отрисовки наших 2D-
       // оверлеев (CheatMenu и Logo), чтобы bloom/tonemap/vignette/grain
       // не размывали и не подкрашивали меню F12 и логотип. Игровой 2D-HUD
       // (внутри glDraw) при этом всё ещё проходит через PostFX — отделить
       // его без хуков в ZDSimulator.exe нельзя.
       //
       // ApplyPostFX сохраняет/восстанавливает GL-state через glPushAttrib,
       // так что DrawCheatMenu / DrawTexture2D работают как раньше.
       ApplyPostFX;

       
       // One keyboard per frame. Never enter 2D while drawing cab geometry.
       BlockKeyboardVisible:=False;
       if BlockKeyboardRequested and BLOCKInitialized then begin
         glPushAttrib(GL_ALL_ATTRIB_BITS);
         try DrawBlockKeyboard(GetMousePos) finally glPopAttrib end;
       end;
       DrawRA3Prompting;
       DrawCheatMenu;

       if ShowLogo and (LogoA<>0) then
       begin
        Begin2D;
        if LogoA>200 then i:=200 else i:=LogoA;
         DrawTexture2D(Logo,InitResX-LOGO_SIZE,InitResY-LOGO_SIZE,LOGO_SIZE,LOGO_SIZE,0,i,$FFFFFF,false);
        End2D;
       end;

      // ZDS-Booster perf fix: glFinish() блокировал CPU до конца GPU-кадра,
      // убивая pipelining и FPS на современных GPU. SwapBuffers сам делает
      // implicit flush, поэтому отдельные glFlush/glFinish не нужны и при
      // их отсутствии 165 Hz ощущается реально (а не урезается до 30-60).
      if paused then Sleep(1);

      
      SwapBuffers(h_DC);
      MeasureSwaps;
end;



{------------------------------------------------------------------}
procedure FreePlugin(Name : string); stdcall;
var i : integer;
begin
 for i:=0 to length(Plugins)-1 do
  if (Plugins[i].Name=Name) and Plugins[i].Loaded then
  begin
  Plugins[i].Loaded:=false;
  if @Plugins[i].Free<>nil then Plugins[i].Free;
  if not FreeLibrary(Plugins[i].Handle) then
  begin
  AddToLogFile(EngineLog,'Error unloading plugin "'+ Name +'"!');
  Exit;
  end;
  AddToLogFile(EngineLog,'Plugin "'+ Name +'" has been freed properly.');
  Exit;
  end;
AddToLogFile(EngineLog,'Plugin "'+ Name +'" is not loaded!');
end;
{------------------------------------------------------------------}
procedure glKillWnd(Fullscreen : Boolean);
var 
  i : integer;
  CleanupTimeout: Cardinal;
  ForcedShutdown: Boolean;
begin
  CleanupTimeout := GetTickCount;
  ForcedShutdown := False;
  
  try
    // Устанавливаем флаг завершения как можно раньше
    StartQuitingEngine := True;
    
    // Быстрое отключение таймеров
    try
      KillTimer(h_Wnd, FPS_TIMER);
      KillTimer(h_Wnd, PROCESS_TIMER);
    except
      // Игнорируем ошибки с таймерами
    end;

    // Вызываем пользовательскую процедуру очистки с тайм-аутом
    try
      if @DestroyAll <> nil then
      begin
        DestroyAll;
        // Проверяем, не зависла ли очистка
        if (GetTickCount - CleanupTimeout) > 2000 then
        begin
          try
            AddToLogFile(EngineLog, 'DestroyAll timeout exceeded, forcing shutdown');
          except
            // Игнорируем ошибки записи в лог
          end;
          ForcedShutdown := True;
        end;
      end;
    except
      on E: Exception do
      begin
        try
          AddToLogFile(EngineLog, 'DestroyAll error: ' + E.Message);
        except
          // Игнорируем ошибки записи в лог
        end;
        ForcedShutdown := True;
      end;
    end;

    if ForcedShutdown then Exit;

    // Освобождаем плагины с тайм-аутом
    try
      if length(Plugins) <> 0 then
      begin
        for i := 0 to length(Plugins) - 1 do
        begin
          if Plugins[i].Loaded then
          begin
            try
              FreePlugin(Plugins[i].Name);
            except
              // Игнорируем ошибки освобождения плагинов
            end;
          end;
          
          // Проверяем тайм-аут
          if (GetTickCount - CleanupTimeout) > 3000 then
          begin
            try
              AddToLogFile(EngineLog, 'Plugin cleanup timeout, forcing shutdown');
            except
              // Игнорируем ошибки записи в лог
            end;
            ForcedShutdown := True;
            Break;
          end;
        end;
      end;
      Plugins := nil;
    except
      on E: Exception do
      begin
        try
          AddToLogFile(EngineLog, 'Plugin cleanup error: ' + E.Message);
        except
          // Игнорируем ошибки записи в лог
        end;
        ForcedShutdown := True;
      end;
    end;

    if ForcedShutdown then Exit;

    // Освобождаем движок с тайм-аутом
    try
      FreeEng;
      if (GetTickCount - CleanupTimeout) > 5000 then
      begin
        try
          AddToLogFile(EngineLog, 'FreeEng timeout exceeded');
        except
          // Игнорируем ошибки записи в лог
        end;
        ForcedShutdown := True;
      end;
    except
      on E: Exception do
      begin
        try
          AddToLogFile(EngineLog, 'FreeEng error: ' + E.Message);
        except
          // Игнорируем ошибки записи в лог
        end;
        ForcedShutdown := True;
      end;
    end;

    if ForcedShutdown then Exit;

    // Быстрая очистка массивов
    try
      ConsoleList := nil;
      Commands := nil;
      EngTimers := nil;
    except
      // Игнорируем ошибки очистки массивов
    end;

    // Освобождаем звук
    try
      StopRA3Audio;
      FreeSound;
    except
      // Игнорируем ошибки звука
    end;

    // Восстанавливаем дисплей
    if Fullscreen and not DrawToPanel then
    begin
      try
        ChangeDisplaySettings(devmode(nil^), 0);
      except
        // Игнорируем ошибки изменения дисплея
      end;
    end;

    if not DrawToPanel then
    begin
      try
        ShowCursor(True);
      except
        // Игнорируем ошибки курсора
      end;
    end;

    // FXAA/Bloom cleanup must happen while context is still current.
    try
      ShutdownFXAA;
      ShutdownBloom;
    except
      // ignore — engine is shutting down anyway
    end;

    // OpenGL очистка с защитой от зависания
    try
      if h_RC <> 0 then
      begin
        if not wglMakeCurrent(h_DC, 0) then
        begin
          try
            AddToLogFile(EngineLog, 'Release of DC and RC failed!');
          except
            // Игнорируем ошибки записи в лог
          end;
        end;

        if not wglDeleteContext(h_RC) then
        begin
          try
            AddToLogFile(EngineLog, 'Release of rendering context failed!');
          except
            // Игнорируем ошибки записи в лог
          end;
        end;
        h_RC := 0;
      end;
    except
      on E: Exception do
      begin
        try
          AddToLogFile(EngineLog, 'OpenGL cleanup error: ' + E.Message);
        except
          // Игнорируем ошибки записи в лог
        end;
      end;
    end;

    try
      if (h_DC > 0) and (h_Wnd <> 0) then
      begin
        if ReleaseDC(h_Wnd, h_DC) = 0 then
        begin
          try
            AddToLogFile(EngineLog, 'Release of device context failed!');
          except
            // Игнорируем ошибки записи в лог
          end;
        end;
        h_DC := 0;
      end;
    except
      on E: Exception do
      begin
        try
          AddToLogFile(EngineLog, 'DC cleanup error: ' + E.Message);
        except
          // Игнорируем ошибки записи в лог
        end;
      end;
    end;

    if not DrawToPanel then
    begin
      try
        if h_Wnd <> 0 then
        begin
          if not DestroyWindow(h_Wnd) then
          begin
            try
              AddToLogFile(EngineLog, 'Unable to destroy window!');
            except
              // Игнорируем ошибки записи в лог
            end;
          end;
          h_Wnd := 0;
        end;
      except
        on E: Exception do
        begin
          try
            AddToLogFile(EngineLog, 'Window destruction error: ' + E.Message);
          except
            // Игнорируем ошибки записи в лог
          end;
        end;
      end;

      try
        if not UnRegisterClass('DGLEngine', h_Instance) then
        begin
          try
            AddToLogFile(EngineLog, 'Unable to unregister window class!');
          except
            // Игнорируем ошибки записи в лог
          end;
        end;
      except
        on E: Exception do
        begin
          try
            AddToLogFile(EngineLog, 'Class unregistration error: ' + E.Message);
          except
            // Игнорируем ошибки записи в лог
          end;
        end;
      end;
    end;

    // Финальная запись в лог с информацией о FPS
    try
      if ciclescount = 0 then ciclescount := 1;
      AddToLogFile(EngineLog, 'Average FPS: ' + inttostr(FpsSumm div ciclescount));
      AddToLogFile(EngineLog, 'Engine shutdown completed.', false, true);
    except
      // Если лог не работает, ничего не делаем
    end;

  except
    on E: Exception do
    begin
      // Критическая ошибка - записываем и принудительно завершаем
      try
        AddToLogFile(EngineLog, 'CRITICAL shutdown error: ' + E.Message + ' - forcing immediate exit');
      except
        // Если даже это не работает, просто выходим
      end;
    end;
  end;
end;


{------------------------------------------------------------------}
function WndProc(hWnd: HWND; Msg: UINT; wParam: WPARAM; lParam: LPARAM): LRESULT; stdcall;
var 
  i : integer; 
  s: string;
  PlMsg : tagMSG;
begin
  // В начале функции добавляем проверку флага завершения
  if StartQuitingEngine then
  begin
    Result := DefWindowProc(hWnd, Msg, wParam, lParam);
    Exit;
  end;

  // Обработка сообщений плагинов с защитой от ошибок
  try
    if length(Plugins) <> 0 then
    begin
      for i := 0 to length(Plugins) - 1 do
      begin
        if Plugins[i].Loaded then
        begin
          try
            PlMsg.hWnd := hWnd;
            PlMsg.Message := Msg;
            PlMsg.wParam := wParam;
            PlMsg.lParam := lParam;
            if @Plugins[i].OnMessage <> nil then 
              Plugins[i].OnMessage(PlMsg);
          except
            // Игнорируем ошибки в плагинах
          end;
        end;
      end;
    end;
  except
    // Игнорируем ошибки массива плагинов
  end;

  case (Msg) of
    WM_KILLFOCUS:
     begin
      try
        BlockMouseDown:=False;
        if RA3NumberSelected then begin
          FillChar(keys,SizeOf(keys),0); RA3ReleaseKeys
        end;
        RA3CancelMouse; if _AllowAutoPause then
        begin
          paused := true;
          PauseRA3Audio(True);
          SetWindowText(h_Wnd, PChar(WND_TITLE + ' [Paused]'));
        end;
      except
        // Игнорируем ошибки паузы
      end;
      result := 0;
     end;

    WM_SETFOCUS:
     begin
      try
        paused := false;
        PauseRA3Audio(False);
        SetWindowText(h_Wnd, PChar(WND_TITLE));
      except
        // Игнорируем ошибки снятия паузы
      end;
      result := 0;
     end;
     
    WM_CLOSE:
     if not DrawToPanel then
      begin
        // Устанавливаем флаг немедленно и максимально быстро завершаем
        StartQuitingEngine := True;
        try
          PostQuitMessage(0);
        except
          // Если PostQuitMessage не работает, просто выходим
        end;
        Result := 0;
      end;
      
    WM_KEYDOWN:
      begin
        try
          if RA3NumberSelected and ((lParam and $40000000)=0) then
            RA3Keyboard(wParam,True,keys[VK_SHIFT] or (GetKeyState(VK_SHIFT)<0));
          if (wParam=VK_BACK) and ((lParam and $40000000)=0) and not RA3NumberSelected then
            WeatherWiperKey(keys[VK_SHIFT] or (GetKeyState(VK_SHIFT)<0));
          keys[wParam] := True;

          if wParam = 123 then
            ToggleMenu;

        except
          // Игнорируем ошибки массива клавиш
        end;
        Result := 0;
      end;
      
    WM_KEYUP:
      begin
        try
          if wParam = 44 then PrintScreen;
          keys[wParam] := False;
          if RA3NumberSelected then RA3Keyboard(wParam,False,False);
        except
          // Игнорируем ошибки обработки клавиш
        end;
        Result := 0;
      end;
      
   WM_CHAR:
      begin
        try
          if textinput then
          begin
           if wParam in [32..255] then 
             InputText := InputText + chr(wParam) 
           else if wParam = 8 then
            begin
            s := InputText;
            InputText := '';
            if length(s) > 1 then
             for i := 1 to length(s) - 1 do 
               InputText := InputText + s[i];
            end;
          end;

          if (ConsoleActive) and (not ConGoUp) then
          begin
          if (wParam = ord('`')) or (wParam = ord('~')) or (wParam = ord('¨')) or (wParam = ord('¸')) then
            if (not ConsoleDraw) then 
              ConsoleDraw := true 
            else if ConY > InitResY div 3 then 
              ConGoUp := true;
          if wParam = 8 then 
            CurentString := OnBack;
          if (wParam in [32..255]) and not (wParam in [ord('`'), ord('~')]) and (wParam <> ord('¨')) and (wParam <> ord('¸'))
          and (ConsoleDraw) then 
            CurentString := CurentString + chr(wParam);
          end;
        except
          // Игнорируем ошибки обработки текста
        end;
      end;
      
    WM_MOUSEWHEEL :
      begin
        try
          WheelDelta := SmallInt(HIWORD(wParam));
          if WheelDelta < 0 then
            Dec(CameraWheelDelta)
          else if WheelDelta > 0 then
            Inc(CameraWheelDelta);
        except
          WheelDelta := 0;
        end;
        Result := 0;
      end;
      
    WM_MOUSEMOVE:
      begin
        try
          MouseMove := True;
          MoveXcoord := LOWORD(lParam);
          MoveYcoord := HIWORD(lParam); RA3RightMotion(SmallInt(LOWORD(lParam)),SmallInt(HIWORD(lParam)));

          HandleMenuHover(Round(MoveXcoord), Round(MoveYcoord));
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
WM_LBUTTONDOWN:
  begin
    try
      ReleaseCapture();
      SetCapture(h_Wnd);
      BlockMouseDown:=HandleBlockKeyboardClick(LOWORD(lParam),HIWORD(lParam));
      if not BlockMouseDown then begin
        RA3MouseEdge(1,True); MouseButton := 1;
        MBLeft := True;
        Xcoord := LOWORD(lParam);
        Ycoord := HIWORD(lParam);
        HandleMenuClick(Xcoord, Ycoord);
      end;
    except
      // Игнорируем ошибки мыши
    end;
    Result := 0;
  end;
      
    WM_RBUTTONDOWN:
      begin
        try
          ReleaseCapture();
          SetCapture(h_Wnd);
          MoveXcoord:=LOWORD(lParam);MoveYcoord:=HIWORD(lParam);
          RA3MouseEdge(2,True); MouseButton := 2;
          MBRight := true;
          Xcoord := LOWORD(lParam);
          Ycoord := HIWORD(lParam);
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
    WM_MBUTTONDOWN:
      begin
        try
          ReleaseCapture();
          SetCapture(h_Wnd);
          MouseButton := 3;
          Xcoord := LOWORD(lParam);
          Ycoord := HIWORD(lParam);
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
    WM_RBUTTONUP:
      begin
        try
          ReleaseCapture();
          MBRight := false;
          RA3RightMotion(SmallInt(LOWORD(lParam)),SmallInt(HIWORD(lParam)));
          RA3MouseEdge(2,False);
          MouseButton := 0;
          XCoord := 0;
          YCoord := 0;
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
    WM_LBUTTONUP:
      begin
        try
          ReleaseCapture();
          if BlockMouseDown then begin
            BlockMouseDown:=False;
            Result:=0;
            Exit;
          end;
          MBLeft := false; RA3MouseEdge(1,False);
          MouseButton := 0;
          XCoord := 0;
          YCoord := 0;

          HandleMenuMouseUp;
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
    WM_MBUTTONUP:
      begin
        try
          ReleaseCapture();
          MouseButton := 0;
          XCoord := 0;
          YCoord := 0;
        except
          // Игнорируем ошибки мыши
        end;
        Result := 0;
      end;
      
    WM_SIZE:
     if not DrawToPanel then
      begin
        try
          if OpenGLInitialized then
           glResizeWnd(LOWORD(lParam), HIWORD(lParam));
        except
          // Игнорируем ошибки изменения размера
        end;
        Result := 0;
      end;
      
    WM_TIMER :
       begin
        try
          if wParam = FPS_TIMER then
          begin
          try
            Mci_loop;
          except
            // Игнорируем ошибки звука
          end;

            FPSCount := Round(FPSCount * 1000/FPS_INTERVAL);
            ExtFPS := FPSCount;
            FpsSumm := FpsSumm + ExtFPS;
            ciclescount := ciclescount + 1;
            FPSCount := 0;
          end;
          
          if DrawToPanel and (wParam = PROCESS_TIMER) then 
          begin
            try
              EngineMainProcess;
            except
              // Игнорируем ошибки основного процесса
            end;
          end;
        except
          // Игнорируем ошибки таймера
        end;
       end;
    else
      Result := DefWindowProc(hWnd, Msg, wParam, lParam);
  end;
end;


{------------------------------------------------------------------}
procedure EngineProcessMessages(var Msg: tagMSG); stdcall;
begin
if (Msg.hwnd = h_Wnd) or (Msg.message=WM_KEYDOWN) or
(Msg.message=WM_KEYUP) or (Msg.message=WM_CHAR) then
 WndProc(h_Wnd,Msg.message,Msg.wParam,Msg.lParam);
end;
{------------------------------------------------------------------}
procedure QuitEngine; stdcall;
begin
StartQuitingEngine := True;
if DrawToPanel then glKillWnd(InitFullScreen);
end;
{------------------------------------------------------------------}
function GetPluginHandle(Name : string) : THandle;stdcall;
var i : integer;
begin
result:=0;
if length(Plugins)<>0 then
 for i:=0 to length(Plugins)-1 do
  if lowercase(Plugins[i].Name)=lowercase(Name) then
  begin
  result:=Plugins[i].Handle;
  Exit;
  end;
end;
{------------------------------------------------------------------}
function IsPluginLoaded(Name : string) : boolean; stdcall;
var i : integer;
begin
result:=false;
if length(Plugins)<>0 then
 for i:=0 to length(Plugins)-1 do
  if lowercase(Plugins[i].Name)=lowercase(Name) then
  begin
  result:=Plugins[i].Loaded;
  Exit;
  end;
end;
{------------------------------------------------------------------}
function LoadPlugin(Filename : string; DGLE_DLL_Handle : THandle) : string; stdcall;
var current : integer;
 function ExtractName(s : string):string;
 var i : integer;
 slash : boolean;
 begin
  result:='';
  slash:=false;
   for i:=1 to length(s)-4 do
   begin
    if s[i]='\' then slash:=true;
   result:=result+s[i];
   end;

 if not slash then exit;

 s:=result;
 result:='';

  for i:=1 to length(s) do
    if s[i]='\' then result:='' else result:=result+s[i];
end;

begin
result:='';
if fileexists(filename) then
begin
setlength(Plugins,length(Plugins)+1);
current:=length(Plugins)-1;

Plugins[current].Name:= ExtractName(Filename);
Plugins[current].Handle := LoadLibrary(PChar(Filename));

if Plugins[current].Handle=0 then
begin
setlength(Plugins,length(Plugins)-1);
MessageBox(0, PChar('Error loading plugin "'+ ExtractName(Filename) +'"!'), PChar('Plugin Unit'), MB_OK);
AddToLogFile(EngineLog,'Error loading plugin "'+ ExtractName(Filename) +'"!');
end;

@Plugins[current].Init:=GetProcAddress(Plugins[current].Handle,'Init');
@Plugins[current].DrawPre:=GetProcAddress(Plugins[current].Handle,'DrawPre');
@Plugins[current].DrawPost:=GetProcAddress(Plugins[current].Handle,'DrawPost');
@Plugins[current].Process:=GetProcAddress(Plugins[current].Handle,'Process');
@Plugins[current].Free:=GetProcAddress(Plugins[current].Handle,'Free');
@Plugins[current].OnMessage:=GetProcAddress(Plugins[current].Handle,'OnMessage');

result:=Plugins[current].Name;
Plugins[current].Loaded:=true;

if not StartQuitingEngine then
AddToLogFile(EngineLog,'Plugin "'+ ExtractName(Filename) +'" loaded successfully.');

if @Plugins[current].Init<>nil then Plugins[current].Init(DGLE_DLL_Handle,h_Wnd,PROCESS_INTERVAL);

end else
begin
MessageBox(0, PChar('File "'+ Filename +'" not found!'), PChar('Plugin Unit'), MB_OK);
AddToLogFile(EngineLog,'File "'+ Filename +'" not found!');
end;
end;
{------------------------------------------------------------------}
procedure VBL2(vsync : TVSyncMode);
var
   i : Integer;
begin
   if WGL_EXT_swap_control then
   begin
      i := wglGetSwapIntervalEXT;
      case VSync of
         vsmSync    : if i<>1 then wglSwapIntervalEXT(1);
         vsmNoSync  : if i<>0 then wglSwapIntervalEXT(0);
      else
         Assert(False);
      end;
   end;

end;

function IsTargetProcess: Boolean;
var
  ModuleName: array[0..MAX_PATH] of Char;
  ProcessName: string;
begin
  Result := False;
  
  // Получаем полный путь к исполняемому файлу текущего процесса
  if GetModuleFileName(0, ModuleName, MAX_PATH) > 0 then
  begin
    ProcessName := LowerCase(ExtractFileName(string(ModuleName)));
    
    // Проверяем, является ли это процессом Launcher.exe или ZDSimulator.exe
    Result := (ProcessName = 'launcher.exe') or (ProcessName = 'zdsimulator.exe');
  end;
end;
{--------------------------------------------------------------------}
// ZDS-Booster: bootstrap WGL ARB extensions via throwaway window.
// Required because wglChoosePixelFormatARB / wglCreateContextAttribsARB
// can only be queried through a live GL context, and a window's pixel
// format can only be set once.
procedure BootstrapWGLExtensions(
  out ChoosePFArb   : TwglChoosePixelFormatARB;
  out CreateCtxArb  : TwglCreateContextAttribsARB);
var
  DummyClass : TWndClass;
  DummyWnd   : HWND;
  DummyDC    : HDC;
  DummyRC    : HGLRC;
  DummyPFD   : TPIXELFORMATDESCRIPTOR;
  PF         : Integer;
  HI         : HINST;
begin
  ChoosePFArb  := nil;
  CreateCtxArb := nil;
  HI := GetModuleHandle(nil);

  ZeroMemory(@DummyClass, SizeOf(DummyClass));
  DummyClass.style         := CS_OWNDC;
  DummyClass.lpfnWndProc   := @DefWindowProc;
  DummyClass.hInstance     := HI;
  DummyClass.lpszClassName := 'DGLE_WGLBootstrap';
  if RegisterClass(DummyClass) = 0 then
    if GetLastError <> ERROR_CLASS_ALREADY_EXISTS then Exit;

  DummyWnd := CreateWindowEx(0, 'DGLE_WGLBootstrap', 'b', WS_OVERLAPPEDWINDOW,
                             0, 0, 1, 1, 0, 0, HI, nil);
  if DummyWnd = 0 then Exit;

  DummyDC := GetDC(DummyWnd);
  if DummyDC = 0 then
  begin
    DestroyWindow(DummyWnd);
    Exit;
  end;

  ZeroMemory(@DummyPFD, SizeOf(DummyPFD));
  DummyPFD.nSize      := SizeOf(DummyPFD);
  DummyPFD.nVersion   := 1;
  DummyPFD.dwFlags    := PFD_DRAW_TO_WINDOW or PFD_SUPPORT_OPENGL or PFD_DOUBLEBUFFER;
  DummyPFD.iPixelType := PFD_TYPE_RGBA;
  DummyPFD.cColorBits := 32;
  DummyPFD.cDepthBits := 24;
  DummyPFD.iLayerType := PFD_MAIN_PLANE;

  PF := ChoosePixelFormat(DummyDC, @DummyPFD);
  if (PF = 0) or (not SetPixelFormat(DummyDC, PF, @DummyPFD)) then
  begin
    ReleaseDC(DummyWnd, DummyDC);
    DestroyWindow(DummyWnd);
    Exit;
  end;

  DummyRC := wglCreateContext(DummyDC);
  if DummyRC = 0 then
  begin
    ReleaseDC(DummyWnd, DummyDC);
    DestroyWindow(DummyWnd);
    Exit;
  end;

  if wglMakeCurrent(DummyDC, DummyRC) then
  begin
    ChoosePFArb  := TwglChoosePixelFormatARB(wglGetProcAddress('wglChoosePixelFormatARB'));
    CreateCtxArb := TwglCreateContextAttribsARB(wglGetProcAddress('wglCreateContextAttribsARB'));
    wglMakeCurrent(0, 0);
  end;

  wglDeleteContext(DummyRC);
  ReleaseDC(DummyWnd, DummyDC);
  DestroyWindow(DummyWnd);
end;

// ZDS-Booster: pick a pixel format with MSAA on the real DC via ARB.
// Returns 0 on failure (caller falls back to ChoosePixelFormat).
// OutSamples receives the number of samples actually obtained.
function PickPixelFormatMSAA(DC : HDC; PixelDepth, ZBits : Integer;
                             UseStencil : Boolean; RequestedSamples : Integer;
                             ChoosePFArb : TwglChoosePixelFormatARB;
                             out OutSamples : Integer) : Integer;
const
  WGL_DRAW_TO_WINDOW_ARB   = $2001;
  WGL_ACCELERATION_ARB     = $2003;
  WGL_SUPPORT_OPENGL_ARB   = $2010;
  WGL_DOUBLE_BUFFER_ARB    = $2011;
  WGL_PIXEL_TYPE_ARB       = $2013;
  WGL_COLOR_BITS_ARB       = $2014;
  WGL_DEPTH_BITS_ARB       = $2022;
  WGL_STENCIL_BITS_ARB     = $2023;
  WGL_FULL_ACCELERATION_ARB = $2027;
  WGL_TYPE_RGBA_ARB        = $202B;
  WGL_SAMPLE_BUFFERS_ARB   = $2041;
  WGL_SAMPLES_ARB          = $2042;
var
  IA : array[0..23] of Integer;
  FA : array[0..0] of Single;
  Formats : array[0..7] of Integer;
  NumFormats : GLuint;
  TryCount, Stencil, n : Integer;
begin
  Result := 0;
  OutSamples := 0;
  if not Assigned(ChoosePFArb) then Exit;
  if RequestedSamples <= 1 then Exit;

  if UseStencil then Stencil := 8 else Stencil := 0;
  FA[0] := 0;
  TryCount := RequestedSamples;

  // Downgrade samples on failure: 16 -> 8 -> 4 -> 2 -> give up.
  while TryCount >= 2 do
  begin
    n := 0;
    IA[n] := WGL_DRAW_TO_WINDOW_ARB;   IA[n+1] := 1; Inc(n, 2);
    IA[n] := WGL_SUPPORT_OPENGL_ARB;   IA[n+1] := 1; Inc(n, 2);
    IA[n] := WGL_DOUBLE_BUFFER_ARB;    IA[n+1] := 1; Inc(n, 2);
    IA[n] := WGL_ACCELERATION_ARB;     IA[n+1] := WGL_FULL_ACCELERATION_ARB; Inc(n, 2);
    IA[n] := WGL_PIXEL_TYPE_ARB;       IA[n+1] := WGL_TYPE_RGBA_ARB; Inc(n, 2);
    IA[n] := WGL_COLOR_BITS_ARB;       IA[n+1] := PixelDepth; Inc(n, 2);
    IA[n] := WGL_DEPTH_BITS_ARB;       IA[n+1] := ZBits; Inc(n, 2);
    IA[n] := WGL_STENCIL_BITS_ARB;     IA[n+1] := Stencil; Inc(n, 2);
    IA[n] := WGL_SAMPLE_BUFFERS_ARB;   IA[n+1] := 1; Inc(n, 2);
    IA[n] := WGL_SAMPLES_ARB;          IA[n+1] := TryCount; Inc(n, 2);
    IA[n] := 0;                        IA[n+1] := 0;

    NumFormats := 0;
    if ChoosePFArb(DC, @IA[0], @FA[0], 8, @Formats[0], @NumFormats)
       and (NumFormats > 0) then
    begin
      Result := Formats[0];
      OutSamples := TryCount;
      Exit;
    end;

    TryCount := TryCount div 2;
  end;
end;

// ZDS-Booster: create GL 4.6 Compatibility context, downgrading on failure.
// Returns 0 if ARB path unavailable; caller falls back to wglCreateContext.
function CreateModernGLContext(DC : HDC;
                               CreateCtxArb : TwglCreateContextAttribsARB;
                               out GotMajor, GotMinor : Integer) : HGLRC;
const
  WGL_CONTEXT_MAJOR_VERSION_ARB            = $2091;
  WGL_CONTEXT_MINOR_VERSION_ARB            = $2092;
  WGL_CONTEXT_PROFILE_MASK_ARB             = $9126;
  WGL_CONTEXT_COMPATIBILITY_PROFILE_BIT_ARB = $00000002;
var
  Attribs : array[0..8] of Integer;
  Versions : array[0..4, 0..1] of Integer;
  i : Integer;
begin
  Result := 0;
  GotMajor := 0;
  GotMinor := 0;
  if not Assigned(CreateCtxArb) then Exit;

  // Try newest first, step down on failure.
  Versions[0, 0] := 4; Versions[0, 1] := 6;
  Versions[1, 0] := 4; Versions[1, 1] := 3;
  Versions[2, 0] := 4; Versions[2, 1] := 0;
  Versions[3, 0] := 3; Versions[3, 1] := 3;
  Versions[4, 0] := 3; Versions[4, 1] := 0;

  for i := 0 to High(Versions) do
  begin
    Attribs[0] := WGL_CONTEXT_MAJOR_VERSION_ARB;
    Attribs[1] := Versions[i, 0];
    Attribs[2] := WGL_CONTEXT_MINOR_VERSION_ARB;
    Attribs[3] := Versions[i, 1];
    Attribs[4] := WGL_CONTEXT_PROFILE_MASK_ARB;
    Attribs[5] := WGL_CONTEXT_COMPATIBILITY_PROFILE_BIT_ARB;
    Attribs[6] := 0;
    Attribs[7] := 0;
    Result := CreateCtxArb(DC, 0, @Attribs[0]);
    if Result <> 0 then
    begin
      GotMajor := Versions[i, 0];
      GotMinor := Versions[i, 1];
      Exit;
    end;
  end;
end;

function glCreateWnd(Width, Height : Integer; Fullscreen : Boolean; PixelDepth, Freq : Integer; Vsync : boolean) : Boolean;
var
  wndClass : TWndClass;
  LocType: Integer;
  dwStyle : DWORD;
  dwExStyle : DWORD;
  DTDC :  HDC;
  DT_W,DT_H : integer;
  dmScreenSettings : DEVMODE;
  PixelFormat : GLuint;
  pfd : TPIXELFORMATDESCRIPTOR;
  EngineIni : TIniFile;
  real_win_h,real_win_w, i, Major, Minor : integer;
  SysInfo : _SYSTEM_INFO;
  ChoosePFArb  : TwglChoosePixelFormatARB;
  CreateCtxArb : TwglCreateContextAttribsARB;
  MSAAPixelFormat : Integer;
  MSAASamplesGot  : Integer;
  ModernMajor, ModernMinor : Integer;
  ModernRC : HGLRC;
  AnisoQuery : GLfloat;



 function BoolToInt(Bool : boolean) : byte;
 begin
 if bool then result:=1 else result:=0;
 end;

begin

  LastConfigReadTime := GetTimer;

  AddToLogFile(EngineLog,ENGINE_LABEL+' Started...',true,true,true);
  AddToLogFile(EngineLog,'Build: '+VERSION);
  AddToLogFile(EngineLog,'http://dronprogs.mirgames.ru');

  GetSystemInfo(SysInfo);
  SetProcessAffinityMask(GetCurrentProcess, SysInfo.dwActiveProcessorMask);

if (UseSettingsIni) and (not DrawToPanel) then
begin
  if fileexists(IniFileName) then
  begin

    EngineIni:=TIniFile.Create(IniFileName);

    AddToLogFile(EngineLog,'Read Ini File ("'+IniFileName+'").');

    Width:=strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','ResX'));
    Height:=strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','ResY'));
    PixelDepth:=strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','PixelDepth'));
    Freq:= strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','DisplayFrequency'));

    InitResX:=Width;
    InitResY:=Height;
    InitPDepth:=PixelDepth;
    InitFREQUENCY:=Freq;

    if strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','Fullscreen')) = 1 then
    Fullscreen:=true else Fullscreen:=false;

    if strtoint(EngineIni.GetIniSectionKeyValue('Screen Mode','VSync')) = 1 then
    Vsync:=true else Vsync:=false;

    InitVSync:=Vsync;
    InitFullscreen:=Fullscreen;

 end else
 begin
 EngineIni:=TIniFile.Create(IniFileName);
 AddToLogFile(EngineLog,'Write Ini File ("'+IniFileName+'").');
 EngineIni.CreateIniSection('Screen Mode');
 EngineIni.SetIniSectionKeyValue('Screen Mode','ResX',inttostr(Width));
 EngineIni.SetIniSectionKeyValue('Screen Mode','ResY',inttostr(Height));
 EngineIni.SetIniSectionKeyValue('Screen Mode','PixelDepth',inttostr(PixelDepth));
 EngineIni.SetIniSectionKeyValue('Screen Mode','DisplayFrequency',inttostr(Freq));
 if Fullscreen then EngineIni.SetIniSectionKeyValue('Screen Mode','Fullscreen','1')
 else EngineIni.SetIniSectionKeyValue('Screen Mode','Fullscreen','0');
 if Vsync then EngineIni.SetIniSectionKeyValue('Screen Mode','VSync','1')
 else EngineIni.SetIniSectionKeyValue('Screen Mode','VSync','0');
 EngineIni.SaveToFile;
 end;

EngineIni.Destroy;
end;

InitOpenGL;

if not DrawToPanel then
begin
  h_Instance := GetModuleHandle(nil);
  ZeroMemory(@wndClass, SizeOf(wndClass));

  with wndClass do
  begin
    style         := CS_HREDRAW or
                     CS_VREDRAW or
                     CS_OWNDC;
    lpfnWndProc   := @WndProc;
    hInstance     := h_Instance;
    hCursor       := LoadCursor(0, IDC_ARROW);
    lpszClassName := 'DGLEngine';
  end;

  if (RegisterClass(wndClass) = 0) then
  begin
    MessageBox(0, 'Failed to register the window class! May be one DGLEngine instance is already opened.', 'Error', MB_OK or MB_ICONERROR);
    AddToLogFile(EngineLog,'Failed to register the window class! May be one DGLEngine instance is already opened.');
    Result := False;
    Exit
  end;

  if Fullscreen then
  begin
    ZeroMemory(@dmScreenSettings, SizeOf(dmScreenSettings));
    with dmScreenSettings do begin
      dmSize       := SizeOf(dmScreenSettings);
      dmPelsWidth  := Width;
      dmPelsHeight := Height;
      dmBitsPerPel := PixelDepth;
      dmDisplayFrequency:=Freq;
      dmFields     := DM_PELSWIDTH or DM_PELSHEIGHT or DM_BITSPERPEL or DM_DISPLAYFREQUENCY;
    end;

    if (ChangeDisplaySettings(dmScreenSettings, CDS_FULLSCREEN) = DISP_CHANGE_FAILED) then
    begin
      MessageBox(0, 'Unable to switch to fullscreen!', 'Error', MB_OK or MB_ICONERROR);
      AddToLogFile(EngineLog,'Unable to switch to fullscreen!');
      Fullscreen := False;
    end;
  end;


  if (Fullscreen) then
  begin
    dwStyle := WS_POPUP or
               WS_CLIPCHILDREN
               or WS_CLIPSIBLINGS;
    dwExStyle := WS_EX_APPWINDOW;
  real_win_w := Width;
  real_win_h := Height;
  WinX:=0;
  WinY:=0;
  end
  else
  begin
    dwStyle := WS_OVERLAPPED or WS_CAPTION or WS_SYSMENU or WS_MINIMIZEBOX;
    dwExStyle := WS_EX_APPWINDOW or
                 WS_EX_WINDOWEDGE;
  real_win_w := Width + GetSystemMetrics(SM_CXDLGFRAME) * 2 + 2;
  real_win_h := Height + GetSystemMetrics(SM_CYCAPTION) + GetSystemMetrics(SM_CYDLGFRAME) * 2 + 2;
  DTDC := GetDC( GetDesktopWindow() );
    DT_W := GetDeviceCaps( DTDC, HORZRES );
    DT_H := GetDeviceCaps( DTDC, VERTRES );
    ReleaseDC( GetDesktopWindow(), DTDC );
   if WinX+WinY=0 then
   begin
   WinX:=(DT_W-real_win_w) div 2;
   WinY:=(DT_H-real_win_h) div 2;
   end;
  end;

  ShowCursor(False);

  if Fullscreen then
  begin
  WinX:=0;
  WinY:=0;
  end;

  h_Wnd := CreateWindowEx(dwExStyle,'DGLEngine',WND_TITLE,dwStyle,WinX, WinY,real_win_w, real_win_h,0,0,h_Instance,nil);

  if h_Wnd = 0 then
  begin
    AddToLogFile(EngineLog,'Unable to create window!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to create window!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;
end;

  h_DC := GetDC(h_Wnd);
  if (h_DC = 0) then
  begin
    AddToLogFile(EngineLog,'Unable to get a device context!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to get a device context!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;


  with pfd do
  begin
    nSize           := SizeOf(TPIXELFORMATDESCRIPTOR);
    nVersion        := 1;
    dwFlags         := PFD_DRAW_TO_WINDOW
                       or PFD_SUPPORT_OPENGL
                       or PFD_DOUBLEBUFFER;
    iPixelType      := PFD_TYPE_RGBA;
    cColorBits      := PixelDepth;
    cRedBits        := 0;
    cRedShift       := 0;
    cGreenBits      := 0;
    cGreenShift     := 0;
    cBlueBits       := 0;
    cBlueShift      := 0;
    cAlphaBits      := 0;
    cAlphaShift     := 0;
    cAccumBits      := BoolToInt(INITStencil);
    cAccumRedBits   := 0;
    cAccumGreenBits := 0;
    cAccumBlueBits  := 0;
    cAccumAlphaBits := 0;
    cDepthBits      := InitZBuffer;
    cStencilBits    := BoolToInt(INITStencil);
    cAuxBuffers     := 0;
    iLayerType      := PFD_MAIN_PLANE;
    bReserved       := 0;
    dwLayerMask     := 0;
    dwVisibleMask   := 0;
    dwDamageMask    := 0;
  end;

  // ZDS-Booster: bootstrap ARB entry points before touching the real window's
  // pixel format. If any step fails we silently fall back to the legacy path.
  ChoosePFArb  := nil;
  CreateCtxArb := nil;
  MSAAPixelFormat := 0;
  MSAASamplesGot  := 0;
  BootstrapWGLExtensions(ChoosePFArb, CreateCtxArb);

  if (InitMSAASamples >= 2) and Assigned(ChoosePFArb) then
    MSAAPixelFormat := PickPixelFormatMSAA(h_DC, PixelDepth, InitZBuffer,
                                           INITStencil, InitMSAASamples,
                                           ChoosePFArb, MSAASamplesGot);

  if MSAAPixelFormat <> 0 then
    PixelFormat := MSAAPixelFormat
  else
  begin
    PixelFormat := ChoosePixelFormat(h_DC, @pfd);
    MSAASamplesGot := 0;
  end;

  if (PixelFormat = 0) then
  begin
    AddToLogFile(EngineLog,'Unable to find a suitable pixel format!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to find a suitable pixel format!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;

  if (not SetPixelFormat(h_DC, PixelFormat, @pfd)) then
  begin
    AddToLogFile(EngineLog,'Unable to set the pixel format!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to set the pixel format!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;

  ModernRC    := 0;
  ModernMajor := 0;
  ModernMinor := 0;
  if Assigned(CreateCtxArb) then
    ModernRC := CreateModernGLContext(h_DC, CreateCtxArb, ModernMajor, ModernMinor);

  if ModernRC <> 0 then
  begin
    h_RC := ModernRC;
    UsingModernContext := True;
    ActualGLMajor := ModernMajor;
    ActualGLMinor := ModernMinor;
  end
  else
  begin
    h_RC := wglCreateContext(h_DC);
    UsingModernContext := False;
  end;

  if (h_RC = 0) then
  begin
    AddToLogFile(EngineLog,'Unable to create an OpenGL rendering context!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to create an OpenGL rendering context!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;

  if (not wglMakeCurrent(h_DC, h_RC)) then
  begin
    AddToLogFile(EngineLog,'Unable to activate OpenGL rendering context!');
    glKillWnd(Fullscreen);
    MessageBox(0, 'Unable to create an OpenGL rendering context!', 'Error', MB_OK or MB_ICONERROR);
    Result := False;
    Exit;
  end;
  ReadExtensions;
  ReadImplementationProperties;
  OpenGLInitialized := True;
  ActualMSAASamples := MSAASamplesGot;

  // ZDS-Booster: enable MSAA if we actually got a multisample buffer.
  if ActualMSAASamples >= 2 then
    glEnable(GL_MULTISAMPLE);

  // ZDS-Booster: probe anisotropic cap directly. dglOpenGL's extension flag
  // can be unreliable on 3.0+ contexts (legacy glGetString(GL_EXTENSIONS)
  // sometimes returns NULL even in Compatibility profile). glGetFloatv with
  // GL_MAX_TEXTURE_MAX_ANISOTROPY_EXT is authoritative.
  // (Note: GL_TEXTURE_MAX_ANISOTROPY_EXT is the per-texture parameter,
  //  GL_MAX_TEXTURE_MAX_ANISOTROPY_EXT is the implementation limit — easy mixup.)
  ActualMaxAniso := 1.0;
  AnisoQuery := 0.0;
  glGetError; // clear any pre-existing error so our check is clean
  glGetFloatv(GL_MAX_TEXTURE_MAX_ANISOTROPY_EXT, @AnisoQuery);
  if (glGetError = GL_NO_ERROR) and (AnisoQuery > 1.0) then
  begin
    if (InitAnisoLevel > 0) and (InitAnisoLevel < Trunc(AnisoQuery)) then
      ActualMaxAniso := InitAnisoLevel
    else
      ActualMaxAniso := AnisoQuery;
  end;

  if not DrawToPanel then
    VBL2(vsmNoSync);

  SetTimer(h_Wnd, FPS_TIMER, FPS_INTERVAL, nil);

  if DrawToPanel then
  SetTimer(h_Wnd, PROCESS_TIMER, PROCESS_INTERVAL, nil);

  if not DrawToPanel then
  begin
  ShowWindow(h_Wnd, SW_SHOW);
  SetForegroundWindow(h_Wnd);
  SetFocus(h_Wnd);
  end;

  glResizeWnd(Width, Height);

      AddToLogFile(EngineLog,'--System Information--');
      GetWindowsVersion(Major,Minor);
      AddToLogFile(EngineLog,'Windows version: '+IntToStr(Major)+'.'+IntToStr(Minor));
      AddToLogFile(EngineLog,'CPU            : '+GetCPU);
      AddToLogFile(EngineLog,'RAM Available  : '+inttostr(round(GetMemoryFree/1048576+0.40))+'Mb');
      AddToLogFile(EngineLog,'RAM Total      : '+inttostr(round(GetMemory/1048576+0.40))+'Mb');
      AddToLogFile(EngineLog,'Video device   : '+glGetString(GL_RENDERER));
      AddToLogFile(EngineLog,'OpenGL         : '+glGetString(GL_VERSION)+' ('+glGetString(GL_VENDOR)+')');
      if UsingModernContext then
        AddToLogFile(EngineLog,'Context        : Modern (Compatibility Profile '
                     +IntToStr(ActualGLMajor)+'.'+IntToStr(ActualGLMinor)+')')
      else
        AddToLogFile(EngineLog,'Context        : Legacy (wglCreateContext fallback)');
      if ActualMSAASamples >= 2 then
        AddToLogFile(EngineLog,'MSAA           : '+IntToStr(ActualMSAASamples)+'x')
      else
        AddToLogFile(EngineLog,'MSAA           : off');
      if ActualMaxAniso > 1.0 then
        AddToLogFile(EngineLog,'Anisotropic    : '+IntToStr(Trunc(ActualMaxAniso))+'x')
      else
        AddToLogFile(EngineLog,'Anisotropic    : unsupported');
      //AddToLogFile(EngineLog,'OpenGL Extensions:'+glGetString(GL_EXTENSIONS));

      glGetIntegerv(GL_MAX_TEXTURE_SIZE,@i);
      AddToLogFile(EngineLog,'Maximum texture resolution:'+inttostr(i)+'x'+inttostr(i));
      if not GL_ARB_multitexture then
      AddToLogFile(EngineLog,'WARNING: Your card does not support multitexturing!') else
      begin
      glGetIntegerv(GL_MAX_TEXTURE_UNITS_ARB,@i);
      AddToLogFile(EngineLog,'Maximum multytexturing layers (in pipeline):'+inttostr(i));
      glGetIntegerv(GL_MAX_TEXTURE_IMAGE_UNITS_ARB,@i);
      AddToLogFile(EngineLog,'Maximum multytexturing layers (in shader):'+inttostr(i));
      end;

      if not WGL_EXT_swap_control then
      AddToLogFile(EngineLog,'WARNING: Your card does not support VSync!');

      if not GL_ARB_texture_compression then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Texture compression!');

      if not GL_ARB_texture_non_power_of_two then
      AddToLogFile(EngineLog,'WARNING: Your card doesnot support non power of two textures!');

      if not GL_ARB_vertex_program then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Vertex shaders!');

      if not GL_ARB_fragment_program then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Pixel shaders!');

      if not GL_ARB_texture_env_combine then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Texture enviroment combine extention!');

      if not GL_ARB_texture_compression then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Texture compression!');

      if not GL_ARB_shadow then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Shadow maps!');

      if not GL_ARB_depth_texture then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Depth textures!');

      if not GL_ARB_texture_env_dot3 then
      AddToLogFile(EngineLog,'WARNING: Your card does not support DOT3 Bump Mapping!');

      if not GL_ARB_texture_cube_map then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Cube Maps!');

      if not GL_ARB_vertex_buffer_object then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Vertex Buffer Objects!');

      if not GL_EXT_framebuffer_object then
      AddToLogFile(EngineLog,'WARNING: Your card does not support Frame Buffer Objects!');

      AddToLogFile(EngineLog,'----------------------');

  AddToLogFile(EngineLog,'Engine created.');
  if DrawToPanel then AddToLogFile(EngineLog,'Draw_To_Panel Mode.') else
  if FullScreen then if Freq=0 then
  AddToLogFile(EngineLog,'Fullscreen Mode:'+inttostr(Width)+'X'+inttostr(Height)+'X'+inttostr(PixelDepth)+' Windows define monitor friquency.'+#13+'VSync is '+booltostr(Vsync)+'.')
  else AddToLogFile(EngineLog,'Fullscreen Mode:'+inttostr(Width)+'X'+inttostr(Height)+'X'+inttostr(PixelDepth)+' '+inttostr(Freq)+'Hz.'+#13+'VSync is '+booltostr(Vsync)+'.')
  else AddToLogFile(EngineLog,'Windowed Mode.');

  glClearColor(0.0, 0.0, 0.0, 0.0);
  glShadeModel(GL_SMOOTH);
  glHint(GL_SHADE_MODEL,GL_NICEST);
  glEnable(GL_DEPTH_TEST);
  glDepthFunc(GL_LEQUAL);
  glDisable(GL_ALPHA_TEST);
  glClearDepth(1.0);

  glHint(GL_PERSPECTIVE_CORRECTION_HINT, GL_NICEST);

  glEnable(GL_TEXTURE_2D);
  glEnable(GL_NORMALIZE);
  glEnable(GL_COLOR_MATERIAL);

  // Legacy single-pass effects, kept for fallback even though ApplyPostFX
  // is what actually runs at present time (see EngineMainDraw).
  InitFXAA(Width, Height);
  InitBloom(Width, Height);
  InitPostFX(Width, Height);

  InitEng;

  InitCheatMenu;

if IsTargetProcess then
begin
  // БЕЗОПАСНАЯ ПРОВЕРКА ТИПА ЛОКОМОТИВА
  try
    // Сначала проверяем, что адрес читается
    if IsBadReadPtr(Pointer($00400000 + $4F8D93C), 4) then
    begin
      AddToLogFile(EngineLog, 'Locomotive type address not readable yet, hook skipped');
      Exit;
    end;

    // Читаем тип локомотива
    if IsRA3Session then PInteger($0538D93C)^:=RA3Type;
    LocType := PInteger(Pointer($00400000 + $4F8D93C))^;
    
    // Проверяем валидность (типы локомотивов обычно в диапазоне 100-50000)
    if not IsRA3Session and ((LocType > 50000) or (LocType < 100)) then
    begin
      AddToLogFile(EngineLog, 'Invalid locomotive type: ' + IntToStr(LocType) + ', hook skipped');
    end;
    
        if not IsRA3Session then case LocType of
          524, 880, 2070, 21014, 1462, 811, 882: begin

            ApplyKPD3Patch();
            ApplyBLOKPatch;
            AddToLogFile(EngineLog, 'KPD-3 patch applied for locomotive type: ' + IntToStr(LocType));
          end;
          822: begin
            WriteHookAddress;
            ApplyKPD3Patch();
            AddToLogFile(EngineLog, 'Hook activated for locomotive type 822 (CS7)');
          end;
          812: begin
            WriteHookAddressCHS8;
            ApplyKPD3Patch();
            AddToLogFile(EngineLog, 'Hook activated for locomotive type 812 (CS8)');
          end;
          3154: begin
            WriteHookAddressED4M;
            ApplyBLOKPatch;
            AddToLogFile(EngineLog, 'Hook activated for locomotive type 3154 (ED4M)');
          end;
          885: begin
            AddToLogFile(EngineLog, 'VL85 detected, applying ZDSim patches immediately...');
            ApplyZDSimPatches;  // Вызываем сразу при обнаружении
            ApplyKPD3Patch();
            ApplyBLOKPatch;
            AddToLogFile(EngineLog, 'ZDSim patches activation completed for locomotive type 885 (VL85)');
          end;

          else
            ApplyBLOKPatch;
            AddToLogFile(EngineLog, 'Hook not supported for locomotive type: ' + IntToStr(LocType));
        end;

  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Failed to check locomotive type: ' + E.Message + ', hook skipped');
    end;
  end;
end;

  //InitializeTrafficLightSystem;

  LoadLogo;

//  if not ConfigLoaded then
//  begin
//    LoadConfigFile;  // Эта функция определена в DrawFunc3D
//  end;

  if IsRA3Session then InitializeRA3Route;
    if @LoadTextures<>nil then LoadTextures;
    


 try
    //InitDiscordRPC;
    AddToLogFile(EngineLog, 'Discord RPC initialized successfully');
  except
    on E: Exception do
      AddToLogFile(EngineLog, 'Discord RPC init failed: ' + E.Message);
  end;

  Result := True;
end;
{------------------------------------------------------------------}
function WinMain(hInstance : HINST; hPrevInstance : HINST;
                 lpCmdLine : PChar; nCmdShow : Integer) : Integer;
var
  msg : TMsg;
  i    : integer;
  flag : boolean;
begin
  StartQuitingEngine := False;

  //ShutdownDiscordRPC; // Завершаем Discord RPC

  if not glCreateWnd(InitResX, InitResY, InitFullscreen, InitPDepth, InitFrequency ,InitVsync) then
  begin
    Result := 0;
    Exit;
  end;

  Time_Old := GetTimer - PROCESS_INTERVAL;

  while not StartQuitingEngine do
  begin

    if (PeekMessage(msg, 0, 0, 0, PM_REMOVE)) then
    begin
      if (msg.message = WM_QUIT) then
        StartQuitingEngine := True
      else
      begin
          TranslateMessage(msg);
        DispatchMessage(msg);
      end;
    end
    else
    begin

    Time       := GetTimer;
    Time_Delta := Time - Time_Old;

    flag := false;

   for i := 1 to Time_Delta div PROCESS_INTERVAL do
   begin
   if not paused then
     EngineMainProcess;
     flag := true;
   end;

   if flag = true then
    Time_Old := Time - Time_Delta mod PROCESS_INTERVAL;

    EngineMainDraw;

  end;
 end;

  glKillWnd(InitFullScreen);
  Result := msg.wParam;

end;
{------------------------------------------------------------------}
procedure StartEngine; stdcall;
begin
WinMain( hInstance, hPrevInst, CmdLine, CmdShow );
end;
{------------------------------------------------------------------}
procedure StartEngine_DrawToPanel(PanelHandle : HWND); stdcall;
begin
DrawToPanel:=TRUE;
StartQuitingEngine:=false;
h_Wnd:=PanelHandle;
glCreateWnd(InitResX, InitResY, FALSE, InitPDepth, 0 ,FALSE);
end;

end.
