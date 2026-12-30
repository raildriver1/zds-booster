//----------------------------------------------------------------------------//
// CameraUnlock.pas — high-refresh RMB mouse-look for ZDSimulator 55.008.    //
//                                                                            //
// The original game updates camera yaw/pitch from the mouse in its process   //
// callback.  That callback is independent from the render loop, so at high  //
// refresh rates the view can visibly step.  This routine repeats the game's  //
// own absolute-cursor formula immediately before glDraw, without changing   //
// the simulator process interval (and therefore without touching physics).  //
//                                                                            //
// 55.008 addresses:                                                          //
//   $9004398  camera yaw (Single)                                             //
//   $900439C  camera pitch (Single)                                           //
//   $7229F8   mouse sensitivity divisor (Single)                             //
//   $791BF6   game input mode; non-zero suppresses normal camera look        //
//   $7FDA18   FOV target (Double); the game's wheel code changes this one  //
//   $7FDA20   FOV actually passed to gluPerspective (Double)               //
//   $725C14..$725C1C  zoom min / max / step (Single)                        //
//                                                                            //
// Wheel zoom in 55.008 (INPUT_PROCESSKEYS, $723264, runs in the process      //
// callback, not in the render loop):                                         //
//   if |cur - target| > 0.1 then                                             //
//     cur := cur + (target - cur) * step / ticksPerSecond;   // own smoothing //
//     gluPerspective(cur, ScreenW / ScreenH, 0.1, zFar);                     //
// ticksPerSecond is $9007C4C = 40 and the callback really runs at ~40 Hz,    //
// so writing only $7FDA18 (as the old code did) gives 12.5 % per tick:       //
// measured live 63 % after ~195 ms, 90 % after ~440 ms, updated in uneven    //
// 17/34 ms steps while the screen runs at 144 Hz, and it stops 0.1 deg short.//
// The render-rate zoom below therefore writes both values and sets the       //
// projection itself right before glDraw.                                     //
//----------------------------------------------------------------------------//
unit CameraUnlock;

interface

procedure SetCameraUnlockEnabled(Enabled: Boolean); stdcall;
function IsCameraUnlockEnabled: Boolean; stdcall;
procedure SetCameraZoomEnabled(Enabled: Boolean); stdcall;
function IsCameraZoomEnabled: Boolean; stdcall;
procedure ApplyCameraWheelZoomFrame; stdcall;
procedure ApplyCameraUnlockFrame; stdcall;

implementation

uses
  Windows, SysUtils, Variables, OpenGL, Advanced3D, DrawFunc3D, BoosterMemory, RA3;

const
  CAMERA_YAW_ADDR_55         = $09004398;
  CAMERA_PITCH_ADDR_55       = $0900439C;
  CAMERA_SENSITIVITY_ADDR_55 = $007229F8;
  CAMERA_INPUT_MODE_ADDR_55  = $00791BF6;
  CAMERA_ZOOM_ADDR_55         = $007FDA18; // FOV target (Double)
  CAMERA_ZOOM_CURRENT_ADDR_55 = $007FDA20; // FOV used by gluPerspective (Double)
  CAMERA_ZOOM_MIN_ADDR_55     = $00725C14;
  CAMERA_ZOOM_MAX_ADDR_55     = $00725C18;
  CAMERA_ZOOM_STEP_ADDR_55    = $00725C1C;
  // Same inputs the game uses for its gluPerspective call at $723B08..$723B49.
  CAMERA_SCREEN_W_ADDR_55     = $0074996C; // SmallInt, ScreenWidth from settings.ini
  CAMERA_SCREEN_H_ADDR_55     = $00749970; // SmallInt, ScreenHeight from settings.ini
  CAMERA_ZFAR_HI_ADDR_55      = $00723B18; // imm32 of "push hi(zFar)"; DomePatch rewrites it
  CAMERA_ZNEAR_55             = 0.1;
  CAMERA_ZFAR_DEFAULT_55      = 1500.0;

  // Render-rate smoothing of one wheel notch. Short on purpose: the old
  // 120 ms filter plus the game's own ~200 ms filter felt like input lag.
  // 0.0 = instant step.
  ZOOM_SMOOTH_TIME = 0.045;

type
  TDoubleBits = packed record
    case Integer of
      0: (Value: Double);
      1: (Lo, Hi: Cardinal);
  end;
  PGameSmallInt = ^SmallInt;

var
  CameraUnlockEnabled: Boolean = False;
  CameraZoomEnabled: Boolean = False;
  CameraDragActive: Boolean = False;
  ZoomTargetActive: Boolean = False;
  ZoomTarget: Double = 0.0;
  ZoomCurrent: Double = 0.0;
  ZoomLastApplied: Double = -1.0;
  ZoomLastQpc: Int64 = 0;
  ZoomQpcFrequency: Int64 = 0;
  AnchorMouseX: Single = 0.0;
  AnchorMouseY: Single = 0.0;
  AnchorYaw: Single = 0.0;
  AnchorPitch: Single = 0.0;

procedure SetCameraUnlockEnabled(Enabled: Boolean); stdcall;
begin
  // This patch is intentionally restricted to the verified 55.008 layout.
  if ZDSVersion <> 55 then
    Enabled := False;

  if CameraUnlockEnabled <> Enabled then
  begin
    CameraUnlockEnabled := Enabled;
    CameraDragActive := False;
  end;
end;

function IsCameraUnlockEnabled: Boolean; stdcall;
begin
  Result := CameraUnlockEnabled and (ZDSVersion = 55);
end;

procedure SetCameraZoomEnabled(Enabled: Boolean); stdcall;
begin
  if ZDSVersion <> 55 then
    Enabled := False;

  if CameraZoomEnabled <> Enabled then
  begin
    CameraZoomEnabled := Enabled;
    ZoomTargetActive := False;
    ZoomLastApplied := -1.0;
    ZoomLastQpc := 0;
    CameraWheelDelta := 0;
  end;
end;

function IsCameraZoomEnabled: Boolean; stdcall;
begin
  Result := CameraZoomEnabled and (ZDSVersion = 55);
end;

function IsCameraMemoryReadable: Boolean;
begin
  Result :=
    (not IsBadReadPtr(Pointer(CAMERA_YAW_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_PITCH_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_SENSITIVITY_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_INPUT_MODE_ADDR_55), SizeOf(Byte)));
end;

function IsCameraZoomMemoryReadable: Boolean;
begin
  Result :=
    (not IsBadReadPtr(Pointer(CAMERA_ZOOM_ADDR_55), SizeOf(Double))) and
    (not IsBadWritePtr(Pointer(CAMERA_ZOOM_ADDR_55), SizeOf(Double))) and
    (not IsBadReadPtr(Pointer(CAMERA_ZOOM_CURRENT_ADDR_55), SizeOf(Double))) and
    (not IsBadWritePtr(Pointer(CAMERA_ZOOM_CURRENT_ADDR_55), SizeOf(Double))) and
    (not IsBadReadPtr(Pointer(CAMERA_ZOOM_MIN_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_ZOOM_MAX_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_ZOOM_STEP_ADDR_55), SizeOf(Single))) and
    (not IsBadReadPtr(Pointer(CAMERA_SCREEN_W_ADDR_55), SizeOf(SmallInt))) and
    (not IsBadReadPtr(Pointer(CAMERA_SCREEN_H_ADDR_55), SizeOf(SmallInt))) and
    (not IsBadReadPtr(Pointer(CAMERA_ZFAR_HI_ADDR_55), SizeOf(Cardinal)));
end;

// Rebuilds the game's projection for the given FOV exactly like
// INPUT_PROCESSKEYS does, but at render rate (called right before glDraw).
procedure ApplyGameProjection(Fov: Double);
var
  W, H: SmallInt;
  ZFar: TDoubleBits;
begin
  if (not Assigned(gluPerspective)) or (not Assigned(glMatrixMode)) or
     (not Assigned(glLoadIdentity)) then Exit;

  W := PGameSmallInt(CAMERA_SCREEN_W_ADDR_55)^;
  H := PGameSmallInt(CAMERA_SCREEN_H_ADDR_55)^;
  if (W <= 0) or (H <= 0) then Exit;

  // The game pushes zFar as two immediates: hi dword at $723B18, lo = 0.
  // Reading the live code keeps the value DomePatch wrote there (8000 m).
  ZFar.Lo := 0;
  ZFar.Hi := PCardinal(CAMERA_ZFAR_HI_ADDR_55)^;
  if (ZFar.Value < 10.0) or (ZFar.Value > 100000.0) then
    ZFar.Value := CAMERA_ZFAR_DEFAULT_55;

  glMatrixMode(GL_PROJECTION);
  glLoadIdentity;
  gluPerspective(Fov, W / H, CAMERA_ZNEAR_55, ZFar.Value);
  glMatrixMode(GL_MODELVIEW);
end;

function ZoomFrameSeconds: Double;
var
  NowQpc: Int64;
begin
  Result := 1.0 / 60.0;
  if ZoomQpcFrequency = 0 then
    if not QueryPerformanceFrequency(ZoomQpcFrequency) then
      ZoomQpcFrequency := -1;
  if (ZoomQpcFrequency > 0) and QueryPerformanceCounter(NowQpc) then
  begin
    if ZoomLastQpc <> 0 then
      Result := (NowQpc - ZoomLastQpc) / ZoomQpcFrequency;
    ZoomLastQpc := NowQpc;
  end;
  if (Result <= 0.0) or (Result > 0.25) then
    Result := 1.0 / 60.0;
end;

function ClampZoom(Value: Double; MinZoom, MaxZoom: Single): Double;
begin
  Result := Value;
  if Result < MinZoom then Result := MinZoom;
  if Result > MaxZoom then Result := MaxZoom;
end;

procedure ApplyCameraWheelZoomFrame; stdcall;
var
  Delta: Integer;
  Step, MinZoom, MaxZoom: Single;
  GameTarget, GameCurrent, Alpha, DeltaSeconds: Double;
begin
  if not IsCameraZoomEnabled then
  begin
    CameraWheelDelta := 0;
    ZoomTargetActive := False;
    ZoomLastApplied := -1.0;
    ZoomLastQpc := 0;
    Exit;
  end;

  if not IsCameraZoomMemoryReadable then Exit;

  Step := ReadMemorySingle(CAMERA_ZOOM_STEP_ADDR_55);
  MinZoom := ReadMemorySingle(CAMERA_ZOOM_MIN_ADDR_55);
  MaxZoom := ReadMemorySingle(CAMERA_ZOOM_MAX_ADDR_55);
  if (Step <= 0.0) or (MinZoom <= 0.0) or (MinZoom >= MaxZoom) or
     (MaxZoom >= 180.0) then Exit;

  GameTarget := PDouble(CAMERA_ZOOM_ADDR_55)^;
  GameCurrent := PDouble(CAMERA_ZOOM_CURRENT_ADDR_55)^;

  // Not a valid in-world FOV yet (loading / menus): leave the game alone.
  if (GameTarget < MinZoom) or (GameTarget > MaxZoom) then
  begin
    CameraWheelDelta := 0;
    ZoomTargetActive := False;
    ZoomLastApplied := -1.0;
    Exit;
  end;

  // The simulator changed the FOV target itself (first frame in the cab,
  // view reset at $724E0B sets 60, ...). Take the transition over so it
  // also runs at render rate instead of the game's 40 Hz tick smoothing.
  if Abs(GameTarget - ZoomLastApplied) > 0.0001 then
  begin
    if not ZoomTargetActive then
    begin
      if (GameCurrent < MinZoom) or (GameCurrent > MaxZoom) then
      begin
        // The game has not built its world projection yet (it starts from
        // cur = 0). Let it do that first; never call gluPerspective before.
        CameraWheelDelta := 0;
        Exit;
      end;
      ZoomCurrent := GameCurrent;
      ZoomLastQpc := 0;
    end;
    ZoomTarget := GameTarget;
    ZoomTargetActive := True;
  end;

  // Ctrl+wheel is reserved by the simulator for its other wheel action.
  // Still continue an already active transition so it does not freeze.
  if (GetAsyncKeyState(VK_CONTROL) and $8000) <> 0 then
    CameraWheelDelta := 0;

  Delta := CameraWheelDelta;
  CameraWheelDelta := 0;
  if Delta <> 0 then
  begin
    if not ZoomTargetActive then
    begin
      ZoomTarget := GameTarget;
      ZoomCurrent := GameTarget;
      ZoomLastQpc := 0;
    end;
    // The New Zoom slider stays the step size per notch.
    ZoomTarget := ClampZoom(ZoomTarget - Step * Delta, MinZoom, MaxZoom);
    ZoomTargetActive := True;
  end;

  if not ZoomTargetActive then Exit;

  DeltaSeconds := ZoomFrameSeconds;
  if ZOOM_SMOOTH_TIME <= 0.0 then
    Alpha := 1.0
  else
  begin
    // Exponential approach with a fixed time constant: same feel at
    // 60/144/165 Hz.
    Alpha := 1.0 - Exp(-DeltaSeconds / ZOOM_SMOOTH_TIME);
    if Alpha > 1.0 then Alpha := 1.0;
  end;
  ZoomCurrent := ZoomCurrent + (ZoomTarget - ZoomCurrent) * Alpha;

  if Abs(ZoomTarget - ZoomCurrent) < 0.01 then
  begin
    ZoomCurrent := ZoomTarget;
    ZoomTargetActive := False;
  end;
  ZoomCurrent := ClampZoom(ZoomCurrent, MinZoom, MaxZoom);

  // Keep target == current so the game's own smoothing in INPUT_PROCESSKEYS
  // (|cur - target| > 0.1) never kicks in, and rebuild the projection now
  // instead of waiting for the next process tick.
  PDouble(CAMERA_ZOOM_ADDR_55)^ := ZoomCurrent;
  PDouble(CAMERA_ZOOM_CURRENT_ADDR_55)^ := ZoomCurrent;
  ZoomLastApplied := ZoomCurrent;
  ApplyGameProjection(ZoomCurrent);
end;

procedure ApplyCameraUnlockFrame; stdcall;
var
  Sensitivity: Single;
  MouseX, MouseY: Single;
  NewYaw, NewPitch: Single;
begin
  // Freecam always receives the render-rate mouse path; the checkbox also
  // enables the same path for the normal in-cab camera.
  if (not CameraUnlockEnabled) and (not FreecamEnabled) then
  begin
    CameraDragActive := False;
    Exit;
  end;
  if ZDSVersion <> 55 then
  begin
    CameraDragActive := False;
    Exit;
  end;

  if (h_Wnd = 0) or (GetForegroundWindow <> h_Wnd) then
  begin
    CameraDragActive := False;
    Exit;
  end;

  if not IsCameraMemoryReadable then Exit;

  // Match the game's normal camera path: mode != 0 means that RMB is being
  // used by another input mode, not by the in-cab look camera.
  if (not FreecamEnabled) and (PByte(CAMERA_INPUT_MODE_ADDR_55)^ <> 0) then
  begin
    CameraDragActive := False;
    Exit;
  end;

  if (GetAsyncKeyState(VK_RBUTTON) and $8000) = 0 then
  begin
    CameraDragActive := False;
    Exit;
  end;

  Sensitivity := ReadMemorySingle(CAMERA_SENSITIVITY_ADDR_55);
  if (Sensitivity <= 0.001) or (Sensitivity > 1000.0) then Exit;

  // MoveXcoord/MoveYcoord are the same client-space coordinates returned by
  // the engine's GetMousePos, and are exactly what the original formula uses.
  MouseX := Round(MoveXcoord);
  MouseY := Round(MoveYcoord);

  if not CameraDragActive then
  begin
    // The game stores the cursor anchor divided by sensitivity on RMB-down,
    // then keeps the current yaw/pitch as the drag origin.
    AnchorMouseX := MouseX / Sensitivity;
    AnchorMouseY := MouseY / Sensitivity;
    AnchorYaw := ReadMemorySingle(CAMERA_YAW_ADDR_55);
    AnchorPitch := ReadMemorySingle(CAMERA_PITCH_ADDR_55);
    CameraDragActive := True;
  end;

  // Anchor on press, but ignore hand jitter during a potential switch tap.
  if RA3OwnsMouse(2) then Exit;
  // This is the game's 55.008 formula from the RMB branch, evaluated once per
  // render frame instead of only when its process callback runs.
  NewYaw := AnchorYaw + MouseX / Sensitivity - AnchorMouseX;
  NewPitch := AnchorPitch + AnchorMouseY - MouseY / Sensitivity;

  WriteMemorySingle(CAMERA_YAW_ADDR_55, NewYaw);
  WriteMemorySingle(CAMERA_PITCH_ADDR_55, NewPitch);
end;

end.
