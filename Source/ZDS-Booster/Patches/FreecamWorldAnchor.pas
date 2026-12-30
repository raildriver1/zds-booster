//----------------------------------------------------------------------------//
// FreecamWorldAnchor.pas — world-space freecam for ZDSimulator 55.008.      //
//                                                                            //
// The simulator stores freecam coordinates in a locomotive-local frame:     //
//   $9008028 / $900802C / $9008030  = local camera X/Y/Z (Single).           //
// The normal renderer then transforms that point using the current train     //
// origin, yaw and pitch.  A simple position-delta compensation is not enough
// when the locomotive turns, so this unit keeps a world-space target and     //
// converts it back to the current local frame every render frame.            //
//                                                                            //
// This follows the external-camera idea visible in the 60.x pseudocode:     //
// the camera position is captured near the train once, then stays in world   //
// coordinates while the train continues moving.  WASD/Space movement is     //
// preserved by folding the local movement delta into the world target.       //
//                                                                            //
// Toggle: Alt+Shift+X.  Alt+X remains the normal freecam toggle.              //
//----------------------------------------------------------------------------//
unit FreecamWorldAnchor;

interface

uses Windows, SysUtils, EngineUtils;

var
  WorldAnchorEnabled: Boolean = False;

procedure ApplyFreecamWorldAnchor;
procedure SetStationaryCamera(Enabled:Boolean);
procedure BeginCameraInput(X,Y,Z:Single);
procedure EndCameraInput(X,Y,Z:Single);
procedure LockRenderedView;

implementation

uses Variables, DrawFunc3D, Math, OpenGL;

const
  FWA_LOG = 'DGLEngine_Log.txt';

  // Static pointer slot -> runtime locomotive/camera state structure.
  LOCS_PTR_SLOT = $0074AEA0;

  // World-origin fields used by the 55.008 renderer.  The renderer smooths
  // fields +8/+16 toward +24/+32 and uses +40 as the vertical origin.
  WORLD_ORIGIN_X_OFFSET = 8;
  WORLD_ORIGIN_Y_OFFSET = 16;
  WORLD_ORIGIN_Z_OFFSET = 40;

  // 55.008 local freecam coordinates.
  FREECAM_X_ADDR = $09008028;
  FREECAM_Y_ADDR = $0900802C;
  FREECAM_Z_ADDR = $09008030;

  // Renderer transform state from Launcher.exe 55.008.
  // 0x9007C5C is yaw in degrees; 0x9007C64 is pitch in radians.
  LOCOMOTIVE_YAW_ADDR   = $09007C5C;
  LOCOMOTIVE_PITCH_ADDR = $09007C64;

  // Camera-local offsets used by the default Draw camera formula.
  CAMERA_OFFSET_FORWARD_ADDR = $007499E8; // off_74B4F0, Double
  CAMERA_OFFSET_Y_ADDR       = $007499F0; // off_74B148, Double
  CAMERA_OFFSET_Z_ADDR       = $007499F8; // off_74B274, Double

type
  TWorldCameraFrame = record
    BaseX, BaseY, BaseZ: Double;
    YawRad, PitchRad: Double;
    OffsetForward, OffsetY, OffsetZ: Double;
    CamX, CamY, CamZ: Single;
  end;

var
  WorldAnchorInitialized: Boolean = False;
  WorldTargetX, WorldTargetY, WorldTargetZ: Double;
  InputX,InputY,InputZ,ActiveX,ActiveY,ActiveZ:Double;
  PreviousBaseX,PreviousBaseY:Double;
  ViewHeld,NeedView:Boolean;
  HeldView:array[0..15] of Double;
  HeldYaw,HeldPitch:Single;
  MainSurface:GLint;

function ReadWorldCameraFrame(var Frame: TWorldCameraFrame): Boolean;
var
  PtrSlot: PCardinal;
  Base: Cardinal;
begin
  Result := False;

  PtrSlot := PCardinal(LOCS_PTR_SLOT);
  if IsBadReadPtr(Pointer(PtrSlot), SizeOf(Cardinal)) then Exit;
  Base := PtrSlot^;
  if (Base = 0) or ((Base and $FFFF0000) = 0) then Exit;

  if IsBadReadPtr(Pointer(Base + WORLD_ORIGIN_X_OFFSET), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(Base + WORLD_ORIGIN_Y_OFFSET), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(Base + WORLD_ORIGIN_Z_OFFSET), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(LOCOMOTIVE_YAW_ADDR), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(LOCOMOTIVE_PITCH_ADDR), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(CAMERA_OFFSET_FORWARD_ADDR), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(CAMERA_OFFSET_Y_ADDR), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(CAMERA_OFFSET_Z_ADDR), SizeOf(Double)) then Exit;
  if IsBadReadPtr(Pointer(FREECAM_X_ADDR), SizeOf(Single)) then Exit;
  if IsBadReadPtr(Pointer(FREECAM_Y_ADDR), SizeOf(Single)) then Exit;
  if IsBadReadPtr(Pointer(FREECAM_Z_ADDR), SizeOf(Single)) then Exit;

  Frame.BaseX := PDouble(Base + WORLD_ORIGIN_X_OFFSET)^;
  Frame.BaseY := PDouble(Base + WORLD_ORIGIN_Y_OFFSET)^;
  Frame.BaseZ := PDouble(Base + WORLD_ORIGIN_Z_OFFSET)^;
  Frame.YawRad := PDouble(LOCOMOTIVE_YAW_ADDR)^ * Pi / 180.0;
  Frame.PitchRad := PDouble(LOCOMOTIVE_PITCH_ADDR)^;
  Frame.OffsetForward := PDouble(CAMERA_OFFSET_FORWARD_ADDR)^;
  Frame.OffsetY := PDouble(CAMERA_OFFSET_Y_ADDR)^;
  Frame.OffsetZ := PDouble(CAMERA_OFFSET_Z_ADDR)^;
  Frame.CamX := PSingle(FREECAM_X_ADDR)^;
  Frame.CamY := PSingle(FREECAM_Y_ADDR)^;
  Frame.CamZ := PSingle(FREECAM_Z_ADDR)^;
  Result := True;
end;

// Renderer-equivalent local -> world conversion for the default 55.008 path.
procedure CameraLocalToWorld(const Frame: TWorldCameraFrame;
  LocalX, LocalY, LocalZ: Single; out WorldX, WorldY, WorldZ: Double);
var
  X0: Double;
  RotatedY: Double;
begin
  X0 := LocalX - Frame.OffsetForward;
  RotatedY := Cos(Frame.PitchRad) * LocalY + Frame.OffsetY;

  WorldX := Cos(Frame.YawRad) * X0 + Sin(Frame.YawRad) * RotatedY + Frame.BaseX;
  WorldY := -Sin(Frame.YawRad) * X0 + Cos(Frame.YawRad) * RotatedY + Frame.BaseY;
  WorldZ := Sin(Frame.PitchRad) * LocalY +
            Frame.BaseZ + LocalZ - Frame.OffsetZ;
end;

// Inverse of CameraLocalToWorld. Returns False near a 90-degree pitch where
// the local camera-Y axis loses its horizontal component.
function WorldToCameraLocal(const Frame: TWorldCameraFrame;
  WorldX, WorldY, WorldZ: Double; out LocalX, LocalY, LocalZ: Single): Boolean;
var
  DX, DY, HorizontalY, CosPitch: Double;
begin
  Result := False;
  CosPitch := Cos(Frame.PitchRad);
  if Abs(CosPitch) < 0.01 then Exit;

  DX := WorldX - Frame.BaseX;
  DY := WorldY - Frame.BaseY;

  LocalX := Cos(Frame.YawRad) * DX - Sin(Frame.YawRad) * DY +
            Frame.OffsetForward;
  HorizontalY := Sin(Frame.YawRad) * DX + Cos(Frame.YawRad) * DY;
  LocalY := (HorizontalY - Frame.OffsetY) / CosPitch;
  LocalZ := WorldZ - Frame.BaseZ - Sin(Frame.PitchRad) * LocalY +
            Frame.OffsetZ;
  Result := True;
end;

// Convert a local movement delta (produced by ProcessFreecam) into world
// coordinates.  Offsets cancel out, so only the current orientation matters.
procedure LocalDeltaToWorld(const Frame: TWorldCameraFrame;
  DX, DY, DZ: Single; out WorldDX, WorldDY, WorldDZ: Double);
var
  HorizontalY: Double;
begin
  HorizontalY := Cos(Frame.PitchRad) * DY;
  WorldDX := Cos(Frame.YawRad) * DX + Sin(Frame.YawRad) * HorizontalY;
  WorldDY := -Sin(Frame.YawRad) * DX + Cos(Frame.YawRad) * HorizontalY;
  WorldDZ := Sin(Frame.PitchRad) * DY + DZ;
end;


procedure SetStationaryCamera(Enabled:Boolean);
begin
 if Enabled=WorldAnchorEnabled then Exit;
 WorldAnchorEnabled:=Enabled;WorldAnchorInitialized:=False;ViewHeld:=False;NeedView:=False;
 InputX:=0;InputY:=0;InputZ:=0
end;

procedure BeginCameraInput(X,Y,Z:Single);
begin ActiveX:=X;ActiveY:=Y;ActiveZ:=Z end;

procedure EndCameraInput(X,Y,Z:Single);
begin
 InputX:=X-ActiveX;InputY:=Y-ActiveY;InputZ:=Z-ActiveZ
end;

// ZDS shifts the local map by whole kilometres while streaming terrain.
function RebaseStep(current,previous:Double):Double;
var jump:Double;
begin
 jump:=current-previous;Result:=0;
 if Abs(jump)>500 then Result:=1000*Round(jump/1000)
end;

procedure ApplyFreecamWorldAnchor;
var F:TWorldCameraFrame;dx,dy,dz:Double;X,Y,Z:Single;
begin
 NeedView:=False;
 if not WorldAnchorEnabled or not FreecamEnabled or (ZDSVersion<>55) or
    not ReadWorldCameraFrame(F) then begin
   WorldAnchorInitialized:=False;ViewHeld:=False;Exit
 end;
 if not WorldAnchorInitialized then begin
   CameraLocalToWorld(F,F.CamX,F.CamY,F.CamZ,WorldTargetX,WorldTargetY,WorldTargetZ);
   WorldAnchorInitialized:=True;ViewHeld:=False
 end else begin
   LocalDeltaToWorld(F,InputX,InputY,InputZ,dx,dy,dz);
   WorldTargetX:=WorldTargetX+dx+RebaseStep(F.BaseX,PreviousBaseX);
   WorldTargetY:=WorldTargetY+dy+RebaseStep(F.BaseY,PreviousBaseY);
   WorldTargetZ:=WorldTargetZ+dz
 end;
 PreviousBaseX:=F.BaseX;PreviousBaseY:=F.BaseY;
 InputX:=0;InputY:=0;InputZ:=0;
 if not WorldToCameraLocal(F,WorldTargetX,WorldTargetY,WorldTargetZ,X,Y,Z) then Exit;
 PSingle(FREECAM_X_ADDR)^:=X;
 PSingle(FREECAM_Y_ADDR)^:=Y;
 PSingle(FREECAM_Z_ADDR)^:=Z;
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@MainSurface);
 NeedView:=True
end;

// The host interpolates the locomotive again after its frame callback.
// Correct the root view before the first child matrix is pushed. This also
// prevents shake and cant from rotating a trackside shot.
procedure LockRenderedView;
var target,mode,k:GLint;pitch,yaw:Single;proj:array[0..15] of Single;
begin
 if not NeedView then Exit;
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@target);
 if target<>MainSurface then Exit;
 glGetIntegerv(GL_MATRIX_MODE,@mode);
 if mode<>GL_MODELVIEW then Exit;
 glGetFloatv(GL_PROJECTION_MATRIX,@proj[0]);
 if Abs(proj[11])<0.5 then Exit;
 yaw:=PSingle($09004398)^;pitch:=PSingle($0900439C)^;
 if not ViewHeld then begin
   glGetDoublev(GL_MODELVIEW_MATRIX,@HeldView[0]);
   if Abs(HeldView[10])>0.99999 then Exit;
   HeldView[12]:=0;HeldView[13]:=0;HeldView[14]:=0;
   ViewHeld:=True
 end else if (yaw<>HeldYaw) or (pitch<>HeldPitch) then begin
   glLoadIdentity;
   glRotated(HeldPitch-pitch,1,0,0);
   glMultMatrixd(@HeldView[0]);
   glRotated(yaw-HeldYaw,0,0,1);
   glGetDoublev(GL_MODELVIEW_MATRIX,@HeldView[0])
 end;
 HeldYaw:=yaw;HeldPitch:=pitch;
 for k:=0 to 2 do HeldView[12+k]:=-HeldView[k]*WorldTargetX-HeldView[4+k]*WorldTargetY-HeldView[8+k]*WorldTargetZ;
 glLoadMatrixd(@HeldView[0]);
 for k:=12 to 14 do HeldView[k]:=0;
 NeedView:=False
end;
end.
