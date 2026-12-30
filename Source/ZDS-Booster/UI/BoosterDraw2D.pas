unit BoosterDraw2D;

// ----------------------------------------------------------------------------
// BoosterDraw2D - rounded 2D primitives for the ZDS-Booster UI (F12 menu,
// Dev Editor, info bar).
//
// Every primitive is emitted as a single glBegin/glEnd batch built from the
// precomputed unit-circle table in DrawFunc2D, so a rounded panel with a
// soft shadow costs two draw calls instead of the dozens of rectangles /
// per-pixel points the menu used before.
//
// Must be called between Begin2D and End2D (screen-space ortho projection).
// Colors are Windows COLORREF ($BBGGRR), same as the rest of DrawFunc2D.
// ----------------------------------------------------------------------------

interface

// Filled rounded rectangle. RoundTop / RoundBottom select which corners are
// rounded (e.g. a window header rounds only its top corners).
procedure DrawRoundRect2D(X, Y, W, H, Radius: Integer; Color, Alpha: Integer;
  RoundTop: Boolean = True; RoundBottom: Boolean = True);

// Filled rounded rectangle with a vertical gradient from ColorTop to
// ColorBottom (and AlphaTop to AlphaBottom).
procedure DrawRoundRectGradient2D(X, Y, W, H, Radius: Integer;
  ColorTop, ColorBottom, AlphaTop, AlphaBottom: Integer;
  RoundTop: Boolean = True; RoundBottom: Boolean = True);

// 1px (or LineWidth) outline of a rounded rectangle.
procedure DrawRoundRectOutline2D(X, Y, W, H, Radius: Integer; Color, Alpha: Integer;
  LineWidth: Single = 1.0);

// Soft drop shadow: the rectangle filled with Alpha, fading to 0 over
// Spread pixels around it. OffsetY moves the shadow down (light from above).
procedure DrawSoftShadow2D(X, Y, W, H, Radius, Spread, OffsetY: Integer;
  Color, Alpha: Integer);

// Capsule (fully rounded ends).
procedure DrawPill2D(X, Y, W, H: Integer; Color, Alpha: Integer);

// Linear interpolation between two COLORREFs.
function LerpColor2D(ColorA, ColorB: Integer; T: Single): Integer;

implementation

uses OpenGL, Windows, DrawFunc2D;

const
  MAX_PATH_POINTS = 4 * (UNIT_CIRCLE_SEGMENTS div 4 + 1) + 4;

var
  PathX, PathY: array[0..MAX_PATH_POINTS - 1] of Single;
  PathN: Integer;

function LerpColor2D(ColorA, ColorB: Integer; T: Single): Integer;
var
  R, G, B: Integer;
begin
  if T <= 0 then begin Result := ColorA; Exit; end;
  if T >= 1 then begin Result := ColorB; Exit; end;
  R := (ColorA and $FF) + Round(((ColorB and $FF) - (ColorA and $FF)) * T);
  G := ((ColorA shr 8) and $FF) + Round((((ColorB shr 8) and $FF) - ((ColorA shr 8) and $FF)) * T);
  B := ((ColorA shr 16) and $FF) + Round((((ColorB shr 16) and $FF) - ((ColorA shr 16) and $FF)) * T);
  Result := R or (G shl 8) or (B shl 16);
end;

procedure SetColor(Color, Alpha: Integer);
begin
  if Alpha < 0 then Alpha := 0;
  if Alpha > 255 then Alpha := 255;
  glColor4ub(GetRValue(Color), GetGValue(Color), GetBValue(Color), Alpha);
end;

// Appends one quarter-circle arc (table indices FromIdx..ToIdx) around
// (CX, CY). Radius < 0.5 collapses the arc into the single corner point.
procedure AddCorner(CX, CY, R: Single; FromIdx, ToIdx, Stride: Integer;
  CornerX, CornerY: Single);
var
  I: Integer;
begin
  if R < 0.5 then
  begin
    PathX[PathN] := CornerX;
    PathY[PathN] := CornerY;
    Inc(PathN);
    Exit;
  end;
  I := FromIdx;
  while I <= ToIdx do
  begin
    PathX[PathN] := CX + UnitCircleCos[I] * R;
    PathY[PathN] := CY + UnitCircleSin[I] * R;
    Inc(PathN);
    Inc(I, Stride);
  end;
end;

// Builds the outline of a rounded rectangle, clockwise on screen (y down),
// starting at the top-left arc. Every arc has the same number of points for
// a given Stride, so two paths built with equal Stride and all-rounded
// corners line up vertex-for-vertex (used by the shadow ring).
procedure BuildPath(X, Y, W, H, R: Single; Stride: Integer;
  RoundTop, RoundBottom: Boolean);
var
  Q: Integer;
  RT, RB: Single;
begin
  PathN := 0;
  if R > W / 2 then R := W / 2;
  if R > H / 2 then R := H / 2;
  if R < 0 then R := 0;
  if RoundTop then RT := R else RT := 0;
  if RoundBottom then RB := R else RB := 0;
  Q := UNIT_CIRCLE_SEGMENTS div 4;
  // Screen space: angle 0 = right, 90 = down, 180 = left, 270 = up.
  AddCorner(X + RT,     Y + RT,     RT, Q * 2, Q * 3, Stride, X,     Y);
  AddCorner(X + W - RT, Y + RT,     RT, Q * 3, Q * 4, Stride, X + W, Y);
  AddCorner(X + W - RB, Y + H - RB, RB, 0,     Q,     Stride, X + W, Y + H);
  AddCorner(X + RB,     Y + H - RB, RB, Q,     Q * 2, Stride, X,     Y + H);
end;

procedure BeginFlat;
begin
  glDisable(GL_TEXTURE_2D);
  glEnable(GL_BLEND);
end;

procedure EndFlat;
begin
  glDisable(GL_BLEND);
  glEnable(GL_TEXTURE_2D);
end;

procedure DrawRoundRect2D(X, Y, W, H, Radius: Integer; Color, Alpha: Integer;
  RoundTop: Boolean; RoundBottom: Boolean);
var
  I: Integer;
begin
  if (W <= 0) or (H <= 0) or (Alpha <= 0) then Exit;
  BuildPath(X, Y, W, H, Radius, CircleStride(Radius), RoundTop, RoundBottom);
  BeginFlat;
  SetColor(Color, Alpha);
  // A rounded rectangle is convex, so a fan around its center is exact.
  glBegin(GL_TRIANGLE_FAN);
    glVertex2f(X + W / 2, Y + H / 2);
    for I := 0 to PathN - 1 do
      glVertex2f(PathX[I], PathY[I]);
    glVertex2f(PathX[0], PathY[0]);
  glEnd;
  EndFlat;
end;

procedure DrawRoundRectGradient2D(X, Y, W, H, Radius: Integer;
  ColorTop, ColorBottom, AlphaTop, AlphaBottom: Integer;
  RoundTop: Boolean; RoundBottom: Boolean);
var
  I: Integer;
  T: Single;

  procedure Vertex(PX, PY: Single);
  begin
    T := (PY - Y) / H;
    SetColor(LerpColor2D(ColorTop, ColorBottom, T),
      AlphaTop + Round((AlphaBottom - AlphaTop) * T));
    glVertex2f(PX, PY);
  end;

begin
  if (W <= 0) or (H <= 0) or ((AlphaTop <= 0) and (AlphaBottom <= 0)) then Exit;
  BuildPath(X, Y, W, H, Radius, CircleStride(Radius), RoundTop, RoundBottom);
  BeginFlat;
  glShadeModel(GL_SMOOTH);
  glBegin(GL_TRIANGLE_FAN);
    Vertex(X + W / 2, Y + H / 2);
    for I := 0 to PathN - 1 do
      Vertex(PathX[I], PathY[I]);
    Vertex(PathX[0], PathY[0]);
  glEnd;
  EndFlat;
end;

procedure DrawRoundRectOutline2D(X, Y, W, H, Radius: Integer; Color, Alpha: Integer;
  LineWidth: Single);
var
  I: Integer;
begin
  if (W <= 0) or (H <= 0) or (Alpha <= 0) then Exit;
  // +0.5 puts the line on pixel centers so a 1px outline stays crisp.
  BuildPath(X + 0.5, Y + 0.5, W - 1, H - 1, Radius, CircleStride(Radius), True, True);
  BeginFlat;
  glLineWidth(LineWidth);
  SetColor(Color, Alpha);
  glBegin(GL_LINE_LOOP);
    for I := 0 to PathN - 1 do
      glVertex2f(PathX[I], PathY[I]);
  glEnd;
  glLineWidth(1.0);
  EndFlat;
end;

procedure DrawSoftShadow2D(X, Y, W, H, Radius, Spread, OffsetY: Integer;
  Color, Alpha: Integer);
var
  I, N, Stride: Integer;
  InX, InY: array[0..MAX_PATH_POINTS - 1] of Single;
begin
  if (W <= 0) or (H <= 0) or (Alpha <= 0) then Exit;
  if Radius < 1 then Radius := 1;
  if Spread < 1 then Spread := 1;
  // Same stride for both paths -> same vertex count -> a clean strip.
  Stride := CircleStride(Radius + Spread);

  BuildPath(X, Y + OffsetY, W, H, Radius, Stride, True, True);
  N := PathN;
  for I := 0 to N - 1 do
  begin
    InX[I] := PathX[I];
    InY[I] := PathY[I];
  end;

  BeginFlat;
  // Core under the rectangle (visible while the window fades in/out).
  SetColor(Color, Alpha);
  glBegin(GL_TRIANGLE_FAN);
    glVertex2f(X + W / 2, Y + OffsetY + H / 2);
    for I := 0 to N - 1 do
      glVertex2f(InX[I], InY[I]);
    glVertex2f(InX[0], InY[0]);
  glEnd;

  // Falloff ring: inner edge at Alpha, outer edge transparent.
  BuildPath(X - Spread, Y + OffsetY - Spread, W + Spread * 2, H + Spread * 2,
    Radius + Spread, Stride, True, True);
  if PathN = N then
  begin
    glShadeModel(GL_SMOOTH);
    glBegin(GL_TRIANGLE_STRIP);
      for I := 0 to N do
      begin
        SetColor(Color, Alpha);
        glVertex2f(InX[I mod N], InY[I mod N]);
        SetColor(Color, 0);
        glVertex2f(PathX[I mod N], PathY[I mod N]);
      end;
    glEnd;
  end;
  EndFlat;
end;

procedure DrawPill2D(X, Y, W, H: Integer; Color, Alpha: Integer);
begin
  DrawRoundRect2D(X, Y, W, H, H div 2, Color, Alpha);
end;

end.
