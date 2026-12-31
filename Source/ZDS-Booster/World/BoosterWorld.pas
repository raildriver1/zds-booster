unit BoosterWorld;

interface

procedure InitializeWorld;
procedure ProcessWorld;
procedure DrawWorldSky(X, Y, Z: Single);
procedure DrawWorldSkyRuntime(X, Y, Z: Single);
procedure DrawWorldSkyLayer(TextureID: Cardinal; Alpha: Byte; ModelID: Word);
procedure LoadWorldSkyTextures;
procedure ApplyWorldSkyHook;
procedure InitializeWorldDayNight;
procedure ApplyWorldDayNightTextures;
procedure ProcessWorldDayNight;
procedure ProcessWorldStepForward;
procedure ProcessWorldSkyPatch;
procedure SyncWorldSkyFrame;
procedure RestoreWorldSkyHook;
procedure ApplyWorldDomePatch;
function FindWorldTextureFile(const FolderPath: string): string;
function GetWorldCurrentSeason: string;
function IsWorldNightTime: Boolean;

implementation

uses
  DrawFunc3D, Variables, Textures, EngineUtils, OpenGL, Windows, MMSystem,
  SysUtils, BoosterExtended, BoosterMegaRealism, KlubData, WeatherFX;

function FindWorldTextureFile(const FolderPath: string): string;
var
  SearchRec: TSearchRec;
begin
  Result := '';
  if FindFirst(FolderPath + '\*254*395*.bmp', faAnyFile, SearchRec) = 0 then
  begin
    Result := FolderPath + '\' + SearchRec.Name;
    FindClose(SearchRec);
    Exit;
  end;
  FindClose(SearchRec);
  if FindFirst(FolderPath + '\*254*.bmp', faAnyFile, SearchRec) = 0 then
  begin
    Result := FolderPath + '\' + SearchRec.Name;
    FindClose(SearchRec);
    Exit;
  end;
  FindClose(SearchRec);
  if FindFirst(FolderPath + '\*395*.bmp', faAnyFile, SearchRec) = 0 then
    Result := FolderPath + '\' + SearchRec.Name;
  FindClose(SearchRec);
end;

function GetWorldCurrentSeason: string;
begin
  try
    if PByte(Pointer($00400000 + $349968))^ = 1 then
      Result := 'ЗИМА'
    else
      Result := 'ЛЕТО';
  except
    Result := 'НЕИЗВЕСТНО';
  end;
end;

function IsWorldNightTime: Boolean;
var
  Hour: Integer;
  Season: Byte;
begin
  Hour := DrawFunc3D.GetCurrentHour;
  if DrawFunc3D.SolarSkyActive then
  begin
    try
      Result := DrawFunc3D.CurrentSolarState.Elevation <= -6;
    except
      Result := (Hour >= 21) or (Hour <= 4);
    end;
    Exit;
  end;
  try
    Season := PByte(Pointer($00400000 + $349968))^;
    if Season = 1 then
      Result := (Hour >= 18) or (Hour <= 7)
    else
      Result := (Hour >= 21) or (Hour <= 4);
  except
    Result := (Hour >= 21) or (Hour <= 4);
  end;
end;

procedure InitializeWorld;
begin
  ApplyWorldSkyHook;
end;

procedure ProcessWorld;
begin
  DrawFunc3D.ProcessFreecam;
  DrawFunc3D.ProcessDayNightSystem;
  DrawFunc3D.ProcessStepForwardConfig;
  DrawFunc3D.ApplyMaxVisibleDistance;
end;

procedure DrawWorldSky(X, Y, Z: Single);
begin
  DrawWorldSkyRuntime(X, Y, Z);
end;

// ============================================================================
// Загрузка текстур неба (лето + зима). Перенесено из LoadBoosterSkyTextures.
// ============================================================================
var BaseLayersOnly:Boolean;

procedure LoadWorldSkyTextures;
var
  routeName: string;
  skyTexturesPath: string;
  sunriseDawnPath, sunsetTwilightPath: string;
  daySnowPath, sunsetSnowPath, sunsetTwilightSnowPath: string;
  nightSnowPath, sunriseDawnSnowPath, sunriseSnowPath: string;
  function OptionalSky(const FileName:string):Cardinal;
  begin
    Result:=0;
    if FileExists(FileName) then Result:=LoadTextureFromFile(FileName,0,-1)
  end;
begin
  if DrawFunc3D.BoosterTexturesLoaded then Exit;

  try
    routeName := DrawFunc3D.GetRouteName;
    if routeName = '' then
    begin
      AddToLogFile(EngineLog, 'Route name not found, skipping sky textures loading');
      Exit;
    end;

    skyTexturesPath := 'routes\' + routeName + '\textures\';

    sunriseDawnPath := skyTexturesPath + 'sky_sunriseDawn.bmp';
    sunsetTwilightPath := skyTexturesPath + 'sky_sunsetTwilight.bmp';

    daySnowPath := skyTexturesPath + 'sky_day_snow.bmp';
    sunsetSnowPath := skyTexturesPath + 'sky_sunset_snow.bmp';
    sunsetTwilightSnowPath := skyTexturesPath + 'sky_sunsetTwilight_snow.bmp';
    nightSnowPath := skyTexturesPath + 'sky_night_snow.bmp';
    sunriseDawnSnowPath := skyTexturesPath + 'sky_sunriseDawn_snow.bmp';
    sunriseSnowPath := skyTexturesPath + 'sky_sunrise_snow.bmp';

    AddToLogFile(EngineLog, '=== ЗАГРУЗКА ТЕКСТУР НЕБА (ЛЕТО + ЗИМА) ===');
    AddToLogFile(EngineLog, 'Route: ' + routeName);

    // A missing seasonal or twilight layer falls back to the route's
    // own base panorama. Never load textures from a different route.
    DrawFunc3D.BoosterSunriseDawnTextureID := OptionalSky(sunriseDawnPath);
    DrawFunc3D.BoosterSunsetTwilightTextureID := OptionalSky(sunsetTwilightPath);
    // On four-layer routes ZDS has selected the season for all four slots.
    if not BaseLayersOnly then begin
      DrawFunc3D.BoosterDaySnowTextureID := OptionalSky(daySnowPath);
      DrawFunc3D.BoosterSunsetSnowTextureID := OptionalSky(sunsetSnowPath);
      DrawFunc3D.BoosterNightSnowTextureID := OptionalSky(nightSnowPath);
      DrawFunc3D.BoosterSunriseSnowTextureID := OptionalSky(sunriseSnowPath);
    end;
    DrawFunc3D.BoosterSunsetTwilightSnowTextureID := OptionalSky(sunsetTwilightSnowPath);
    DrawFunc3D.BoosterSunriseDawnSnowTextureID := OptionalSky(sunriseDawnSnowPath);
    DrawFunc3D.BoosterTexturesLoaded := True;
    AddToLogFile(EngineLog, 'Available route sky textures loaded');

  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Error loading route sky textures: ' + E.Message);
      if DrawFunc3D.BoosterSunriseDawnTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunriseDawnTextureID);
        DrawFunc3D.BoosterSunriseDawnTextureID := 0;
      end;
      if DrawFunc3D.BoosterSunsetTwilightTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunsetTwilightTextureID);
        DrawFunc3D.BoosterSunsetTwilightTextureID := 0;
      end;
      if DrawFunc3D.BoosterDaySnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterDaySnowTextureID);
        DrawFunc3D.BoosterDaySnowTextureID := 0;
      end;
      if DrawFunc3D.BoosterSunsetSnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunsetSnowTextureID);
        DrawFunc3D.BoosterSunsetSnowTextureID := 0;
      end;
      if DrawFunc3D.BoosterSunsetTwilightSnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunsetTwilightSnowTextureID);
        DrawFunc3D.BoosterSunsetTwilightSnowTextureID := 0;
      end;
      if DrawFunc3D.BoosterNightSnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterNightSnowTextureID);
        DrawFunc3D.BoosterNightSnowTextureID := 0;
      end;
      if DrawFunc3D.BoosterSunriseDawnSnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunriseDawnSnowTextureID);
        DrawFunc3D.BoosterSunriseDawnSnowTextureID := 0;
      end;
      if DrawFunc3D.BoosterSunriseSnowTextureID > 0 then
      begin
        FreeTexture(DrawFunc3D.BoosterSunriseSnowTextureID);
        DrawFunc3D.BoosterSunriseSnowTextureID := 0;
      end;
    end;
  end;
end;

// ============================================================================
// Отрисовка одного слоя неба. Перенесено из DrawSkyLayer.
// ============================================================================
// Sun and moon are composited in WeatherFX. Remove the photograph's
// second light source in dome UVs, before the dawn/day layers cross-fade.
var photoSky:GLuint;photoCenter:GLint;photoFailed:Boolean;
function PhotoSkyReady:Boolean;
const
  Vert:AnsiString=
    '#version 330 compatibility'#10+
    'out vec2 uv;out vec4 tint;'#10+
    'void main(){uv=gl_MultiTexCoord0.xy;tint=gl_Color;gl_Position=ftransform();}'#10;
  Frag:AnsiString=
    '#version 330 compatibility'#10+
    'in vec2 uv;in vec4 tint;uniform sampler2D dome;uniform vec3 center;'#10+
    // Both horizontal edges meet the opposite half of the panorama.
    'vec2 unfold(vec2 p){float halfID=step(.5,p.y);return p+vec2(halfID,-.5*halfID);}'#10+
    'vec3 cloud(vec2 p,vec2 dx,vec2 dy){'#10+
    ' p.x=mod(p.x,2.);float halfID=step(1.,p.x);'#10+
    ' return textureGrad(dome,p+vec2(-halfID,.5*halfID),dx,dy).rgb;'#10+
    '}'#10+
    'void main(){'#10+
    ' vec4 c=texture(dome,uv);vec2 p=unfold(uv);'#10+
    ' vec2 d=p-unfold(center.xy);d.x=mod(d.x+1.,2.)-1.;'#10+
    ' vec2 dx=dFdx(uv),dy=dFdy(uv);'#10+
    ' if(center.z>.5){'#10+
    '   float r=length(d/vec2(.107,.10));'#10+
    '   if(r<1.){'#10+
    // A dimmed full moon is still visible at new moon. Reconstruct the
    // local cloud colour on both sides of the seam, including the halo.
    '     vec3 a=cloud(p-vec2(.119,0.),dx,dy);'#10+
    '     vec3 b=cloud(p+vec2(.119,0.),dx,dy);'#10+
    '     vec3 ref=mix(a,b,smoothstep(-.095,.095,d.x));'#10+
    '     c.rgb=mix(ref,c.rgb,smoothstep(.36,1.,r));'#10+
    '   }'#10+
    ' }else{'#10+
    ' float r=length(d/vec2(.123,.133));'#10+
    ' if(r<1.){'#10+
    '  vec3 a=cloud(p+vec2(.133,0.),dx,dy);'#10+
    '  vec3 b=cloud(p-vec2(.133,0.),dx,dy);'#10+
    '  vec3 ref=mix(a,b,smoothstep(-.10,.10,d.x));'#10+
    // Smooth monotone roll-off preserves cloud gradients without dark
    // rings around a saturated disk. Leave the horizon strip untouched.
    '  float w=(1.-smoothstep(.54,1.,r))*(1.-smoothstep(.465,.482,p.y));'#10+
    '  vec3 delta=max(c.rgb-ref,vec3(0.));'#10+
    '  c.rgb-=w*(delta-delta/(1.+18.*delta));'#10+
    ' }'#10+
    ' }'#10+
    ' gl_FragColor=c*tint;'#10+
    '}'#10;
var vs,fs:GLuint;linked:GLint;
  function Compile(kind:GLenum;const data:AnsiString):GLuint;
  var ptr:PAnsiChar;
  begin
    Result:=glCreateShader(kind);ptr:=PAnsiChar(data);
    glShaderSource(Result,1,@ptr,nil);glCompileShader(Result)
  end;
begin
  Result:=False;
  if photoFailed or not Assigned(glCreateShader) then Exit;
  if photoSky=0 then begin
    vs:=Compile(GL_VERTEX_SHADER,Vert);fs:=Compile(GL_FRAGMENT_SHADER,Frag);
    photoSky:=glCreateProgram();glAttachShader(photoSky,vs);glAttachShader(photoSky,fs);
    glLinkProgram(photoSky);glDeleteShader(vs);glDeleteShader(fs);
    glGetProgramiv(photoSky,GL_LINK_STATUS,@linked);
    if linked=0 then begin
      glDeleteProgram(photoSky);photoSky:=0;photoFailed:=True;
      AddToLogFile(EngineLog,'Sky: photo shader unavailable');Exit
    end;
    photoCenter:=glGetUniformLocation(photoSky,'center')
  end;
  Result:=True
end;


procedure DrawWorldSkyLayer(TextureID: Cardinal; Alpha: Byte; ModelID: Word);
var saved:GLint;u,v:Single;lunar:Boolean;
begin
  try
    if (TextureID > 0) and (ModelID > 0) and (Alpha > 0) then
    begin
      DrawFunc3D.Color3D($FFFFFF, Alpha, False, 0.0);
      DrawFunc3D.SetTexture(TextureID);
      if DrawFunc3D.SolarSkyActive and ((AstroFlags and 9)<>0) and
         SkyPhotoSource(TextureID,u,v,lunar) and
         ((lunar and ((AstroFlags and 8)<>0)) or
          (not lunar and ((AstroFlags and 1)<>0))) and PhotoSkyReady then begin
        glGetIntegerv(GL_CURRENT_PROGRAM,@saved);
        glUseProgram(photoSky);
        try
          glUniform3f(photoCenter,u,v,Ord(lunar));
          DrawFunc3D.DrawModel(ModelID,0,True)
        finally
          glUseProgram(saved)
        end
      end else DrawFunc3D.DrawModel(ModelID,0,True);
    end;
  except
    // Безопасный fallback - пропускаем проблемную текстуру
  end;
end;

// ============================================================================
// Отрисовка неба (day/night/sunset/sunrise + MegaRealism фазы).
// Перенесено из DrawSky.
// ============================================================================
procedure ClassicSkyPlan(Winter:Boolean; Minute:Integer; out Prev,Next:Integer; out A,B:Byte);
const
  Starts:array[Boolean,1..6] of Integer =
    ((180,300,420,1020,1140,1260),(390,510,630,930,1050,1170));
  Duration:array[Boolean] of Integer = (60,30);
  Opacity:array[0..5] of Integer = (240,255,255,255,255,255);
var I,D:Integer;
begin
  Prev:=0; Next:=0; A:=240; B:=0;
  for I:=6 downto 1 do begin
    D:=Minute-Starts[Winter,I];
    if D<0 then Continue;
    Next:=I mod 6;
    if D<Duration[Winter] then begin
      Prev:=I-1;
      A:=Round(Opacity[Prev]-(D*Opacity[Prev])/Duration[Winter]);
      B:=Round((D*Opacity[Next])/Duration[Winter])
    end else begin
      Prev:=Next;
      A:=Opacity[Prev]
    end;
    Exit
  end
end;

procedure DrawWorldSkyRuntime(X, Y, Z: Single);
var
  v5: Single;
  Classic:array[0..5] of Cardinal;
  Prev,Next,Seconds:Integer;
  A,B:Byte;
  SkyTime:Double;
  currentHour, currentMinute: Integer;
  lightingCheck: Byte;
  modelAddr, textureAddr: Pointer;
  modelID: Word;

  dayTextureID, sunsetTextureID, nightTextureID, sunriseTextureID: Word;

  totalMinutes: Integer;

  isWinter: Boolean;

  Sun: TSunState;
  Layers: array[0..3] of Cardinal;
  mrHandled: Boolean;
  FogWasEnabled: BYTEBOOL;
  FogStateCaptured: Boolean;
  SkyProjection, SkyView:array[0..15] of Single;
  SkyPushed:Boolean;

begin
  FogWasEnabled := GL_FALSE;
  FogStateCaptured := False;
  SkyPushed:=False;
  try
    if not DrawFunc3D.BoosterTexturesLoaded then
      LoadWorldSkyTextures;

    try
      isWinter := PByte(Pointer($00400000 + $349968))^ = 1;
    except
      isWinter := False;
    end;

    Seconds:=KlubData.SimulatorSecondsOfDay;
    currentHour:=Seconds div 3600;
    currentMinute:=(Seconds div 60) mod 60;

    DrawFunc3D.BeginObj3D;

    // The host can leave its short loading frustum active until the first zoom.
    // Keep the actual FOV/aspect, project the dome at infinity and leave the
    // scene depth buffer untouched (also for blended dawn/dusk layers).
    glGetFloatv(GL_PROJECTION_MATRIX,@SkyProjection[0]);
    if (Abs(SkyProjection[11]+1)<0.001) and (Abs(SkyProjection[15])<0.001) then begin
      if not DrawFunc3D.SkyDrawLoggedOnce then
        AddToLogFile(EngineLog,Format('Sky projection at startup: m22=%.9f m32=%.6f',[SkyProjection[10],SkyProjection[14]]));
      glPushAttrib(GL_DEPTH_BUFFER_BIT or GL_VIEWPORT_BIT);
      glDepthMask(GL_FALSE);
      glDepthFunc(GL_LEQUAL);
      glDepthRange(1.0,1.0);
      glMatrixMode(GL_PROJECTION);glPushMatrix;
      SkyProjection[10]:=-1.0;
      SkyProjection[14]:=-0.2;
      glLoadMatrixf(@SkyProjection[0]);
      glMatrixMode(GL_MODELVIEW);
      SkyPushed:=True
    end;
    glGetBooleanv(GL_FOG, @FogWasEnabled);
    FogStateCaptured := True;
    glDisable(GL_FOG);

    DrawFunc3D.DeactiveLight(-1);

    // Keep the dome at the eye in the active view, including external and
    // free cameras. Only orientation belongs in the sky transform. The
    // enclosing BeginObj3D/EndObj3D restores the full route view.
    glGetFloatv(GL_MODELVIEW_MATRIX,@SkyView[0]);
    if DrawFunc3D.SolarSkyActive and not AstroReady and WeatherFX.MainSceneTarget then begin
      Move(SkyView[0], AstroView[0], SizeOf(SkyView));
      AstroReady:=True
    end;
    SkyView[12]:=0;
    SkyView[13]:=0;
    SkyView[14]:=0;
    glLoadMatrixf(@SkyView[0]);

    SkyTime:=Seconds;
    try
      SkyTime:=PDouble(Pointer($0538D920))^;
      if not DrawFunc3D.SolarSkyActive then
        if not ((SkyTime>=Seconds) and (SkyTime<Seconds+1)) then SkyTime:=Seconds;
    except
      SkyTime:=Seconds
    end;
    v5:=SkyTime*15.0/3600.0-180.0;
    DrawFunc3D.RotateZ(v5);

    try
      lightingCheck := PByte(Pointer($090043A4))^;
      if lightingCheck = 0 then
        DrawFunc3D.Scale3D(1.2);
    except
      DrawFunc3D.Scale3D(1.2);
    end;

    DrawFunc3D.Scale3D((maxvisibledistance - 1500) / 1500.0 + 1.0);

    try
      modelAddr := Pointer(PCardinal(Pointer($09110D70))^ + $02);
      modelID := PWord(modelAddr)^;
      if modelID = 0 then modelID := 1;
    except
      modelID := 1;
    end;

    try
      textureAddr := Pointer(PCardinal(Pointer($09110D60))^ + $42);
      dayTextureID := PWord(textureAddr)^;
      if dayTextureID = 0 then dayTextureID := 1;

      textureAddr := Pointer(PCardinal(Pointer($09110D60))^ + $44);
      sunsetTextureID := PWord(textureAddr)^;
      if sunsetTextureID = 0 then sunsetTextureID := 1;

      textureAddr := Pointer(PCardinal(Pointer($09110D60))^ + $02);
      nightTextureID := PWord(textureAddr)^;
      if nightTextureID = 0 then nightTextureID := 1;

      textureAddr := Pointer(PCardinal(Pointer($09110D60))^ + $40);
      sunriseTextureID := PWord(textureAddr)^;
      if sunriseTextureID = 0 then sunriseTextureID := 1;
    except
      dayTextureID := 1;
      sunsetTextureID := 1;
      nightTextureID := 1;
      sunriseTextureID := 1;
    end;

    totalMinutes := currentHour * 60 + currentMinute;

    if not DrawFunc3D.SkyDrawLoggedOnce then
    begin
      DrawFunc3D.SkyDrawLoggedOnce := True;
      AddToLogFile(EngineLog, Format('=== DrawSky CALLED: hour=%d min=%d modelID=%d day=%d sunset=%d night=%d sunrise=%d isWinter=%s ===',
        [currentHour, currentMinute, modelID, dayTextureID, sunsetTextureID, nightTextureID, sunriseTextureID, BoolToStr(isWinter, True)]));
      AddToLogFile(EngineLog, Format('=== DrawSky Booster: dawn=%d twilight=%d daySnow=%d sunsetSnow=%d twilightSnow=%d nightSnow=%d dawnSnow=%d sunriseSnow=%d loaded=%s ===',
        [DrawFunc3D.BoosterSunriseDawnTextureID, DrawFunc3D.BoosterSunsetTwilightTextureID, DrawFunc3D.BoosterDaySnowTextureID,
         DrawFunc3D.BoosterSunsetSnowTextureID, DrawFunc3D.BoosterSunsetTwilightSnowTextureID, DrawFunc3D.BoosterNightSnowTextureID,
         DrawFunc3D.BoosterSunriseDawnSnowTextureID, DrawFunc3D.BoosterSunriseSnowTextureID,
         BoolToStr(DrawFunc3D.BoosterTexturesLoaded, True)]));
      AddToLogFile(EngineLog, Format('=== DrawSky pos: x=%.2f y=%.2f z=%.2f rot=%.2f Config_NewSky=%s Config_MegaRealism=%s ===',
        [X, Y, Z, v5, BoolToStr(DrawFunc3D.Config_NewSky, True), BoolToStr(DrawFunc3D.Config_MegaRealism, True)]));
    end;

    // ===== MEGA REALISM: динамические фазы неба по городу и месяцу =====
    mrHandled := False;
    if DrawFunc3D.SolarSkyActive then
    begin
      Sun := DrawFunc3D.CurrentSolarState;
      Layers[0] := nightTextureID;
      Layers[3] := dayTextureID;
      if Sun.Morning then
      begin
        Layers[1] := DrawFunc3D.BoosterSunriseDawnTextureID;
        Layers[2] := sunriseTextureID;
      end
      else
      begin
        Layers[1] := DrawFunc3D.BoosterSunsetTwilightTextureID;
        Layers[2] := sunsetTextureID;
      end;
      if isWinter then
      begin
        if DrawFunc3D.BoosterNightSnowTextureID<>0 then Layers[0] := DrawFunc3D.BoosterNightSnowTextureID;
        if DrawFunc3D.BoosterDaySnowTextureID<>0 then Layers[3] := DrawFunc3D.BoosterDaySnowTextureID;
        if Sun.Morning then
        begin
          if DrawFunc3D.BoosterSunriseDawnSnowTextureID<>0 then Layers[1] := DrawFunc3D.BoosterSunriseDawnSnowTextureID;
          if DrawFunc3D.BoosterSunriseSnowTextureID<>0 then Layers[2] := DrawFunc3D.BoosterSunriseSnowTextureID;
        end
        else
        begin
          if DrawFunc3D.BoosterSunsetTwilightSnowTextureID<>0 then Layers[1] := DrawFunc3D.BoosterSunsetTwilightSnowTextureID;
          if DrawFunc3D.BoosterSunsetSnowTextureID<>0 then Layers[2] := DrawFunc3D.BoosterSunsetSnowTextureID;
        end;
      end;
      if Layers[1]=0 then Layers[1]:=Layers[2];
      DrawWorldSkyLayer(Layers[Sun.Layer], 255, modelID);
      if Sun.Layer<3 then DrawWorldSkyLayer(Layers[Sun.Layer+1], Sun.Alpha, modelID);
      mrHandled := True;
    end;

    if not mrHandled then begin
      Classic[0]:=nightTextureID;
      Classic[1]:=DrawFunc3D.BoosterSunriseDawnTextureID;
      Classic[2]:=sunriseTextureID;
      Classic[3]:=dayTextureID;
      Classic[4]:=sunsetTextureID;
      Classic[5]:=DrawFunc3D.BoosterSunsetTwilightTextureID;
      if isWinter then begin
        if DrawFunc3D.BoosterNightSnowTextureID<>0 then Classic[0]:=DrawFunc3D.BoosterNightSnowTextureID;
        if DrawFunc3D.BoosterSunriseDawnSnowTextureID<>0 then Classic[1]:=DrawFunc3D.BoosterSunriseDawnSnowTextureID;
        if DrawFunc3D.BoosterSunriseSnowTextureID<>0 then Classic[2]:=DrawFunc3D.BoosterSunriseSnowTextureID;
        if DrawFunc3D.BoosterDaySnowTextureID<>0 then Classic[3]:=DrawFunc3D.BoosterDaySnowTextureID;
        if DrawFunc3D.BoosterSunsetSnowTextureID<>0 then Classic[4]:=DrawFunc3D.BoosterSunsetSnowTextureID;
        if DrawFunc3D.BoosterSunsetTwilightSnowTextureID<>0 then Classic[5]:=DrawFunc3D.BoosterSunsetTwilightSnowTextureID;
      end;
      if Classic[1]=0 then Classic[1]:=Classic[2];
      if Classic[5]=0 then Classic[5]:=Classic[4];
      ClassicSkyPlan(isWinter,totalMinutes,Prev,Next,A,B);
      if B>0 then DrawWorldSkyLayer(Classic[Next],B,modelID);
      DrawWorldSkyLayer(Classic[Prev],A,modelID);
    end;

  finally
    if SkyPushed then begin
      glMatrixMode(GL_PROJECTION);glPopMatrix;
      glMatrixMode(GL_MODELVIEW);glPopAttrib
    end;
    if FogStateCaptured then
    begin
      if FogWasEnabled then
        glEnable(GL_FOG)
      else
        glDisable(GL_FOG);
    end;
    DrawFunc3D.EndObj3D;
  end;
end;

// ============================================================================
// Патч вызова DrawSky в игре. Перенесено из PatchDrawSkyCall.
// ============================================================================


procedure ApplyWorldSkyHook;
var
  CallAddress: Cardinal;
  DrawSkyAddress: Cardinal;
  NewOffset: Integer;
  OldProtect: DWORD;
  routeName: string;
  skyTexturesPath: string;
  sunriseDawnPath, sunsetTwilightPath: string;
  daySnowPath, sunsetSnowPath, sunsetTwilightSnowPath: string;
  nightSnowPath, sunriseDawnSnowPath, sunriseSnowPath: string;
begin
  if not DrawFunc3D.Config_NewSky then
  begin
    AddToLogFile(EngineLog, 'Sky patching disabled in config (newsky: 0)');
    Exit;
  end;

  if DrawFunc3D.SkyPatchApplied and BaseLayersOnly and not DrawFunc3D.Config_MegaRealism then
  begin
    RestoreWorldSkyHook;
    Exit
  end;
  if DrawFunc3D.SkyPatchApplied then
  begin
    AddToLogFile(EngineLog, 'Sky patch already applied');
    Exit;
  end;

  try
    routeName := DrawFunc3D.GetRouteName;
    if routeName = '' then
    begin
      AddToLogFile(EngineLog, 'Route name not found, skipping sky patch');
      Exit;
    end;

    skyTexturesPath := 'routes\' + routeName + '\textures\';

    sunriseDawnPath := skyTexturesPath + 'sky_sunriseDawn.bmp';
    sunsetTwilightPath := skyTexturesPath + 'sky_sunsetTwilight.bmp';

    daySnowPath := skyTexturesPath + 'sky_day_snow.bmp';
    sunsetSnowPath := skyTexturesPath + 'sky_sunset_snow.bmp';
    sunsetTwilightSnowPath := skyTexturesPath + 'sky_sunsetTwilight_snow.bmp';
    nightSnowPath := skyTexturesPath + 'sky_night_snow.bmp';
    sunriseDawnSnowPath := skyTexturesPath + 'sky_sunriseDawn_snow.bmp';
    sunriseSnowPath := skyTexturesPath + 'sky_sunrise_snow.bmp';

    BaseLayersOnly:=not (FileExists(sunriseDawnPath) and FileExists(sunsetTwilightPath) and
            FileExists(daySnowPath) and FileExists(sunsetSnowPath) and
            FileExists(sunsetTwilightSnowPath) and FileExists(nightSnowPath) and
            FileExists(sunriseDawnSnowPath) and FileExists(sunriseSnowPath));
    if BaseLayersOnly then
    begin
      if not (DrawFunc3D.Config_MegaRealism and
              FileExists(skyTexturesPath+'sky_night.bmp') and
              FileExists(skyTexturesPath+'sky_sunrise.bmp') and
              FileExists(skyTexturesPath+'sky_day.bmp') and
              FileExists(skyTexturesPath+'sky_sunset.bmp')) then
      begin
        AddToLogFile(EngineLog, 'Keeping original route sky');
        Exit
      end;
      AddToLogFile(EngineLog, 'Using base route sky with optional layers');
    end;

    CallAddress := $00400000 + $335FFF;
    DrawSkyAddress := Cardinal(@DrawWorldSkyRuntime);
    NewOffset := Integer(DrawSkyAddress) - Integer(CallAddress + 5);

    if VirtualProtect(Pointer(CallAddress + 1), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      PInteger(CallAddress + 1)^ := NewOffset;
      VirtualProtect(Pointer(CallAddress + 1), 4, OldProtect, OldProtect);
      DrawFunc3D.SkyPatchApplied := True;
      AddToLogFile(EngineLog, 'DrawSky call patched successfully for route: ' + routeName);
    end;

  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Error patching DrawSky call: ' + E.Message);
    end;
  end;
end;

// ============================================================================
// Восстановление оригинального вызова неба. Перенесено из RestoreOriginalSkyCall.
// ============================================================================
procedure RestoreWorldSkyHook;
var
  CallAddress: Cardinal;
  OriginalOffset: Integer;
  OldProtect: DWORD;
begin
  if not DrawFunc3D.SkyPatchApplied then
  begin
    AddToLogFile(EngineLog, 'Sky patch not applied, nothing to restore');
    Exit;
  end;

  try
    CallAddress := $00400000 + $335FFF;
    OriginalOffset := $FFD49418;

    if VirtualProtect(Pointer(CallAddress + 1), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      PInteger(CallAddress + 1)^ := OriginalOffset;
      VirtualProtect(Pointer(CallAddress + 1), 4, OldProtect, OldProtect);
      DrawFunc3D.SkyPatchApplied := False;
      AddToLogFile(EngineLog, 'Original DrawSky call restored successfully');
    end;

  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Error restoring original DrawSky call: ' + E.Message);
    end;
  end;
end;

// ============================================================================
// Проверка смены состояния NewSky и применение/откат патча.
// Перенесено из ProcessNewSkyPatch.
// ============================================================================
var
  SkyModeKnown,LastSkyEnabled,LastSkyMega:Boolean;

// Keep the original route initialisation point, then commit mode changes
// before the frame samples the ambient light or starts drawing the dome.
// The periodic module tick alone can lag a menu click by up to 1.5 s.
procedure SyncWorldSkyFrame;
begin
  if SkyModeKnown then ProcessWorldSkyPatch
end;

procedure ProcessWorldSkyPatch;
var
  StateChanged: Boolean;
begin
  // Cabin day/night processing tracks its own changes independently.
  StateChanged := not SkyModeKnown or (LastSkyEnabled<>DrawFunc3D.Config_NewSky)
    or (LastSkyMega<>DrawFunc3D.Config_MegaRealism);

  if StateChanged then
  begin
    AddToLogFile(EngineLog, Format('Изменение состояния NewSky: %s -> %s',
      [BoolToStr(DrawFunc3D.LastNewSkyState, True), BoolToStr(DrawFunc3D.Config_NewSky, True)]));

    if DrawFunc3D.Config_NewSky then
    begin
      AddToLogFile(EngineLog, 'Применяем патч неба (newsky: 1)');
      ApplyWorldSkyHook;
    end
    else
    begin
      AddToLogFile(EngineLog, 'Восстанавливаем оригинальный вызов неба (newsky: 0)');
      RestoreWorldSkyHook;
    end;

    LastSkyEnabled:=DrawFunc3D.Config_NewSky;
    LastSkyMega:=DrawFunc3D.Config_MegaRealism;
    SkyModeKnown:=True;
  end;
end;

// ============================================================================
// Инициализация системы день/ночь (текстуры кабины).
// Перенесено из InitializeDayNightSystem.
// ============================================================================
procedure InitializeWorldDayNight;
var
  locFolder: string;
  directoryPath: string;
  dayFolderPath, nightFolderPath: string;
  cabDayPath, pultDayPath, day254Path, klubDayPath: string;
  cabNightPath, pultNightPath, night254Path, klubNightPath: string;
begin
  if DrawFunc3D.DayNightInitialized then Exit;

  try
    locFolder := DrawFunc3D.GetLocomotiveFolder(DrawFunc3D.GetLocomotiveTypeFromMemory);
    directoryPath := 'data\' + locFolder + '\' + DrawFunc3D.LocNum + '\';

    AddToLogFile(EngineLog, '=== ДИАГНОСТИКА СИСТЕМЫ ДЕНЬ/НОЧЬ ===');
    AddToLogFile(EngineLog, 'LocNum: ' + DrawFunc3D.LocNum);
    AddToLogFile(EngineLog, 'locFolder: ' + locFolder);
    AddToLogFile(EngineLog, 'directoryPath: ' + directoryPath);

    dayFolderPath := directoryPath;
    nightFolderPath := directoryPath + 'night';

    AddToLogFile(EngineLog, 'dayFolderPath: ' + dayFolderPath);
    AddToLogFile(EngineLog, 'nightFolderPath: ' + nightFolderPath);
    AddToLogFile(EngineLog, 'day folder exists: ' + BoolToStr(DirectoryExists(dayFolderPath), True));
    AddToLogFile(EngineLog, 'night folder exists: ' + BoolToStr(DirectoryExists(nightFolderPath), True));

    DrawFunc3D.HasDayNightFolders := DirectoryExists(dayFolderPath) and DirectoryExists(nightFolderPath);

    if DrawFunc3D.HasDayNightFolders then
    begin
      AddToLogFile(EngineLog, 'Найдены папки day/night, инициализируем систему смены текстур');

      cabDayPath := dayFolderPath + '\cab.bmp';
      pultDayPath := dayFolderPath + '\pult.bmp';
      day254Path := FindWorldTextureFile(dayFolderPath);
      klubDayPath := dayFolderPath + '\klub_bil.bmp';

      cabNightPath := nightFolderPath + '\cab.bmp';
      pultNightPath := nightFolderPath + '\pult.bmp';
      night254Path := FindWorldTextureFile(nightFolderPath);
      klubNightPath := nightFolderPath + '\klub_bil.bmp';

      AddToLogFile(EngineLog, '=== ДИАГНОСТИКА KLUB ФАЙЛОВ ===');
      AddToLogFile(EngineLog, 'klubDayPath: ' + klubDayPath);
      AddToLogFile(EngineLog, 'klubNightPath: ' + klubNightPath);
      AddToLogFile(EngineLog, 'Day klub file exists: ' + BoolToStr(FileExists(klubDayPath), True));
      AddToLogFile(EngineLog, 'Night klub file exists: ' + BoolToStr(FileExists(klubNightPath), True));

      if FileExists(klubDayPath) then
      begin
        try
          AddToLogFile(EngineLog, 'Попытка загрузки дневной klub текстуры...');
          DrawFunc3D.DayKlubTextureID := LoadTextureFromFile(klubDayPath, 0, -1);
          if DrawFunc3D.DayKlubTextureID > 0 then
            AddToLogFile(EngineLog, 'УСПЕШНО: Загружена дневная текстура klub: ' + IntToStr(DrawFunc3D.DayKlubTextureID))
          else
            AddToLogFile(EngineLog, 'ОШИБКА: LoadTextureFromFile вернул 0 для дневной klub текстуры');
        except
          on E: Exception do
            AddToLogFile(EngineLog, 'ИСКЛЮЧЕНИЕ при загрузке дневной klub текстуры: ' + E.Message);
        end;
      end
      else
      begin
        AddToLogFile(EngineLog, 'ФАЙЛ НЕ НАЙДЕН: ' + klubDayPath);
      end;

      if FileExists(klubNightPath) then
      begin
        try
          AddToLogFile(EngineLog, 'Попытка загрузки ночной klub текстуры...');
          DrawFunc3D.NightKlubTextureID := LoadTextureFromFile(klubNightPath, 0, -1);
          if DrawFunc3D.NightKlubTextureID > 0 then
            AddToLogFile(EngineLog, 'УСПЕШНО: Загружена ночная текстура klub: ' + IntToStr(DrawFunc3D.NightKlubTextureID))
          else
            AddToLogFile(EngineLog, 'ОШИБКА: LoadTextureFromFile вернул 0 для ночной klub текстуры');
        except
          on E: Exception do
            AddToLogFile(EngineLog, 'ИСКЛЮЧЕНИЕ при загрузке ночной klub текстуры: ' + E.Message);
        end;
      end
      else
      begin
        AddToLogFile(EngineLog, 'ФАЙЛ НЕ НАЙДЕН: ' + klubNightPath);
      end;

      if FileExists(cabDayPath) then
      begin
        DrawFunc3D.DayCabTextureID := LoadTextureFromFile(cabDayPath, 0, -1);
        AddToLogFile(EngineLog, 'Загружена дневная текстура cab: ' + IntToStr(DrawFunc3D.DayCabTextureID));
      end;

      if FileExists(pultDayPath) then
      begin
        DrawFunc3D.DayPultTextureID := LoadTextureFromFile(pultDayPath, 0, -1);
        AddToLogFile(EngineLog, 'Загружена дневная текстура pult: ' + IntToStr(DrawFunc3D.DayPultTextureID));
      end;

      if day254Path <> '' then
      begin
        DrawFunc3D.Day254TextureID := LoadTextureFromFile(day254Path, 0, -1);
        AddToLogFile(EngineLog, 'Загружена дневная текстура 254: ' + IntToStr(DrawFunc3D.Day254TextureID));
      end;

      if FileExists(cabNightPath) then
      begin
        DrawFunc3D.NightCabTextureID := LoadTextureFromFile(cabNightPath, 0, -1);
        AddToLogFile(EngineLog, 'Загружена ночная текстура cab: ' + IntToStr(DrawFunc3D.NightCabTextureID));
      end;

      if FileExists(pultNightPath) then
      begin
        DrawFunc3D.NightPultTextureID := LoadTextureFromFile(pultNightPath, 0, -1);
        AddToLogFile(EngineLog, 'Загружена ночная текстура pult: ' + IntToStr(DrawFunc3D.NightPultTextureID));
      end;

      if night254Path <> '' then
      begin
        DrawFunc3D.Night254TextureID := LoadTextureFromFile(night254Path, 0, -1);
        AddToLogFile(EngineLog, 'Загружена ночная текстура 254: ' + IntToStr(DrawFunc3D.Night254TextureID));
      end;

      AddToLogFile(EngineLog, '=== ИТОГИ ИНИЦИАЛИЗАЦИИ ===');
      AddToLogFile(EngineLog, 'DayKlubTextureID: ' + IntToStr(DrawFunc3D.DayKlubTextureID));
      AddToLogFile(EngineLog, 'NightKlubTextureID: ' + IntToStr(DrawFunc3D.NightKlubTextureID));
      AddToLogFile(EngineLog, 'Система день/ночь инициализирована успешно');
    end
    else
    begin
      AddToLogFile(EngineLog, 'Папки day/night не найдены, система день/ночь отключена');
    end;

  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'КРИТИЧЕСКАЯ ОШИБКА инициализации системы день/ночь: ' + E.Message);
      DrawFunc3D.HasDayNightFolders := False;
    end;
  end;

  DrawFunc3D.DayNightInitialized := True;
end;

// ============================================================================
// Применение дневных/ночных текстур кабины. Перенесено из ApplyDayNightTextures.
// ============================================================================
procedure ApplyWorldDayNightTextures;
var
  isNight: Boolean;
  newTimeMode: Integer;
  textureAddr: Pointer;
  cabTextureID, pultTextureID, texture254ID, klubTextureID: Cardinal;
  OldProtect: DWORD;
begin
  if not DrawFunc3D.HasDayNightFolders then Exit;

  try
    isNight := IsWorldNightTime;
    newTimeMode := Integer(isNight);

    if newTimeMode = DrawFunc3D.CurrentTimeMode then Exit;

    DrawFunc3D.CurrentTimeMode := newTimeMode;
    DrawFunc3D.CurrentIsNight := isNight;

    if isNight then
    begin
      AddToLogFile(EngineLog, 'Переключение на ночные текстуры (' + GetWorldCurrentSeason + ', час: ' + IntToStr(DrawFunc3D.GetCurrentHour) + ')');
      cabTextureID := DrawFunc3D.NightCabTextureID;
      pultTextureID := DrawFunc3D.NightPultTextureID;
      texture254ID := DrawFunc3D.Night254TextureID;
      klubTextureID := DrawFunc3D.NightKlubTextureID;
    end
    else
    begin
      AddToLogFile(EngineLog, 'Переключение на дневные текстуры (' + GetWorldCurrentSeason + ', час: ' + IntToStr(DrawFunc3D.GetCurrentHour) + ')');
      cabTextureID := DrawFunc3D.DayCabTextureID;
      pultTextureID := DrawFunc3D.DayPultTextureID;
      texture254ID := DrawFunc3D.Day254TextureID;
      klubTextureID := DrawFunc3D.DayKlubTextureID;
    end;

    if cabTextureID > 0 then
    begin
      try
        textureAddr := Pointer(PCardinal(Pointer($91D427C))^ + $06);
        if VirtualProtect(textureAddr, SizeOf(Word), PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          PWord(textureAddr)^ := Word(cabTextureID);
          VirtualProtect(textureAddr, SizeOf(Word), OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Установлена cab текстура ID: ' + IntToStr(cabTextureID));
        end;
      except
        AddToLogFile(EngineLog, 'Ошибка установки cab текстуры');
      end;
    end;

    if pultTextureID > 0 then
    begin
      try
        textureAddr := Pointer(PCardinal(Pointer($91D427C))^ + $08);
        if VirtualProtect(textureAddr, SizeOf(Word), PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          PWord(textureAddr)^ := Word(pultTextureID);
          VirtualProtect(textureAddr, SizeOf(Word), OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Установлена pult текстура ID: ' + IntToStr(pultTextureID));
        end;
      except
        AddToLogFile(EngineLog, 'Ошибка установки pult текстуры');
      end;
    end;

    if texture254ID > 0 then
    begin
      try
        textureAddr := Pointer(PCardinal(Pointer($9110D60))^ + $38);
        if VirtualProtect(textureAddr, SizeOf(Word), PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          PWord(textureAddr)^ := Word(texture254ID);
          VirtualProtect(textureAddr, SizeOf(Word), OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Установлена 254 текстура ID: ' + IntToStr(texture254ID));
        end;
      except
        AddToLogFile(EngineLog, 'Ошибка установки 254 текстуры');
      end;
    end;

    if klubTextureID > 0 then
    begin
      try
        textureAddr := Pointer(PCardinal(Pointer($9110D60))^ + $34);
        if VirtualProtect(textureAddr, SizeOf(Word), PAGE_EXECUTE_READWRITE, OldProtect) then
        begin
          PWord(textureAddr)^ := Word(klubTextureID);
          VirtualProtect(textureAddr, SizeOf(Word), OldProtect, OldProtect);
          AddToLogFile(EngineLog, 'Установлена klub текстура ID: ' + IntToStr(klubTextureID) + ' по адресу: ' + IntToHex(Cardinal(textureAddr), 8));
        end;
      except
        AddToLogFile(EngineLog, 'Ошибка установки klub текстуры');
      end;
    end;

  except
    on E: Exception do
      AddToLogFile(EngineLog, 'Ошибка применения текстур день/ночь: ' + E.Message);
  end;
end;

// ============================================================================
// Периодическая проверка системы день/ночь. Перенесено из ProcessDayNightSystem.
// ============================================================================
procedure ProcessWorldDayNight;
var
  currentTime: Cardinal;
  StateChanged: Boolean;
begin
  currentTime := timeGetTime;

  StateChanged := not DrawFunc3D.NewSkyInitialized or (DrawFunc3D.Config_NewSky <> DrawFunc3D.LastNewSkyState);

  if StateChanged then
  begin
    AddToLogFile(EngineLog, Format('Изменение состояния NewSky: %s -> %s',
      [BoolToStr(DrawFunc3D.LastNewSkyState, True), BoolToStr(DrawFunc3D.Config_NewSky, True)]));

    DrawFunc3D.LastNewSkyState := DrawFunc3D.Config_NewSky;
    DrawFunc3D.NewSkyInitialized := True;
  end;

  if (currentTime - DrawFunc3D.LastTimeCheck) > DrawFunc3D.TimeCheckInterval1 then
  begin
    if not DrawFunc3D.DayNightInitialized and DrawFunc3D.Config_NewSky then
    begin
      AddToLogFile(EngineLog, 'Инициализируем систему день/ночь');
      InitializeWorldDayNight;
    end;

    if DrawFunc3D.Config_NewSky and DrawFunc3D.HasDayNightFolders then
    begin
      ApplyWorldDayNightTextures;
    end
    else if StateChanged and not DrawFunc3D.Config_NewSky then
    begin
      AddToLogFile(EngineLog, 'Система день/ночь отключена в конфиге');
    end;

    DrawFunc3D.LastTimeCheck := currentTime;
  end;
end;

// ============================================================================
// Запись 80-bit Extended по адресу stepForward. Перенесено из
// WriteStepForwardToMemory (SingleToExtended80 -> BoosterExtended).
// ============================================================================
procedure WriteWorldStepForwardToMemory(Value: Single);
const
  TARGET_ADDRESS = $00725C24;
var
  ExtBytes: TBoosterExtendedBytes;
  OldProtect: DWORD;
  i: Integer;
begin
  try
    ExtBytes := SingleToBoosterExtended80(Value);

    if VirtualProtect(Pointer(TARGET_ADDRESS), 10, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 9 do
        PByte(TARGET_ADDRESS + i)^ := ExtBytes[i];

      VirtualProtect(Pointer(TARGET_ADDRESS), 10, OldProtect, OldProtect);
    end
    else
    begin
      AddToLogFile(EngineLog, 'Ошибка изменения защиты памяти для stepForward');
    end;

  except
    on E: Exception do
      AddToLogFile(EngineLog, 'Ошибка записи stepForward в память: ' + E.Message);
  end;
end;

// ============================================================================
// Периодическая проверка stepForward (MainCamera). Перенесено из
// ProcessStepForwardConfig.
// ============================================================================
procedure ProcessWorldStepForward;
var
  currentTime: Cardinal;
  StateChanged: Boolean;
begin
  currentTime := timeGetTime;

  StateChanged := not DrawFunc3D.MainCameraInitialized or (DrawFunc3D.Config_MainCamera <> DrawFunc3D.LastMainCameraState);

  if StateChanged then
  begin
    AddToLogFile(EngineLog, Format('Изменение состояния MainCamera: %s -> %s',
      [BoolToStr(DrawFunc3D.LastMainCameraState, True), BoolToStr(DrawFunc3D.Config_MainCamera, True)]));
  end;

  if DrawFunc3D.Config_MainCamera then
  begin
    if (currentTime - DrawFunc3D.LastStepForwardCheck) > DrawFunc3D.StepForwardCheckInterval then
    begin
      WriteWorldStepForwardToMemory(stepforward);

      if StateChanged then
        AddToLogFile(EngineLog, Format('stepForward применен: %.6f', [stepforward]));

      DrawFunc3D.LastStepForwardCheck := currentTime;
    end;
  end
  else
  begin
    if StateChanged then
    begin
      AddToLogFile(EngineLog, 'Восстанавливаем оригинальный stepForward: 0.1');
      WriteWorldStepForwardToMemory(DrawFunc3D.OriginalStepForwardValue);
    end;
  end;

  DrawFunc3D.LastMainCameraState := DrawFunc3D.Config_MainCamera;
  DrawFunc3D.MainCameraInitialized := True;
end;

// ============================================================================
// Снятие невидимого купола (zFar 1500 -> 8000). Перенесено из ApplyDomePatch.
// ============================================================================
procedure ApplyWorldDomePatch;
const
  ZFAR_TARGET_M = 8000.0;
var
  ZFarBuf: Double;
  ZFarHigh: Cardinal;
  InstructionAddress: PByte;
  OldProtect: DWORD;
  CurHighDWord: Cardinal;
begin
  try
    ZFarBuf := ZFAR_TARGET_M;
    ZFarHigh := PCardinal(Cardinal(@ZFarBuf) + 4)^;

    InstructionAddress := Pointer($00723B18);
    try
      CurHighDWord := PCardinal(InstructionAddress)^;
    except
      CurHighDWord := 0;
    end;
    if CurHighDWord = ZFarHigh then Exit;

    if VirtualProtect(InstructionAddress, 4, PAGE_EXECUTE_READWRITE, @OldProtect) then
    begin
      PCardinal(InstructionAddress)^ := ZFarHigh;
      FlushInstructionCache(GetCurrentProcess, InstructionAddress, 4);
      VirtualProtect(InstructionAddress, 4, OldProtect, @OldProtect);
      AddToLogFile(EngineLog,
        'DomePatch: $00723B18 ' + IntToHex(CurHighDWord, 8) +
        ' -> ' + IntToHex(ZFarHigh, 8) + ' (zFar=' + FloatToStr(ZFarBuf) + 'm)');
    end
    else
    begin
      AddToLogFile(EngineLog,
        'DomePatch: VirtualProtect FAILED for $00723B18: ' +
        SysErrorMessage(GetLastError));
    end;
  except
    on E: Exception do
      AddToLogFile(EngineLog, 'DomePatch: исключение - ' + E.Message);
  end;
end;

end.