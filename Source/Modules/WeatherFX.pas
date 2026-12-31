unit WeatherFX;
interface
uses Windows,SysUtils,Classes,OpenGL,Variables,DMD_MultyMesh,EngineUtils,Math;
type TWeatherChannel=(wcRain,wcSnow,wcFog,wcTemp);
const WeatherMinC=-45; WeatherMaxC=50;
procedure ResetCabWater;
var RainAmount,SnowAmount,WeatherSeconds,Downpour:Single;
    RainClock,StormClock:Double;
procedure BindRunoff(slot:Integer;wet,feed:Single);
procedure BindParallelWipers(slot,cab:Integer;heelX,heelZ,tipX,tipZ,spacing:Single;wet:Boolean);
function WindowWaterShader:AnsiString;
function WeatherValue(Channel:TWeatherChannel):Integer;
procedure SetWeatherValue(Channel:TWeatherChannel;Value:Integer);
function WeatherAutomatic(Channel:TWeatherChannel):Boolean;
procedure ToggleWeatherAuto(Channel:TWeatherChannel);
procedure ClearWeather;
function LiquidFraction(GlassC:Single):Single;
procedure WeatherStart(paused:Boolean);
procedure AdjustPostHaze(var Density,R,G,B:Single);
function WorldAmbientScale:Single;
procedure WeatherWorld;
type TGlassLayout=(glSeparate,glCab,glChS4,glTEM18,glChS7);
procedure WeatherWiperKey(pressed:Boolean);
procedure SmoothBlade(mesh:TGLMultyMesh;x,y,z,angle:Single);
procedure WeatherBlade(Mesh:TGLMultyMesh);
procedure WeatherGlass(Mesh:TGLMultyMesh;layout:TGlassLayout);
procedure SetWeatherHeadlight(mountY,mountZ,slope,strength:Single);
procedure WeatherOutside(speed:Single;sharedDepth:GLuint=0);
procedure WeatherLabel(font:Cardinal;x,y:Integer;const s:string);
procedure WeatherEnd;
function MainSceneTarget:Boolean;
function SolarNight:Boolean;
function InstructorOpen:Boolean;
implementation
uses DrawFunc2D, DrawFunc3D, RA3Physics, BoosterMegaRealism, KlubData, BoosterWorld;
const BaseParticleCount=8192;
      SnowFieldCount=2*BaseParticleCount;
      MaxParticleCount=3*BaseParticleCount;
var snap,drawn:Boolean;lines:TStringList;tick,visible:Cardinal;folder:string;
    oldNative,rain,snow,seasonAir,glassAir:Integer;
    nativeSeen,menuRain,manualTemp,climateReady:Boolean;
    travel,dt,FogAmount,glassWater:Single;
    weatherTime:Double;
    clockHz,clockPrev:Int64;
    wetCopied:Boolean;
    manualFog:Boolean;
    fogLevel:Integer;
    seed:Cardinal=31377;
    snowPeak:Single;
    drops:array[0..MaxParticleCount-1] of record x,y,z,f,sinPhase,cosPhase:Single end;
    ready,frameOpen:Boolean;
    frameViewport:array[0..3] of GLint;
    frameTarget:GLint;
    frameProjection:array[0..15] of Single;
    frameTextures:GLint;
    dusk:Single;
    extras:Integer;

// Session controls are shared by F12 and the renderer. The native F9
// instructor can still report a changed rain intensity, but opening the
// instructor must not replace the weather selected in F12.
function WeatherAutomatic(Channel:TWeatherChannel):Boolean;
begin
  Result:=((Channel=wcFog) and not manualFog) or
          ((Channel=wcTemp) and not manualTemp)
end;

function WeatherValue(Channel:TWeatherChannel):Integer;
begin
  case Channel of
    wcRain: Result:=rain;
    wcSnow: Result:=snow;
    wcFog: if manualFog then Result:=fogLevel
           else Result:=Min(100,Round(0.65*rain+0.78*snow));
    wcTemp: begin
      if manualTemp then Result:=glassAir
      else begin
        if not climateReady then begin
          seasonAir:=OutsideTemperature;
          climateReady:=True
        end;
        Result:=seasonAir;
        if (snow>0) and (rain=0) then Result:=Min(-2,Result)
      end
    end
  else Result:=0
  end
end;

procedure SetWeatherValue(Channel:TWeatherChannel;Value:Integer);
begin
  if Channel<>wcTemp then Value:=EnsureRange(Value,0,100);
  case Channel of
    wcRain: begin rain:=Value;menuRain:=True end;
    wcSnow: snow:=Value;
    wcFog: begin manualFog:=True;fogLevel:=Value end;
    wcTemp: begin manualTemp:=True;glassAir:=EnsureRange(Value,WeatherMinC,WeatherMaxC) end
  end
end;

procedure ToggleWeatherAuto(Channel:TWeatherChannel);
begin
  if WeatherAutomatic(Channel) then SetWeatherValue(Channel,WeatherValue(Channel))
  else if Channel=wcTemp then manualTemp:=False
  else if Channel=wcFog then manualFog:=False
end;

procedure ClearWeather;
begin
  SetWeatherValue(wcRain,0);
  SetWeatherValue(wcSnow,0);
  manualFog:=False
end;

// Liquid coverage follows the temperature of the glass, not merely the
// season. A heated windscreen can still melt snow during a cold spell.
function LiquidFraction(GlassC:Single):Single;
begin
  Result:=EnsureRange((GlassC+1.5)/3.0,0.0,1.0);
  Result:=Result*Result*(3.0-2.0*Result)
end;

function Noise:Single;
begin
 seed:=seed xor (seed shl 13);seed:=seed xor (seed shr 17);seed:=seed xor (seed shl 5);
 Result:=(seed and $ffffff)/16777216.0
end;

{$I WindowWipers.inc}
{$I WindowRunoff.inc}

function SolarNight:Boolean;
begin
 Result:=frameOpen and (dusk>=0.999)
end;

function MainSceneTarget:Boolean;
var target:GLint;vp:array[0..3] of GLint;
begin
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@target);
 Result:=target=frameTarget;
 if not Result then Exit;
 glGetIntegerv(GL_VIEWPORT,@vp[0]);
 Result:=(vp[2]>0) and (vp[3]>0) and CompareMem(@vp[0],@frameViewport[0],SizeOf(vp))
end;

function WorldAmbientScale:Single;
begin
 Result:=1-0.40*dusk
end;

var lampOrigin,lampDir:array[0..2] of Single;
    lampPower:Single;
procedure SetWeatherHeadlight(mountY,mountZ,slope,strength:Single);
var m:array[0..15] of Single;i:Integer;k:Single;
begin
 glGetFloatv(GL_MODELVIEW_MATRIX,@m[0]);
 k:=1/Sqrt(1+Sqr(slope));
 for i:=0 to 2 do begin
   lampOrigin[i]:=m[12+i]+mountY*m[4+i]+mountZ*m[8+i];
   lampDir[i]:=(m[4+i]+slope*m[8+i])*k
 end;
 lampPower:=EnsureRange(strength,0.0,1.0)
end;

procedure WeatherStart(paused:Boolean);
var now:Cardinal;liquid,target:Single;clockNow:Int64;
begin
 lampPower:=0;
 SyncWorldSkyFrame;
 BeginRouteLights;
 Inc(wipeFrame);bladeCount:=0;paneCount:=0;
 frameOpen:=False;wetCopied:=False;
 // Record the actual target after BeginFXAAFrame even on a dry, clear day.
 glGetIntegerv(GL_VIEWPORT,@frameViewport[0]);
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@frameTarget);
 dusk:=0; extras:=0; AstroReady:=False;
 if SolarSkyActive then begin
   extras:=AstroFlags;
   dusk:=EnsureRange((3-CurrentSolarState.Elevation)/9,0.0,1.0)
 end;
 drawn:=False;now:=GetTickCount;
 // One high resolution time base for the glass, particles and native blades.
 if clockHz=0 then QueryPerformanceFrequency(clockHz);
 QueryPerformanceCounter(clockNow);
 if clockPrev=0 then dt:=0
 else dt:=EnsureRange((clockNow-clockPrev)/clockHz,0.0,0.08);
 clockPrev:=clockNow;
 if paused then dt:=0;
 weatherTime:=weatherTime+dt;WeatherSeconds:=weatherTime;
 AdvanceShunterWiper;
 RainAmount:=RainAmount+(rain*0.01-RainAmount)*Min(1.0,dt*2);
 SnowAmount:=SnowAmount+(snow*0.01-SnowAmount)*Min(1.0,dt*2);
 // Increase actual rainfall in the last 40% of the slider. Keep the
 // normalized amount for sound, fog, cloud cover and temperature.
 Downpour:=Sqr(EnsureRange((RainAmount-0.60)*2.5,0.0,1.0));
 // Integrated exposure avoids a jump in droplet age when the slider moves.
 StormClock:=StormClock+dt*Downpour;
 RainClock:=RainClock+dt*(Min(1.0,RainAmount+0.18*SnowAmount)+0.78*Downpour);
 // Same upper range as rain. Use the smoothed amount, including on pause
 // and fade-out. Fog, glass and the headlight still use normalized snowfall.
 snowPeak:=Sqr(EnsureRange((SnowAmount-0.60)*2.5,0.0,1.0));
 FogAmount:=FogAmount+(WeatherValue(wcFog)*0.01-FogAmount)*(1-Exp(-dt*2.7));
 if not RA3NumberSelected then begin
   liquid:=LiquidFraction(WeatherValue(wcTemp));
   target:=Sqrt(Min(1.0,RainAmount+0.18*SnowAmount))*liquid;
   if target>glassWater then glassWater:=glassWater+(target-glassWater)*Min(1.0,dt*1.35)
   else glassWater:=Max(target,glassWater-dt*0.15);
   glassWater:=Min(glassWater,liquid)
 end else glassWater:=0;
 if shuntSeen or (glassWater>=0.006) or (RainAmount>=0.001) or (SnowAmount>=0.001) or ((FogAmount>=0.001) or ((dusk>=0.001) or (extras<>0))) then begin
   frameOpen:=True;
   glGetFloatv(GL_PROJECTION_MATRIX,@frameProjection[0]);
   if frameTextures=0 then glGetIntegerv(GL_MAX_TEXTURE_UNITS,@frameTextures);
 end;
 if folder='' then folder:=ExtractFilePath(ParamStr(0));
 if (now-tick)>220 then begin
   tick:=now;
   snap:=(SysUtils.GetEnvironmentVariable('RA3_TRACE')='1') and FileExists(folder+'weather.inspect') and SysUtils.DeleteFile(folder+'weather.inspect');
   if snap then lines:=TStringList.Create
 end
end;
procedure WeatherLabel(font:Cardinal;x,y:Integer;const s:string);
var i,j,n:Integer;
begin
 if snap then lines.Add(Format('%d %d %d %s',[font,x,y,s]));
 if Length(s)<12 then Exit;
 if (Pos('Интенсивность=',s)=0) or (Pos('дожд',s)=0) then Exit;
 visible:=GetTickCount;
 i:=Pos('/',s);j:=Pos('%',s);
 if (i>0) and (j>i) then begin
   n:=StrToIntDef(Copy(s,i+1,j-i-1),-1);
    if (n>=0) and (n<=100) then begin
      if (not nativeSeen and not menuRain) or (nativeSeen and (n<>oldNative)) then rain:=n;
      oldNative:=n;nativeSeen:=True
    end
 end
end;
function InstructorOpen:Boolean;
begin Result:=(visible<>0) and (GetTickCount-visible<250) end;

function Wrap(v:Single):Single;
begin Result:=v-Int(v);if Result<0 then Result:=Result+1 end;
var flake:GLuint;
procedure SnowTexture;
var x,y:Integer;data:array[0..31,0..31] of Byte;
begin
 if flake=0 then begin
   for y:=0 to 31 do for x:=0 to 31 do
     data[y,x]:=Round(255*Sqr(Max(0.0,1.0-(Sqr(x-15.5)+Sqr(y-15.5))/240)));
   glGenTextures(1,@flake);glBindTexture(GL_TEXTURE_2D,flake);
   glTexImage2D(GL_TEXTURE_2D,0,GL_ALPHA,32,32,0,GL_ALPHA,GL_UNSIGNED_BYTE,@data[0,0]);
   glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
   glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR)
 end;
 glEnable(GL_TEXTURE_2D);glBindTexture(GL_TEXTURE_2D,flake);
 glTexEnvi(GL_TEXTURE_ENV,GL_TEXTURE_ENV_MODE,GL_MODULATE)
end;

var hazeProgram,hazeDepth,sceneColor:GLuint; sceneW,sceneH:Integer;hazeW,hazeH:Integer;hazeFailed:Boolean;
function SceneDaylight:Single;
var hour:Double;
begin
  if SolarSkyActive then Result:=CurrentSolarState.Light
  else begin
    hour:=KlubData.SimulatorSecondsOfDay/3600.0;
    Result:=EnsureRange((Sin((hour-6)*Pi/12)+0.14)*1.8,0.0,1.0)
  end
end;

// Atmospheric haze is the clear-weather layer. The weather pass already
// applies its own depth fog, including automatic fog in rain and snow.
procedure AdjustPostHaze(var Density,R,G,B:Single);
var light,weight:Single;
begin
  light:=SceneDaylight;
  R:=0.009+(R-0.009)*light;
  G:=0.021+(G-0.021)*light;
  B:=0.039+(B-0.039)*light;
  if drawn and not hazeFailed and (FogAmount>0) then begin
    weight:=Min(1.0,FogAmount/0.60);
    Density:=Density*(1-weight*weight*(3-2*weight))
  end
end;

procedure Atmosphere(day,haze,snowfall:Single;sharedDepth:GLuint);
const vertex:AnsiString='#version 330 compatibility'#10+
 'out vec2 uv;void main(){uv=gl_Vertex.xy;gl_Position=vec4(uv*2.-1.,0.,1.);}';
 fragment:AnsiString=
 '#version 330 compatibility'#10+
 'uniform sampler2D depths,scene;'#10+
 'uniform float dusk, twilight, daylightGap;'#10+
 'uniform vec3 weather, sunDir, moonDir, skyUp, lighting, shade;'#10+
 'uniform int flags,fast;'#10+
 'in vec2 uv;'#10+
 'float occlusion(vec3 p,float distanceToEye,vec3 normal){'#10+
 '  float limit=shade.y;'#10+
 '  if(shade.x==0. || distanceToEye>limit || distanceToEye<3.1) return 0.;'#10+
 '  float n2=dot(normal,normal);'#10+
 '  if(n2<1.e-16) return 0.;'#10+
 '  normal*=inversesqrt(n2);'#10+
 '  if(dot(normal,p)>0.) normal=-normal;'#10+
 '  // Do not turn the receiver itself into a blocker on grazing/back faces.'#10+
 '  float facing=smoothstep(.025,.20,dot(normal,sunDir));'#10+
 '  if(facing<=0.) return 0.;'#10+
 '  float occ=0.;'#10+
 '  float len=min(6.,distanceToEye*.31);'#10+
 '  vec4 a=gl_ProjectionMatrix*vec4(p,1.);'#10+
 '  vec4 b=gl_ProjectionMatrix*vec4(sunDir,0.);'#10+
 '  vec2 slope=.5*(b.xy-a.xy*(b.w/a.w));'#10+
 '  float rate=length(slope*vec2(textureSize(depths,0)))/a.w;'#10+
 '  float count=shade.x;'#10+
 '  // Limit sparse rays in the foreground. Preserve the contact edge when'#10+
 '  // a pole or roof detail is only a few pixels wide.'#10+
 '  len=min(len,3.8*count/max(rate,1.));'#10+
 '  float bias=.012+distanceToEye*.0014;'#10+
 '  float previous=0.;'#10+
 '  for(int i=1;i<=24;++i){'#10+
 '    if(i>int(count)) break;'#10+
 '    float t=float(i)/count;'#10+
 '    float travel=len*t*(.46+.54*t);'#10+
 '    vec4 clip=a+b*travel;'#10+
 '    if(clip.w<=0.) break;'#10+
 '    vec2 st=clip.xy/clip.w*.5+.5;'#10+
 '    vec2 side=min(st,1.-st);'#10+
 '    float edge=min(side.x,side.y);'#10+
 '    if(edge<=.001) break;'#10+
 '    float z=textureLod(depths,st,0.).x;'#10+
 '    float depth=gl_ProjectionMatrix[3].z/(2.*z-1.+gl_ProjectionMatrix[2].z);'#10+
 '    float gap=clip.w-depth;'#10+
 '    float thickness=.21+travel*.14;'#10+
 '    float hit=0.;'#10+
 '    if(depth>3. && gap>bias && gap<thickness){'#10+
 '      vec3 blocker=(p+sunDir*travel)*(depth/clip.w);'#10+
 '      float separated=smoothstep(bias,2.4*bias,dot(blocker-p,normal));'#10+
 '      hit=smoothstep(bias,2.*bias,gap)*(1.-smoothstep(.42*thickness,thickness,gap));'#10+
 '      hit*=separated*smoothstep(.001,.065,edge);'#10+
 '    }'#10+
 '    // A crossing needs support from neighbouring depths. Fade isolated'#10+
 '    // samples away from the contact point instead of copying their outline.'#10+
 '    float supported=mix(min(previous,hit),hit,1.-smoothstep(.0,.28,t));'#10+
 '    occ=max(occ,supported*(1.-smoothstep(.06,1.,t)));'#10+
 '    previous=hit;'#10+
 '  }'#10+
 '  return occ*facing*(1.-smoothstep(limit*.72,limit,distanceToEye));'#10+
 '}'#10+
 ''#10+
 'void main(){'#10+
 ' float z=texture(depths,uv).r;'#10+
 ' vec4 p=gl_ProjectionMatrixInverse*vec4(uv*2.-1.,z*2.-1.,1.);'#10+
 ' float eye=abs(p.z)/max(abs(p.w),.000001);'#10+
 ' vec3 viewPos=p.xyz/max(.000001,p.w);'#10+
 ' vec3 receiver=cross(dFdx(viewPos),dFdy(viewPos));'#10+
 ' bool sky=z>=.999998;'#10+
 ' float d=sky?6000.:clamp(eye-3.,0.,6000.);'#10+
 ' float l=weather.x*(.54+.12*weather.z), k=weather.y*weather.y;'#10+
 ' float a=smoothstep(0.,.60,weather.y)*.96*(1.-exp(-d*(.001+.018*k*k)));'#10+
 ' vec3 fog=vec3(.009,.021,.039)+l;'#10+
 ' if(flags==0 && dusk<=.001){gl_FragColor=vec4(fog,a);return;}'#10+
 ' if(!sky && d<=0.){gl_FragColor=vec4(0.);return;}'#10+
 ' if(fast!=0){'#10+
 '   if(!sky){'#10+
 '     float w=occlusion(viewPos,eye,receiver)*shade.z*smoothstep(0.,3.,d);'#10+
 '     gl_FragColor=vec4(vec3(.016,.023,.039),w);'#10+
 '     return;'#10+
 '   }'#10+
 '   vec3 ray=normalize(p.xyz);'#10+
 '   float vis=smoothstep(-.012,.003,dot(ray,skyUp));'#10+
 '   float r=length(ray-sunDir);'#10+
 '   float strength=0.;'#10+
 '   vec3 color=vec3(1.,.992,.92);'#10+
 '   if((flags&1)!=0 && r<.32)'#10+
 '     strength=clamp(.48*exp(-r*22.)+.55*exp(-r*94.)+1.-smoothstep(.0041,.0055,r),0.,1.);'#10+
 '   if((flags&8)!=0){'#10+
 '     vec3 off=(ray-moonDir)/.005;'#10+
 '     float r2=dot(off,off);'#10+
 '     if(r2<1.3){'#10+
 '       vec3 n=off-moonDir*sqrt(max(0.,1.-r2));'#10+
 '       strength=.68*smoothstep(-.025,.025,dot(n,sunDir))*(1.-smoothstep(.78,1.22,r2));'#10+
 '       color=vec3(.87,.91,.97);'#10+
 '     }'#10+
 '   }'#10+
 '   gl_FragColor=vec4(color,strength*vis);return;'#10+
 ' }'#10+
 ''#10+
 ' vec3 c=texture(scene,uv).rgb;'#10+
 ' float v=max(c.r,max(c.g,c.b));'#10+
 ' float cover=lighting.x, warm=lighting.y, lunar=lighting.z;'#10+
 ' // Only diffuse daylight responds to clouds. Night lighting is applied'#10+
 ' // in the route draw, before the artificial lights and the headlight.'#10+
 ' float lo=min(c.r,min(c.g,c.b));'#10+
 ' float signal=smoothstep(.35,.68,v-lo)*smoothstep(.45,.86,v);'#10+
 ' float lamp=.60*smoothstep(.91,1.,lo);'#10+
 ' float mask=sky?1.:smoothstep(0.,3.,d)*(1.-max(signal,lamp));'#10+
 ' if(!sky){'#10+
 '   float shadow=occlusion(viewPos,eye,receiver)*shade.z;'#10+
 '   c*=1.-mask*shadow;'#10+
 '   // The legacy daylight pass can still be active after local sunset.'#10+
 '   // Only diffuse distant surfaces. Preserve nearby instruments, the'#10+
 '   // high-luminance sources and strongly coloured signals.'#10+
 '   if(daylightGap>0.){'#10+
 '     float surface=smoothstep(3.,11.,eye);'#10+
 '     // Compact bright points survive, broad sunlit facades and paint do not.'#10+
 '     float retain=0.;'#10+
 '     if(v>.44 && surface>0.){'#10+
 '       vec2 px=2.5/vec2(textureSize(scene,0));'#10+
 '       vec3 side=max(texture(scene,uv+vec2(px.x,0.)).rgb,texture(scene,uv-vec2(px.x,0.)).rgb);'#10+
 '       vec3 top=max(texture(scene,uv+vec2(0.,px.y)).rgb,texture(scene,uv-vec2(0.,px.y)).rgb);'#10+
 '       vec3 nearMax=max(side,top);'#10+
 '       float contrast=v-max(nearMax.r,max(nearMax.g,nearMax.b));'#10+
 '       retain=smoothstep(.44,.8,v)*smoothstep(.16,.48,contrast);'#10+
 '     }'#10+
 '     c*=mix(vec3(1.),vec3(.31,.38,.48),daylightGap*surface*(1.-retain));'#10+
 '   }'#10+
 '   mask*=1.-dusk*smoothstep(.035,.20,v);'#10+
 '   c+=vec3(.034,.052,.082)*lunar*mask*smoothstep(.008,.095,v);'#10+
 ' }'#10+
 ' float cloudMask=sky ? 1.-smoothstep(.32,.83,v) : (1.-dusk);'#10+
 ' c*=mix(vec3(1.),vec3(.71,.75,.81),cover*mask*cloudMask);'#10+
 ' c*=mix(vec3(1.),vec3(1.11,.965,.79),warm*mask);'#10+
 ' if(sky){'#10+
 '   vec3 ray=normalize(p.xyz);'#10+
 '   float above=smoothstep(-.012,.003,dot(ray,skyUp));'#10+
 '   float transmission=above*(1.-.96*cover);'#10+
 '   if((flags&1)!=0){'#10+
 '     float r=length(ray-sunDir);'#10+
 '     vec3 tint=mix(vec3(1.,.98,.85),vec3(1.,.52,.19),warm);'#10+
 '     c+=tint*transmission*(.28*exp(-r*22.)+.44*exp(-r*94.));'#10+
 '     c=mix(c,tint*1.28,transmission*(1.-smoothstep(.0041,.0055,r)));'#10+
 '   }'#10+
 '   if((flags&8)!=0){'#10+
 '     vec3 off=(ray-moonDir)/.005;'#10+
 '     float r2=dot(off,off);'#10+
 '     if(r2<1.3){'#10+
 '       vec3 n=off-moonDir*sqrt(max(0.,1.-r2));'#10+
 '       float lit=smoothstep(-.025,.025,dot(n,sunDir));'#10+
 '       vec3 disc=vec3(.87,.91,.97)*(.035+.965*lit);'#10+
 '       c=mix(c,max(c,disc),transmission*(1.-smoothstep(.78,1.22,r2)));'#10+
 '     }'#10+
 '   }'#10+
 ' }'#10+
 ' if(sky && twilight>0.){'#10+
 '   float alt=clamp(dot(normalize(p.xyz),skyUp),0.,1.);'#10+
 '   vec3 blue=mix(vec3(.073,.112,.166),vec3(.016,.039,.084),smoothstep(.0,.48,alt));'#10+
 '   c=max(c,blue*twilight);'#10+
 ' }'#10+
 ' gl_FragColor=vec4(mix(c,fog,a),1.);'#10+
 '}';
var state:TSunState;sun,moon,up:TAstroVec;
    cover,warm,lunar,power,steps,twilight,daylightGap,hour:Single;bits:Integer;fast:Boolean;
    vs,fs:GLuint;ok,rf,df:GLint;vp:array[0..3] of GLint;
 function ViewVec(const V:TAstroVec):TAstroVec;
 var n:Single;
 begin
   Result.X:=AstroView[0]*V.X+AstroView[4]*V.Y+AstroView[8]*V.Z;
   Result.Y:=AstroView[1]*V.X+AstroView[5]*V.Y+AstroView[9]*V.Z;
   Result.Z:=AstroView[2]*V.X+AstroView[6]*V.Y+AstroView[10]*V.Z;
   n:=Max(0.00001,Sqrt(Sqr(Result.X)+Sqr(Result.Y)+Sqr(Result.Z)));
   Result.X:=Result.X/n; Result.Y:=Result.Y/n; Result.Z:=Result.Z/n
 end;
 function CompileStage(kind:GLenum;const data:AnsiString):GLuint;
 var ptr:PAnsiChar;
 begin
   Result:=glCreateShader(kind);ptr:=PAnsiChar(data);
   glShaderSource(Result,1,@ptr,nil);glCompileShader(Result)
 end;
begin
 if ((haze<0.001) and (extras=0) and (dusk<0.001)) or hazeFailed or not Assigned(glCreateShader) then Exit;
 if hazeProgram=0 then begin
   vs:=CompileStage(GL_VERTEX_SHADER,vertex);fs:=CompileStage(GL_FRAGMENT_SHADER,fragment);
   hazeProgram:=glCreateProgram();glAttachShader(hazeProgram,vs);glAttachShader(hazeProgram,fs);
   glLinkProgram(hazeProgram);glDeleteShader(vs);glDeleteShader(fs);
   glGetProgramiv(hazeProgram,GL_LINK_STATUS,@ok);
   if ok=0 then begin glDeleteProgram(hazeProgram);hazeFailed:=True;Exit end;
   glGenTextures(1,@hazeDepth)
 end;
 glGetIntegerv(GL_VIEWPORT,@vp[0]);

 glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@rf);glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@df);
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,df);
 fast:=(extras<>0) and AstroReady and (dusk<0.001) and (haze<0.001) and
   (RainAmount<0.001) and (SnowAmount<0.001) and (CurrentSolarState.Elevation>=12);
 if not fast and ((dusk>=0.001) or (extras<>0)) then begin
   glActiveTexture(GL_TEXTURE0+1);
   if sceneColor=0 then glGenTextures(1,@sceneColor);
   glBindTexture(GL_TEXTURE_2D,sceneColor);
   if (sceneW<>vp[2]) or (sceneH<>vp[3]) then begin
     sceneW:=vp[2];sceneH:=vp[3];
     glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,sceneW,sceneH,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST)
   end;
   glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],sceneW,sceneH);
   glActiveTexture(GL_TEXTURE0)
 end;
 // A beam pass writes colour only. Its full-resolution depth snapshot
 // still matches the route here. Other passes take their own snapshot.
 if sharedDepth<>0 then glBindTexture(GL_TEXTURE_2D,sharedDepth)
 else begin
   glBindTexture(GL_TEXTURE_2D,hazeDepth);
   if (vp[2]<>hazeW) or (vp[3]<>hazeH) then begin
     hazeW:=vp[2];hazeH:=vp[3];
     glTexImage2D(GL_TEXTURE_2D,0,GL_DEPTH_COMPONENT24,hazeW,hazeH,0,GL_DEPTH_COMPONENT,GL_UNSIGNED_INT,nil);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST)
   end;
   glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],hazeW,hazeH)
 end;
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,rf);
 if snap then lines.Add(Format('fog=%.3f frame=%d/%d',[haze,rf,df]));
 glUseProgram(hazeProgram);glUniform1i(glGetUniformLocation(hazeProgram,'depths'),0);
 glUniform1i(glGetUniformLocation(hazeProgram,'scene'),1);
 bits:=extras;
 if not AstroReady then bits:=0;
 // Twilight remains part of the city sky, even with all six effects off.
 // Always upload neutral light/shadow parameters for that pass. Uniforms
 // persist between frames, including a previous storm or warm sunset.
 if (bits<>0) or (dusk>=0.001) then begin
   state:=CurrentSolarState;
   sun:=ViewVec(state.SunDir);moon:=ViewVec(state.MoonDir);
   up.X:=0;up.Y:=0;up.Z:=1;up:=ViewVec(up);
   cover:=0; warm:=0; lunar:=0; steps:=0;
   if bits and 4<>0 then cover:=Min(1.0,Max(Max(RainAmount,SnowAmount)*1.25,FogAmount*0.88));
   if bits and 32<>0 then warm:=Max(0.0,1.0-Abs(state.Elevation-1)/11)*(1-cover);
   if bits and 16<>0 then lunar:=Sqr(state.Illum)*Sqrt(Max(0.0,state.MoonDir.Z))*(1-state.Light)*(1-cover);
   power:=0;
   if bits and 2<>0 then begin
     power:=0.42*(1-cover)*EnsureRange(state.Elevation/8,0.0,1.0);
     if power>0.001 then steps:=6 shl AstroQuality
   end;
   glUniform3f(glGetUniformLocation(hazeProgram,'sunDir'),sun.X,sun.Y,sun.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'moonDir'),moon.X,moon.Y,moon.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'skyUp'),up.X,up.Y,up.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'lighting'),cover,warm,lunar);
   glUniform3f(glGetUniformLocation(hazeProgram,'shade'),steps,ShadowMetres[AstroRange],power)
 end;
 glUniform1i(glGetUniformLocation(hazeProgram,'fast'),Ord(fast));
 glUniform1i(glGetUniformLocation(hazeProgram,'flags'),bits);
 twilight:=0;daylightGap:=0;
 if (dusk>0) and AstroReady then begin
   state:=CurrentSolarState;
   twilight:=EnsureRange((state.Elevation+12)/5,0.0,1.0)*EnsureRange((-state.Elevation-2)/4,0.0,1.0);
   hour:=KlubData.SimulatorSecondsOfDay/3600.0;
   daylightGap:=EnsureRange(Min(hour-5,19-hour)/2,0.0,1.0)*
     Sqr(EnsureRange((dusk-0.42)/0.58,0.0,1.0))
 end;
 glUniform1f(glGetUniformLocation(hazeProgram,'twilight'),twilight);
 glUniform1f(glGetUniformLocation(hazeProgram,'daylightGap'),daylightGap);
 glUniform1f(glGetUniformLocation(hazeProgram,'dusk'),dusk);
 glUniform3f(glGetUniformLocation(hazeProgram,'weather'),day,haze,snowfall);
 glDisable(GL_DEPTH_TEST);
 glBegin(GL_QUADS);glVertex2f(0,0);glVertex2f(1,0);glVertex2f(1,1);glVertex2f(0,1);glEnd;
 glUseProgram(0);glEnable(GL_DEPTH_TEST)
end;

// Daylight lifts streaks against the pale sky. Do not brighten the
// headlight cone at night. Limit the extra exposure when moving fast.
procedure RainOptics(speed,day:Single;out gain,shutter,tail:Single);
begin
 gain:=1+(0.50+0.52*day)*Downpour;
 shutter:=Downpour/(1+Abs(speed)*0.07);
 tail:=0.018+0.082*day*Downpour
end;

function ParticleCount(isSnow:Boolean):Integer;
const extra=MaxParticleCount-BaseParticleCount;
begin
 if isSnow then Result:=Round(BaseParticleCount*SnowAmount+extra*snowPeak)
 else Result:=Round(BaseParticleCount*RainAmount+extra*Downpour)
end;

// Share flake size, opacity and drift between both render paths. Change
// drift amplitude, not the clock, so a moving slider cannot teleport flakes.
procedure SnowOptics(day:Single;out size,gain,drift:Single);
begin
 size:=1+0.22*snowPeak;
 gain:=1+(0.10+0.24*day)*snowPeak;
 drift:=1+0.48*snowPeak
end;

function NextLightCell(const m:array of Single;useBasis:Boolean):Single;
var axis:Single;
begin
 Result:=0;
 if lampPower<=0 then Exit;
 if useBasis then axis:=lampDir[0]*m[4]+lampDir[1]*m[5]+lampDir[2]*m[6]
 else axis:=-lampDir[2];
 if axis>0.85 then Result:=34 else if axis< -0.85 then Result:=-34
end;

{$I WeatherParticles.inc}

// ZDS route shaders read slot 1 even when fixed-function lights are
// disabled. Query it in eye space before drawing any cab geometry.
procedure ReadRouteHeadlight;
var rgb,pos,aim:array[0..3] of GLfloat;len2,peak:Single;i:Integer;
begin
 lampPower:=0;
 glGetLightfv(GL_LIGHT1,GL_DIFFUSE,@rgb[0]);
 peak:=Max(rgb[0],Max(rgb[1],rgb[2]));
 if not ((peak>0.001) and (peak<16)) then Exit;
 glGetLightfv(GL_LIGHT1,GL_POSITION,@pos[0]);
 if Abs(pos[3]-1)>0.001 then Exit;
 glGetLightfv(GL_LIGHT1,GL_SPOT_DIRECTION,@aim[0]);
 len2:=Sqr(aim[0])+Sqr(aim[1])+Sqr(aim[2]);
 if not ((len2>0.0001) and (len2<1E8)) then Exit;
 len2:=1/Sqrt(len2);
 for i:=0 to 2 do begin
   lampOrigin[i]:=pos[i];
   lampDir[i]:=aim[i]*len2
 end;
 // Stock warm white has peak components of 62 and 127 (dim / high).
 lampPower:=Min(1.0,peak*(255/127))
end;

// Same eye-space cone as WeatherParticles.inc on non-instancing drivers.
function ParticleLight(x,y,z,day:Single):Single;
var d,w,k:Single;
begin
 Result:=0;
 if lampPower<=0 then Exit;
 x:=x-lampOrigin[0];y:=y-lampOrigin[1];z:=z-lampOrigin[2];
 d:=x*lampDir[0]+y*lampDir[1]+z*lampDir[2];
 if (d<=0.35) or (d>=130) then Exit;
 w:=0.46+0.15*d;
 k:=(Sqr(x-d*lampDir[0])+Sqr(y-d*lampDir[1])+Sqr(z-d*lampDir[2]))/Sqr(w);
 if k>8 then Exit;
 d:=Min(1.0,Min((d-0.35)/1.45,(130-d)/88));
 Result:=lampPower*(1-0.8*day)*Sqr(d)*(3-2*d)*Exp(-1.55*k)
end;

procedure Precipitation(speed:Single;rail:Boolean;sharedDepth:GLuint=0);

var m,p:array[0..15] of Single;pr,active,i,j,n,target,mode:Integer;
    vp:array[0..3] of GLint;
    mask:array[0..3] of GLboolean;
    a,b,c,x,y,z,f,intensity,u,v,w,l,dx,dy,dz,r,t,day,haze,sx,cx,sy,cy,lit:Single;
    useBasis,localRain,localSnow:Boolean;cell:Integer;offset,shutter,rainGain,rainTail:Single;
    flakeSize,flakeGain,drift:Single;
begin
 if drawn or not frameOpen then Exit;
 if (RainAmount<0.001) and (SnowAmount<0.001) and (FogAmount<0.001) and (extras=0) and (dusk<0.001) then Exit;
 // A mirror, instrument or shadow pass must never consume the main view.
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@target);
 if target<>frameTarget then Exit;
 glGetIntegerv(GL_VIEWPORT,@vp[0]);
 if not CompareMem(@vp[0],@frameViewport[0],SizeOf(vp)) then Exit;
 if (vp[2]<=0) or (vp[3]<=0) then Exit;
 glGetBooleanv(GL_COLOR_WRITEMASK,@mask[0]);
 if not (mask[0] and mask[1] and mask[2]) then Exit;
 glGetFloatv(GL_PROJECTION_MATRIX,@p[0]);
 if Abs(p[11])<0.5 then Exit;
 glGetIntegerv(GL_MATRIX_MODE,@mode);
 if not ready then begin
   for i:=0 to High(drops) do with drops[i] do begin
     x:=Noise;y:=Noise;z:=Noise;f:=Noise;
     sinPhase:=Sin(i);cosPhase:=Cos(i)
   end;
   ready:=True
 end;
 glGetFloatv(GL_MODELVIEW_MATRIX,@m[0]);glGetIntegerv(GL_CURRENT_PROGRAM,@pr);
 glGetIntegerv(GL_ACTIVE_TEXTURE,@active);
 glPushAttrib(GL_ALL_ATTRIB_BITS);
 glMatrixMode(GL_MODELVIEW);glPushMatrix;glLoadIdentity;
 try
   glUseProgram(0);
   for i:=frameTextures-1 downto 0 do begin
     glActiveTexture(GL_TEXTURE0+i);
     glDisable(GL_TEXTURE_2D);glDisable(GL_TEXTURE_CUBE_MAP)
   end;
   glActiveTexture(GL_TEXTURE0);
   glDepthFunc(GL_LEQUAL);glBlendEquation(GL_FUNC_ADD);
   for i:=0 to 5 do glDisable(GL_CLIP_PLANE0+i);
   glDisable(GL_LIGHTING);glDisable(GL_FOG);glDisable(GL_ALPHA_TEST);
   glDisable(GL_SCISSOR_TEST);glDisable(GL_STENCIL_TEST);glDisable(GL_CULL_FACE);glEnable(GL_DEPTH_TEST);glDepthMask(False);
   glEnable(GL_BLEND);glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
   glLineWidth(1);glEnable(GL_LINE_SMOOTH);
   day:=SceneDaylight;
   haze:=FogAmount;
   if not rail then speed:=ReadSpeedKPH/3.6;
   // Native cabs supply the same train-local axes as the RA3 renderer.
   // Ignore a reset (2D) modelview or a scaled accessory transform.
   useBasis:=rail or ((Abs(m[8])<0.05) and
     (Abs(Sqr(m[0])+Sqr(m[1])+Sqr(m[2])-1)<0.01) and
     (Abs(Sqr(m[4])+Sqr(m[5])+Sqr(m[6])-1)<0.01) and
     (Abs(Sqr(m[8])+Sqr(m[9])+Sqr(m[10])-1)<0.01) and
     ((Abs(m[9])>0.001) or (m[10]<0)));
   Atmosphere(day,haze,SnowAmount,sharedDepth);
   travel:=Wrap(travel+speed*dt/34);t:=WeatherSeconds;
   if (RainAmount<0.001) and (SnowAmount<0.001) then begin drawn:=True;Exit end;
   if not rail then ReadRouteHeadlight;
   if DrawParticleField(m,useBasis,speed,day,t) then begin drawn:=True;Exit end;
   // Compatibility path for older drivers. Use the same seeds and optics.
   // Factor the common time term out of the per-flake wind oscillation.
   SnowOptics(day,flakeSize,flakeGain,drift);
   sx:=drift*0.38*Sin(t*1.6);cx:=drift*0.38*Cos(t*1.6);
   sy:=drift*0.25*Sin(t*1.3);cy:=drift*0.25*Cos(t*1.3);
   offset:=NextLightCell(m,useBasis);
   RainOptics(speed,day,rainGain,shutter,rainTail);
   for j:=0 to 1 do begin
     intensity:=RainAmount;if j=1 then intensity:=SnowAmount;
     if intensity<0.001 then Continue;
     n:=ParticleCount(j=1);
     if j=0 then glBegin(GL_LINES) else begin SnowTexture;glBegin(GL_QUADS) end;
     for cell:=0 to Ord(offset<>0) do for i:=0 to n-1 do begin
       f:=drops[i].f;
       if j=0 then begin l:=7+3*f;dx:=0.75;dy:=-speed;dz:=-l end
       else begin l:=0.72+1.4*f;dx:=1.15;dy:=-speed;dz:=-l end;
       localRain:=(j=0) and (i>=BaseParticleCount);
       localSnow:=(j=1) and (i>=SnowFieldCount);
       if (localRain or localSnow) and (cell<>0) then Break;
       if localRain or localSnow then begin
         if localRain then dx:=0.55+0.65*f;
         a:=(Wrap(drops[i].x+t*dx/13)-0.5)*13;
         b:=(Wrap(drops[i].y-2*travel)-0.5)*17;
         if localSnow then c:=(Wrap(drops[i].z-t*l/14)-0.5)*14
         else c:=(Wrap(drops[i].z-t*l/7)-0.5)*7
       end else begin
         a:=(Wrap(drops[i].x+t*dx/26)-0.5)*26;
         b:=(Wrap(drops[i].y-travel)-0.5)*34+cell*offset;
         c:=(Wrap(drops[i].z-t*l/14)-0.5)*14
       end;
       if j=1 then begin
         a:=a+sx*drops[i].cosPhase+cx*drops[i].sinPhase;
         b:=b+cy*drops[i].cosPhase-sy*drops[i].sinPhase
       end;
       if useBasis then begin
         x:=a*m[0]+b*m[4]+c*m[8];y:=a*m[1]+b*m[5]+c*m[9];z:=a*m[2]+b*m[6]+c*m[10]
       end else begin x:=a;y:=c;z:=-b end;
       if (z> -1.95) or (Abs(x*p[0])>0.3-z) or (Abs(y*p[5])>0.3-z) then Continue;
       lit:=ParticleLight(x,y,z,day);
       if cell=0 then r:=Max(0.0,1+z/19) else r:=0;
       r:=Min(1.0,(-z-1.95)*1.6)*(0.55+0.45*f)*(r*(0.32+0.68*day)+1.14*lit*Max(0.0,1+z/34));
       if localRain then r:=r*Min(1.0,Max(0.0,(8.5+z)*0.25));
       if localSnow then r:=r*EnsureRange((35-Sqr(a)-Sqr(b)-Sqr(c))*0.04,0.0,1.0);
       if r<0.0005 then Continue;
       if j=0 then begin
         if useBasis then begin
           u:=dx*m[0]+dy*m[4]+dz*m[8];v:=dx*m[1]+dy*m[5]+dz*m[9];w:=dx*m[2]+dy*m[6]+dz*m[10]
         end else begin u:=dx;v:=dz;w:=-dy end;
         l:=0.014+shutter*(0.003+0.007*f);
         r:=r*rainGain;
         glColor4f(0.77+0.23*lit,0.86+0.095*lit,0.94-0.085*lit,rainTail*r);glVertex3f(x,y,z);
         glColor4f(0.84+0.16*lit,0.91+0.045*lit,1-0.145*lit,0.59*r);glVertex3f(x+u*l,y+v*l,z+w*l)
       end else begin
         l:=(0.012+0.018*f)*flakeSize;
         glColor4f(0.95+0.05*lit,0.97-0.015*lit,1-0.145*lit,Min(1.0,1.55*r*flakeGain));
         glTexCoord2f(0,0);glVertex3f(x-l,y-l,z);
         glTexCoord2f(1,0);glVertex3f(x+l,y-l,z);
         glTexCoord2f(1,1);glVertex3f(x+l,y+l,z);
         glTexCoord2f(0,1);glVertex3f(x-l,y+l,z)
       end
     end;
     glEnd
   end;
   drawn:=True
 finally
   glMatrixMode(GL_MODELVIEW);glPopMatrix;glPopAttrib;
   glActiveTexture(active);glUseProgram(pr);glMatrixMode(mode)
 end
end;
procedure WeatherWorld;
begin
 if frameOpen and not drawn and not RA3NumberSelected then Precipitation(0,False)
end;
procedure WeatherOutside(speed:Single;sharedDepth:GLuint);
begin Precipitation(speed,True,sharedDepth) end;

{$I WetWindows.inc}

procedure FinishWeather;
var oldMode,oldTarget:GLint;
begin
 if not frameOpen or (frameViewport[2]<=0) or (frameViewport[3]<=0) then Exit;
 glGetIntegerv(GL_MATRIX_MODE,@oldMode);
 glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@oldTarget);
 glPushAttrib(GL_VIEWPORT_BIT or GL_COLOR_BUFFER_BIT);
 glMatrixMode(GL_PROJECTION);glPushMatrix;
 try
   if oldTarget<>frameTarget then glBindFramebuffer(GL_DRAW_FRAMEBUFFER,frameTarget);
   glViewport(frameViewport[0],frameViewport[1],frameViewport[2],frameViewport[3]);
   glColorMask(True,True,True,True);
   if Abs(frameProjection[11])>0.5 then glLoadMatrixf(@frameProjection[0])
   else begin
     glLoadIdentity;gluPerspective(initAngle,frameViewport[2]/frameViewport[3],InitZNear,InitZFar)
   end;
   Precipitation(0,False)
 finally
   if oldTarget<>frameTarget then glBindFramebuffer(GL_DRAW_FRAMEBUFFER,oldTarget);
   glMatrixMode(GL_PROJECTION);glPopMatrix;glMatrixMode(oldMode);glPopAttrib
 end
end;
procedure WeatherEnd;
var buf:Pointer;byteCount:Integer;
begin
 // Some exterior cameras omit Begin2D, others only use it for offscreen work.
 if not drawn and ((RainAmount>=0.001) or (SnowAmount>=0.001) or ((FogAmount>=0.001) or ((dusk>=0.001) or (extras<>0)))) then
   FinishWeather;
 FinishWipers;
 frameOpen:=False;
 if not snap then Exit;
 snap:=False;
 try
   byteCount:=InitResX*InitResY*4;GetMem(buf,byteCount);
   try
     glReadPixels(0,0,InitResX,InitResY,GL_RGBA,GL_UNSIGNED_BYTE,buf);
     with TFileStream.Create(folder+'weather.rgba',fmCreate) do
     try WriteBuffer(buf^,byteCount) finally Free end
   finally FreeMem(buf) end;
   lines.SaveToFile(folder+'weather.view')
 finally lines.Free end
end;
end.
