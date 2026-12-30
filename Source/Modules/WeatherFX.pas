unit WeatherFX;
interface
uses Windows,SysUtils,Classes,OpenGL,Variables,DMD_MultyMesh,EngineUtils,Math;
type TWeatherChannel=(wcRain,wcSnow,wcFog,wcTemp);
const WeatherMinC=-45; WeatherMaxC=50;
var RainAmount,SnowAmount,WeatherSeconds:Single;
function WeatherValue(Channel:TWeatherChannel):Integer;
procedure SetWeatherValue(Channel:TWeatherChannel;Value:Integer);
function WeatherAutomatic(Channel:TWeatherChannel):Boolean;
procedure ToggleWeatherAuto(Channel:TWeatherChannel);
procedure ClearWeather;
function LiquidFraction(GlassC:Single):Single;
procedure WeatherStart(paused:Boolean);
procedure WeatherWorld;
type TGlassLayout=(glSeparate,glCab,glChS4,glTEM18);
procedure WeatherWiperKey(pressed:Boolean);
procedure WeatherBlade(Mesh:TGLMultyMesh);
procedure WeatherGlass(Mesh:TGLMultyMesh;layout:TGlassLayout);
procedure WeatherOutside(speed:Single);
procedure WeatherLabel(font:Cardinal;x,y:Integer;const s:string);
procedure WeatherEnd;
function InstructorOpen:Boolean;
implementation
uses DrawFunc2D, DrawFunc3D, RA3Physics, BoosterMegaRealism;
var snap,drawn:Boolean;lines:TStringList;tick,last,visible:Cardinal;folder:string;
    oldNative,rain,snow,seasonAir,glassAir:Integer;
    nativeSeen,menuRain,manualTemp,climateReady:Boolean;
    travel,dt,FogAmount,glassWater:Single;
    wetCopied:Boolean;
    manualFog:Boolean;
    fogLevel:Integer;
    seed:Cardinal=31377;
    drops:array[0..8191] of record x,y,z,f:Single end;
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

procedure WeatherStart(paused:Boolean);
var now:Cardinal;liquid,target:Single;
begin
 Inc(wipeFrame);bladeCount:=0;paneCount:=0;
 frameOpen:=False;wetCopied:=False;
 dusk:=0; extras:=0; AstroReady:=False;
 if Config_MegaRealism and Config_NewSky and BoosterTexturesLoaded then extras:=AstroFlags;
 if Config_MegaRealism and Config_NewSky and BoosterTexturesLoaded then
   dusk:=EnsureRange((3-CurrentSolarState.Elevation)/9,0.0,1.0);
 drawn:=False;now:=GetTickCount;
 dt:=Min(0.08,Cardinal(now-last)*0.001);last:=now;
 if paused then dt:=0;
 WeatherSeconds:=WeatherSeconds+dt;
 AdvanceShunterWiper;
 RainAmount:=RainAmount+(rain*0.01-RainAmount)*Min(1.0,dt*2);
 SnowAmount:=SnowAmount+(snow*0.01-SnowAmount)*Min(1.0,dt*2);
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
   glGetIntegerv(GL_VIEWPORT,@frameViewport[0]);
   glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@frameTarget);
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
procedure Atmosphere(day,haze,snowfall:Single);
const vertex:AnsiString='#version 330 compatibility'#10+
 'out vec2 uv;void main(){uv=gl_Vertex.xy;gl_Position=vec4(uv*2.-1.,0.,1.);}';
 fragment:AnsiString=
 '#version 330 compatibility'#10+
 'uniform sampler2D depths,scene;'#10+
 'uniform float dusk;'#10+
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
 '  float len=min(8.,distanceToEye*.31);'#10+
 '  vec4 a=gl_ProjectionMatrix*vec4(p,1.);'#10+
 '  vec4 b=gl_ProjectionMatrix*vec4(sunDir*len,0.);'#10+
 '  float bias=.018+distanceToEye*.0018;'#10+
 '  for(int i=1;i<=12;++i){'#10+
 '    if(i>int(shade.x)) break;'#10+
 '    float t=float(i)/shade.x;'#10+
 '    vec4 clip=a+b*t*t;'#10+
 '    if(clip.w<=0.) break;'#10+
 '    vec2 st=clip.xy/clip.w*.5+.5;'#10+
 '    vec2 side=min(st,1.-st);'#10+
 '    float edge=min(side.x,side.y);'#10+
 '    if(edge<=.001) break;'#10+
 '    float z=textureLod(depths,st,0.).x;'#10+
 '    float depth=gl_ProjectionMatrix[3].z/(2.*z-1.+gl_ProjectionMatrix[2].z);'#10+
 '    float gap=clip.w-depth;'#10+
 '    float thickness=.21+len*.095*t;'#10+
 '    if(depth>3. && gap>bias && gap<thickness){'#10+
 '      vec3 blocker=(p+sunDir*(len*t*t))*(depth/clip.w);'#10+
 '      float separated=smoothstep(bias,2.4*bias,dot(blocker-p,normal));'#10+
 '      float hit=smoothstep(bias,2.*bias,gap)*(1.-smoothstep(.48*thickness,thickness,gap));'#10+
 '      occ=max(occ,separated*hit*smoothstep(.001,.065,edge)*(1.-.7*t));'#10+
 '    }'#10+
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
 ' if(flags==0 && (dusk<=.001 || sky || d<=0.)){gl_FragColor=vec4(fog,a);return;}'#10+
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
 ' // Scale diffuse surfaces continuously. A light stripe is not an emitter.'#10+
 ' float lo=min(c.r,min(c.g,c.b));'#10+
 ' float signal=smoothstep(.35,.68,v-lo)*smoothstep(.45,.86,v);'#10+
 ' float lamp=.60*smoothstep(.91,1.,lo);'#10+
 ' float mask=sky?1.:smoothstep(0.,3.,d)*(1.-max(signal,lamp));'#10+
 ' if(!sky){'#10+
 '   float w=dusk*(.775-.43/(1.+12.*v));'#10+
 '   float shadow=occlusion(viewPos,eye,receiver)*shade.z;'#10+
 '   c*=1.-mask*(w+(1.-w)*shadow);'#10+
 '   c+=vec3(.034,.052,.082)*lunar*mask*smoothstep(.008,.095,v);'#10+
 ' }'#10+
 ' c*=mix(vec3(1.),vec3(.71,.75,.81),cover*mask);'#10+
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
 ' gl_FragColor=vec4(mix(c,fog,a),1.);'#10+
 '}';
var state:TSunState;sun,moon,up:TAstroVec;
    cover,warm,lunar,power,steps:Single;bits:Integer;fast:Boolean;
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
 glBindTexture(GL_TEXTURE_2D,hazeDepth);
 if (vp[2]<>hazeW) or (vp[3]<>hazeH) then begin
   hazeW:=vp[2];hazeH:=vp[3];
   glTexImage2D(GL_TEXTURE_2D,0,GL_DEPTH_COMPONENT24,hazeW,hazeH,0,GL_DEPTH_COMPONENT,GL_UNSIGNED_INT,nil);
   glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
   glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST)
 end;
 glGetIntegerv(GL_READ_FRAMEBUFFER_BINDING,@rf);glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@df);
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,df);
 glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],hazeW,hazeH);
 fast:=(extras<>0) and AstroReady and (dusk<0.001) and (haze<0.001) and
   (RainAmount<0.001) and (SnowAmount<0.001) and (CurrentSolarState.Elevation>=12);
 if not fast and ((dusk>=0.001) or (extras<>0)) then begin
   glActiveTexture(GL_TEXTURE0+1);
   if sceneColor=0 then glGenTextures(1,@sceneColor);
   glBindTexture(GL_TEXTURE_2D,sceneColor);
   if (sceneW<>hazeW) or (sceneH<>hazeH) then begin
     sceneW:=hazeW;sceneH:=hazeH;
     glTexImage2D(GL_TEXTURE_2D,0,GL_RGBA8,sceneW,sceneH,0,GL_RGBA,GL_UNSIGNED_BYTE,nil);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_NEAREST);
     glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_NEAREST)
   end;
   glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,vp[0],vp[1],sceneW,sceneH);
   glActiveTexture(GL_TEXTURE0)
 end;
 if rf<>df then glBindFramebuffer(GL_READ_FRAMEBUFFER,rf);
 if snap then lines.Add(Format('fog=%.3f frame=%d/%d',[haze,rf,df]));
 glUseProgram(hazeProgram);glUniform1i(glGetUniformLocation(hazeProgram,'depths'),0);
 glUniform1i(glGetUniformLocation(hazeProgram,'scene'),1);
 bits:=extras;
 if not AstroReady then bits:=0;
 if bits<>0 then begin
   state:=CurrentSolarState;
   sun:=ViewVec(state.SunDir);moon:=ViewVec(state.MoonDir);
   up.X:=0;up.Y:=0;up.Z:=1;up:=ViewVec(up);
   cover:=0; warm:=0; lunar:=0; steps:=0;
   if bits and 4<>0 then cover:=Min(1.0,Max(Max(RainAmount,SnowAmount)*1.25,FogAmount*0.88));
   if bits and 32<>0 then warm:=Max(0.0,1.0-Abs(state.Elevation-1)/11)*(1-cover);
   if bits and 16<>0 then lunar:=Sqr(state.Illum)*Sqrt(Max(0.0,state.MoonDir.Z))*(1-state.Light)*(1-cover);
   power:=0.42*(1-cover)*EnsureRange(state.Elevation/8,0.0,1.0);
   if (bits and 2<>0) and (power>0.001) then steps:=3 shl AstroQuality;
   glUniform3f(glGetUniformLocation(hazeProgram,'sunDir'),sun.X,sun.Y,sun.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'moonDir'),moon.X,moon.Y,moon.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'skyUp'),up.X,up.Y,up.Z);
   glUniform3f(glGetUniformLocation(hazeProgram,'lighting'),cover,warm,lunar);
   glUniform3f(glGetUniformLocation(hazeProgram,'shade'),steps,ShadowMetres[AstroRange],power)
 end;
 glUniform1i(glGetUniformLocation(hazeProgram,'fast'),Ord(fast));
 glUniform1i(glGetUniformLocation(hazeProgram,'flags'),bits);
 glUniform1f(glGetUniformLocation(hazeProgram,'dusk'),dusk);
 glUniform3f(glGetUniformLocation(hazeProgram,'weather'),day,haze,snowfall);
 glDisable(GL_DEPTH_TEST);
 glBegin(GL_QUADS);glVertex2f(0,0);glVertex2f(1,0);glVertex2f(1,1);glVertex2f(0,1);glEnd;
 glUseProgram(0);glEnable(GL_DEPTH_TEST)
end;

procedure Precipitation(speed:Single;rail:Boolean);

var m,p:array[0..15] of Single;pr,active,i,j,n,target,mode:Integer;
    vp:array[0..3] of GLint;
    mask:array[0..3] of GLboolean;
    a,b,c,x,y,z,f,intensity,u,v,w,l,dx,dy,dz,r,t,day,haze:Single;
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
     x:=Noise;y:=Noise;z:=Noise;f:=Noise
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
   if Config_MegaRealism and Config_NewSky then day:=CurrentSolarState.Light
   else day:=EnsureRange((Sin((GetCurrentHour-6)*Pi/12)+0.14)*1.8,0.0,1.0);
   haze:=FogAmount;
   if not rail then speed:=ReadSpeedKPH/3.6;
   Atmosphere(day,haze,SnowAmount);
   travel:=Wrap(travel+speed*dt/34);t:=WeatherSeconds;
   for j:=0 to 1 do begin
     intensity:=RainAmount;if j=1 then intensity:=SnowAmount;
     if intensity<0.001 then Continue;
     n:=Round(8192*intensity);
     if j=0 then glBegin(GL_LINES) else begin SnowTexture;glBegin(GL_QUADS) end;
     for i:=0 to n-1 do begin
       f:=drops[i].f;
       if j=0 then begin l:=7+3*f;dx:=0.75;dy:=-speed;dz:=-l end
       else begin l:=0.72+1.4*f;dx:=1.15;dy:=-speed;dz:=-l end;
       a:=(Wrap(drops[i].x+t*dx/26)-0.5)*26;
       b:=(Wrap(drops[i].y-travel)-0.5)*34;
       c:=(Wrap(drops[i].z-t*l/14)-0.5)*14;
       if j=1 then begin a:=a+0.38*Sin(t*1.6+i);b:=b+0.25*Cos(t*1.3+i) end;
       if rail then begin
         x:=a*m[0]+b*m[4]+c*m[8];y:=a*m[1]+b*m[5]+c*m[9];z:=a*m[2]+b*m[6]+c*m[10]
       end else begin x:=a;y:=c;z:=-b end;
       if (z> -1.95) or (Abs(x*p[0])>0.3-z) or (Abs(y*p[5])>0.3-z) then Continue;
       r:=Min(1.0,(-z-1.95)*1.6)*Max(0.0,1+z/19)*(0.55+0.45*f)*(0.32+0.68*day);
       if j=0 then begin
         if rail then begin
           u:=dx*m[0]+dy*m[4]+dz*m[8];v:=dx*m[1]+dy*m[5]+dz*m[9];w:=dx*m[2]+dy*m[6]+dz*m[10]
         end else begin u:=dx;v:=dz;w:=-dy end;
         glColor4f(0.77,0.86,0.94,0.018*r);glVertex3f(x,y,z);
         glColor4f(0.84,0.91,1,0.59*r);glVertex3f(x+u*0.014,y+v*0.014,z+w*0.014)
       end else begin
         l:=0.012+0.018*f;
         glColor4f(0.95,0.97,1,Min(1.0,1.55*r));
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
procedure WeatherOutside(speed:Single);
begin Precipitation(speed,True) end;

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
