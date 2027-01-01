// RA3 local mixer. The BASS device can be shared. Pause only the train stream.
var
  AudioLib:THandle;
  AudioTried,AudioOK,AudioOwned,AudioPaused,SoundFirst:Boolean;
  MixStream,LastMix,LastDetent:Cardinal;
  AudioInit:function(device:Integer;freq,flags:Cardinal;wnd:HWND;cls:Pointer):LongBool;stdcall;
  AudioDevice:function:Cardinal;stdcall;
  AudioStream:function(rate,chans,flags:Cardinal;proc,user:Pointer):Cardinal;stdcall;
  AudioPlay:function(h:Cardinal;restart:LongBool):LongBool;stdcall;
  AudioPause:function(h:Cardinal):LongBool;stdcall;
  AudioAttr:function(h,attr:Cardinal;v:Single):LongBool;stdcall;
  AudioRelease:function(h:Cardinal):LongBool;stdcall;
  AudioFree:function:LongBool;stdcall;
  SndBoard,SndPark,SndRB,SndWindow:Boolean;
  SndHandle,SndDirection,SndNotch:Integer;
  SndPack:array[1..4] of TDieselState;
  SndCompressor:array[1..4] of Boolean;
  SndToggles:array of Integer;
  SndValve,SndLastPipe,SndFilter,SndWindowGain,SndDeskGain,SndDeskPan:Single;
  SndBlade:Double;
  SndDoor,SndDoorWarn:array[0..5,0..1] of Double;
  SndRolling:array[0..5] of record Range,Velocity,TC,Flow:Single;Travel:Double end;
  SndJoint:array[0..5,0..3] of Integer;
  SndWorld:array[0..15] of Single;
  SndEyeX,SndEyeY,SndEyeZ,SndInside,SndX,SndY,SndZ,SndSin,SndCos,SndDoppler:Single;
  SndHeld:array[0..1] of Boolean;
  SndShort:array[0..1] of Cardinal;

function RA3StreamProc(h:Cardinal;buf:Pointer;bytes:Cardinal;user:Pointer):Cardinal;stdcall;
begin
  RenderPCM(buf,bytes div 4);PAOutput(buf,bytes div 4);
  Result:=bytes
end;

procedure RA3AudioLog(const line:string);
begin
  NewCabLog(line);
  AddToLogFile(EngineLog,line)
end;

{$I RA3Wave.inc}

var AudioRetry:Cardinal;
    AudioClips:Integer;

procedure ReleaseAudioOutput;
begin
  AudioOK:=False;
  CloseWave;
  if MixStream<>0 then AudioRelease(MixStream);
  MixStream:=0;
  if AudioOwned then AudioFree;
  AudioOwned:=False;
  if AudioLib<>0 then FreeLibrary(AudioLib);
  AudioLib:=0
end;

function TryBass(const folder:string):Boolean;
begin
  Result:=False;
  if not FileExists(folder+'bass.dll') then Exit;
  AudioLib:=LoadLibrary(PChar(folder+'bass.dll'));
  if AudioLib=0 then Exit;
  @AudioInit:=GetProcAddress(AudioLib,'BASS_Init');
  @AudioDevice:=GetProcAddress(AudioLib,'BASS_GetDevice');
  @AudioStream:=GetProcAddress(AudioLib,'BASS_StreamCreate');
  @AudioPlay:=GetProcAddress(AudioLib,'BASS_ChannelPlay');
  @AudioPause:=GetProcAddress(AudioLib,'BASS_ChannelPause');
  @AudioAttr:=GetProcAddress(AudioLib,'BASS_ChannelSetAttribute');
  @AudioRelease:=GetProcAddress(AudioLib,'BASS_StreamFree');
  @AudioFree:=GetProcAddress(AudioLib,'BASS_Free');
  if not (Assigned(AudioInit) and Assigned(AudioDevice) and Assigned(AudioStream)
    and Assigned(AudioPlay) and Assigned(AudioPause) and Assigned(AudioRelease)
    and Assigned(AudioFree)) then Exit;
  AudioOwned:=AudioInit(-1,44100,0,0,nil);
  if (AudioDevice=$FFFFFFFF) or (AudioDevice=0) then Exit;
  MixStream:=AudioStream(MixRate,2,0,@RA3StreamProc,nil);
  if MixStream=0 then Exit;
  if Assigned(AudioAttr) then AudioAttr(MixStream,13,0);
  Result:=AudioPlay(MixStream,False)
end;

function AudioReady:Boolean;
var folder:string;tick:Cardinal;
begin
  Result:=False;
  if AudioOK then begin
    if (WaveDevice=0) or (InterlockedCompareExchange(WaveFailed,0,0)=0) then begin Result:=True;Exit end;
    ReleaseAudioOutput
  end;
  tick:=GetTickCount;
  if AudioTried and (Cardinal(tick-AudioRetry)<4000) then Exit;
  AudioRetry:=tick;SoundFirst:=True;
  folder:=ExtractFilePath(ParamStr(0));
  if not AudioTried then begin
    AudioTried:=True;
    if RouteReady then RA3AudioLog(Format('RA3: KLUB=%d alternate=%d',[PByte($007498A8)^,PByte($007498AC)^]));
    AudioClips:=BuildBank(RA3Root+'sounds\',folder+'data\'+RA3Folder+'\01801\sounds\');
    RA3AudioLog(Format('RA3 stereo sources %d/%d',[AudioClips,LastClip]))
  end;
  if AudioClips=0 then Exit;
  AudioOK:=TryBass(folder);
  if AudioOK then RA3AudioLog('RA3 output BASS')
  else begin
    ReleaseAudioOutput;
    AudioOK:=OpenWave;
    if AudioOK then RA3AudioLog('RA3 output waveOut')
  end;
  RA3AudioLog('RA3 stereo ready='+IntToStr(Ord(AudioOK)));
  Result:=AudioOK
end;


procedure PauseRA3Audio(value:Boolean);
begin
  if AudioPaused=value then Exit;
  AudioPaused:=value;
  if value then begin PAStop(False);Captured:=-1 end;
  if not AudioOK then Exit;
  if WaveDevice<>0 then begin
    if value then waveOutPause(WaveDevice) else begin
      LastMix:=0;SoundFirst:=True;waveOutRestart(WaveDevice)
    end;
    Exit
  end;
  if value then AudioPause(MixStream) else begin
    LastMix:=0;SoundFirst:=True;AudioPlay(MixStream,False)
  end
end;
procedure StopRA3Audio;
begin
  ReleaseAudioOutput;
  PAShutdown;
  if AudioTried then ClearBank;
  AudioTried:=False;AudioPaused:=False;AudioRetry:=0;AudioClips:=0
end;

function UnitLevel(x:Single):Single;inline;
begin Result:=EnsureRange(x,0.0,1.0) end;

procedure DeskSound(id:Integer;gain:Single);
begin
  if AudioOK and not AudioPaused then
    Strike(id,gain*SndDeskGain,1,SndDeskPan,0.22+0.74*SndInside)
end;
procedure AudibleButton(const name:string);
begin
  if Pos('button_whistle_',name)=1 then SndShort[0]:=GetTickCount
  else if Pos('button_typhon_',name)=1 then SndShort[1]:=GetTickCount;
  DeskSound(cSwitch,0.185)
end;

// Source pose in the same local track frame as the rendered car and trucks.
procedure AudioCar(j,last:Integer);
var angle:Double;
begin
  SndX:=0;SndY:=-CarCentreOffset(j,last);SndZ:=0;SndSin:=0;SndCos:=1;
  if RailFit[j].Valid then begin
    SndX:=RailFit[j].Lateral;SndY:=RailFit[j].Along;SndZ:=RailFit[j].Height;
    angle:=RailFit[j].Heading*Pi/180;SndSin:=Sin(angle);SndCos:=Cos(angle)
  end
end;
procedure SourceAt(x,y,z:Single;var gain,pan,coef:Single);
var xx,yy,zz,r:Single;
begin
  xx:=SndX+x*SndCos+y*SndSin-SndEyeX;
  yy:=SndY+y*SndCos-x*SndSin-SndEyeY;
  zz:=SndZ+z-SndEyeZ;
  r:=Sqrt(xx*xx+yy*yy+zz*zz);
  gain:=1/Sqrt(1+Sqr(r/8));
  pan:=EnsureRange((SndWorld[0]*xx+SndWorld[4]*yy+SndWorld[8]*zz)/Max(2.3,r),-0.93,0.93);
  coef:=0.96/(1+0.016*r)
end;
procedure WorldLoop(slot,clip:Integer;x,y,z,vol,rate:Single;up:Single=0.075;down:Single=0.125);
var gain,pan,coef:Single;
begin
  if vol<0.0001 then Exit;
  SourceAt(x,y,z,gain,pan,coef);
  Bed(slot,clip,vol*gain*SndWindowGain,rate*SndDoppler,
      pan*(1-0.37*SndInside),coef*SndFilter,up,down)
end;
procedure WorldHit(clip:Integer;x,y,z,vol,rate:Single);
var gain,pan,coef:Single;
begin
  SourceAt(x,y,z,gain,pan,coef);
  Strike(clip,vol*gain*SndWindowGain,rate*SndDoppler,pan*(1-0.37*SndInside),coef*SndFilter)
end;

procedure AudioListener(last:Integer);
var j:Integer;x,y,z,aperture,dist,lp:Single;
begin
  glGetFloatv(GL_MODELVIEW_MATRIX,@SndWorld[0]);
  SndEyeX:=-(SndWorld[0]*SndWorld[12]+SndWorld[1]*SndWorld[13]+SndWorld[2]*SndWorld[14]);
  SndEyeY:=-(SndWorld[4]*SndWorld[12]+SndWorld[5]*SndWorld[13]+SndWorld[6]*SndWorld[14]);
  SndEyeZ:=-(SndWorld[8]*SndWorld[12]+SndWorld[9]*SndWorld[13]+SndWorld[10]*SndWorld[14]);
  SndInside:=0;
  for j:=0 to last do begin
    AudioCar(j,last);
    x:=Abs(SndCos*(SndEyeX-SndX)-SndSin*(SndEyeY-SndY));
    y:=Abs(SndSin*(SndEyeX-SndX)+SndCos*(SndEyeY-SndY));
    z:=SndEyeZ-SndZ;
    SndInside:=Max(SndInside,UnitLevel((1.69-x)*3)*UnitLevel((11.62-y)*2)*
      UnitLevel((z-1.11)*4)*UnitLevel((4.12-z)*4))
  end;
  AudioCar(EnsureRange(Network.CabIndex,0,last),last);
  SourceAt(0.35*CabSign,10.15*CabSign,2.52,SndDeskGain,SndDeskPan,lp);
  dist:=Sqrt(Sqr(SndEyeX-SndX)+Sqr(SndEyeY-SndY-9.8*CabSign)+Sqr(SndEyeZ-SndZ-2.9));
  SndDeskGain:=SndDeskGain*(0.105+0.895*SndInside)/Max(1.0,dist/4);
  aperture:=UnitLevel(WindowSlide/0.46+Max(ServiceAngle[0],ServiceAngle[1])/90)*UnitLevel(2-dist/7);
  SndWindowGain:=1-SndInside*(0.31-0.235*aperture);
  SndFilter:=1-SndInside*(0.68-0.56*aperture)
end;

procedure MixDiesel(i,car,last:Integer);
var d:TDieselState;q,rpm,boost,power,fan,rate,y,outside:Single;slot:Integer;
begin
  AudioCar(car,last);SndDoppler:=343/(343+SndRolling[car].Velocity);
  slot:=8+8*(i-1);y:=3.2;
  if (i=2) or (i=3) then y:=-y;
  d:=Packs[i].DieselState;
  if not SoundFirst then begin
    if (d=dsOff) and (SndPack[i]=dsRunning) then WorldHit(cStop,0,y,0.9,0.405,1);
    if (d=dsCranking) and (SndPack[i]<>dsCranking) then WorldHit(cRelay,0,y,0.9,0.24,0.85);
    if (not Nodes[car].Pump) and SndCompressor[i] then WorldHit(cVent,0,1.8,0.8,0.21,0.9)
  end;
  SndPack[i]:=d;SndCompressor[i]:=Nodes[car].Pump;
  rate:=1+0.002*(i-1);
  if Nodes[car].Pump then WorldLoop(slot,cPump,0,1.8,0.85,0.176,rate,0.18,0.22);
  fan:=0.133*Packs[i].FanDuty+0.039*Ord(Nodes[car].BatteryFan)+0.04*Ord(Nodes[car].PreheaterPump);
  WorldLoop(slot+1,cFan,0,-y,1.1,fan,0.73+0.35*Packs[i].FanDuty,0.23,0.4);
  case d of
    dsPriming:WorldLoop(slot+2,cPrime,0,y,0.7,0.176,rate,0.038,0.065);
    dsCranking:WorldLoop(slot+3,cCrank,0,y,1,0.47,rate,0.015,0.15);
    dsRunning:begin
      rpm:=PackRPM(i);
      q:=UnitLevel((rpm-800)/1700);
      power:=UnitLevel((Packs[i].ShaftKW-0.3*Packs[i].omega_eng-20)/342);
      boost:=UnitLevel(Packs[i].Boost);
      outside:=UnitLevel((SndWindowGain-0.69)/0.31);
      // Crossfade the alternate exterior takes as the camera leaves the cab.
      WorldLoop(107+i,cOutIdle,0,y,1.08,(0.037+0.21*outside)*(1-0.79*q),rate*(0.99+0.27*q));
      WorldLoop(111+i,cOutPower,0,y,1.17,(0.084+0.25*outside)*q*(0.55+0.45*power),
                rate*(0.69+0.315*q));
      // Independent torque and engine speed: lifting off unloads the note
      // before the shafts have spun down. The turbo follows simulated boost.
      WorldLoop(slot+4,cIdle,0,y,0.9,(0.39-0.102*outside)*Cos(q*1.41),rate*(0.97+0.405*q),0.10,0.145);
      WorldLoop(slot+5,cPower,0,y,0.9,(0.26+0.105*power)*(1-0.35*outside)*Sin(q*1.55),rate*(0.70+0.365*q));
      WorldLoop(slot+6,cBlock,0,y,0.97,0.068+0.15*power,rate*(1+1.31*q));
      WorldLoop(slot+7,cTurbo,0,y,1.26,0.082*boost*(0.24+0.76*q),0.72+0.42*q+0.14*boost,0.12,0.24)
    end
  end
end;


procedure MixRolling(j,last:Integer;v,dt:Single);
const
  Speed:array[0..10] of Single=(6.5,15,25,35,45,55,65,75,85,103,124);
var b,i,k,n,slot,id:Integer;dx,y,vel,blend,level,pressure,squeal,tc,delta,r,flow,
    truck,pitch,per,slip,w,shunt:Single; travel,track:Double;
begin
  AudioCar(j,last);
  r:=Sqrt(Sqr(SndEyeX-SndX)+Sqr(SndEyeY-SndY)+Sqr(SndEyeZ-SndZ));
  with SndRolling[j] do begin
    vel:=(r-Range)/dt;
    if SoundFirst or (Abs(vel)>62) or (dt>0.15) then Velocity:=0
    else Velocity:=Velocity+(vel-Velocity)*Min(1.0,dt*10);
    Range:=r;SndDoppler:=343/(343+Velocity)
  end;
  n:=0;
  while (n<9) and (v>Speed[n+1]) do Inc(n);
  blend:=UnitLevel((v-Speed[n])/(Speed[n+1]-Speed[n]));
  level:=UnitLevel(v/6)*(0.106+0.166*UnitLevel(v/110));
  tc:=Max(Nodes[j].TC[0],Nodes[j].TC[1]);
  delta:=tc-SndRolling[j].TC;
  if SoundFirst then delta:=0;
  flow:=Min(1.0,Abs(delta)/dt*0.52);
  SndRolling[j].TC:=tc;
  SndRolling[j].Flow:=SndRolling[j].Flow+(flow-SndRolling[j].Flow)*Min(1.0,dt*11);
  WorldLoop(88+j,cFill,0,1.3,1,0.135*SndRolling[j].Flow,0.81+0.16*UnitLevel(tc/FullCylinderPressure),0.025,0.13);
  pressure:=UnitLevel(tc/FullCylinderPressure);
  slip:=0;for i:=0 to 3 do slip:=Max(slip,Abs(CarState[j].Axle[i].Slip));
  squeal:=UnitLevel(Abs(CarCurve[j])*530-0.48)*UnitLevel(v/23);
  WorldLoop(64+j,cShoe,0,5.6,0.62,UnitLevel(v/3)*pressure*(0.059+0.096*UnitLevel((26-v)/20)),
            0.87+0.24*UnitLevel(v/68),0.09,0.17);
  WorldLoop(70+j,cFlange,0,6.1,0.57,0.074*squeal+0.066*UnitLevel(slip/2),0.91+0.16*UnitLevel(v/71));
  WorldLoop(94+j,cWind,0,0,3.8,0.137*Sqr(UnitLevel(v/130)),0.80+0.27*UnitLevel(v/130),0.3,0.4);
  truck:=7.504765;if MotorIndex(j,last)=0 then truck:=7.290113;
  travel:=CarState[j].Travel;
  if (TrainLast>=j) and IndependentDMU then v:=Abs(CarState[j].V)*3.6;
  for b:=0 to 1 do begin
    y:=TruckCentreOffset(j,last)+(1-2*b)*truck;
    slot:=40+4*j+2*b;
    shunt:=1+Min(0.35,Abs(CarState[j].Primary[b].D)*4.0);
    for k:=0 to 1 do begin
      id:=n+k;w:=Cos(blend*Pi/2);
      if k=1 then w:=Sin(blend*Pi/2);
      pitch:=EnsureRange(1+0.51*(v-Speed[id])/Speed[id],0.63,1.32);
      WorldLoop(slot+(id mod 2),cWheel+id,0,y,0.55,level*w*shunt,pitch,0.057,0.072)
    end;
    // A virtual 25 m rail grid, not a timer. The two axles are 2.15 m apart.
    // The same wheel coordinates work in reverse and during coasting.
    for i:=0 to 1 do begin
      dx:=y+(1-2*i)*1.075;
      track:=travel-CarCentreOffset(j,last)+dx;
      k:=Floor((track+4.7)/25);id:=2*b+i;
      if not SoundFirst and (v>1) and (Abs(k-SndJoint[j,id])=1) and
         (Abs(travel-SndRolling[j].Travel)<3.5) and (r<81) then begin
        per:=0.75+0.23*Sin((k+Ord(CarState[j].V<0))*13.179);
        WorldHit(cRailA+((j+i+b+k) and 1),0,dx,0.53,per*(0.115+0.135*UnitLevel(v/65))*UnitLevel(v/9),
          0.93+0.043*i+0.023*b+0.055*UnitLevel(v/100))
      end;
      SndJoint[j,id]:=k
    end
  end;
  SndRolling[j].Travel:=travel;
  // Do not play door motors if the command was blocked, steps are still
  // deploying, air is depleted, or a leaf is obstructed.
  for i:=0 to 1 do begin
    if i=0 then w:=DoorMotion[j].l else w:=DoorMotion[j].r;
    delta:=w-SndDoor[j,i];dx:=(2*i-1)*1.48;
    if not SoundFirst then begin
      if (delta>0) and (SndDoor[j,i]<=0) or (delta<0) and (SndDoor[j,i]>=1) then
        WorldHit(cVent,dx,0,1.2,0.154,1.18);

      if ((delta<0) and (w<=0)) or ((delta>0) and (w>=1)) then
        WorldHit(cLatch,dx,0,1.47,0.30-0.103*w,0.92+0.19*w);
      WorldLoop(76+j*2+i,cDoorDrive,dx,0,1.66,0.173*UnitLevel(Abs(delta)/dt*2.7),
        0.67+0.43*UnitLevel(Abs(delta)/dt*1.9),0.033,0.075)
    end;
    SndDoor[j,i]:=w;
    if i=0 then w:=DoorMotion[j].warnL else w:=DoorMotion[j].warnR;
    if not SoundFirst and (w>0) and ((SndDoorWarn[j,i]=0) or
        (Trunc(w)>Trunc(SndDoorWarn[j,i]))) then WorldHit(cDoor,dx,0,2.7,0.245,1);
    SndDoorWarn[j,i]:=w
  end;
  if FanRPM[j]>1 then WorldLoop(100+j,cFan,0,0,3.63,0.064*UnitLevel(FanRPM[j]/480),0.65+0.39*UnitLevel(FanRPM[j]/480))
end;

procedure MixDesk(v,dt:Single;now:Cardinal);
var i,n,car,side:Integer;pipe,ch,drag,gain,pan,coef:Single;held:Boolean;
begin
  car:=EnsureRange(Network.CabIndex,0,5);AudioCar(car,BrakeCarCount-1);
  SndDoppler:=343/(343+SndRolling[car].Velocity);side:=CabSign;
  if not SoundFirst then begin
    if BoardOn<>SndBoard then DeskSound(cRelay,0.31);
    if Parked<>SndPark then WorldHit(cPark,0,7*side,1.45,0.227,1);
    if CabDir<>SndDirection then DeskSound(cToggle,0.24);
    if Air.Handle<>SndHandle then DeskSound(cSwitch,0.22);
    if WindowOpen<>SndWindow then DeskSound(cLatch,0.135)
  end;
  SndHandle:=Air.Handle;SndDirection:=CabDir;SndPark:=Parked;
  SndBoard:=BoardOn;SndWindow:=WindowOpen;
  if Length(SndToggles)<>Length(NewCabItems) then SetLength(SndToggles,Length(NewCabItems));
  for i:=0 to Min(High(NewCabItems),High(Toggle3State)) do
    if NewCabItems[i].ItemType in [nciKey,nciToggle,nciAzv] then begin
      n:=Ord(NewCabItems[i].Toggled)+2*Toggle3State[i];
      if not SoundFirst and (n<>SndToggles[i]) and (NewCabItems[i].Name<>'toggle_direction_of_movement') then begin
        if NewCabItems[i].ItemType=nciAzv then DeskSound(cRelay,0.21)
        else DeskSound(cToggle,0.178)
      end;
      SndToggles[i]:=n
    end;
  n:=Round(GetRRSHandlePos*10);
  if not SoundFirst and (n<>SndNotch) and (now-LastDetent>=64) then begin
    DeskSound(cKm,0.235);LastDetent:=now
  end;
  SndNotch:=n;
  // Follow the measured air flow, not just the handle position.
  pipe:=(Air.Pipe-SndLastPipe)/dt;SndLastPipe:=Air.Pipe;
  if SoundFirst then begin SndValve:=0;pipe:=0 end;
  ch:=EnsureRange(pipe/0.55,-1.0,1.0);
  SndValve:=SndValve+(ch-SndValve)*Min(1.0,dt*16);
  if Air.Emergency then
    WorldLoop(0,cEmergency,0.7*side,8.5*side,1.8,0.43*UnitLevel(-SndValve*2),0.88+0.15*UnitLevel(Air.Pipe/5),0.014,0.12)
  else if SndValve<0 then
    WorldLoop(1,cDump,0.8*side,9.3*side,1.9,0.25*Sqrt(-SndValve),0.87+0.09*UnitLevel(Air.Pipe/5),0.024,0.13)
  else
    WorldLoop(2,cFill,0.8*side,9.3*side,1.9,0.206*Sqrt(SndValve),0.94,0.03,0.16);
  if Network.BlockRB and not SndRB and not SoundFirst and ((RBWindow<>0) or Network.VigilancePending) then DeskSound(cSwitch,0.152);
  SndRB:=Network.BlockRB;
  if Network.VigilancePending or Network.OverspeedWarn or Network.EPKLatched then
    Bed(3,cEPK,0.337*SndDeskGain,1,SndDeskPan,0.9,0.012,0.033);
  if CabSand then WorldLoop(4,cSand,0,7.3*side,0.55,0.194,1);
  if (BladeSpeed>0) or (BladePhase>0) then begin
    drag:=Abs(Sin(2*Pi*BladePhase));
    Bed(5,cRubber,(0.046+0.079*drag)*SndDeskGain,0.67+0.27*drag+0.15*Ord(BladeSpeed=2),
      0.28*Cos(2*Pi*BladePhase),0.61,0.026,0.042);
    if not SoundFirst and (((SndBlade<0.5) and (BladePhase>=0.5)) or (BladePhase<SndBlade)) then
      DeskSound(cLatch,0.043)
  end;
  SndBlade:=BladePhase;
  for i:=0 to 1 do begin
    held:=False;
    if LastLeft and (Captured>=0) and (Captured<Length(NewCabItems)) then begin
      if i=0 then held:=Pos('button_whistle_',NewCabItems[Captured].Name)=1
      else held:=Pos('button_typhon_',NewCabItems[Captured].Name)=1
    end;
    if not IsKeyDownEx(VK_CONTROL) and not IsKeyDownEx(VK_MENU) then begin
      if i=0 then held:=held or IsKeyDownEx(VK_SPACE)
      else held:=held or IsKeyDownEx(Ord('B'))
    end;
    held:=held or ((SndShort[i]<>0) and (now-SndShort[i]<128));
    if held then begin
      if i=0 then n:=cWhistle else n:=cHorn;
      if not SndHeld[i] then WorldHit(cWhistleOn-i,0,11*side,2.7,0.46,1.088);
      WorldLoop(6+i,n,0,11.06*side,2.7,0.46,1,0.045,0.09)
    end else if SndHeld[i] then WorldHit(cVent,0,11*side,2.7,0.114,1.38);
    SndHeld[i]:=held
  end;
  SourceAt(1.45*side,9.42*side,2.9,gain,pan,coef);
  Bed(106,cWind,0.23*gain*UnitLevel(WindowSlide/0.46)*UnitLevel(v/84),0.84+0.27*UnitLevel(v/117),pan,coef)
end;

function PAHasPower:Boolean;
begin
  Result:=BoardOn and Breakers[17] and Breakers[18] and
    (Nodes[Network.CabIndex].U110>77) and not ChangingEnds
end;
procedure MixAnnouncements(last:Integer;now:Cardinal);
var j,k:Integer;gain,pan,coef,level,p,best,dist:Single;held,live:Boolean;
    status:string;
begin
  held:=LastLeft and (Captured>=0) and (Captured<Length(NewCabItems)) and
    (NewCabItems[Captured].Name='button_microphone');
  live:=PAHasPower and CabFocused and not PAPanelOpen;
  if held and not live then Captured:=-1;
  status:=PAStatus;
  best:=0;p:=0;
  if PAEnabled and live then begin
    // Three ceiling loudspeaker positions per car. Use the closest source
    // for the direct signal so a six-car formation cannot overload the bus.
    for j:=0 to last do if Nodes[j].Connected and (Nodes[j].U110>77) then begin
      AudioCar(j,last);
      for k:=-1 to 1 do begin
        SourceAt(0,6.1*k,3.31,gain,pan,coef);
        dist:=Sqr(gain)*gain;
        level:=dist*(0.075+0.74*SndInside);
        if (j=Network.CabIndex) and ((SndEyeY-SndY)*CabSign>8) then level:=level*0.46;
        if level>best then begin best:=level;p:=pan*0.64 end
      end
    end
  end;
  PAFrame(held,live,now,best,p);
  if (PAStatus<>'') and (status<>PAStatus) then NotifyCab(PAStatus)
end;
procedure MixRA3;
var j,last:Integer;v,dt:Single;now:Cardinal;
begin
  if AudioPaused then Exit;
  now:=GetTickCount;
  if (LastMix<>0) and (now-LastMix<16) then Exit;
  if not AudioReady then Exit;
  dt:=EnsureRange((now-LastMix)*0.001,0.009,0.25);
  LastMix:=now;
  last:=EnsureRange(BrakeCarCount-1,1,5);
  v:=Abs(ReadSpeedKPH);
  OpenScene;
  AudioListener(last);
  MixAnnouncements(last,now);
  for j:=0 to last do MixRolling(j,last,v,dt);
  for j:=1 to MotorCount(last+1) do MixDiesel(j,MotorCar(j,last),last);
  MixDesk(v,dt,now);
  PublishScene;
  SoundFirst:=False
end;

