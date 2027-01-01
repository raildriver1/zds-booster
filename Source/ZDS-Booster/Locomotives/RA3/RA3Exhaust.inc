// RA3 model 018. The exposed rim in motion018/2_0.dmd is centred at
// (-1.119, 0.633, 4.309) in the head's own frame. Keep the actual body
// transform: the second head faces the opposite direction on a curve.
// Plume density, coupling to the slipstream and condensation are estimates.
const PuffLimit=72;
type TExhaustPuff=record
  BirthM:Double;
  Age,Life,Power,Shade,Phase,Rise,Spread:Single;
end;
var
  Exhaust:array[1..4] of record
    M:TViewMatrix;
    Present:Boolean;
    Carry:Single;
    Next:Integer;
    Part:array[0..PuffLimit-1] of TExhaustPuff
  end;
  ExhaustStamp:Single;
  ExhaustMap:GLuint;
  ExhaustDrawn:Integer;

procedure ExhaustSocket;
var id:Integer;
begin
  id:=MotorIndex(RenderCar,RA3Cars);
  if id=0 then Exit;
  glGetFloatv(GL_MODELVIEW_MATRIX,@Exhaust[id].M[0]);
  Exhaust[id].Present:=True
end;

procedure MakeExhaustMap;
var mask:array[0..63,0..63] of Byte;i,j:Integer;x,y,s,fall:Double;
begin
  if ExhaustMap<>0 then Exit;
  for i:=0 to 63 do for j:=0 to 63 do begin
    x:=(i-31.5)/31.5;y:=(j-31.5)/31.5;
    s:=0.8+0.12*Sin(9*x+2*Cos(6*y))*Cos(7*y-3*x)+
       0.10*Sin(18*x+7*y+Sin(12*y))*Cos(11*y)+0.04*Cos(29*x-23*y);
    fall:=Max(0.0,1.0-x*x-y*y);
    mask[i,j]:=Round(255*Min(1.0,s*fall*fall*fall))
  end;
  glGenTextures(1,@ExhaustMap);glBindTexture(GL_TEXTURE_2D,ExhaustMap);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
  glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
  glTexImage2D(GL_TEXTURE_2D,0,GL_ALPHA,64,64,0,GL_ALPHA,GL_UNSIGNED_BYTE,@mask[0,0])
end;

procedure AdvanceExhaust(id,car:Integer;dt:Single);
var n:Integer;load,lag,cold,steam,burst,flow,freq,amount,age,spin:Single;
begin
  if dt<=0 then Exit;
  for n:=0 to PuffLimit-1 do with Exhaust[id].Part[n] do
    if Age<Life then Age:=Age+dt;
  if (Packs[id].DieselState<>dsRunning) or (Packs[id].FlowLph<=0) then begin
    Exhaust[id].Carry:=0;Exit
  end;
  with Packs[id] do begin
    load:=EnsureRange((ShaftKW-0.3*omega_eng)/360,0.0,1.0);
    spin:=EnsureRange((PackRPM(id)-800)/1700,0.0,1.0);
    lag:=EnsureRange(TurboDemand-Boost,0.0,1.0);
    cold:=EnsureRange((65-WaterC)/62,0.0,1.0);
    steam:=EnsureRange((8-AmbientC)/26,0.0,1.0);
    if SnowAmount>0.1 then steam:=Max(steam,0.42);
    burst:=Exp(-RunSeconds/0.85);
    flow:=EnsureRange(FlowLph/94,0.0,1.0)
  end;
  amount:=0.008+0.013*cold+0.058*steam+0.047*flow+
          0.19*lag+burst*(0.25+0.14*cold);
  freq:=24+10*spin+Min(12.0,Abs(CarState[car].V)*0.65);
  with Exhaust[id] do begin
    Carry:=Carry+dt*freq;
    while Carry>=1 do begin
      Carry:=Carry-1;age:=Carry/freq;
      Part[Next].Age:=age;
      Part[Next].BirthM:=CarState[car].Travel-CarState[car].V*age;
      Part[Next].Phase:=Next*2.39996+id*3.1;
      Part[Next].Life:=1.22+0.29*steam-0.17*spin;
      Part[Next].Shade:=EnsureRange(0.47+steam*0.34+0.15*cold-0.24*lag-0.13*load,0.17,0.91);
      Part[Next].Power:=amount*(1+0.18*Sin(Part[Next].Phase))*24/freq;
      Part[Next].Rise:=1.63+spin*1.3+load*0.9+burst*1.07;
      Part[Next].Spread:=0.55+0.12*Cos(Part[Next].Phase)+0.17*load;
      Next:=(Next+1) mod PuffLimit
    end
  end
end;

procedure DrawExhaust;
var id,car,i,j,old,unitNo,mode:Integer;
    dt,sign,drift,lifeT,distance,lum,radius,c,s,lx,ly,lz,x,y,z,opacity,spin:Single;
    mat:TViewMatrix;started:Boolean;
begin
  dt:=EnsureRange(WeatherSeconds-ExhaustStamp,0.0,0.12);
  ExhaustStamp:=WeatherSeconds;ExhaustDrawn:=0;started:=False;
  try
    for id:=1 to MotorCount(RA3Cars+1) do begin
      if not Exhaust[id].Present then Continue;
      Exhaust[id].Present:=False;
      car:=MotorCar(id,RA3Cars);
      if (car<0) or (car>TrainLast) then Continue;
      AdvanceExhaust(id,car,dt);
      mat:=Exhaust[id].M;
      if (mat[14]>70) or (mat[14]<-202) then Continue;
      sign:=1;if id in [2,3] then sign:=-1;
      for i:=0 to PuffLimit-1 do begin
        j:=(i+Exhaust[id].Next) mod PuffLimit;
        with Exhaust[id].Part[j] do begin
          if Age>=Life then Continue;
          lifeT:=Age/Life;
          distance:=sign*(CarState[car].Travel-BirthM);
          drift:=distance*(0.90-0.75*Exp(-Age*3));
          lx:=-1.119+Age*(0.21*Sin(0.91*WeatherSeconds+id)+0.15*Sin(Phase+Age*2));
          ly:=0.633-drift+0.11*Age*Cos(Phase);
          lz:=4.317+Rise*Age/(1+0.89*Age)+0.12*Age*Sin(Phase*3);
          x:=mat[0]*lx+mat[4]*ly+mat[8]*lz+mat[12];
          y:=mat[1]*lx+mat[5]*ly+mat[9]*lz+mat[13];
          z:=mat[2]*lx+mat[6]*ly+mat[10]*lz+mat[14];
          if (z> -0.22) or (Abs(x)>-3*z+2) or (Abs(y)>-2*z+2) then Continue;
          radius:=0.103+Age*Spread+Min(0.34,Abs(drift)*0.056);
          opacity:=Power*Sqr(1-lifeT)*Min(1.0,-z/1.35)*Min(1.0,(195+z)/95);
          if opacity<0.0015 then Continue;
          if not started then begin
            glGetIntegerv(GL_CURRENT_PROGRAM,@old);glGetIntegerv(GL_ACTIVE_TEXTURE,@unitNo);
            glGetIntegerv(GL_MATRIX_MODE,@mode);
            glPushAttrib(GL_ALL_ATTRIB_BITS);glMatrixMode(GL_MODELVIEW);glPushMatrix;glLoadIdentity;
            started:=True;
            glUseProgram(0);glActiveTexture(GL_TEXTURE0);
            glEnable(GL_TEXTURE_2D);glTexEnvi(GL_TEXTURE_ENV,GL_TEXTURE_ENV_MODE,GL_MODULATE);
            MakeExhaustMap;glBindTexture(GL_TEXTURE_2D,ExhaustMap);
            glEnable(GL_DEPTH_TEST);glDepthMask(False);glDisable(GL_CULL_FACE);
            glDisable(GL_LIGHTING);glDisable(GL_ALPHA_TEST);
            glEnable(GL_BLEND);glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
            glBegin(GL_QUADS)
          end;
          lum:=Shade*(0.23+0.77*skyLevel);
          spin:=Phase+Age*0.78;
          c:=radius*Cos(spin);s:=radius*Sin(spin);
          glColor4f(lum*0.965,lum*0.987,lum,opacity);
          glTexCoord2f(0,0);glVertex3f(x-c+s,y-s-c,z);
          glTexCoord2f(1,0);glVertex3f(x+c+s,y+s-c,z);
          glTexCoord2f(1,1);glVertex3f(x+c-s,y+s+c,z);
          glTexCoord2f(0,1);glVertex3f(x-c-s,y-s+c,z);
          Inc(ExhaustDrawn)
        end
      end
    end
  finally
    if started then begin
      glEnd;glPopMatrix;glMatrixMode(mode);glPopAttrib;
      glActiveTexture(unitNo);glUseProgram(old)
    end
  end
end;
