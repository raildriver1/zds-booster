var glassProgram,glassImage,clearProgram:GLuint;
    glassW,glassH:Integer;
    water,filmTime:Single;
    glassFailed:Boolean;
    FogPane,IcePane,GlassDust,GlassTemp:array[0..1] of Single;
    LastIceReport,LastSeatReport:Cardinal;
    PaneReady:array[0..1] of Boolean;

procedure WetSurface;
var dt,amount,ambient,dew,heatFlow,v:Double;idx:Integer;
begin
 dt:=Max(0.0,Min(0.1,WeatherSeconds-filmTime));
 if dt<=0 then Exit;
 filmTime:=WeatherSeconds;
 ambient:=WeatherValue(wcTemp);
 v:=Min(1.0,Abs(ReadSpeedKPH)/100);
 amount:=Min(1.0,RainAmount*(0.78+v*0.9+0.22*Downpour)+0.18*SnowAmount);
 if (WasherUntil<>0) and (Integer(WasherUntil-GetTickCount)>0) then begin
   RainClock:=RainClock+dt*Max(0.0,1-RainAmount-0.18*SnowAmount);amount:=1
 end;
 DirtBody:=EnsureRange(DirtBody+dt*(v*(0.00007+RainAmount*0.00012)-0.00004*RainAmount),0.0,1.0);
 for idx:=0 to 1 do begin
   if not PaneReady[idx] then begin GlassTemp[idx]:=ambient;PaneReady[idx]:=True end;
   heatFlow:=0;
   if idx=Ord(Network.CabIndex<>0) then begin
     if BoardOn and GlassHeat and (Nodes[Network.CabIndex].U110>77) then heatFlow:=32;
     if BoardOn and (Heat or Climate) and Nodes[Network.CabIndex].PhaseOK then heatFlow:=heatFlow+IfThen(Heat and not Climate and (HeatLevel=1),4.0,8.0);
     if (WasherUntil<>0) and (Integer(WasherUntil-GetTickCount)>0) then GlassDust[idx]:=Max(0.0,GlassDust[idx]-dt*0.45)
   end;
   GlassTemp[idx]:=GlassTemp[idx]+dt*(ambient+heatFlow+0.15*(TempCab-ambient)-GlassTemp[idx])*(0.045+0.035*v);
   dew:=TempCab-12+8*RainAmount+4*SnowAmount-6*Ord(Vent and BoardOn);
   FogPane[idx]:=EnsureRange(FogPane[idx]+dt*EnsureRange((dew-GlassTemp[idx])*0.0015-0.017*Ord((heatFlow>=32) and (GlassTemp[idx]>dew)),-0.05,0.009),0.0,0.76);
   IcePane[idx]:=EnsureRange(IcePane[idx]+dt*(0.012*EnsureRange(-GlassTemp[idx]/4,0.0,1.0)*Max(Max(RainAmount,SnowAmount),0.66*FogPane[idx])-0.007*Max(0.0,GlassTemp[idx])),0.0,0.88);
   GlassDust[idx]:=EnsureRange(GlassDust[idx]+dt*v*(0.00016+0.00018*RainAmount),0.0,0.8)
 end;
 if (AirTraceInterval=100) and (GetTickCount-LastIceReport>2000) then begin
   LastIceReport:=GetTickCount;idx:=Ord(Network.CabIndex<>0);
   NewCabLog(Format('pane %d air=%.1f glass=%.1f ice=%.3f fog=%.3f heat=%d snow=%.2f key=%d cab=%d yaw=%.3f',[LastIceReport,ambient,GlassTemp[idx],IcePane[idx],FogPane[idx],Ord(GlassHeat),SnowAmount,Ord(EmergencyKey),Network.CabIndex,TailHeading]))
 end;
 if amount>0.001 then water:=water+(Sqrt(amount)-water)*Min(1.0,dt*(0.42+amount))
 else water:=Max(0.0,water-dt*(0.026+0.05*AnalogSignal[64]*Ord(BoardOn)));
 // Only liquid water runs down the active glass. Heating may thaw it.
 water:=Min(water,LiquidFraction(GlassTemp[Ord(Network.CabIndex<>0)]));
end;

procedure CabWater;
var dx,dy,dz:Double;feed:Single;
begin
 WiperOffset(dx,dy,dz);
 // Endpoints measured on the glass-facing edge of motion018/2_1 and 2_3.
 // Front() projects body Z into metres along the slanted windscreen.
 BindParallelWipers(3,Ord(Network.CabIndex<>0),-0.8148+dx,(2.7473+dz-2.55)*1.166,
   -0.9820+dx,(3.3579+dz-2.55)*1.166,0.831815,water>=0.005);
 feed:=RainAmount+0.18*SnowAmount;
 if (WasherUntil<>0) and (Integer(WasherUntil-GetTickCount)>0) then feed:=1;
 BindRunoff(2,water,feed)
end;

// Coordinates are in the individual vehicle's body frame (metres).
// The left motor-car wall has a blank bay in place of the fifth window.
procedure DrawConsistGlass(programID:GLuint);
const
 MotorY:array[0..7] of Single=(-10.415,-8.710,-7.005,-5.300,-3.595,2.703,4.403,6.103);
 TrailerY:array[0..9] of Single=(-7.8105,-6.1055,-4.4005,-2.6955,-0.9905,0.9905,2.6955,4.4005,6.1055,7.8105);
 // Quarter of a rounded rubber seal. Avoid per-frame trigonometry.
 Arc:array[0..6] of Single=(1,0.965926,0.866025,0.707107,0.5,0.258819,0);
var n,j,s:Integer;seed,dir:Single;
 procedure Pane(x,y,z,halfWidth,halfHeight,radius:Single);
 var p,u,v,k:Integer;dy,dz,bx,bz:Single;
 begin
   // A narrow overlap under the rubber lip prevents cracks at grazing angles.
   bx:=halfWidth-radius;bz:=halfHeight-radius;
   glNormal3f(s,0,0);
   glBegin(GL_TRIANGLE_FAN);
   for p:=0 to 3 do begin
     if p in [0,3] then u:=1 else u:=-1;
     if p<2 then v:=1 else v:=-1;
     for k:=0 to 6 do begin
       if Odd(p) then begin dy:=Arc[6-k];dz:=Arc[k] end
       else begin dy:=Arc[k];dz:=Arc[6-k] end;
       dy:=u*(bx+radius*dy);dz:=v*(bz+radius*dz);
       glTexCoord2f(seed+dir*(y+dy),dz+halfHeight);
       glVertex3f(s*x,y+dy,z+dz)
     end
   end;
   glEnd
 end;
 procedure Pair(center:Single);
 var leaf:Integer;
 begin
   for leaf:=-1 to 1 do if leaf<>0 then
    Pane(1.540+Glazing[n].stroke[j],center+leaf*(0.3385+Glazing[n].travel[j]),2.8535,0.203,0.444,0.124)
 end;
 procedure RearCab;
 var x:Single;l:Integer;
 begin
   // Inactive windscreens have no sweep from the active cab's blades.
   glNormal3f(0,0.8575,0.5145);
   glBegin(GL_QUADS);
   glTexCoord2f(-1.04,0);glVertex3f(-1.04,11.309,2.60);
   glTexCoord2f(1.04,0);glVertex3f(1.04,11.309,2.60);
   glTexCoord2f(1.16,1.26);glVertex3f(1.16,10.661,3.68);
   glTexCoord2f(-1.16,1.26);glVertex3f(-1.16,10.661,3.68);
   glEnd;
   for l:=0 to 1 do begin
     s:=2*l-1;
     x:=Glazing[n].slide;
     Pane(1.472,9.65+x,3.03,0.27,0.39,0);
     glNormal3f(s,0.12,0);
     glBegin(GL_QUADS);
     glTexCoord2f(0,0);glVertex3f(s*1.481,9.91,2.598);
     glTexCoord2f(0.99,0);glVertex3f(s*1.392,10.90,2.598);
     glTexCoord2f(0.47,0.866);glVertex3f(s*1.478,10.38,3.464);
     glTexCoord2f(0,0.866);glVertex3f(s*1.481,9.91,3.464);
     glEnd
   end
 end;
 procedure Side;
 var i:Integer;
 begin
   if Glazing[n].middle then begin
     for i:=0 to High(TrailerY) do Pane(1.520,TrailerY[i],2.8535,0.646,0.444,0.124);
     Pair(-10.044);Pair(10.044)
   end else begin
     for i:=0 to High(MotorY) do
       if (s>0) or (i<>4) then Pane(1.520,MotorY[i],2.8535,0.646,0.444,0.124);
     Pair(-0.778);
     glPushMatrix;
     // Same service-door hinge as motion group 1, with the body offset.
     PivotAt(s*1.49,8.361-1.19806,0,s*Glazing[n].service[j],0,0,1);
     Pane(1.520,7.4725,3.0365,0.205,0.446,0.126);
     glPopMatrix
   end
 end;
begin
 if programID<>0 then begin
   PU(programID,'side',2);
   glUniform4f(glGetUniformLocation(programID,'surfaceState'),0,0,0,0);
   glUniform4f(glGetUniformLocation(programID,'climate'),WeatherSeconds,water,0,ReadSpeedKPH/3.6);
   // All panes sample the same opaque background. Depth selects the near pane.
   glDepthMask(True)
 end;
 for n:=0 to GlazingCount-1 do begin
   glLoadMatrixf(@Glazing[n].modelView[0]);
   dir:=1;if Glazing[n].reverse then dir:=-1;
   for j:=0 to 1 do begin
     s:=2*j-1;seed:=Glazing[n].car*1.781+j*0.733;
     Side
   end;
   if not Glazing[n].middle and (Glazing[n].car<>Network.CabIndex) then RearCab
 end
end;

// Only the active cab can use single-layer glass. All four corners of
// the view must point forward. Keep the sliding panes out of the cone
// and the rear glazing behind the observer. Otherwise use refraction.
function DirectCabGlass(const v:TViewMatrix):Boolean;
var p:TViewMatrix;x,y,z,forward,across:Single;idx:Integer;
begin
 Result:=False;
 idx:=Ord(Network.CabIndex<>0);
 if (clearProgram=0) or (water>=0.005) or (IcePane[idx]>0) or (FogPane[idx]>0) or
    (GlazingCount<>1) or (Glazing[0].car<>Network.CabIndex) or
    (Glazing[0].middle) or not MainSceneTarget then Exit;
 x:=-(v[0]*v[12]+v[1]*v[13]+v[2]*v[14]);
 y:=-(v[4]*v[12]+v[5]*v[13]+v[6]*v[14]);
 z:=-(v[8]*v[12]+v[9]*v[13]+v[10]*v[14]);
 if (Abs(x)>1.22) or (y<9.30) or (y>10.60) or (z<2.0) or (z>3.8) then Exit;
 if glIsEnabled(GL_FRAMEBUFFER_SRGB) then Exit;
 glGetFloatv(GL_PROJECTION_MATRIX,@p[0]);
 if (p[11]<>-1) or (p[15]<>0) or (p[8]<>0) or (p[9]<>0) or
    (p[1]<>0) or (p[4]<>0) or (p[0]<=0) or (p[5]<=0) then Exit;
 forward:=-v[6]-Abs(v[4]/p[0])-Abs(v[5]/p[5]);
 if forward<=0.01 then Exit;
 across:=Abs(v[2])+Abs(v[0]/p[0])+Abs(v[1]/p[5]);
 Result:=(9.93+WindowSlide-y)*across<(1.46-Abs(x))*forward
end;

procedure CabGlass;
var i:Integer;v:TViewMatrix;direct:Boolean;programID:GLuint;
 procedure Front(x,z:Single);
 begin
   glTexCoord2f(x,(z-2.55)*1.166);glVertex3f(x,11.33-0.60*(z-2.565),z)
 end;
 procedure SidePane(s,x,y1,y2,z1,z2:Single);
 begin
   glNormal3f(s,0,0);
   glBegin(GL_QUADS);
   glTexCoord2f(0,0);glVertex3f(s*x,y1,z1);
   glTexCoord2f(y2-y1,0);glVertex3f(s*x,y2,z1);
   glTexCoord2f(y2-y1,z2-z1);glVertex3f(s*x,y2,z2);
   glTexCoord2f(0,z2-z1);glVertex3f(s*x,y1,z2);
   glEnd
 end;
begin
 if not renderPBR or glassFailed or (sceneW<1) then begin
   glPushAttrib(GL_ENABLE_BIT or GL_CURRENT_BIT or GL_DEPTH_BUFFER_BIT or GL_COLOR_BUFFER_BIT or GL_TEXTURE_BIT);
   glPushMatrix;
   try
     glDisable(GL_TEXTURE_2D);glDisable(GL_LIGHTING);glDisable(GL_CULL_FACE);glDisable(GL_ALPHA_TEST);
     glEnable(GL_DEPTH_TEST);glDepthMask(False);glEnable(GL_BLEND);
     glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
     glColor4f(0.13,0.22,0.30,0.20+0.10*RainAmount);DrawConsistGlass(0)
   finally glPopMatrix;glPopAttrib end;
   Exit
 end;
 if glassProgram=0 then try
   glassProgram:=PProgram('glass');PLog('glass ready');
   if Assigned(glBlendFuncSeparate) then try
     clearProgram:=PProgram('glass',True);PLog('direct glass ready')
   except on err:Exception do PLog('standard glass: '+err.Message) end
 except on err:Exception do begin glassFailed:=True;PLog('glass '+err.Message);Exit end end;
 glPushAttrib(GL_ENABLE_BIT or GL_CURRENT_BIT or GL_DEPTH_BUFFER_BIT or GL_COLOR_BUFFER_BIT);
 glPushMatrix;
 try
   CabPose;glGetFloatv(GL_MODELVIEW_MATRIX,@v[0]);
   glDisable(GL_ALPHA_TEST);glDisable(GL_BLEND);glDisable(GL_CULL_FACE);glEnable(GL_DEPTH_TEST);glDepthMask(False);
   if (AirTraceInterval=100) and (GetTickCount-LastSeatReport>2000) then begin
     LastSeatReport:=GetTickCount;
     NewCabLog(Format('seat %.3f %.3f %.3f facing=%.3f',[
       -v[0]*v[12]-v[1]*v[13]-v[2]*v[14],
       -v[4]*v[12]-v[5]*v[13]-v[6]*v[14],
       -v[8]*v[12]-v[9]*v[13]-v[10]*v[14],ArcTan2(-v[2],-v[6])*180/Pi]));
   end;
   WetSurface;
   direct:=DirectCabGlass(v);
   if direct then begin
     programID:=clearProgram;
     glEnable(GL_BLEND);glBlendEquation(GL_FUNC_ADD);
     glBlendFuncSeparate(GL_ONE,GL_SRC1_COLOR,GL_ONE,GL_ZERO)
   end else begin
     programID:=glassProgram;
     if (glassW<>sceneW) or (glassH<>sceneH) then begin
       glassW:=sceneW;glassH:=sceneH;PAlloc(glassImage,glassW,glassH);
       glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR)
     end;
     PBind(4,glassImage);glCopyTexSubImage2D(GL_TEXTURE_2D,0,0,0,0,0,sceneW,sceneH);
   end;
    CabWater;
   glActiveTexture(GL_TEXTURE6);glBindTexture(GL_TEXTURE_CUBE_MAP,cubeMap);
   glActiveTexture(GL_TEXTURE7);glBindTexture(GL_TEXTURE_CUBE_MAP,worldCube);
   glUseProgram(programID);
    PU(programID,'runoffMap',2);
    glUniform3f(glGetUniformLocation(programID,'rainState'),RainClock,Downpour,StormClock);
   PU(programID,'background',4);PU(programID,'film',3);
   PU(programID,'insideEnv',6);PU(programID,'outsideEnv',7);
   glUniformMatrix4fv(glGetUniformLocation(programID,'view'),1,False,@v[0]);
   glUniform4f(glGetUniformLocation(programID,'climate'),WeatherSeconds,water,0.5*Ord(Network.CabIndex<>0),ReadSpeedKPH/3.6);
   i:=Ord(Network.CabIndex<>0);
   glUniform4f(glGetUniformLocation(programID,'surfaceState'),FogPane[i],IcePane[i],GlassDust[i],GlassTemp[i]);
   glUniform2f(glGetUniformLocation(programID,'light'),skyLevel,lighting[1]);
   glDepthMask(True);PU(programID,'side',0);glNormal3f(0,0.8575,0.5145);
   glBegin(GL_QUADS);
   Front(-1.04,2.60);Front(1.04,2.60);Front(1.16,3.68);Front(-1.16,3.68);
   glEnd;
   PU(programID,'side',1);
   for i:=-1 to 1 do if i<>0 then begin
     SidePane(i,1.472,9.38+WindowSlide,9.92+WindowSlide,2.64,3.42);
     // The fixed pane narrows at the top and turns in towards the A-pillar.
     glNormal3f(i,0.12,0);
     glBegin(GL_QUADS);
     glTexCoord2f(0,0);glVertex3f(i*1.481,9.91,2.598);
     glTexCoord2f(0.99,0);glVertex3f(i*1.392,10.90,2.598);
     glTexCoord2f(0.47,0.866);glVertex3f(i*1.478,10.38,3.464);
     glTexCoord2f(0,0.866);glVertex3f(i*1.481,9.91,3.464);
     glEnd
   end;
   if not direct then DrawConsistGlass(programID)
 finally glPopMatrix;glPopAttrib;glUseProgram(oldProg);glActiveTexture(GL_TEXTURE0) end
end;

