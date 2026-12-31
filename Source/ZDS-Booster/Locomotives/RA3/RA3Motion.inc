function MotionDir:string; begin Result:=ExtractFilePath(ParamStr(0))+'ra3\motion018\' end;
type TDoorMotion=record
  l,r,sl,sr,outL,outR,sideL,sideR:Double
end;
var Moving:array[1..23,0..7] of Integer;
    LastPart:array[1..23] of Integer;
    DoorMotion:array[0..64] of TDoorMotion;
    ServiceOpen:array[0..1] of Boolean;
    ServiceAngle:array[0..1] of Double;
    PassageOpen,WindowOpen,DoorsUnsafe:Boolean;
    PassageAngle,WindowSlide,BladePhase,BladeAngle:Double;
    DieselPhase:array[1..4] of Double;
    StoredSlide:array[0..1] of Double;
    StoredService:array[0..1,0..1] of Double;
    StoredOpen:array[0..1,0..1] of Boolean;
    BladeSpeed:Integer;
    GearDetail:Integer;
    FanPhase,FanRPM:array[0..64] of Double;

procedure LoadMotion;
var i,k,n:Integer;path:string;
begin
  for i:=1 to 23 do begin
    n:=0;
    case i of
      1:n:=3;2:n:=4;3,4,20..23:n:=1;7,17:n:=7;11,13,14:n:=2;
      else Continue
    end;
    LastPart[i]:=-1;
    for k:=0 to n do begin
      path:=MotionDir+IntToStr(i)+'_'+IntToStr(k)+'.dmd';
      if not FileExists(path) then Break;
      Moving[i,k]:=LoadModel(path,0,False);
      if Moving[i,k]=0 then Break;
      if k=n then LastPart[i]:=k
    end;
    NewCabLog(Format('RA3 motion group=%d loaded=%d',[i,LastPart[i]+1]))
  end
end;

procedure PivotAt(x,y,z,a,dx,dy,dz:Double);
begin
  glTranslatef(x,y,z);glRotatef(a,dx,dy,dz);glTranslatef(-x,-y,-z)
end;

procedure FlexJoint(side:Integer;anchor:Double;hose:Boolean);
var j,other:Integer;d,offset,stretch,yaw,local:Double;matrix:array[0..15] of Single;
begin
  j:=RenderCar;other:=j+side;
  if (other<0) or (other>TrainLast) or (j>TrainLast) or CarState[Min(j,other)].Broken then Exit;
  d:=side*(CarState[j].Travel-CarState[other].Travel)*0.5;
  yaw:=(RailFit[other].Heading-RailFit[j].Heading)*Pi/360;
  local:=-side;if tailPass then local:=-local;
  offset:=CarState[other].Sway.X-CarState[j].Sway.X;
  if tailPass then offset:=-offset;
  stretch:=IfThen(hose,0.5,0.4);
  FillChar(matrix,SizeOf(matrix),0);
  matrix[0]:=1;matrix[5]:=1+d/stretch;matrix[10]:=1;matrix[15]:=1;
  matrix[4]:=local*offset/(2*stretch);
  matrix[1]:=-yaw;
  matrix[6]:=local*(CarState[other].Heave.X-CarState[j].Heave.X)/(2*stretch);
  if hose then matrix[6]:=matrix[6]+local*(d*0.45-0.007)/stretch;
  glTranslatef(0,anchor,0);glMultMatrixf(@matrix[0]);glTranslatef(0,-anchor,0)
end;

// Both pins on the blade carrier make the same translation. Interpolate
// along the linkage from the two fixed pivots to the two moving pins.
procedure WiperOffset(out dx,dy,dz:Double);
const cy=0.857492926; cz=0.514495755;
var a,c,s,q,d:Double;
begin
  a:=BladeAngle*Pi/180;c:=Cos(a);s:=Sin(a);
  q:=cy*0.501+cz*0.264;
  dx:=0.47*(1-c)+q*s;
  d:=0.47*s+q*(c-1);dy:=-cz*d;dz:=cy*d;
end;

procedure WiperLink(x:Double;carrier:Boolean);
var dx,dy,dz,nx,nz:Double;m:array[0..15] of Single;
begin
  WiperOffset(dx,dy,dz);
  if carrier then begin glTranslatef(dx,dy,dz);Exit end;
  nz:=1/(0.4995+0.45*0.477);nx:=-0.45*nz;
  FillChar(m,SizeOf(m),0);
  m[0]:=1+nx*dx;m[1]:=nx*dy;m[2]:=nx*dz;m[5]:=1;
  m[8]:=nz*dx;m[9]:=nz*dy;m[10]:=1+nz*dz;m[15]:=1;
  glTranslatef(x-0.009,0,2.565);glMultMatrixf(@m[0]);glTranslatef(0.009-x,0,-2.565)
end;

procedure DrawMotion(tag,original:Integer);
var i,b,k,side,j:Integer;dy,amount,shift,x:Double;
begin
  if (tag=0) or (LastPart[tag]<=0) then begin PDraw(original,0,False);Exit end;
  j:=RenderCar;
  for i:=0 to LastPart[tag] do begin
    glPushMatrix;
    case tag of
      1:case i of
        1:FlexJoint(1-2*Ord(tailPass),-10.2134,False);
        2,3:if not InnerHead then begin
          side:=2*i-5;
          if RenderCar=Network.CabIndex then amount:=ServiceAngle[i-2]
          else amount:=StoredService[Ord(tailPass),i-2];
          PivotAt(side*1.49,8.361,0,side*amount,0,0,1)
        end
      end;
      2:if (i>0) and (RenderCar=Network.CabIndex) then begin
        x:=-0.4+0.8317*Ord(i>2);
        WiperLink(x,Odd(i))
      end;
      3:if i=1 then PivotAt(-0.343,-11.18,0,PassageAngle,0,0,1);
      4:if i=1 then FlexJoint(1-2*Ord(tailPass),-11.33,True);
      11,13,14:if i>0 then begin
        side:=3-2*i;
        if tag=13 then PivotAt(-side*0.343,-side*10.78,0,PassageAngle,0,0,1)
        else FlexJoint(side,-side*IfThen(tag=11,11.115,11.035),tag=14)
      end;
      7,17:begin
        k:=Ord(tag=17);
        if i<4 then b:=i mod 2 else b:=(i-4) div 2;
        PivotTruck(k,b);
        b:=b xor Ord(tailPass);
        shift:=CarState[j].Primary[b].X;
        if i<2 then glTranslatef(0,0,shift)
        else if i<4 then begin
          glTranslatef(0,0,0.538);
          glScalef(1,1,1+EnsureRange(shift/0.42,-0.1,0.1));
          glTranslatef(0,0,-0.538)
        end else begin
          amount:=EnsureRange(Nodes[j].TC[b]/0.42,0.0,1.0);
          glTranslatef(0,(2*(i mod 2)-1)*0.008*amount,0)
        end
      end;
      20..23:if i=1 then begin
        b:=(tag mod 2) xor Ord(tailPass);
        with CarState[j] do dy:=Heave.X+(1-2*b)*7.4*Pitch.X-Primary[b].X;
        glTranslatef(0,0,1.05);glScalef(1,1,1+EnsureRange(dy/0.33,-0.12,0.12));
        glTranslatef(0,0,-1.05)
      end
    end;
    PDraw(Moving[tag,i],0,False);
    glPopMatrix
  end
end;


// Separate transparent panes and replacement roof rotors. The original
// window surround and the recessed fan well stay in the static model.
// Capture each car in the same model-view as its body and door leaves.
// The glass pass runs once after all opaque geometry has filled the depth buffer.
type TGlazingPose=record
  modelView:array[0..15] of Single;
  car:Integer;
  middle,reverse,inner:Boolean;
  stroke,travel,service:array[0..1] of Single;
  slide:Single
end;
var Glazing:array[0..64] of TGlazingPose;
    GlazingCount:Integer;

procedure RememberGlazing(isMiddle:Boolean);
var j:Integer;
begin
 if GlazingCount>=Length(Glazing) then Exit;
 with Glazing[GlazingCount] do begin
   glGetFloatv(GL_MODELVIEW_MATRIX,@modelView[0]);
   car:=RenderCar;middle:=isMiddle;reverse:=tailPass;inner:=InnerHead;
   stroke[0]:=LocoLeftDoorXOut;stroke[1]:=LocoRightDoorXOut;
   travel[0]:=LocoLeftDoorSide;travel[1]:=LocoRightDoorSide;
   slide:=0;
   if car=Network.CabIndex then slide:=WindowSlide
   else if not inner then slide:=StoredSlide[Ord(reverse)];
   for j:=0 to 1 do begin
     service[j]:=0;
     if not inner then begin
       if car=Network.CabIndex then service[j]:=ServiceAngle[j]
       else service[j]:=StoredService[Ord(reverse),j]
     end
   end
 end;
 Inc(GlazingCount)
end;

procedure DrawAuxiliary(middle:Boolean);
var prev:GLint;side,i,k:Integer;y,x,light,a:Double;
 procedure Pane(x0,y0,y1,z0,z1:Double);
 begin
   glBegin(GL_QUADS);
   glVertex3f(side*x0,y0,z0);glVertex3f(side*x0,y1,z0);
   glVertex3f(side*x0,y1,z1);glVertex3f(side*x0,y0,z1);
   glEnd
 end;
begin
 RememberGlazing(middle);
 glGetIntegerv(GL_CURRENT_PROGRAM,@prev);
 glPushAttrib(GL_ENABLE_BIT or GL_COLOR_BUFFER_BIT or GL_CURRENT_BIT or GL_DEPTH_BUFFER_BIT);
 glUseProgram(0);
 try
   glDisable(GL_LIGHTING);glDisable(GL_TEXTURE_2D);glDisable(GL_CULL_FACE);
   glDisable(GL_BLEND);glDisable(GL_ALPHA_TEST);
   light:=1;
   if SolarSkyActive then light:=0.15+0.85*CurrentSolarState.Light
   else if (GetCurrentHour>=21) or (GetCurrentHour<5) then light:=0.15;
   for i:=0 to 1 do begin
     if middle then y:=(2*i-1)*10.0665 else y:=IfThen(i=0,-10.4085,5.4195);
     glPushMatrix;
     glTranslatef(0,y,4.899);
     // Mask the stationary blade print inside the existing circular recess.
     glColor3f(0.055*light,0.06*light,0.066*light);
     glBegin(GL_TRIANGLE_FAN);glVertex3f(0,0,-0.016);
     for k:=0 to 40 do begin a:=Pi*k/20;glVertex3f(0.379*Cos(a),0.379*Sin(a),-0.016) end;
     glEnd;
     glRotatef(FanPhase[RenderCar]*(1-2*i),0,0,1);
     for k:=0 to 7 do begin
       glRotatef(45,0,0,1);
       glColor3f(0.14*light,0.15*light,0.16*light);
       glBegin(GL_QUADS);
       glVertex3f(0.045,-0.023,0);glVertex3f(0.343,0.025,-0.009);
       glColor3f(0.255*light,0.26*light,0.275*light);glVertex3f(0.355,0.114,0.005);glVertex3f(0.054,0.023,0.009);
       glEnd
     end;
     glColor3f(0.115*light,0.12*light,0.13*light);
     glBegin(GL_TRIANGLE_FAN);glVertex3f(0,0,0.019);
     for k:=0 to 20 do begin a:=Pi*k/10;glVertex3f(0.088*Cos(a),0.088*Sin(a),0.01) end;
     glEnd;
     glPopMatrix
   end;
   if not middle then begin
     for i:=0 to 1 do begin
       side:=2*i-1;
       y:=9.38;
       if RenderCar=Network.CabIndex then y:=y+WindowSlide
       else if not InnerHead then y:=y+StoredSlide[Ord(tailPass)];
       x:=1.469;
       glColor3f(0.07*light,0.075*light,0.08*light);
       Pane(x,y,y+0.016,2.638,3.418);
       Pane(x,y+0.524,y+0.54,2.638,3.418);
       Pane(x,y,y+0.54,2.638,2.653);
       Pane(x,y,y+0.54,3.404,3.418);
       glEnable(GL_BLEND);glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
       glDepthMask(False);
       glColor4f(0.24*light,0.34*light,0.42*light,0.105);
       Pane(x,y+0.016,y+0.524,2.653,3.404);
       glDepthMask(True);glDisable(GL_BLEND)
     end
   end
 finally glPopAttrib;glUseProgram(prev) end
end;
