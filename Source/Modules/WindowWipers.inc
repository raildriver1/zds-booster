// Native ZDS wipers are drawn separately from the cab glass. Match them
// in vehicle coordinates within one frame, never by their screen position.
const
  WipeWidth=256; WipeHeight=160; // 64 texels/metre, two cab ends stacked
  WipeScale=64; WipeBaseZ=2.25;
type
  TWipeMatrix=array[0..15] of Single;
  TBladePose=record
    pivot,heel,tip:TGLVertex;
  end;
  TBladeTrack=record
    pose:TBladePose;
    seen:Cardinal;
  end;
  TWipeMap=record
    owner:TGLMultyMesh;
    tex:GLuint;
    lastUsed:Cardinal;
    dirty:Boolean;
    lo,hi:Integer;
    tracks:array[0..7] of TBladeTrack;
    stamp:array[0..WipeHeight*2-1,0..WipeWidth-1] of Single;
  end;
  PWipeMap=^TWipeMap;
  TPanePose=record
    mesh:TGLMultyMesh;
    matrix:TWipeMatrix;
    lowY,highY:Single;
    processed:Integer;
  end;
var
  panes:array[0..7] of TPanePose;
  blades:array[0..15] of TBladePose;
  wipeMaps:array[0..3] of TWipeMap;
  paneCount,bladeCount:Integer;
  wipeFrame:Cardinal;

procedure WeatherBlade(Mesh:TGLMultyMesh);
var m:TWipeMatrix;vp:array[0..3] of GLint;df:GLint;
  function AtBlade(x,y:Single):TGLVertex;
  begin
    Result.x:=m[12]+m[0]*x+m[4]*y;
    Result.y:=m[13]+m[1]*x+m[5]*y;
    Result.z:=m[14]+m[2]*x+m[6]*y
  end;
begin
  if (glassWater<0.006) or not frameOpen or bump_active or (bladeCount>=Length(blades)) then Exit;
  glGetIntegerv(GL_DRAW_FRAMEBUFFER_BINDING,@df);
  if df<>frameTarget then Exit;
  glGetIntegerv(GL_VIEWPORT,@vp[0]);
  if not CompareMem(@vp[0],@frameViewport[0],SizeOf(vp)) then Exit;
  glGetFloatv(GL_MODELVIEW_MATRIX,@m[0]);
  with blades[bladeCount] do begin
    pivot:=AtBlade(0,0);
    // Rubber strip limits in dvornik.dmd, excluding the metal arm.
    if TGLMesh(Mesh.Meshes[Mesh.CurrentFrame]).VertexCount=26 then begin
      heel:=AtBlade(0.359,0.012);tip:=AtBlade(0.984,0.019)
    end else begin
      heel:=AtBlade(0.4,0);tip:=AtBlade(1,0)
    end
  end;
  Inc(bladeCount)
end;

// TEM18DM-325 ships with three tall windows, but ZDS 55.008 does not
// issue dvornik draws for this cab. Drive both arm and rubber from one pose.
var shuntRun:Boolean;shuntCycle:Double;shuntSeen:Boolean;

procedure WeatherWiperKey(pressed:Boolean);
begin
  if shuntSeen then shuntRun:=pressed
end;

procedure AdvanceShunterWiper;
begin
  if not shuntRun and (shuntCycle=0) then Exit;
  shuntCycle:=shuntCycle+dt*0.67;
  if shuntCycle>=1 then begin
    if shuntRun then shuntCycle:=Frac(shuntCycle) else shuntCycle:=0
  end
end;

procedure DrawShunterWipers(const m:TWipeMatrix);
var pr,active:GLint;
  function Eye(x,y,z:Single):TGLVertex;
  begin
    Result.x:=m[12]+m[0]*x+m[4]*y+m[8]*z;
    Result.y:=m[13]+m[1]*x+m[5]*y+m[9]*z;
    Result.z:=m[14]+m[2]*x+m[6]*y+m[10]*z
  end;
  procedure Arm(cx,y,top,span:Single);
  var x,z,d:Single;
    procedure Bar(x0,z0,x1,z1,width:Single);
    begin
      glVertex3f(x0-width,y,z0);glVertex3f(x0+width,y,z0);
      glVertex3f(x1+width,y,z1);glVertex3f(x1-width,y,z1)
    end;
  begin
    if bladeCount>=Length(blades) then Exit;
    d:=span*Cos(2*Pi*shuntCycle);x:=cx+d;
    z:=top-Sqrt(Sqr(0.405)-Sqr(d));
    with blades[bladeCount] do begin
      pivot:=Eye(cx,y,top);
      heel:=Eye(x,y,z+0.27);
      tip:=Eye(x,y,z-0.27)
    end;
    Inc(bladeCount);
    glColor3f(0.058,0.061,0.066);
    Bar(cx-0.009,top,x-0.009,z,0.004);Bar(cx+0.009,top,x+0.009,z,0.004);
    glColor3f(0.022,0.024,0.026);
    Bar(x,z+0.27,x,z-0.27,0.007);
    Bar(x,z+0.065,x,z-0.065,0.013);
    Bar(cx,top+0.019,cx,top-0.019,0.022)
  end;
begin
  // A stopped blade stays parked against the edge of its window.
  glGetIntegerv(GL_CURRENT_PROGRAM,@pr);glGetIntegerv(GL_ACTIVE_TEXTURE,@active);
  glPushAttrib(GL_ENABLE_BIT or GL_TEXTURE_BIT or GL_CURRENT_BIT or GL_DEPTH_BUFFER_BIT);
  try
    glUseProgram(0);glActiveTexture(GL_TEXTURE0);glDisable(GL_TEXTURE_2D);
    glDisable(GL_CULL_FACE);glDisable(GL_LIGHTING);glDisable(GL_ALPHA_TEST);
    glDisable(GL_BLEND);glEnable(GL_DEPTH_TEST);glDepthMask(True);
    glBegin(GL_QUADS);
    Arm(1.195,-4.088,4.123,0.183);
    Arm(1.194,-6.115,4.045,0.146);
    Arm(-1.195,-6.124,4.092,-0.18);
    glEnd
  finally
    glUseProgram(pr);glPopAttrib;glActiveTexture(active)
  end
end;

// The model-view columns are orthogonal (rotation, reflection and scale).
function ToPane(const p:TGLVertex;const m:TWipeMatrix):TGLVertex;
var x,y,z:Single;
  function Project(i:Integer):Single;
  begin
    Result:=(x*m[i]+y*m[i+1]+z*m[i+2])/
      Max(1E-8,Sqr(m[i])+Sqr(m[i+1])+Sqr(m[i+2]))
  end;
begin
  x:=p.x-m[12];y:=p.y-m[13];z:=p.z-m[14];
  Result.x:=Project(0);Result.y:=Project(4);Result.z:=Project(8)
end;

function WipeMapFor(mesh:TGLMultyMesh;createMap:Boolean):PWipeMap;
var i,k:Integer;
begin
  k:=0;
  for i:=0 to High(wipeMaps) do begin
    Result:=@wipeMaps[i];
    if Result^.owner=mesh then begin Result^.lastUsed:=wipeFrame;Exit end;
    if wipeMaps[i].lastUsed<wipeMaps[k].lastUsed then k:=i
  end;
  Result:=nil;
  if not createMap then Exit;
  Result:=@wipeMaps[k];
  with Result^ do begin
    owner:=mesh;lastUsed:=wipeFrame;
    FillChar(tracks,SizeOf(tracks),0);FillChar(stamp,SizeOf(stamp),0);
    dirty:=True;lo:=0;hi:=High(stamp)
  end
end;

// Interpolate between consecutive poses so low FPS does not leave holes.
procedure Sweep(var mask:TWipeMap;const a,b:TBladePose;row:Integer);
var i,j,u,v,r,steps,samples:Integer;f,x,z,dx,dz:Single;
begin
  steps:=Max(1,Ceil(Hypot(b.tip.x-a.tip.x,b.tip.z-a.tip.z)*WipeScale*1.5));
  samples:=Max(1,Ceil(Hypot(b.tip.x-b.heel.x,b.tip.z-b.heel.z)*WipeScale*1.5));
  for i:=0 to steps do begin
    f:=i/steps;
    x:=a.heel.x+(b.heel.x-a.heel.x)*f;
    z:=a.heel.z+(b.heel.z-a.heel.z)*f;
    dx:=(a.tip.x+(b.tip.x-a.tip.x)*f-x)/samples;
    dz:=(a.tip.z+(b.tip.z-a.tip.z)*f-z)/samples;
    for j:=0 to samples do begin
      u:=Floor((x+j*dx)*WipeScale)+WipeWidth div 2;
      v:=Floor((z+j*dz-WipeBaseZ)*WipeScale);
      if (u<=0) or (u>=WipeWidth-1) or (v<=0) or (v>=WipeHeight-1) then Continue;
      Inc(v,row);
      if not mask.dirty then begin mask.lo:=v;mask.hi:=v;mask.dirty:=True end;
      mask.lo:=Min(mask.lo,v-1);mask.hi:=Max(mask.hi,v+1);
      for r:=v-1 to v+1 do begin
        mask.stamp[r,u-1]:=WeatherSeconds+1;
        mask.stamp[r,u]:=WeatherSeconds+1;
        mask.stamp[r,u+1]:=WeatherSeconds+1
      end
    end
  end
end;

procedure MatchBlades(var pane:TPanePose);
var p:TBladePose;mask:PWipeMap;i,k,row:Integer;movement:Single;
begin
  while pane.processed<bladeCount do begin
    i:=pane.processed;Inc(pane.processed);
    p.pivot:=ToPane(blades[i].pivot,pane.matrix);
    if (Abs(p.pivot.x)>1.9) or (p.pivot.z<2.1) or (p.pivot.z>4.9) then Continue;
    p.tip:=ToPane(blades[i].tip,pane.matrix);
    if (Abs(p.tip.x)>2.1) or (p.tip.z<2.1) or (p.tip.z>4.9) then Continue;
    row:=0;
    if Abs(p.tip.y-pane.highY)<Abs(p.tip.y-pane.lowY) then row:=WipeHeight;
    if Min(Abs(p.tip.y-pane.highY),Abs(p.tip.y-pane.lowY))>1.1 then Continue;
    p.heel:=ToPane(blades[i].heel,pane.matrix);
    if (Abs(p.heel.x)>2.1) or (p.heel.z<2.1) or (p.heel.z>4.9) then Continue;
    mask:=WipeMapFor(pane.mesh,True);
    k:=0;
    for i:=0 to High(mask^.tracks) do with mask^.tracks[i] do begin
      if (seen<>0) and (Sqr(p.pivot.x-pose.pivot.x)+Sqr(p.pivot.y-pose.pivot.y)+
          Sqr(p.pivot.z-pose.pivot.z)<Sqr(0.05)) then begin k:=i;Break end;
      if seen<mask^.tracks[k].seen then k:=i
    end;
    // Losing a frame or switching views starts a fresh arc, never a jump.
    with mask^.tracks[k] do begin
      if (seen<>0) and (seen+1=wipeFrame) then begin
        // Ignore common translation noise on parked blades.
        movement:=Hypot((p.tip.x-p.pivot.x)-(pose.tip.x-pose.pivot.x),
                        (p.tip.z-p.pivot.z)-(pose.tip.z-pose.pivot.z));
        if (movement>0.0006) and (movement<0.95) then Sweep(mask^,pose,p,row)
      end;
      pose:=p;seen:=wipeFrame
    end
  end
end;

procedure FinishWipers;
var i:Integer;
begin
  // Some locomotives draw the blades after the glass.
  for i:=0 to paneCount-1 do MatchBlades(panes[i])
end;

function BindWipers(mesh:TGLMultyMesh;const m:TWipeMatrix;lowY,highY:Single):Boolean;
var mask:PWipeMap;
begin
  if paneCount<Length(panes) then begin
    panes[paneCount].matrix:=m;
    panes[paneCount].mesh:=mesh;
    panes[paneCount].lowY:=lowY;panes[paneCount].highY:=highY;
    panes[paneCount].processed:=0;
    MatchBlades(panes[paneCount]);Inc(paneCount)
  end;
  mask:=WipeMapFor(mesh,False);Result:=mask<>nil;
  if not Result then Exit;
  glActiveTexture(GL_TEXTURE0+2);
  with mask^ do begin
    if tex=0 then begin
      glGenTextures(1,@tex);glBindTexture(GL_TEXTURE_2D,tex);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_CLAMP_TO_EDGE);
      glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_CLAMP_TO_EDGE);
      glTexImage2D(GL_TEXTURE_2D,0,GL_R32F,WipeWidth,WipeHeight*2,0,GL_RED,GL_FLOAT,@stamp[0,0])
    end else begin
      glBindTexture(GL_TEXTURE_2D,tex);
      if dirty then glTexSubImage2D(GL_TEXTURE_2D,0,0,lo,WipeWidth,hi-lo+1,GL_RED,GL_FLOAT,@stamp[lo,0])
    end;
    dirty:=False
  end;
  glActiveTexture(GL_TEXTURE0+1)
end;
