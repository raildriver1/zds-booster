// Shared pane-space water height tile. All positions are in 2.5 mm texels.
// Gravity is -Y. The fixed step keeps collisions and trail deposition
// independent of the number of panes drawn and of the frame rate.
const
  RunW=1024; RunH=512; RunHz=75;
  // Shared by pane impacts, seal runoff and the two fine spray layers.
  PaneRainPercent=135;
  DropCapacity=(1280*PaneRainPercent+99) div 100;
  BinW=RunW div 16; BinH=RunH div 16;
type
  TRunDrop=record
    x,y,mass,vx,speed,age,life:Single;
    next:Integer;
    fromSeal:Boolean;
    adhesion,phase:Single;
  end;
var
  runoff:array[0..RunH-1,0..RunW-1] of Byte;
  runDrops:array[1..DropCapacity] of TRunDrop;
  bins:array[0..BinH-1,0..BinW-1] of Integer;
  trail:array[0..RunW*RunH-1] of Byte;
  trailIndex:array[0..RunW*RunH-1] of Integer;
  trailCount:Integer;
  runSeed:Cardinal=145733;
  runTex:GLuint;
  runSlot:Integer;
  runLast,runDebt,runBirths,retained:Double;
  runActive:Boolean;

function RunRand:Single;
begin
  runSeed:=runSeed xor (runSeed shl 13);
  runSeed:=runSeed xor (runSeed shr 17);
  runSeed:=runSeed xor (runSeed shl 5);
  Result:=(runSeed and $ffffff)/16777216.0
end;

// Keep only occupied texels in the evaporation list. Never replay each
// drop's whole path on the CPU when drawing a new frame.
procedure Evaporate;
var i,k,p,loss:Integer;
begin
  // Water running down from the seal keeps the existing tracks wet.
  // Distribute fractional evaporation over the fixed simulation steps.
  loss:=2;
  retained:=retained+0.88*Downpour;
  if retained>=1 then begin retained:=retained-1;loss:=1 end;
  k:=0;
  for i:=0 to trailCount-1 do begin
    p:=trailIndex[i];
    if trail[p]>loss then begin
      Dec(trail[p],loss);
      trailIndex[k]:=p;Inc(k)
    end else trail[p]:=0
  end;
  trailCount:=k
end;

procedure LeaveWater(x,y,width,height:Single);
var left,right,low,high,i,j,h,p:Integer; sx,sy,row:Single;
begin
  left:=Max(0,Trunc(x-width));right:=Min(RunW-1,Trunc(x+width));
  low:=Max(0,Trunc(y-width-0.4));high:=Min(RunH-1,Trunc(y+width+0.4));
  sx:=height/Sqr(width);sy:=height/Sqr(width+0.4);
  for j:=low to high do begin
    row:=height-Sqr(j-y)*sy;
    for i:=left to right do begin
      p:=j*RunW+i;h:=Round(row-Sqr(i-x)*sx);
      if h>trail[p] then begin
        if trail[p]=0 then begin trailIndex[trailCount]:=p;Inc(trailCount) end;
        trail[p]:=h
      end
    end
  end
end;

procedure RunStep(feed:Single);
const step=1.0/RunHz;
var i,j,u,v,bx,by,n:Integer; size,dx,dy,distance2,total,pull,r,prevX,prevY,neck,h,bend,rate:Single;
    other:^TRunDrop;
begin
  Evaporate;
  runBirths:=runBirths+step*(34+190*feed)*feed*(PaneRainPercent/100.0)*(1+0.60*Downpour);
  while runBirths>=1 do begin
    runBirths:=runBirths-1;
    for i:=1 to High(runDrops) do begin
      runSlot:=runSlot mod High(runDrops)+1;
      if runDrops[runSlot].mass<=0 then Break
    end;
    with runDrops[runSlot] do if mass<=0 then begin
      x:=RunRand*RunW;y:=RunRand*RunH;
      age:=0;life:=1.3+RunRand*2.7;speed:=0;vx:=0;
      // Only water fed by the top seal makes a sustained run. Impacts
      // elsewhere cling to the pane until a contact or a short slip.
      phase:=RunRand*6.2831853;adhesion:=0.84+RunRand*0.36;
      mass:=0.12+0.53*RunRand;
      fromSeal:=RunRand<(0.027+0.112*Downpour)*feed;
      if fromSeal then begin
        y:=RunH-1;mass:=1.9+0.68*RunRand;life:=5.4
      end else if RunRand<(0.047+0.082*Downpour)*feed then mass:=1.02+0.39*RunRand
    end
  end;
  FillChar(bins,SizeOf(bins),0);
  for i:=1 to High(runDrops) do with runDrops[i] do if mass>0 then begin
    age:=age+step;
    if age>=life then begin mass:=0;Continue end;
    // Small drops cling to the glass. Above the release threshold they
    // accelerate, pick up neighbours and lose water to the trailing film.
    if (mass>adhesion) or (speed>3) then begin
      prevX:=x;prevY:=y;
      // Local wetting varies along the glass. Bends and narrow sections
      // stay put as water passes, instead of oscillating with the drop.
      bend:=Sin(y*0.058+phase+0.91*Sin(phase+y*0.117))+0.56*Sin(y*0.198+phase*2);
      neck:=0.5+0.5*Sin(phase+y*0.113+0.8*bend);
      if fromSeal then rate:=Min(175.0,mass*(49+19*neck))
      else rate:=Min(122.0,Max(0.0,116*(mass-adhesion*0.82)))*(0.64+0.36*neck);
      speed:=speed+(rate-speed)*0.18;
      vx:=vx*0.76+0.037*speed*bend;
      x:=x+vx*step;y:=y-speed*step;
      if (x<0) or (x>=RunW) or (y<0) then begin mass:=0;Continue end;
      if speed>9 then begin
        if fromSeal then begin
          r:=0.88+0.55*neck+0.12*mass+(0.42+0.94*neck)*Downpour;
          h:=72+68*neck+30*mass;
          mass:=mass-(prevY-y)*0.0014
        end else begin
          // A sliding bead deposits a faint, discontinuous film. Once it
          // has shed enough volume the contact line pins again.
          r:=0.79+0.48*neck+0.32*Downpour;
          h:=(20+64*neck)*Min(1.0,speed/38);
          mass:=mass-(prevY-y)*0.0105
        end;
        LeaveWater(prevX,prevY,r,h);
        if prevY-y>1.1 then LeaveWater((prevX+x)*0.5,(prevY+y)*0.5,r,h)
      end
    end else mass:=mass+step*feed*0.083;
    bx:=Trunc(x) shr 4;by:=Trunc(y) shr 4;
    // Compare each pair once. A nearby bead bends the track; contact
    // pools their volume up to the shedding limit and can unpin both.
    for v:=Max(0,by-1) to Min(BinH-1,by+1) do
      for u:=Max(0,bx-1) to Min(BinW-1,bx+1) do begin
        j:=bins[v,u];
        while j>0 do begin
          other:=@runDrops[j];j:=other^.next;
          if other^.mass<=0 then Continue;
          dx:=other^.x-x;dy:=other^.y-y;distance2:=dx*dx+dy*dy;
          if distance2>121 then Continue;
          total:=mass+other^.mass;
          size:=Min(8.0,2.0+1.32*total);
          if distance2<Sqr(size) then begin
            pull:=other^.mass/total;
            x:=x+dx*pull;y:=y+dy*pull;
            speed:=Max(speed,other^.speed);vx:=vx+(other^.vx-vx)*pull;
            if other^.fromSeal then begin
              fromSeal:=True;phase:=other^.phase;adhesion:=other^.adhesion
            end;
            mass:=Min(2.8,total);age:=Max(0.15,Min(age,other^.age));
            life:=Max(life,other^.life);other^.mass:=0
          end else if dy<0 then vx:=vx+dx*0.09
          else other^.vx:=other^.vx-dx*0.09
        end
      end;
    n:=Trunc(x) shr 4;j:=Trunc(y) shr 4;
    next:=bins[j,n];bins[j,n]:=i
  end
end;

// Compact, sub-texel rounded splats. The shader derives the normal from
// the merged height. A continuous run has no separate bulb at its end.
procedure WaterCap(x,y,rx,ry,height:Single);
var left,right,low,high,i,j,h:Integer; sx,sy,row:Single;
begin
  left:=Max(0,Trunc(x-rx));right:=Min(RunW-1,Trunc(x+rx));
  low:=Max(0,Trunc(y-ry));high:=Min(RunH-1,Trunc(y+ry));
  sx:=height/(rx*rx);sy:=height/(ry*ry);
  for j:=low to high do begin
    row:=height-Sqr(j-y)*sy;
    if row<=0 then Continue;
    for i:=left to right do begin
      h:=Round(row-Sqr(i-x)*sx);
      if h>runoff[j,i] then runoff[j,i]:=h
    end
  end
end;

procedure RunHeight;
var i:Integer;a,r:Single;
begin
  Move(trail[0],runoff[0,0],SizeOf(trail));
  for i:=1 to High(runDrops) do with runDrops[i] do if mass>0 then begin
    a:=Min(1.0,Min(10*age,3*(life-age)));
    if fromSeal then Continue;
    r:=(0.83+1.05*Sqrt(mass))/(1+0.004*speed);
    WaterCap(x,y,r,r*(1+speed*0.002),Min(188.0,70+88*mass)*a)
  end
end;

procedure BindRunoff(slot:Integer;wet,feed:Single);
var elapsed:Double;changed:Boolean;
begin
  elapsed:=weatherTime-runLast;runLast:=weatherTime;
  if wet<0.005 then begin runActive:=False;Exit end;
  glActiveTexture(GL_TEXTURE0+slot);
  if runTex=0 then begin
    glGenTextures(1,@runTex);glBindTexture(GL_TEXTURE_2D,runTex);
    glTexImage2D(GL_TEXTURE_2D,0,GL_R8,RunW,RunH,0,GL_RED,GL_UNSIGNED_BYTE,nil);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MIN_FILTER,GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_MAG_FILTER,GL_LINEAR);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_S,GL_REPEAT);
    glTexParameteri(GL_TEXTURE_2D,GL_TEXTURE_WRAP_T,GL_REPEAT)
  end else glBindTexture(GL_TEXTURE_2D,runTex);
  changed:=not runActive or (elapsed>0.5) or (elapsed<0);
  if changed then begin
    FillChar(runDrops,SizeOf(runDrops),0);
    FillChar(trail,SizeOf(trail),0);trailCount:=0;runBirths:=0;runDebt:=0;retained:=0;
    runActive:=True
  end;
  runDebt:=runDebt+EnsureRange(elapsed,0.0,0.08)*RunHz;
  while runDebt>=1 do begin
    RunStep(EnsureRange(feed,0.0,1.0));runDebt:=runDebt-1;changed:=True
  end;
  if changed then begin
    RunHeight;
    glTexSubImage2D(GL_TEXTURE_2D,0,0,0,RunW,RunH,GL_RED,GL_UNSIGNED_BYTE,@runoff[0,0])
  end
end;

function WindowWaterShader:AnsiString;
begin
  Result:=
    'uniform sampler2D runoffMap;'#10+
    '// Wipe clock, peak intensity, integrated downpour time.'#10+
    'uniform vec3 rainState;'#10+
    ''#10+
    '// The two halves store the last blade contact on opposite cab ends.'#10+
    '// Measure replenishment by incident rain, not elapsed wall time.'#10+
    'float sinceBlade(sampler2D stamps,vec2 pane,float endOffset){'#10+
    '  vec2 uv=vec2(.5+pane.x*.25,pane.y*.2);'#10+
    '  if(uv.y<=0. || uv.y>=.5 || uv.x<=0. || uv.x>=1.)return 100.;'#10+
    '  float last=texture(stamps,uv+vec2(0.,endOffset)).r;'#10+
    '  return last>0.?max(0.,rainState.x+1.-last):100.;'#10+
    '}'#10+
    ''#10+
    'vec3 beads(vec2 uv,float freq,float t,float wet,float pixel){'#10+
    '  // Scale both axes by sqrt(density), keeping bead radii in metres.'#10+
    '  const float pitchScale=sqrt('+IntToStr(PaneRainPercent)+'.0/100.0);'#10+
    '  freq*=pitchScale;'#10+
    '  vec2 p=uv*freq;'#10+
    '  p.y+=hash(vec2(floor(p.x),11.2))*19.;'#10+
    '  vec2 id=floor(p);'#10+
    '  float seed=hash(id);'#10+
    '  float cycle=(t+rainState.z*1.65)*(.095+seed*.12)+hash(id+8.)*13.;'#10+
    '  float age=fract(cycle);'#10+
    '  float a=hash(id+floor(cycle));'#10+
    '  float gate=smoothstep(0.,.06,age)*(1.-smoothstep(.78,1.,age))*smoothstep(a,a+.12,wet*.99);'#10+
    '  if(gate<=0.)return vec3(0.);'#10+
    '  float size=hash(id+3.);'#10+
    '  float radius=pitchScale*mix(.039,.194,size*size)*sqrt(gate)*(1.+.42*rainState.y);'#10+
    '  vec2 q=fract(p)-.5+(vec2(seed,hash(id+5.))-.5)*(.81-2.*radius);'#10+
    '  q.x+=q.y*(seed-.5)*.28;'#10+
    '  q.y*=.93+.17*a;'#10+
    '  float aa=max(.008,pixel*freq);'#10+
    '  float mask=(1.-smoothstep(radius-aa,radius+aa,length(q)))*gate;'#10+
    '  return vec3(q/max(.025,radius)*mask,mask);'#10+
    '}'#10+
    ''#10+
    'vec3 paneWater(vec2 xy,float t,float wet,float pixel,float age,out float rim){'#10+
    '  rim=0.;'#10+
    '  if(age<.09 || wet<.005)return vec3(0.);'#10+
    '  // Fine spray reforms first. Large drops need more time to accumulate.'#10+
    '  float fresh=wet*smoothstep(.09,1.95,age);'#10+
    '  vec3 d=beads(xy,49.,t,fresh,pixel)+.52*beads(xy+6.32,97.,t,fresh*.89,pixel);'#10+
    '  float closePane=1.-smoothstep(.005,.023,pixel);'#10+
    '  float spray=rainState.y*closePane;'#10+
    '  if(spray>.005)d+=.62*spray*beads(xy+vec2(.73,.18),74.,t,wet*smoothstep(.09,1.18,age),pixel);'#10+
    '  float flow=wet*smoothstep(.50,2.55,age)*closePane;'#10+
    '  if(flow>.004){'#10+
    '    vec2 uv=xy*vec2(.390625,.78125)+vec2(.5,.01);'#10+
    '    vec2 e=vec2(.0009765625,.001953125);'#10+
    '    float h=texture(runoffMap,uv).r;'#10+
    '    if(h>.005){'#10+
    '      vec2 slope=vec2(texture(runoffMap,uv-vec2(e.x,0.)).r-texture(runoffMap,uv+vec2(e.x,0.)).r,'#10+
    '                      texture(runoffMap,uv-vec2(0.,e.y)).r-texture(runoffMap,uv+vec2(0.,e.y)).r);'#10+
    '      // Curved water refracts sky at the upper rim and the dark sill below.'#10+
    '      float cover=smoothstep(.018,.32,h)*flow;'#10+
    '      rim=cover*(.145*slope.x+.114*smoothstep(.37,.70,-slope.x)-.016*h);'#10+
    '      d=mix(d,vec3(1.13*slope,min(1.,.23+1.12*h)),cover);'#10+
    '    }'#10+
    '  }'#10+
    '  return d;'#10+
    '}'#10;
end;

procedure ResetCabWater;
begin
  runActive:=False;
  with wipeMaps[0] do begin
    FillChar(stamp,SizeOf(stamp),0);FillChar(tracks,SizeOf(tracks),0);
    dirty:=True;lo:=0;hi:=High(stamp)
  end
end;
