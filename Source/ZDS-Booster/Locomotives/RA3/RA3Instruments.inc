// RA-3 instrument inputs. Speed samples use simulated seconds, never wall time.
// Derive d|v|/dt since the indicated speed is unsigned in either cab.
procedure ResetBlockMotion(v:Double);
begin
  with CabMeters do begin
    SampleSpeed:=Abs(v);PreviousSpeed:=SampleSpeed;HavePrevious:=False;
    Elapsed:=0;Acceleration:=0;LastSpeed:=SampleSpeed
  end
end;

procedure SampleBlockMotion(v,dt:Double);
const Period=0.1;
var sample:Double;
begin
  if dt<=0 then Exit;
  v:=Abs(v);
  with CabMeters do begin
    if LostCode then LostDistance:=LostDistance+0.5*(LastSpeed+v)*dt;
    if v<0.0001 then begin ResetBlockMotion(0);Exit end;
    Elapsed:=Elapsed+dt;
    while Elapsed+1E-9>=Period do begin
      Elapsed:=Max(0.0,Elapsed-Period);
      sample:=v+(LastSpeed-v)*(Elapsed/dt);
      if HavePrevious then Acceleration:=(3*sample-4*SampleSpeed+PreviousSpeed)/(2*Period)
      else Acceleration:=(sample-SampleSpeed)/Period;
      HavePrevious:=True;PreviousSpeed:=SampleSpeed;SampleSpeed:=sample
    end;
    LastSpeed:=v
  end
end;

// ZDS 55.008 exposes speeds*.dat to the KLUB profile with a +3 km/h
// allowance (97 in Sergach-Kanash means 100 on the HUD). Do not add a
// second allowance. The RA-3 ceiling and signal curves use the RRS BLOK
// convention: 120+1, 60+1 km/h, deceleration 0.7 m/s^2, distances in m.
procedure UpdateBlockLimits(armed:Boolean;aspect,track,next,native:Integer;
                           toChange,toSignal:Double);
const ProfileAllowance=3;
var cap:Double;
  function ApproachLimit(target,distance:Double):Double;
  begin Result:=Sqrt(Sqr(target)+2*0.7*Max(0.0,distance)*Sqr(3.6)) end;
begin
  with CabMeters do begin
    Valid:=True;
    if not armed or (aspect=0) then begin
      Limit:=120;Target:=120;LostCode:=False;LostDistance:=0;LastAspect:=0;Exit
    end;
    if (track>0) and (track<=400) then begin
      cap:=Min(121,track+ProfileAllowance);
      if (next>0) and (next<track) and (toChange>=0) then
        cap:=Min(cap,ApproachLimit(next+ProfileAllowance,toChange))
    end else begin
      cap:=121;
      if (native>0) and (native<cap) then cap:=native
    end;
    Target:=120;
    if (next>0) and (next<track) then Target:=Min(120,next+ProfileAllowance);
    if aspect<>1 then begin LostCode:=False;LostDistance:=0 end;
    case aspect of
      1:begin
        if not LostCode then begin
          LostCap:=41;LostDistance:=0;
          if LastAspect in [4,5] then LostCap:=Max(41,Trunc(LastSpeed*3.6)+5);
          LostCode:=True
        end;
        cap:=Min(cap,Max(41,LostCap-Trunc(LostDistance/50)));
        Target:=Min(Target,40)
      end;
      2:begin cap:=0;Target:=0 end;
      3:begin cap:=Min(cap,Min(61.0,ApproachLimit(0,toSignal)));Target:=0 end;
      4:begin cap:=Min(cap,ApproachLimit(61,toSignal));Target:=Min(Target,60) end
    end;
    LastAspect:=aspect;
    Limit:=Trunc(cap);
    Target:=Min(Limit,Target)
  end
end;
