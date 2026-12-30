type
  TPickPoint=record x,y,z:Double end;
  TPickFace=record a,b,c:Integer end;
  TPickMesh=record
    verts,screen:array of TPickPoint;
    faces:array of TPickFace;
    radius,glow:Single
  end;
var PickMeshes:array of TPickMesh;
    PickPrevious:Integer=-1;
    PickDirect:Boolean;
procedure ReadPickMesh(var mesh:TPickMesh;const name,path:string);
var f:TextFile;nv,nf,i:Integer;s:string;
begin
 with mesh do begin
  radius:=0.012;
  AssignFile(f,path);Reset(f);
  try
   try
    for i:=1 to 3 do ReadLn(f,s);
    ReadLn(f,nv,nf);
    if (nv<3) or (nv>10000) or (nf<1) or (nf>20000) then Exit;
    SetLength(verts,nv);SetLength(screen,nv);
    ReadLn(f,s);
    for i:=0 to nv-1 do with verts[i] do begin
      ReadLn(f,x,y,z);radius:=Max(radius,Sqrt(x*x+y*y+z*z))
    end;
    ReadLn(f,s);ReadLn(f,s);
    SetLength(faces,nf);
    for i:=0 to nf-1 do with faces[i] do begin
      ReadLn(f,a,b,c);
      if (Min(a,Min(b,c))<1) or (Max(a,Max(b,c))>nv) then raise EConvertError.Create('face');
      Dec(a);Dec(b);Dec(c)
    end
   except
    SetLength(faces,0);NewCabLog('RA3 pick fallback '+name)
   end
  finally CloseFile(f) end
 end
end;

// Negative IDs distinguish the separately drawn levers and vigilance buttons
// from indexes into NewCabItems. -1 always means no object.
const
  PickTraction=-2; PickBrake=-3; PickRB=-4; PickRBP=-5; PickRBS=-6;
var
  MovingMeshes:array[PickRBS..PickTraction] of TPickMesh;

procedure ReadMovingMeshes;
const
  dir='ra3\dynamic\';
  procedure Load(id:Integer;const name:string);
  var path:string;
  begin
    path:=ExtractFilePath(ParamStr(0))+dir+name+'.dmd';
    if FileExists(path) then ReadPickMesh(MovingMeshes[id],name,path)
  end;
begin
  Load(PickTraction,'kontroller');
  Load(PickBrake,'controller_braking');
  Load(PickRB,'button_RB');
  Load(PickRBP,'button_RBP');
  Load(PickRBS,'button_RBS')
end;

// Project only meshes whose bounding sphere intersects the pointer area.
// All screen vertices use the same animated local transform as PDraw.
function PickControl(px,py:Double;previous:Integer;out direct:Boolean):Integer;
type TMat=array[0..15] of Double;
var base,model,proj:TMat;vp:array[0..3] of GLint;
    centre:TPickPoint;spec:TNewCabAnimSpec;tr:TNewCabTransform;
    i:Integer;value:Single;
    scale,dx,dy,pad,score,best,closest:Double;
 function Project(const m:TMat;x,y,z:Double;var p:TPickPoint):Boolean;
 var a,b,c,w:Double;
 begin
   a:=m[0]*x+m[4]*y+m[8]*z+m[12];
   b:=m[1]*x+m[5]*y+m[9]*z+m[13];
   c:=m[2]*x+m[6]*y+m[10]*z+m[14];
   w:=proj[3]*a+proj[7]*b+proj[11]*c+proj[15];
   p.z:=-1;Result:=w>0.001;
   if not Result then Exit;
   p.x:=vp[0]+vp[2]*0.5*(1+(proj[0]*a+proj[4]*b+proj[8]*c+proj[12])/w);
   p.y:=vp[3]*0.5*(1-(proj[1]*a+proj[5]*b+proj[9]*c+proj[13])/w)-vp[1]-1;
   p.z:=1/w
 end;
 function Cross(const a,b:TPickPoint;x,y:Double):Double;
 begin Result:=(b.x-a.x)*(y-a.y)-(b.y-a.y)*(x-a.x) end;
 procedure TestMesh(var mesh:TPickMesh;id:Integer);
 var j:Integer;depth,area,u,v:Double;
 begin
   with mesh do begin
     for j:=0 to High(verts) do Project(model,verts[j].x,verts[j].y,verts[j].z,screen[j]);
     for j:=0 to High(faces) do with faces[j] do begin
       if (screen[a].z<=0) or (screen[b].z<=0) or (screen[c].z<=0) then Continue;
       area:=Cross(screen[a],screen[b],screen[c].x,screen[c].y);
       if Abs(area)<0.00001 then Continue;
       u:=Cross(screen[b],screen[c],px,py)/area;
       v:=Cross(screen[c],screen[a],px,py)/area;
       if (u<0) or (v<0) or (u+v>1) then Continue;
       depth:=screen[a].z*u+screen[b].z*v+screen[c].z*(1-u-v);
       if depth>closest then begin closest:=depth;Result:=id;direct:=True end
     end
   end
 end;
 // Match the exact rigid transform used by PDraw. The brake grip already
 // has a 30-degree rake baked into its DMD and must not be tilted twice.
 procedure Moving(id,mid:Integer;x,y,z,angle:Single);
 var r,limit:Double;
 begin
   if (mid=0) or (Length(MovingMeshes[id].faces)=0) then Exit;
   r:=MovingMeshes[id].radius;
   if Project(base,x,y,z,centre) and (centre.z*r<0.7) then begin
     limit:=(0.5*vp[3]*Abs(proj[5])+Abs(centre.x-vp[2]*0.5)+Abs(centre.y-vp[3]*0.5))
       *r*centre.z/(1-r*centre.z)+3;
     if (Abs(centre.x-px)>limit) or (Abs(centre.y-py)>limit) then Exit
   end;
   glPushMatrix;
   glTranslatef(x,y,z);
   if angle<>0 then glRotatef(angle,-1,0,0);
   glGetDoublev(GL_MODELVIEW_MATRIX,@model[0]);
   glPopMatrix;
   TestMesh(MovingMeshes[id],id)
 end;
begin
 Result:=-1;direct:=False;closest:=0;best:=1E10;
 glGetDoublev(GL_MODELVIEW_MATRIX,@base[0]);glGetDoublev(GL_PROJECTION_MATRIX,@proj[0]);
 glGetIntegerv(GL_VIEWPORT,@vp[0]);
 if (px<0) or (py<0) or (px>=vp[2]) or (py>=vp[3]) then Exit;
 Moving(PickTraction,ControllerModelID,CONTROLLER_POS_X,CONTROLLER_POS_Y,CONTROLLER_POS_Z,ControllerAngle);
 Moving(PickBrake,ControllerBrakingModelID,BRAKE_POS_X,BRAKE_POS_Y,BRAKE_POS_Z,-BrakeControllerAngle);
 Moving(PickRB,ButtonRBModelID,RB_X,RB_Y,RB_Z+RB_Offset,0);
 Moving(PickRBP,ButtonRBPModelID,RBP_X,RBP_Y,RBP_Z+RBP_Offset,0);
 Moving(PickRBS,ButtonRBSModelID,RBS_X,RBS_Y,RBS_Z+RBS_Offset,0);
 FillChar(tr,SizeOf(tr),0);
 for i:=0 to High(NewCabItems) do with NewCabItems[i],PickMeshes[i] do begin
   if (ModelID=0) or (ItemType=nciGeneric) then Continue;
   if not Project(base,X,Y,BaseZ,centre) then Continue;
   scale:=0.5*vp[3]*Abs(proj[5])*centre.z;
   dx:=centre.x-px;dy:=centre.y-py;
   if dx*dx+dy*dy>Sqr(1.7*scale*radius+10) then Continue;
   spec:=NewCabAnimSpec(Name,ItemType);
   if spec.Mode=ncamRotation then value:=SwitchAngle else value:=NewCabAnimValue(spec,NewCabItems[i],i);
   glPushMatrix;
   glTranslatef(X,Y,BaseZ);OrientCabPart(Name);ApplyNewCabAnim(spec,value,tr);
   glGetDoublev(GL_MODELVIEW_MATRIX,@model[0]);
   glPopMatrix;
   TestMesh(PickMeshes[i],i);
   if direct or (ItemType=nciAzv) then Continue;
   pad:=EnsureRange(scale*Min(radius,0.015)+2,5.0,12.0);
   score:=Sqrt(dx*dx+dy*dy);
   if i=previous then score:=score-1.25;
   if (score<=pad) and (score<best) then begin best:=score;Result:=i end
 end
end;
procedure UpdateNewCabHover;
var i:Integer;
begin
 HoveredNewCabIdx:=-1;
 HoveredController:=False;HoveredBrake:=False;
 HoveredRB:=False;HoveredRBP:=False;HoveredRBS:=False;
 for i:=0 to High(NewCabItems) do NewCabItems[i].Hovered:=False;
 if not CabFocused or DraggingController or DraggingBrake then Exit;
 if (Captured>=0) and (IsKeyDownEx(VK_LBUTTON) or IsKeyDownEx(VK_RBUTTON)) then HoveredNewCabIdx:=Captured
 else HoveredNewCabIdx:=PickControl(MoveXcoord,MoveYcoord,PickPrevious,PickDirect);
 case HoveredNewCabIdx of
   PickTraction:HoveredController:=True;
   PickBrake:HoveredBrake:=True;
   PickRB:HoveredRB:=True;
   PickRBP:begin HoveredRB:=True;HoveredRBP:=True end;
   PickRBS:HoveredRBS:=True
 end;
 if HoveredNewCabIdx<0 then HoveredNewCabIdx:=-1;
 PickPrevious:=HoveredNewCabIdx;
 if HoveredNewCabIdx>=0 then begin
   NewCabItems[HoveredNewCabIdx].Hovered:=True;
   HoveredController:=False;HoveredBrake:=False
 end
end;

procedure HighlightControl(id:Integer;amount:Single;pressed:Boolean);
var oldProgram:GLint;
begin
 if amount<0.025 then Exit;
 glGetIntegerv(GL_CURRENT_PROGRAM,@oldProgram);
 glPushAttrib(GL_ENABLE_BIT or GL_CURRENT_BIT or GL_COLOR_BUFFER_BIT or GL_DEPTH_BUFFER_BIT or GL_POLYGON_BIT);
 try
  glUseProgram(0);glDisable(GL_LIGHTING);glDisable(GL_TEXTURE_2D);
  glDisable(GL_FOG);glDisable(GL_ALPHA_TEST);glDisable(GL_CULL_FACE);
  glDepthMask(False);glEnable(GL_DEPTH_TEST);glDepthFunc(GL_LEQUAL);
  glEnable(GL_POLYGON_OFFSET_FILL);glPolygonOffset(-2,-2);
  glEnable(GL_BLEND);glBlendFunc(GL_SRC_ALPHA,GL_ONE_MINUS_SRC_ALPHA);
  if pressed then glColor4f(1,0.65,0.14,0.30*amount)
  else glColor4f(0.18,0.88,1,0.17*amount);
  DrawModel(id,0,False)
 finally glPopAttrib;glUseProgram(oldProgram) end
end;

var PickPreview:Integer=-1;
procedure InspectPick(const target:string);
var i,k:Integer;p:TPoint;v:TVertex;direct:Boolean;
begin
 for i:=0 to High(NewCabItems) do if NewCabItems[i].Name=target then begin
   v.x:=NewCabItems[i].x;v.y:=NewCabItems[i].y;v.z:=NewCabItems[i].BaseZ;
   p:=Get2DPos(v);k:=PickControl(p.x,p.y,-1,direct);
   if k=i then PickPreview:=i;
   NewCabLog(Format('RA3 pick %s expected=%d actual=%d direct=%d faces=%d',[target,i,k,Ord(direct),Length(PickMeshes[i].faces)]));
 end
end;

