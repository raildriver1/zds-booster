type TMiddlePart=record model,texture,kind,motionGroup:Integer;x,y,z:Single end;
var midParts:array of TMiddlePart;
function LoadMiddle01803:Boolean;
function root:string; begin Result:=ExtractFilePath(ParamStr(0))+'ra3\middle01803\' end;
var fileIn:TextFile;i,m,k,x,y,z:Integer;path:string;
begin
 Result:=False;
 if not FileExists(root+'parts.txt') then Exit;
 LoadTruckFrames(1,root);
 AssignFile(fileIn,root+'parts.txt');Reset(fileIn);
 try
  while not Eof(fileIn) do begin
   ReadLn(fileIn,m,k,x,y,z);
   if not (m in [1..11,13,14]) then Exit;
   path:=root+IntToStr(m)+'_'+IntToStr(k)+'.dmd';
   if not FileExists(path) then Exit;
   i:=Length(midParts);SetLength(midParts,i+1);
   if (m=6) and (k=0) and SplitFrame(1) then k:=20;
   midParts[i].motionGroup:=0;
   if (k=0) and (m in [1,3,4,7]) then midParts[i].motionGroup:=10+m;
   midParts[i].kind:=k;midParts[i].x:=x/1E6;midParts[i].y:=y/1E6;midParts[i].z:=z/1E6;
   if diagnose then PLog('middle '+path);
   midParts[i].model:=LoadModel(path,0,False);
   if renderPBR then midParts[i].texture:=PLoad(root+'ra3_'+IntToStr(m)+'_RGBA.bmp',0,-1)
   else midParts[i].texture:=LoadTextureFromFile(PRoot+IntToStr(m)+'.jpg',0,-1);
   if (midParts[i].texture=0) or (midParts[i].model=0) then Exit
  end;
  Result:=Length(midParts)>0;
  PLog('01803 RRS parts='+IntToStr(Length(midParts)))
 finally CloseFile(fileIn);if not Result then SetLength(midParts,0) end
end;
procedure DrawMiddle01803;
var i:Integer;
begin
 glPushMatrix;BodyPose;DrawAuxiliary(True);glPopMatrix;
 for i:=0 to High(midParts) do with midParts[i] do begin
  if kind=20 then begin DrawTruckFrames(1,texture);Continue end;
  glPushMatrix;
  if (kind<11) and (motionGroup<>17) then BodyPose;
  case kind of
    1:glTranslatef(-LocoLeftDoorXOut,LocoLeftDoorSide,0);
    2:glTranslatef(-LocoLeftDoorXOut,-LocoLeftDoorSide,0);
    3:glTranslatef(LocoRightDoorXOut,-LocoRightDoorSide,0);
    4:glTranslatef(LocoRightDoorXOut,LocoRightDoorSide,0);
    5:glTranslatef(-StepL,0,0);
    6:glTranslatef(StepR,0,0);
    7:glTranslatef(-LocoLeftDoorXOut,0,0);
    8:glTranslatef(LocoRightDoorXOut,0,0);
    11..14:begin PositionAxle(1,kind-11,x,y,z);RotateX(CarRotation(kind-11)) end;
  end;
  SetTexture(texture);DrawMotion(motionGroup,model);glPopMatrix
 end
end;

