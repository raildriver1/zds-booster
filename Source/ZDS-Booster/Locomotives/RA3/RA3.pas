unit RA3;

interface
function RA3DestinationCount:Integer;
function RA3DestinationName(index:Integer):string;
function RA3DestinationIndex:Integer;
procedure RA3SelectDestination(index:Integer);
procedure SelectRA3EN(Table: Integer);
function RA3ENLabel: string;
procedure RA3BlockClick;
procedure RA3Keyboard(k:Integer;down,shift:Boolean);
procedure RA3ReleaseKeys;
function RA3KeyForRoute(key:Integer;pressed:Boolean):Boolean;

procedure PauseRA3Audio(value:Boolean);
procedure StopRA3Audio;
function IsRA3NativeHint(const S: string): Boolean;
function RA3Prompt: string;
function MFDUTexture: Cardinal;
procedure BindMFDU;
function IsRA3Active: Boolean;
procedure InitRA3;
procedure DrawRA3;
procedure ApplyRA3BlockTransform(x, y, z, AngZ: Single);

// RRS-state контроллера машиниста (mode_pos + trac_level/brake_level).
// Возвращает handle_pos = (mode_pos*10 + trac_level - brake_level) / 100,
// диапазон [-1.1 .. +1.0]. Тождественно RRS getHandlePosition().
// Используется физикой РА-3 чтобы получить точный float-уровень тяги/тормоза
// без потерь точности через byte (0..5/251..255).
function GetRRSHandlePos: Single;

// Публичные hover-флаги для CameraResetPatch (подавление LMB-в-центре сброса
// камеры). Выставляются внутри UpdateHover / UpdateRBButtons каждый кадр.
var
  HoveredController: Boolean = False;
  HoveredBrake:      Boolean = False;
  HoveredRB:         Boolean = False;
  HoveredRBS:        Boolean = False;

function RA3ControlUnderPointer:Boolean;
procedure RA3RightMotion(x,y:Integer);
procedure RA3CancelMouse;
procedure RA3MouseEdge(button:Integer;down:Boolean);
function RA3OwnsMouse(button:Integer):Boolean;
implementation

uses MMSystem, RA3PA, RA3Mix, RA3Session, Console,
  OpenGL, Windows, Messages, SysUtils, Classes, Math, Variables, EngineUtils, DrawFunc3D, Advanced3D, Textures, KlubData, CheatMenu, RA3Air, RA3Physics, RA3Animation, BoosterBLOKRuntime, WeatherFX, BoosterTrafficRuntime;


var
  ADDR_CAM_X: Cardinal = $9008028;
  ADDR_CAM_Y: Cardinal = $900802C;
  ADDR_CAM_Z: Cardinal = $9008030;
  _addrLocoAngle: Cardinal = $09110D3C;
  _addrLocoAngZ: Cardinal = $09007C5C;
  _addrLocSecPtrSlot: Cardinal = $0074AEA0;

  CAM_INIT_X: Single = 0.5500000119;
  CAM_INIT_Y: Single = 9.800003052;
  CAM_INIT_Z: Single = 2.9;

  BUTTON_PRESS_DELTA: Single = 0.005;

var
  RA3_LocoInitialized: Boolean = False;
  RA3_DynamicInitialized: Boolean = False;
  RA3_CabInitialized: Boolean = False;
  RA3_CameraWritten: Boolean = False;
  RA3_WagonInitialized: Boolean = False;

  WagonModelIDs: array of Integer;
  WagonTextureIDs: array of Integer;
  WagonWheelsetID: Integer = 0;
  WagonWheelsetTextureID: Integer = 0;
  WagonWheelRotation: Single = 0;

  LocoModelIDs: array of Integer;
  LocoTextureIDs: array of Integer;

  ControllerModelID: Integer = 0;
  ControllerTextureID: Integer = 0;

  ControllerBrakingModelID: Integer = 0;

  ButtonRBModelID: Integer = 0;
  ButtonRBPModelID: Integer = 0;
  ButtonRBSModelID: Integer = 0;

  // ALS-EN (АЛС-ЕН) green signal count blocks
  IndicatorG1ModelID: Integer = 0;
  IndicatorG2ModelID: Integer = 0;
  IndicatorG3ModelID: Integer = 0;
  IndicatorG4ModelID: Integer = 0;

  // Standard ALS colors
  IndicatorR_M_ModelID:  Integer = 0;  // Red (value 2)
  IndicatorY_M_ModelID:  Integer = 0;  // Yellow (value 4)
  IndicatorW_M_ModelID:  Integer = 0;  // White (value 1)
  IndicatorRY_M_ModelID: Integer = 0;  // Red-Yellow / КЖ (value 3)

  ALSTextureID: Integer = 0;

  ArrowPMModelID: Integer = 0;
  ArrowTC1ModelID: Integer = 0;
  ArrowTC2ModelID: Integer = 0;
  ArrowTMModelID: Integer = 0;
  ArrowTextureID: Integer = 0;

  NumberDecalID: Integer = 0;
  TelegaMotorID: Integer = 0;
  TelegaNemotorID: Integer = 0;

  CabModelIDs: array[0..7] of Integer;
  CabTextureIDs: array[0..7] of Integer;

  ControllerMemValue: Integer = 0;

  TargetAngle: Single = 0;
  InputTimer: Cardinal = 0;
  MemTimer: Cardinal = 0;
  LastWriteValue: Integer = -1;

  WheelRotation: Single = 0;
  WheelModelIDs: array[0..3] of Integer;
  TelegaTextureID: Integer = 0;

  // Модели с НЕнулевыми пивотами — рисуются явно с указанием Position3D
  // (в DrawLocoRA3 generic-цикл их пропускает, чтобы не дублировать в (0,0,0)).
  KuzovVneshModelID:  Integer = 0;       // KUZOVVNESH.dmd  (Y=-1.198, Z=2.363)
  KuzovVneshTextureID:Integer = 0;
  PassDoorLLModelID:  Integer = 0;       // passdoor_ll     (X=-0.107, Z=-1.265)
  PassDoorLRModelID:  Integer = 0;       // passdoor_lr
  PassDoorRLModelID:  Integer = 0;       // passdoor_rl     (X=+0.107)
  PassDoorRRModelID:  Integer = 0;       // passdoor_rr
  PassDoorTextureID:  Integer = 0;

  // Анимация локомотивных пасс. дверей — точно как у вагонов:
  //   фаза 1: LocoLeft/RightDoorXOut выдвигает створку по X (от стенки)
  //   фаза 2: LocoLeft/RightDoorSide раздвигает половинки по Y (с разными знаками)
  // Работают синхронно с LeftDoorsOpen/RightDoorsOpen (общие с вагонами).
  LocoLeftDoorXOut:    Single = 0;       // выдвиг створок левой стороны
  LocoLeftDoorSide:    Single = 0;       // разъезд левых половинок (ll > -Y, lr > +Y)
  LocoRightDoorXOut:   Single = 0;       // выдвиг створок правой стороны
  LocoRightDoorSide:   Single = 0;       // разъезд правых половинок (rl > -Y, rr > +Y)

  HoverMode: Boolean = False;
  PatchActive: Boolean = False;

  DragStartValue: Integer = 0;

  LastTState: Boolean = False;
  LastYState: Boolean = False;
  LeftDoorsOpen: Boolean = False;
  LeftDoorOffset: Single = 0;
  LeftForwardOffset: Single = 0;
  DoorForwardOffset: Single = 0;

  BrakeControllerPos: Integer = 0;    // 0=отпуск, 1=перекрыша, 2=торможение
  BrakeControllerAngle: Single = 0.0;
  BrakeTargetAngle: Single = 0.0;
  LastBrakeIncKey: Boolean = False;
  LastBrakeDecKey: Boolean = False;
  DraggingBrake: Boolean = False;
  DragBrakeStartY: Single;
  BrakeMoved: Boolean;
  DragBrakeStartX: Single = 0;
  DragBrakeStartPos: Integer = 0;
  LastBrakeLButtonState: Boolean = False;

  LastBoosterToggle: Boolean = False;

  ControllerAngle: Single = 0.0;

  PendingEPK: Integer = -1;
  HeldOutsideCab:array[0..255] of Boolean;
  BlockingCab:Boolean;
  LastLButtonState: Boolean;

  DraggingController: Boolean;
  DragStartX,DragStartY: Single;
  DragAxis:Integer;
  NeutralLatch,RightController,ControllerTap:Boolean;
  DragStartAngle: Single;

  InputCooldown: Cardinal = 0;

RB_Offset: Single = 0;
RBS_Offset: Single = 0;

RB_Target: Single = 0;
RBS_Target: Single = 0;

const
  // Нижний якорь контроллера (у основания)
  CONTROLLER_POS_X: Single = 0.199975;
  CONTROLLER_POS_Y: Single = 10.4241;
  CONTROLLER_POS_Z: Single = 2.59945;
  BRAKE_POS_X: Single = 0.981241;
  BRAKE_POS_Y: Single = 10.3818;
  BRAKE_POS_Z: Single = 2.5848;

  HOVER_RADIUS_PX: Integer = 50;
  DRAG_PX_PER_STEP: Single = 30.0;
  DRAG_ANGLE_PER_PX: Single = 1.5;

  // Смещение первого вагона относительно начала координат локомотива (по оси Y):
  WAGON_FIRST_OFFSET_Y: Single = -23.33;
  // Шаг между вагонами по Y (негатив — «назад»):
  WAGON_STEP_Y: Single = -23.0;
  // X и Z локального положения (обычно оставить 0):
  WAGON_POS_X: Single = 0.0;
  WAGON_POS_Z: Single = 0.0;
  // Колёсные пары вагона (относительно центра вагона):
  WAGON_WS_X: Single = 0.000053;
  WAGON_WS_Z: Single = 0.710448;
  WAGON_WS_Y_1: Single =  8.40357;
  WAGON_WS_Y_2: Single =  6.25357;
  WAGON_WS_Y_3: Single = -6.17666;
  WAGON_WS_Y_4: Single = -8.32665;

  RB_X = 1.170629; RB_Y = 10.476131; RB_Z = 2.627157;
  RBP_X = -1.186029; RBP_Y = 10.496479; RBP_Z = 2.627157;
  RBS_X = 1.363431; RBS_Y = 9.821863; RBS_Z = 3.651384;

var
  DoorModelIDs: array of Integer;
  DoorPos: array of record
    x, y, z: Single;
  end;
  DoorTextureID: Integer = 0;
  RightDoorsOpen: Boolean = False;
  RightDoorOffset: Single = 0;

// HoveredRB / HoveredRBS вынесены в interface (секция var выше).

HoveredRBP: Boolean;
RBP_Target, RBP_Offset: Single;
RBWindow: HWND;
AssistantRB:Boolean;
  UpperRB:Boolean;
RBPressed: Boolean = False;
RBSPressed: Boolean = False;

LastButtonsLMB: Boolean = False;

const
  DOOR_FORWARD_MAX: Single = 0.09; // выдвиг по X наружу перед разъездом
  DOOR_SIDE_MAX: Single = 0.63;    // разъезд по Y
  DOOR_STEP: Single = 0.04;

  // Локомотивные двери — двухстворчатые сдвижные. Медленнее вагонных
  // (DOOR_STEP=0.04 > LOCO_DOOR_STEP=0.012, ~3.3? медленнее).
  // Геометрия меньше: створка по X выдвигается на 0.04, разъезжается
  // на 0.40 каждой половиной.
  LOCO_DOOR_X_MAX:    Single = 0.09;   // выдвиг створки по X
  LOCO_DOOR_SIDE_MAX: Single = 0.63;   // разъезд каждой половины по Y
  LOCO_DOOR_STEP:     Single = 0.012;  // шаг анимации (~3.3? медленнее вагонных)

  // Направление каждой створки вагонной двери по Y при открытии
  // (8 дверей вагона: пары 0-1, 2-3, 4-5, 6-7).
  DOOR_Y_DIR: array[0..7] of Integer = (-1, 1, 1, -1, -1, 1, -1, 1);

// ============================================================================
// NEWCAB — интерактивная кабина РА-3 с hover/click элементами
// ============================================================================
// Источник моделей: data\ra-3\<number>\newcab\
//   objects_data.txt        — координаты каждого .dmd объекта (UTF-8, ASCII keys)
//   material{0..7}\*.dmd    — отдельный .dmd на каждую кнопку/тумблер/индикатор
// (старая cab\ — слитный main.dmd на материал, без интерактивности).
//
// Каждый объект из objects_data.txt > запись в NewCabItems с координатой,
// текстурой и типом (button/toggle/dimmer/azv/...). UpdateNewCabHover каждый
// кадр считает экранную позицию (Get2DPos) и проверяет курсор; при попадании
// модель подсвечивается жёлтым и для button-типов опускается по Z при ЛКМ.
// ============================================================================
type
  TNewCabItemType = (
    nciGeneric,    // не-интерактивная (стрелка/индикатор/кресла/кузов)
    nciButton,     // кнопка — приседает по Z при ЛКМ
    nciToggle,     // тумблер — переключает Toggled при клике
    nciDimmer,     // диммер/регулятор — пока без вращения, только hover
    nciAzv,        // АЗВ (автомат защиты) — двухпозиционный, как toggle
    nciKey         // ключ (key_*) — кратковременное нажатие
  );

  TNewCabItem = record
    Name:           AnsiString;    // например, 'button_diesel_start'
    ModelID:        Integer;
    TextureID:      Integer;
    MaterialFolder: AnsiString;    // имя папки, например 'Material #15.006'
    X, Y, Z:        Single;        // координата в локальном пространстве кабины
    SwitchAngle: Single;
    Returning: Boolean;
    BaseZ:          Single;        // оригинальный Z (для возврата после press)
    ItemType:       TNewCabItemType;
    Hovered:        Boolean;
    LastLMB:        Boolean;       // edge-detect ЛКМ для toggle
    Toggled:        Boolean;       // состояние тумблера/АЗВ
    PressOffset:    Single;        // текущее смещение по Z вниз (анимация)
    PressTarget:    Single;        // целевое смещение
  end;

  // Геометрия интерактивных объектов RA-3. В оригинале эти параметры
  // находятся в data\animations\ra3-head\*.xml. DMD хранит только mesh,
  // поэтому ось и диапазон должны применяться здесь, на уровне объекта.
  TNewCabAnimMode = (ncamNone, ncamRotation, ncamTranslation);
  TNewCabAnimSpec = record
    Mode: TNewCabAnimMode;
    AxisX, AxisY, AxisZ: Single;
    Values: array[0..3] of Single;
    ValueCount: Integer;
  end;

  // Базовая матрица отдельного объекта. В старом ZDS эта часть была
  // разбросана по коду каждой кабины: сначала ставилась модель в её pivot,
  // затем применялась исходная ориентация, и только потом анимация.
  TNewCabTransform = record
    PivotX, PivotY, PivotZ: Single;
    PreRotateX, PreRotateY, PreRotateZ: Single;
  end;

  TFolderTexCache = record
    Folder: AnsiString;
    TexID:  Integer;
  end;

const
  NEWCAB_HOVER_RADIUS_PX: Integer = 25;     // px радиус hit-теста
  MicTravel = 0.0025;
  NEWCAB_PRESS_DEPTH:     Single  = -0.004; // насколько кнопка "приседает" по Z
  NEWCAB_PRESS_LERP:      Single  = 0.3;    // скорость анимации press

var
  // Some RRS XML axes run across the cap or along the rear wall.
  // Allow a literal animation comparison without breaking normal picking.
  RRSXmlAxes:Boolean;
  Toggle3State: array of Integer;       // 0/1/2 для 3-позиционных тумблеров

function NewCabAnimSpec(const Name: AnsiString;
  ItemType: TNewCabItemType): TNewCabAnimSpec;
begin
  FillChar(Result, SizeOf(Result), 0);

  // Точное соответствие исходным XML RA-3. Значения — абсолютная
  // величина от исходного (нулевого) положения модели.
  if Pos('arrow_voltmeter_',Name)=1 then begin
    Result.Mode:=ncamRotation;Result.AxisY:=-1;Result.ValueCount:=2;Exit
  end;
  if Pos('cap_',Name)=1 then begin
    Result.Mode:=ncamRotation;Result.AxisX:=1;Result.ValueCount:=2;
    Result.Values[1]:=180;
    if Name='cap_emergency_management' then begin Result.Values[1]:=120;Result.AxisX:=-1 end;
    if RRSXmlAxes then begin Result.AxisX:=0;Result.AxisY:=-1 end;
    Exit
  end;
  if Name = 'key_emergency_management' then
  begin
    Result.Mode := ncamRotation;
    Result.AxisX := 0; Result.AxisY := -1; Result.AxisZ := 0;
    Result.Values[0] := 0; Result.Values[1] := 84;
    Result.ValueCount := 2;
    Exit;
  end;

  if ItemType = nciDimmer then
  begin
    Result.Mode := ncamRotation;
    if RRSXmlAxes then Result.AxisX:=1
    else if Name='dimmer_temperature_cabin' then Result.AxisY:=-1 else Result.AxisZ:=-1;
    Result.Values[0] := 0; Result.Values[1] := 360;
    Result.ValueCount := 2;
    Exit;
  end;

  if (ItemType = nciButton) or (ItemType = nciKey) then
  begin
    Result.Mode := ncamTranslation;
    // Travel along the cap normal before OrientCabPart transforms it.
    // Back wall faces +Y. Desk and tilted console caps face local +Z.
    if (Name = 'button_boardnet_on') or (Name = 'button_boardnet_off') or
       (not RRSXmlAxes and ((Name = 'button_transition') or (Name = 'button_recharge'))) then
      Result.AxisY := -1
    else
      Result.AxisZ := -1;
    Result.Values[0] := 0;
    Result.Values[1] := 0.0025;
    Result.ValueCount := 2;
    if Name = 'button_emergency_stop' then Result.Values[1] := 0.012
    else if (Name = 'button_RB') or (Name = 'button_RBP') then Result.Values[1] := 0.004
    else if Name = 'button_microphone' then Result.Values[1] := MicTravel
    else if Name = 'button_RBS' then Result.Values[1] := 0.010
    else if (Name = 'button_boardnet_on') or (Name = 'button_boardnet_off') or
            ((Pos('buttonindicator_',Name)=1) and (Name<>'buttonindicator_mirror_heating')) then
      Result.Values[1] := 0.0022
    else if Name = 'button_windscreen_washers' then Result.Values[1] := 0.001;
    Exit;
  end;

  if ItemType = nciAzv then
  begin
    Result.Mode := ncamRotation;
    Result.AxisX := 1; Result.AxisY := 0; Result.AxisZ := 0;
    Result.Values[0] := 0; Result.Values[1] := 80;
    Result.ValueCount := 2;
    Exit;
  end;

  if ItemType <> nciToggle then Exit;

  Result.Mode := ncamRotation;
  Result.AxisX := 0; Result.AxisY := -1; Result.AxisZ := 0;
  Result.Values[0] := 0;
  Result.Values[1] := 84;
  Result.ValueCount := 2;

  // The desk controls were exported horizontally. Rear wall controls
  // retain their local Y axis. Restore the left-hand detent on the desk.
  if RRSXmlAxes or (Name = 'toggle_searchlight') or (Name = 'toggle_lighting_salon') or
     (Name = 'toggle_windscreen_wipers') or (Name = 'toggle_parking_brake') or
     (Name = 'toggle_cabin_lighting') or (Name = 'toggle_buffered_warning_lights') or
     (Name = 'toggle_maneuvering_warning_lights') or
     (Pos('toggle_remote_control_lighting_',Name)=1) or
     (Name = 'toggle_EPK') or (Name = 'toggle_direction_of_movement') then
  begin
    Result.AxisY := 0;
    Result.AxisZ := -1;
  end;
  if Name = 'toggle_EPK' then Result.Values[1] := 90;
  if (Name = 'toggle_conditioner_cabin') or
     (Name = 'toggle_ventilation_cabin') then
  begin
    Result.Values[1] := 60; Result.Values[2] := 120; Result.Values[3] := 180;
    Result.ValueCount := 4;
  end
  else if Name = 'toggle_direction_of_movement' then
  begin
    Result.AxisZ := 1;
    Result.Values[0] := -180; Result.Values[1] := -90; Result.Values[2] := 0;
    Result.ValueCount := 3;
  end
  else if (Name = 'toggle_cabin_lighting') or
          (Name = 'toggle_heater_cabin') or
          (Name = 'toggle_lighting_salon') or
          (Name = 'toggle_maneuvering_warning_lights') or
          (Name = 'toggle_PZD') or
          (Name = 'toggle_searchlight') or
          (Name = 'toggle_windscreen_wipers') or
          (Name = 'toggle_buffered_warning_lights') then
  begin
    Result.Values[1] := 42; Result.Values[2] := 84;
    Result.ValueCount := 3;
  end
  else if Name = 'toggle_climate_control_salon' then
  begin
    Result.ValueCount := 2;
  end;
end;

procedure OrientCabPart(const Name:AnsiString);
begin
  // The DMD stores local vertices. Apply the static node transform first.
  if Pos('azv_',Name)=1 then begin glRotatef(-80,1,0,0);Exit end;
  if Name='pult_light' then begin glScalef(3,3,3);Exit end;
  {$I RA3CabAxes.inc}
end;

function NewCabAnimValue(const Spec: TNewCabAnimSpec;
  Item: TNewCabItem; ItemIndex: Integer): Single;
var
  pos: Integer;
  pressRatio: Single;
begin
  Result := 0;
  if Spec.ValueCount = 0 then Exit;
  if Item.Name='arrow_voltmeter_24v' then begin Result:=86*AnalogSignal[SIGNAL_ARROW_VOLT_24V];Exit end;
  if Item.Name='arrow_voltmeter_110v' then begin Result:=98*AnalogSignal[SIGNAL_ARROW_VOLT_110V];Exit end;
  if Item.ItemType = nciDimmer then
  begin
    Result := Toggle3State[ItemIndex]*3.6;
    Exit;
  end;

  if Spec.Mode = ncamTranslation then
  begin
    // PressOffset остаётся сглаженным состоянием нажатия, но величина
    // берётся из оригинального XML, а не из произвольного dz.
    if NEWCAB_PRESS_DEPTH <> 0 then
      pressRatio := Item.PressOffset / NEWCAB_PRESS_DEPTH
    else
      pressRatio := 0;
    if pressRatio < 0 then pressRatio := 0;
    if pressRatio > 1 then pressRatio := 1;
    Result := Spec.Values[1] * pressRatio;
    Exit;
  end;

  pos := 0;
  if (ItemIndex < Length(Toggle3State)) and (Spec.ValueCount > 2) then
    pos := Toggle3State[ItemIndex]
  else if Item.Toggled then
    pos := 1;

  if pos < 0 then pos := 0;
  if pos >= Spec.ValueCount then pos := Spec.ValueCount - 1;
  Result := Spec.Values[pos];
end;

procedure ApplyNewCabAnim(const Spec: TNewCabAnimSpec; Value: Single;
  const Transform: TNewCabTransform);
begin
  // T * P * Rpre * Ranim * (-P). Это та же схема, что matrix * rotate в
  // RRS, только pivot хранится отдельно, потому что DMD не хранит node tree.
  if (Transform.PivotX <> 0) or (Transform.PivotY <> 0) or
     (Transform.PivotZ <> 0) then
    Position3D(Transform.PivotX, Transform.PivotY, Transform.PivotZ);

  if Transform.PreRotateX <> 0 then RotateX(Transform.PreRotateX);
  if Transform.PreRotateY <> 0 then RotateY(Transform.PreRotateY);
  if Transform.PreRotateZ <> 0 then RotateZ(Transform.PreRotateZ);

  if Spec.Mode = ncamRotation then
  begin
    // DGLEngine's RotateX/Y/Z internally use negative OpenGL axes.
    if Spec.AxisX <> 0 then RotateX(-Value * Spec.AxisX)
    else if Spec.AxisY <> 0 then RotateY(-Value * Spec.AxisY)
    else if Spec.AxisZ <> 0 then RotateZ(-Value * Spec.AxisZ);
  end
  else if Spec.Mode = ncamTranslation then
  begin
    Position3D(Spec.AxisX * Value, Spec.AxisY * Value, Spec.AxisZ * Value);
  end;

  if (Transform.PivotX <> 0) or (Transform.PivotY <> 0) or
     (Transform.PivotZ <> 0) then
    Position3D(-Transform.PivotX, -Transform.PivotY, -Transform.PivotZ);
end;

var
  NewCabItems:           array of TNewCabItem;
  CabAnimation:          array of TNewCabAnimSpec;
  NewCabFolderTex:       array of TFolderTexCache;  // кэш текстур по имени папки
  RA3_NewCabInitialized: Boolean = False;
  HoveredNewCabIdx:      Integer = -1;


function CabInputBlocked:Boolean;
begin
  Result:=FreecamEnabled or ConsoleDraw or PAPanelOpen or InstructorOpen
end;
function CabFocused: Boolean;
var pid: DWORD;
begin
  pid := 0;
  GetWindowThreadProcessId(GetForegroundWindow, @pid);
  Result := (pid = GetCurrentProcessId) and not CabInputBlocked
end;
function IsKeyDownEx(Key: Integer): Boolean;
begin
  Result := CabFocused and not HeldOutsideCab[Key] and (GetAsyncKeyState(Key)<0)
end;

procedure SyncHoverModeWithSettings;
var
  want: Boolean;
begin
  want := IsRA3HoverEnabled;
  if want = HoverMode then Exit;
  HoverMode := want;
  // ZDS-Booster: hover-патч ($743B9E NOP) и системный курсор отключены —
  // ориентация только по жёлтой подсветке рычага в DrawController/DrawBrake.

end;

procedure UpdateButtonsHoverAndClick;
var lb:Boolean;
begin
  lb:=IsKeyDownEx(VK_LBUTTON);
  if (HoveredNewCabIdx>=0) or DraggingController or DraggingBrake or not CabFocused then
  begin
    HoveredRB:=False;HoveredRBS:=False;HoveredRBP:=False
  end;
  // Hold the original plunger even when it travels out from under the pointer.
  if lb and not LastButtonsLMB and (HoveredRB or HoveredRBS) and CabFocused then begin
    UpperRB:=HoveredRBS;AssistantRB:=HoveredRBP;
    RBWindow:=GetForegroundWindow
  end;
  RB_Target:=0;RBS_Target:=0;RBP_Target:=0;
  if RBWindow<>0 then begin
    if not lb then begin
      RBWindow:=0
    end else if UpperRB then RBS_Target:=-0.010
    else if AssistantRB then RBP_Target:=-0.004
    else RB_Target:=-0.004
  end;
  LastButtonsLMB:=lb
end;

procedure NewCabLog(const Msg: AnsiString); forward;
var MotionShell,RenderCar:Integer;
var TailX,TailY,TailZ,TailHeading,TailGrade,ParentAdjust:Single;
    TailKnown:Boolean;
    ActivePulse:Single;DirtBody:Single;FuelPage,ReservePage:Boolean;
{$I RA3PBR.inc}
{$I RA3Bogies.inc}
{$I RA3Exhaust.inc}
procedure HighlightControl(id:Integer;amount:Single;pressed:Boolean);forward;
procedure DrawSimpleModel(ModelID: Integer; x, y, z: Single; TextureID: Integer = 0);
begin
  if ModelID = 0 then Exit;
  BeginObj3D;
  Position3D(x, y, z);
  if TextureID <> 0 then
    SetTexture(TextureID);
  PDraw(ModelID, 0, False);
  if HoverMode and (((ModelID=ButtonRBModelID) and HoveredRB and not HoveredRBP)
     or ((ModelID=ButtonRBPModelID) and HoveredRBP) or ((ModelID=ButtonRBSModelID) and HoveredRBS)) then
    HighlightControl(ModelID,1,IsKeyDownEx(VK_LBUTTON));
  EndObj3D;
end;

function IsRA3Active: Boolean;
begin
  Result:=DrawFunc3D.RA3NumberSelected
end;

procedure WriteRA3CameraInit;
begin
  if RA3_CameraWritten then Exit;
  try
    PSingle(ADDR_CAM_X)^ := CAM_INIT_X;
    PSingle(ADDR_CAM_Y)^ := CAM_INIT_Y;
    PSingle(ADDR_CAM_Z)^ := CAM_INIT_Z;
    RA3_CameraWritten := True;
  except
    // writes may fail if address not yet mapped; retry next frame
  end;
end;

procedure InitDynamicRA3;
var
  basePath, texPath: string;
  arrowPath: string;

  function Load(const FileName: string): Integer;
  begin
    if FileExists(basePath + FileName) then
      Result := LoadModel(basePath + FileName, 0, False)
    else
      Result := 0;
  end;

begin
  if RA3_DynamicInitialized then Exit;
  RA3_DynamicInitialized := True;

  basePath := RA3Root+'dynamic\';

  // Controllers
  ControllerModelID         := Load('kontroller.dmd');
  ControllerBrakingModelID  := Load('controller_braking.dmd');

  // Buttons
  ButtonRBModelID   := Load('button_RB.dmd');
  ButtonRBPModelID  := Load('button_RBP.dmd');
  ButtonRBSModelID  := Load('button_RBS.dmd');

  // ALS-EN (АЛС-ЕН) green-signal-count blocks
  IndicatorG1ModelID := Load('indicator_LS_G1_M.dmd');
  IndicatorG2ModelID := Load('indicator_LS_G2_M.dmd');
  IndicatorG3ModelID := Load('indicator_LS_G3_M.dmd');
  IndicatorG4ModelID := Load('indicator_LS_G4_M.dmd');

  // Standard ALS indicators
  IndicatorR_M_ModelID  := Load('indicator_LS_R_M.dmd');
  IndicatorY_M_ModelID  := Load('indicator_LS_Y_M.dmd');
  IndicatorW_M_ModelID  := Load('indicator_LS_W_M.dmd');
  IndicatorRY_M_ModelID := Load('indicator_LS_RY_M.dmd');

  // Gauge arrows.
  // These are deliberately loaded from newcab/Material #16.011, not from
  // dynamic/.  The newcab exports contain the same local pivot/orientation
  // as the gauge objects.  The old dynamic copies have a different baked
  // orientation, so they sink into the dial when rotated.
  arrowPath := RA3Root+'newcab\Material #16.011\';
  if FileExists(arrowPath + 'arrow_PM.dmd') then
    ArrowPMModelID := LoadModel(arrowPath + 'arrow_PM.dmd', 0, False)
  else
    ArrowPMModelID := Load('arrow_PM.dmd');
  if FileExists(arrowPath + 'arrow_TC1.dmd') then
    ArrowTC1ModelID := LoadModel(arrowPath + 'arrow_TC1.dmd', 0, False)
  else
    ArrowTC1ModelID := Load('arrow_TC1.dmd');
  if FileExists(arrowPath + 'arrow_TC2.dmd') then
    ArrowTC2ModelID := LoadModel(arrowPath + 'arrow_TC2.dmd', 0, False)
  else
    ArrowTC2ModelID := Load('arrow_TC2.dmd');
  if FileExists(arrowPath + 'arrow_TM.dmd') then
    ArrowTMModelID := LoadModel(arrowPath + 'arrow_TM.dmd', 0, False)
  else
    ArrowTMModelID := Load('arrow_TM.dmd');

  texPath := arrowPath + 'ra3_11_RGBA.bmp';
  if FileExists(texPath) then
    ArrowTextureID := PLoad(texPath, 0, -1);

  // Textures
  texPath := basePath + 'ra3_22_RGBA.bmp';
  if FileExists(texPath) then
    ControllerTextureID := PLoad(texPath, 0, -1);

  texPath := basePath + 'ra3_21_RGBA.bmp';
  if FileExists(texPath) then
    ALSTextureID := PLoad(texPath, 0, -1);
end;

function GearRoot:string; begin Result:=RA3Root+'gear01801\' end;
var BodyTags:array of Integer;
    ShaftMesh:array[0..1] of Integer;
    ShaftTexture:Integer;
    GearModels:array[5..8] of Integer;
    GearTex:array[4..5] of Integer;
    StepL,StepR:Double;
    DeploySteps:Boolean;
procedure InitLocoRA3;
var
  sr, sr2: TSearchRec;
  i: Integer;
  basePath, matPath, texPath: string;
begin
  if RA3_LocoInitialized then Exit;
  RA3_LocoInitialized := True;
  LoadMotion;MotionShell:=Moving[1,0];

  // Переход с loco/ на newmodel/ — обновлённая 3D-модель РА-3 (3 колесные пары
  // вместо 4, отдельных файлов телеги нет — она входит в main.dmd).
  basePath := RA3Root+'newmodel\';

  for i:=0 to 3 do begin
    WheelModelIDs[i]:=LoadModel(GearRoot+'6_'+IntToStr(i+11)+'.dmd',0,False);
    NewCabLog(Format('RA3 RRS wheelset %d model=%d',[i+1,WheelModelIDs[i]]))
  end;
  if FileExists(GearRoot+'6_0.dmd') then begin
    LoadTruckFrames(0,GearRoot);
    for i:=0 to 1 do if FileExists(GearRoot+'7_'+IntToStr(22+i)+'.dmd') then
      ShaftMesh[i]:=LoadModel(GearRoot+'7_'+IntToStr(22+i)+'.dmd',0,False);
    ShaftTexture:=PLoad(basePath+'Material #18\ra3_7_RGBA.bmp',0,-1);
    NewCabLog(Format('RA3 shafts=%d/%d tex=%d',[ShaftMesh[0],ShaftMesh[1],ShaftTexture]));
    TelegaMotorID:=LoadModel(GearRoot+'6_0.dmd',0,False);
    for i:=5 to 8 do GearModels[i]:=LoadModel(GearRoot+IntToStr(4+Ord(i>=7))+'_'+IntToStr(i)+'.dmd',0,False);
    for i:=4 to 5 do GearTex[i]:=PLoad(GearRoot+'ra3_'+IntToStr(i)+'_RGBA.bmp',0,-1);
    NewCabLog(Format('RA3 frame=%d steps=%d/%d guides=%d/%d',[TelegaMotorID,GearModels[5],GearModels[6],GearModels[7],GearModels[8]]))
  end;
  TelegaNemotorID := 0;

  // Текстура для wheelsets (берётся та же что у Material #15 main.dmd).
  texPath := RA3Root+'newmodel\Material #15\ra3_6_RGBA.bmp';
  if FileExists(texPath) then
    TelegaTextureID := PLoad(texPath, 0, -1);

  // -- KUZOVVNESH (внешний кузов, пивот Y=-1.198, Z=2.363) и пасс. двери --
  // Текстура у всех общая — Material #12.001\ra3_1_RGBA.bmp.
  KuzovVneshModelID := LoadModel(RA3Root+'newmodel\Material #12.001\KUZOVVNESH.dmd', 0, False);
  PassDoorLLModelID := LoadModel(RA3Root+'newmodel\Material #12.001\passdoor_ll.dmd', 0, False);
  PassDoorLRModelID := LoadModel(RA3Root+'newmodel\Material #12.001\passdoor_lr.dmd', 0, False);
  PassDoorRLModelID := LoadModel(RA3Root+'newmodel\Material #12.001\passdoor_rl.dmd', 0, False);
  PassDoorRRModelID := LoadModel(RA3Root+'newmodel\Material #12.001\passdoor_rr.dmd', 0, False);
  texPath := RA3Root+'newmodel\Material #12.001\ra3_1_RGBA.bmp';
  if FileExists(texPath) then begin
    KuzovVneshTextureID := PLoad(texPath, 0, -1);
    PassDoorTextureID   := KuzovVneshTextureID;
  end;

  SetLength(LocoModelIDs, 0);
  SetLength(LocoTextureIDs, 0);

  i := 0;

  if FindFirst(basePath + '*', faDirectory, sr) = 0 then
  begin
    repeat
      if (sr.Name <> '.') and (sr.Name <> '..') then
      begin
        matPath := basePath + sr.Name + '\';

        if not DirectoryExists(matPath) then
          Continue;

        // --- текстура ---
        texPath := '';
        if FileExists(matPath + 'ra3_1_RGBA.bmp') then texPath := matPath + 'ra3_1_RGBA.bmp'
        else if FileExists(matPath + 'ra3_2_RGBA.bmp') then texPath := matPath + 'ra3_2_RGBA.bmp'
        else if FileExists(matPath + 'ra3_3_RGBA.bmp') then texPath := matPath + 'ra3_3_RGBA.bmp'
        else if FileExists(matPath + 'ra3_4_RGBA.bmp') then texPath := matPath + 'ra3_4_RGBA.bmp'
        else if FileExists(matPath + 'ra3_5_RGBA.bmp') then texPath := matPath + 'ra3_5_RGBA.bmp'
        else if FileExists(matPath + 'ra3_6_RGBA.bmp') then texPath := matPath + 'ra3_6_RGBA.bmp'
        else if FileExists(matPath + 'ra3_7_RGBA.bmp') then texPath := matPath + 'ra3_7_RGBA.bmp'
        else if FileExists(matPath + 'ra3_8_RGBA.bmp') then texPath := matPath + 'ra3_8_RGBA.bmp'
        else if FileExists(matPath + 'ra3_9_RGBA.bmp') then texPath := matPath + 'ra3_9_RGBA.bmp'
        else if FileExists(matPath + 'ra3_10_RGBA.bmp') then texPath := matPath + 'ra3_10_RGBA.bmp'
        else if FileExists(matPath + 'ra3_11_RGBA.bmp') then texPath := matPath + 'ra3_11_RGBA.bmp'
        else if FileExists(matPath + 'ra3_12_RGBA.bmp') then texPath := matPath + 'ra3_12_RGBA.bmp'
        else if FileExists(matPath + 'ra3_13_RGBA.bmp') then texPath := matPath + 'ra3_13_RGBA.bmp'
        else if FileExists(matPath + 'ra3_14_RGBA.bmp') then texPath := matPath + 'ra3_14_RGBA.bmp'
        else if FileExists(matPath + 'ra3_15_RGBA.bmp') then texPath := matPath + 'ra3_15_RGBA.bmp'
        else if FileExists(matPath + 'ra3_16_RGBA.bmp') then texPath := matPath + 'ra3_16_RGBA.bmp'
        else if FileExists(matPath + 'ra3_17_RGBA.bmp') then texPath := matPath + 'ra3_17_RGBA.bmp'
        else if FileExists(matPath + 'ra3_18_RGBA.bmp') then texPath := matPath + 'ra3_18_RGBA.bmp';

        // --- загружаем ВСЕ .dmd ---
        if FindFirst(matPath + '*.dmd', faAnyFile, sr2) = 0 then
        begin
repeat
  // Пропускаем модели которые уже загружены явно с привязкой к пивоту:
  // wheelsets, KUZOVVNESH, passdoor_*. Они рисуются через DrawWheels /
  // DrawKuzovVnesh / DrawPassDoors с правильными Position3D.
  if SameText(sr.Name,'Material #23') then Continue;
  if ((TelegaMotorID<>0) and (SameText(sr.Name,'Material #15') or SameText(sr.Name,'Material #17'))) or (Pos('wheelset', LowerCase(sr2.Name)) > 0)
     or (Pos('kuzovvnesh', LowerCase(sr2.Name)) > 0)
     or (Pos('passdoor',  LowerCase(sr2.Name)) > 0) then
    Continue;

  SetLength(LocoModelIDs, Length(LocoModelIDs) + 1);
  SetLength(LocoTextureIDs, Length(LocoTextureIDs) + 1);

  LocoModelIDs[High(LocoModelIDs)] :=
    LoadModel(matPath + sr2.Name, 0, False);
  SetLength(BodyTags,Length(LocoModelIDs));
  if SameText(sr2.Name,'main.dmd') then begin
    if SameText(sr.Name,'Material #13.001') then BodyTags[High(BodyTags)]:=2;
    if SameText(sr.Name,'Material #14.001') then BodyTags[High(BodyTags)]:=3;
    if SameText(sr.Name,'Material #17.001') then BodyTags[High(BodyTags)]:=4;
    if SameText(sr.Name,'Material #18') and (LastPart[7]>0) and (ShaftMesh[0]<>0) and (ShaftMesh[1]<>0) then begin
      GearDetail:=LocoModelIDs[High(LocoModelIDs)];BodyTags[High(BodyTags)]:=7
    end
  end;
  if SameText(sr.Name,'Material #20') then NumberDecalID:=LocoModelIDs[High(LocoModelIDs)];

  if texPath <> '' then
    LocoTextureIDs[High(LocoTextureIDs)] :=
      PLoad(texPath, 0, -1)
  else
    LocoTextureIDs[High(LocoTextureIDs)] := 0;

until FindNext(sr2) <> 0;

          FindClose(sr2);
        end;

        Inc(i);
      end;
    until FindNext(sr) <> 0;

    FindClose(sr);
  end;
end;

{$I Middle01803.inc}
procedure InitWagonRA3;
var
  sr, sr2: TSearchRec;
  basePath, matPath, texPath: string;
  k: Integer;
  rgbaNames: array[1..18] of string;

function FindTexture(const path: string; const IsWheelset: Boolean): string;
var
  sr: TSearchRec;
begin
  Result := '';

  if FindFirst(path + '*.bmp', faAnyFile, sr) = 0 then
  begin
    repeat
      if IsWheelset then
      begin
        if Pos('wheelset', LowerCase(sr.Name)) > 0 then
        begin
          Result := path + sr.Name;
          Break;
        end;
      end
      else
      begin
        if Pos('rgba', LowerCase(sr.Name)) > 0 then
        begin
          Result := path + sr.Name;
          Break;
        end;
      end;

    until FindNext(sr) <> 0;

    FindClose(sr);
  end;
end;

  function LoadWagonModel(const fileName, tex: string): Integer;
  begin
    Result := LoadModel(fileName, 0, False);
  end;

begin
  if RA3_WagonInitialized then Exit;
  RA3_WagonInitialized := True;
  if RA3NumberSelected and LoadMiddle01803 then Exit;

RightDoorOffset := 0;
DoorForwardOffset := 0;
RightDoorsOpen := False;
LeftDoorOffset := 0;
LeftForwardOffset := 0;
LeftDoorsOpen := False;

  basePath := RA3Root+'wagon\';

  SetLength(WagonModelIDs, 0);
  SetLength(WagonTextureIDs, 0);

  WagonWheelsetID := 0;
  WagonWheelsetTextureID := 0;

  rgbaNames[1]  := 'ra3_1_RGBA.bmp';
  rgbaNames[2]  := 'ra3_2_RGBA.bmp';
  rgbaNames[3]  := 'ra3_3_RGBA.bmp';
  rgbaNames[4]  := 'ra3_4_RGBA.bmp';
  rgbaNames[5]  := 'ra3_5_RGBA.bmp';
  rgbaNames[6]  := 'ra3_6_RGBA.bmp';
  rgbaNames[7]  := 'ra3_7_RGBA.bmp';
  rgbaNames[8]  := 'ra3_8_RGBA.bmp';
  rgbaNames[9]  := 'ra3_9_RGBA.bmp';
  rgbaNames[10] := 'ra3_10_RGBA.bmp';
  rgbaNames[11] := 'ra3_11_RGBA.bmp';
  rgbaNames[12] := 'ra3_12_RGBA.bmp';
  rgbaNames[13] := 'ra3_13_RGBA.bmp';
  rgbaNames[14] := 'ra3_14_RGBA.bmp';
  rgbaNames[15] := 'ra3_15_RGBA.bmp';
  rgbaNames[16] := 'ra3_16_RGBA.bmp';
  rgbaNames[17] := 'ra3_17_RGBA.bmp';
  rgbaNames[18] := 'ra3_18_RGBA.bmp';

// === ДВЕРИ ===
SetLength(DoorModelIDs, 8);
SetLength(DoorPos, 8);

DoorModelIDs[0] := LoadModel(basePath + 'Material #4.004\doors\left1.dmd', 0, False);
DoorModelIDs[1] := LoadModel(basePath + 'Material #4.004\doors\left2.dmd', 0, False);
DoorModelIDs[2] := LoadModel(basePath + 'Material #4.004\doors\left2_1.dmd', 0, False);
DoorModelIDs[3] := LoadModel(basePath + 'Material #4.004\doors\left2_002.dmd', 0, False);

DoorModelIDs[4] := LoadModel(basePath + 'Material #4.004\doors\right1.dmd', 0, False);
DoorModelIDs[5] := LoadModel(basePath + 'Material #4.004\doors\right1_1.dmd', 0, False);
DoorModelIDs[6] := LoadModel(basePath + 'Material #4.004\doors\right2.dmd', 0, False);
DoorModelIDs[7] := LoadModel(basePath + 'Material #4.004\doors\right2_1.dmd', 0, False);

// координаты
DoorPos[0].x :=  1.54027; DoorPos[0].y := -10.364;  DoorPos[0].z := 2.72325;
DoorPos[1].x :=  1.54086; DoorPos[1].y := -9.72216; DoorPos[1].z := 2.73019;
DoorPos[2].x :=  1.53711; DoorPos[2].y := 10.3636;  DoorPos[2].z := 2.72394;
DoorPos[3].x :=  1.53756; DoorPos[3].y := 9.72142;  DoorPos[3].z := 2.73681;

DoorPos[4].x := -1.53711; DoorPos[4].y := -10.3636; DoorPos[4].z := 2.72394;
DoorPos[5].x := -1.53756; DoorPos[5].y := -9.72142; DoorPos[5].z := 2.73681;
DoorPos[6].x := -1.54086; DoorPos[6].y := 9.72214;  DoorPos[6].z := 2.73019;
DoorPos[7].x := -1.54027; DoorPos[7].y := 10.364;   DoorPos[7].z := 2.72325;

DoorTextureID := PLoad(
  RA3Root+'wagon\Material #4.004\ra3_27_RGBA.bmp',
  0, -1
);

  if FindFirst(basePath + '*', faDirectory, sr) = 0 then
  begin
    repeat
      if (sr.Name = '.') or (sr.Name = '..') then Continue;

      matPath := basePath + sr.Name + '\';
      if not DirectoryExists(matPath) then Continue;

      texPath := FindTexture(matPath, False);

      // --- wheelset отдельно ---
      if (WagonWheelsetID = 0) and FileExists(matPath + 'wheelset.dmd') then
      begin
        WagonWheelsetID := LoadModel(matPath + 'wheelset.dmd', 0, False);

        if texPath <> '' then
          WagonWheelsetTextureID := PLoad(texPath, 0, -1);
      end;

      // --- корпус вагона ---
      if FindFirst(matPath + '*.dmd', faAnyFile, sr2) = 0 then
      begin
        repeat
          if Pos('wheelset', LowerCase(sr2.Name)) > 0 then
            Continue;

          SetLength(WagonModelIDs, Length(WagonModelIDs) + 1);
          SetLength(WagonTextureIDs, Length(WagonTextureIDs) + 1);

          WagonModelIDs[High(WagonModelIDs)] :=
            LoadModel(matPath + sr2.Name, 0, False);

          if texPath <> '' then
            WagonTextureIDs[High(WagonTextureIDs)] :=
              PLoad(texPath, 0, -1)
          else
            WagonTextureIDs[High(WagonTextureIDs)] := 0;

        until FindNext(sr2) <> 0;

        FindClose(sr2);
      end;

    until FindNext(sr) <> 0;

    FindClose(sr);
  end;
end;

var
  NSVETOFORS_ADDR: Cardinal = $091D4EA8; // из ассемблера
  POEZD_PTR_ADDR: Cardinal = $0074B52C;

const
  POEZD_FIRST_WAGON_OFFSET = 108; // начальное смещение ebx от базы
  WAGON_STRIDE = 144;             // 0x90 байт на вагон

  // Смещения относительно ebx (указателя на текущий вагон)
  // ebx указывает на поле [+108] первого вагона
  // Позиции читаются как [ebx - 0x6C], [ebx - 0x64], [ebx - 0x2C]
  REL_OFF_X    = -$6C;  // -108 -> позиция X (double)
  REL_OFF_Y    = -$64;  // -100 -> позиция Y (double)
  REL_OFF_Z    = -$2C;  // -44  -> позиция Z (double)
  REL_OFF_ANGZ = -$14;  // -20  -> RotateZ (double)
  REL_OFF_PITCH= -$24;  // -36  -> RotateX/pitch (double)

function GetLocoAngleZ: Single;
begin
  // NSVETOFORS[584] для локомотива — или из LOCSECTIONS
  // *((double *)&U__VARIABLES____LOCSECTIONS + 61) — это RotateZ локомотива
  // Но проще взять U__VARIABLES____PREVLOKANGLEZDEG
  Result := PSingle(_addrLocoAngle)^;  // off_74B4F4 = PREVLOKANGLEZDEG (нужно уточнить)
end;

function GetWagonAngleZ(wagonIdx: Integer): Single;
var
  i: Integer;
begin
  i := wagonIdx + 1;
  // 584 = offset AngleZ (градусы) внутри NSVETOFORS
  Result := PDouble(NSVETOFORS_ADDR + Cardinal(144 * i + 584))^;
end;

var targetDoor: Single;
const
  WAGON_CENTER_OFFSET_X: Single = 0.0;
  WAGON_CENTER_OFFSET_Y: Single = 0.0;
  WAGON_CENTER_OFFSET_Z: Single = 0.0;
var
  targetSide, targetForward: Single;
var
  baseX, baseY, baseZ: Single;

var DoorL,DoorR:Double;
    GearTick:Cardinal;
var DoorStage:Integer;
procedure StepGear;
var tick:Cardinal;dt,h:Double;j,last:Integer;live:Boolean;
 procedure MoveLeaf(var a,warning:Double;opening:Boolean);
 var travelTime:Double;
 begin
   if opening then begin warning:=0;a:=a+dt/3.5 end
   else if a>0 then begin
     // Two seconds of warning precede closure. Obstruction reopens
     // the door and starts a fresh warning before the next attempt.
     travelTime:=Max(0.0,dt-Max(0.0,2.0-warning));
     warning:=warning+dt;
     a:=a-travelTime/3.5;
     if a<=0 then warning:=0
   end;
   if a<0 then a:=0;
   if a>1 then a:=1;
 end;
 function Ease(x:Double):Double;
 begin
   if x>1 then x:=1;
   if x<0 then x:=0;
   Result:=x*x*(3-2*x)
 end;
begin
 tick:=GetTickCount;
 if (GearTick=0) or (tick<GearTick) then dt:=0 else dt:=(tick-GearTick)*0.001;
 GearTick:=tick;
 if dt>0.15 then dt:=0.15;
 WheelRotation:=WheelRotation+ReadLineSpeed*dt*180/(0.43*Pi);
 WheelRotation:=WheelRotation-360*Trunc(WheelRotation/360);
 WagonWheelRotation:=WheelRotation;
 for j:=1 to MotorCount(RA3Cars+1) do DieselPhase[j]:=Frac(DieselPhase[j]/(2*Pi)+PackRPM(j)*dt/60)*2*Pi;
 for j:=0 to 1 do ServiceAngle[j]:=ServiceAngle[j]+EnsureRange(Ord(ServiceOpen[j])*86-ServiceAngle[j],-95*dt,95*dt);
 PassageAngle:=PassageAngle+EnsureRange(Ord(PassageOpen)*88-PassageAngle,-95*dt,95*dt);
 WindowSlide:=WindowSlide+EnsureRange(Ord(WindowOpen)*0.46-WindowSlide,-0.36*dt,0.36*dt);
 if (BladeSpeed>0) or (BladePhase>0) then begin
   BladePhase:=BladePhase+dt*IfThen(BladeSpeed=2,1.05,0.56);
   if BladePhase>=1 then begin
     if BladeSpeed=0 then BladePhase:=0 else BladePhase:=BladePhase-1
   end
 end;
 BladeAngle:=34*(1-Cos(2*Pi*BladePhase));
 j:=Ord(Network.CabIndex=0);
 DoorsUnsafe:=ServiceOpen[0] or ServiceOpen[1] or (ServiceAngle[0]+ServiceAngle[1]>0.01)
   or StoredOpen[j,0] or StoredOpen[j,1] or (StoredService[j,0]+StoredService[j,1]>0.01);
 last:=EnsureRange(RA3Cars,1,64);h:=dt;
 for j:=0 to last do with DoorMotion[j] do begin
   live:=Nodes[j].Connected and (Nodes[j].U110>77);
   if live and (Nodes[0].Converter or Nodes[last].Converter) then
     FanRPM[j]:=FanRPM[j]+(480-FanRPM[j])*(1-Exp(-h/1.6))
   else FanRPM[j]:=FanRPM[j]*Exp(-h/2.7);
   FanPhase[j]:=Frac(FanPhase[j]/360+FanRPM[j]*h/60)*360;
   dt:=h*Ord(live)*EnsureRange(Nodes[j].Main/6.5,0.0,1.0);
   if DeploySteps and LeftDoorsOpen then sl:=Min(0.17,sl+dt*0.085)
   else if l<=0 then sl:=Max(0.0,sl-dt*0.085);
   if DeploySteps and RightDoorsOpen then sr:=Min(0.17,sr+dt*0.085)
   else if r<=0 then sr:=Max(0.0,sr-dt*0.085);
   // Wait for the footboard before opening. Never close a door just because steps were enabled.
   if not LeftDoorsOpen or not DeploySteps or (sl>=0.17) then MoveLeaf(l,warnL,LeftDoorsOpen or (Nodes[j].ObstructL and (l>0)));
   if not RightDoorsOpen or not DeploySteps or (sr>=0.17) then MoveLeaf(r,warnR,RightDoorsOpen or (Nodes[j].ObstructR and (r>0)));
   outL:=LOCO_DOOR_X_MAX*Ease(l*7);outR:=LOCO_DOOR_X_MAX*Ease(r*7);
   sideL:=LOCO_DOOR_SIDE_MAX*Ease((l*7-1)/6);sideR:=LOCO_DOOR_SIDE_MAX*Ease((r*7-1)/6);
   DoorsUnsafe:=DoorsUnsafe or (l+r+sl+sr>0)
 end;
 DoorL:=DoorMotion[0].l;DoorR:=DoorMotion[0].r;
 StepL:=DoorMotion[0].sl;StepR:=DoorMotion[0].sr;
 LeftForwardOffset:=DOOR_FORWARD_MAX*Ease(DoorL*7);
 DoorForwardOffset:=DOOR_FORWARD_MAX*Ease(DoorR*7);
 LeftDoorOffset:=DOOR_SIDE_MAX*Ease((DoorL*7-1)/6);
 RightDoorOffset:=DOOR_SIDE_MAX*Ease((DoorR*7-1)/6);
 LocoLeftDoorXOut:=LOCO_DOOR_X_MAX*Ease(DoorL*7);
 LocoRightDoorXOut:=LOCO_DOOR_X_MAX*Ease(DoorR*7);
 LocoLeftDoorSide:=LOCO_DOOR_SIDE_MAX*Ease((DoorL*7-1)/6);
 LocoRightDoorSide:=LOCO_DOOR_SIDE_MAX*Ease((DoorR*7-1)/6);
 if DoorStage<>Ord(DoorL=1)+2*Ord(DoorR=1)+4*Ord(DoorL+DoorR+StepL+StepR>0) then begin
   DoorStage:=Ord(DoorL=1)+2*Ord(DoorR=1)+4*Ord(DoorL+DoorR+StepL+StepR>0);
   NewCabLog(Format('RA3 doors stage=%d L=%.2f/%.2f R=%.2f/%.2f steps=%.2f/%.2f',[DoorStage,LocoLeftDoorXOut,LocoLeftDoorSide,LocoRightDoorXOut,LocoRightDoorSide,StepL,StepR]))
 end
end;
procedure DrawFrontSign; forward;
procedure DrawLocoRA3; forward;
procedure DrawTelega; forward;
procedure DrawWheels; forward;

procedure DrawParkedDesk; forward;
procedure DrawTailCab;
var dx,dy:Single;
begin
 dx:=LocoLeftDoorXOut;dy:=LocoLeftDoorSide;
 LocoLeftDoorXOut:=LocoRightDoorXOut;LocoLeftDoorSide:=LocoRightDoorSide;
 LocoRightDoorXOut:=dx;LocoRightDoorSide:=dy;
 WheelRotation:=-WheelRotation;
 try
   tailPass:=True;
   glPushMatrix;
   try
     BodyPose;DrawLocoRA3;
     if not InnerHead and (RenderCar<>Network.CabIndex) then DrawParkedDesk
   finally glPopMatrix end;
   DrawTelega;DrawWheels
 finally
   tailPass:=False;
   WheelRotation:=-WheelRotation;
   LocoRightDoorXOut:=LocoLeftDoorXOut;LocoRightDoorSide:=LocoLeftDoorSide;
   LocoLeftDoorXOut:=dx;LocoLeftDoorSide:=dy;
 end
end;

function CarOutsideView:Boolean;
const radius=16.0;
var m,p:array[0..15] of Single;
    x,y,z:Single;
begin
 Result:=False;
 if not renderPBR or (RenderCar=Network.CabIndex) then Exit;
 glGetFloatv(GL_PROJECTION_MATRIX,@p[0]);
 if (p[11]<>-1) or (p[15]<>0) or (p[8]<>0) or (p[9]<>0) or
    (p[1]<>0) or (p[4]<>0) or (p[3]<>0) or (p[7]<>0) or
    (p[12]<>0) or (p[13]<>0) then Exit;
 glGetFloatv(GL_MODELVIEW_MATRIX,@m[0]);
 // Rigid car transform, including host pitch and track curvature.
 // Keep a generous sphere around the body, running gear and lamp halos.
 if (m[15]<>1) or (Abs(Sqr(m[0])+Sqr(m[1])+Sqr(m[2])-1)>0.001) or
    (Abs(Sqr(m[4])+Sqr(m[5])+Sqr(m[6])-1)>0.001) or
    (Abs(Sqr(m[8])+Sqr(m[9])+Sqr(m[10])-1)>0.001) then Exit;
 x:=m[12]+2*m[8];y:=m[13]+2*m[9];z:=m[14]+2*m[10];
 Result:=(z>radius) or (Abs(x*p[0])+z>radius*Sqrt(1+Sqr(p[0]))) or
         (Abs(y*p[5])+z>radius*Sqrt(1+Sqr(p[5])))
end;

procedure DrawWagonRA3;
var
  w, i, cars: Integer;
  prevX,prevY,segLen,spacing:Double;
  wagonAngZ: Single;
  locoAngZ, wagAng, diff: Double;
  locoX, locoY, locoZ: Double;
  wagX, wagY, wagZ, wagPitch: Double;
  dx, dy, cosA, sinA: Double;
  localX, localY, relZ: Single;
  poezdBase, ebxAddr, locsecPtr: Cardinal;
  speed: Single;
  shakeX, shakeY, shakeZ, shakeAng: Single;
  shakeTime: Double;
  shakeIntensity: Single;

  baseX, baseY, baseZ: Single;

  procedure DrawModelSafe(ModelID, TexID: Integer);
  begin
    if ModelID = 0 then Exit;

    BeginObj3D;
      Position3D(localX + shakeX, localY + shakeY, relZ + shakeZ);
      RotateZ(wagonAngZ + shakeAng);
      RotateX(wagPitch);
      Position3D(WAGON_CENTER_OFFSET_X, WAGON_CENTER_OFFSET_Y, WAGON_CENTER_OFFSET_Z);

      if TexID <> 0 then
        SetTexture(TexID);

      PDraw(ModelID, 0, False);
  if HoverMode and (((ModelID=ButtonRBModelID) and HoveredRB and not HoveredRBP)
     or ((ModelID=ButtonRBPModelID) and HoveredRBP) or ((ModelID=ButtonRBSModelID) and HoveredRBS)) then
    HighlightControl(ModelID,1,IsKeyDownEx(VK_LBUTTON));
    EndObj3D;
  end;

  procedure DrawWheelset(offsetY: Single);
  begin
    if WagonWheelsetID = 0 then Exit;

    BeginObj3D;
      Position3D(localX, localY, relZ);
      RotateZ(wagonAngZ);
      RotateX(wagPitch);

      Position3D(WAGON_WS_X, offsetY, WAGON_WS_Z);
      RotateX(WagonWheelRotation);

      if WagonWheelsetTextureID <> 0 then
        SetTexture(WagonWheelsetTextureID);

      PDraw(WagonWheelsetID, 0, False);
    EndObj3D;
  end;

begin


  poezdBase := PCardinal(POEZD_PTR_ADDR)^;
  if poezdBase = 0 then Exit;

  locsecPtr := PCardinal(_addrLocSecPtrSlot)^;
  if locsecPtr = 0 then Exit;

  locoAngZ := PDouble(_addrLocoAngZ)^;
  locoX := PDouble(locsecPtr + 24)^;
  locoY := PDouble(locsecPtr + 32)^;
  locoZ := PDouble(locsecPtr + 40)^;

  cosA := Cos(locoAngZ * Pi / 180.0);
  sinA := Sin(locoAngZ * Pi / 180.0);

  speed := Abs(StrToFloatDef(GetSpeed, 0));
  shakeTime := GetTickCount / 1000.0;

  cars:=GetWagonCount;
  if RA3NumberSelected and (cars>=1) and (cars<=64) then RA3Cars:=cars;
  prevX:=0;prevY:=0;
  for w := 0 to cars - 1 do
  begin
    ebxAddr := poezdBase + 108 + Cardinal(w) * 144;

    wagPitch := PDouble(ebxAddr - $24)^;
    if Abs(wagPitch)>15 then wagPitch:=0;

    wagX := PDouble(ebxAddr - $6C)^;
    wagY := PDouble(ebxAddr - $64)^;
    wagZ := PDouble(ebxAddr - $2C)^;

    wagAng := PDouble(ebxAddr - $14)^;

    diff := wagAng - locoAngZ;
    while diff > 180 do diff := diff - 360;
    while diff < -180 do diff := diff + 360;
    wagonAngZ := diff;

    dx := wagX - locoX;
    dy := wagY - locoY;

    localX := dx * cosA - dy * sinA;
    localY := dx * sinA + dy * cosA;
    if RA3NumberSelected then begin
      // Retain track curvature while enforcing centre distances from RRS 018.
      dx:=localX-prevX;dy:=localY-prevY;
      segLen:=Sqrt(dx*dx+dy*dy);
      spacing:=CarHalfLength(w,cars)+CarHalfLength(w+1,cars);
      if cars=TrainLast then spacing:=spacing+CarState[w].Travel-CarState[w+1].Travel;
      if segLen<0.001 then begin
        if (w>=64) or not RailFit[w+1].Valid then Exit;
        segLen:=1
      end;
      localX:=prevX+spacing*dx/segLen;localY:=prevY+spacing*dy/segLen;
      prevX:=localX;prevY:=localY
    end;
    if diagnose and (pFrame=1200) then NewCabLog(Format('wagon %d local=%.2f %.2f height=%.3f pitch=%.3f yaw=%.2f',[w,localX,localY,wagZ-locoZ,wagPitch,diff]));
    relZ:=wagZ-locoZ;
    if Abs(relZ)>25 then relZ:=0;

    RenderCar:=Min(w+1,64);
    with DoorMotion[RenderCar] do begin
      LocoLeftDoorXOut:=outL;LocoRightDoorXOut:=outR;
      LocoLeftDoorSide:=sideL;LocoRightDoorSide:=sideR;
      StepL:=sl;StepR:=sr
    end;
    if RA3NumberSelected and (cars<=64) and RailFit[RenderCar].Valid then
      with RailFit[RenderCar] do begin
        // The host already pitches the whole consist about the leading car.
        // Use the same rail datum for every vehicle, including the rear cab.
        localX:=Lateral;localY:=Along;relZ:=Height;wagonAngZ:=Heading;wagPitch:=Slope
      end;
    if RA3NumberSelected and (MotorIndex(RenderCar,cars) in [3,4]) then begin
      BeginObj3D;
      try
        InnerHead:=True;
        if RailFit[0].Valid and RailFit[RenderCar].Valid then glRotatef(RA3ParentPitch,1,0,0);
        Position3D(localX,localY,relZ);RotateZ(wagonAngZ);RotateX(wagPitch);
        if CarOutsideView then Continue;
        if MotorIndex(RenderCar,cars)=3 then begin RotateZ(180);DrawTailCab end
        else begin
          glPushMatrix;try BodyPose;DrawLocoRA3 finally glPopMatrix end;
          DrawTelega;DrawWheels
        end
      finally InnerHead:=False;EndObj3D end;
      Continue
    end;
    if RA3NumberSelected and (w=cars-1) then begin
      TailX:=localX;TailY:=localY;TailZ:=relZ;TailHeading:=wagonAngZ;TailGrade:=wagPitch;
      ParentAdjust:=0;TailKnown:=True;
      if (cars<=64) and RailFit[0].Valid and RailFit[RenderCar].Valid then ParentAdjust:=RA3ParentPitch;
      BeginObj3D;
      try
        if (cars<=64) and RailFit[0].Valid and RailFit[RenderCar].Valid then
         glRotatef(RA3ParentPitch,1,0,0);
       Position3D(localX,localY,relZ);RotateZ(wagonAngZ);RotateX(wagPitch);RotateZ(180);
        if not CarOutsideView then DrawTailCab
      finally EndObj3D end;
      Continue
    end;
    shakeIntensity := speed / 400.0;
    if shakeIntensity > 0.03 then shakeIntensity := 0.03;

    shakeX := Sin(shakeTime * (7.3 + w * 2.1) + w * 17.0) * shakeIntensity;
    shakeY := 0;
    shakeZ := 0;
    shakeAng := Sin(shakeTime * (6.4 + w * 1.5) + w * 13.0) * shakeIntensity * 15.0;

    // =========================
    // ДВЕРИ
    // =========================
    if Length(midParts)>0 then begin
      BeginObj3D;
      try
       if (cars<=64) and RailFit[0].Valid and RailFit[RenderCar].Valid then
         glRotatef(RA3ParentPitch,1,0,0);
       Position3D(localX,localY,relZ);RotateZ(wagonAngZ);RotateX(wagPitch);
       if not CarOutsideView then begin middlePass:=True;DrawMiddle01803 end
      finally middlePass:=False;EndObj3D end;
      Continue
    end;
    for i := 0 to High(DoorModelIDs) do
    begin
      if DoorModelIDs[i] = 0 then Continue;

      BeginObj3D;
      Position3D(localX+shakeX,localY,relZ);
      RotateZ(wagonAngZ+shakeAng);
      RotateX(wagPitch);

      baseX := DoorPos[i].x;
      baseY := DoorPos[i].y;
      baseZ := DoorPos[i].z;

      if i < 4 then
      begin
        baseX := baseX + DoorForwardOffset;
        baseY := baseY + DOOR_Y_DIR[i] * RightDoorOffset;
      end
      else
      begin
        baseX := baseX - LeftForwardOffset;
        baseY := baseY + DOOR_Y_DIR[i] * LeftDoorOffset;
      end;

      Position3D(baseX, baseY, baseZ);

      if DoorTextureID <> 0 then
        SetTexture(DoorTextureID);

      PDraw(DoorModelIDs[i], 0, False);
      EndObj3D;
    end;

    // модели вагона
    for i := 0 to High(WagonModelIDs) do
      DrawModelSafe(WagonModelIDs[i], WagonTextureIDs[i]);

    // колесные пары
    DrawWheelset(WAGON_WS_Y_1);
    DrawWheelset(WAGON_WS_Y_2);
    DrawWheelset(WAGON_WS_Y_3);
    DrawWheelset(WAGON_WS_Y_4);

  end;
end;

procedure InitCabRA3;
var
  i: Integer;
  basePath, matPath, modelPath, texPath: string;
begin
  if RA3_CabInitialized then Exit;
  RA3_CabInitialized := True;

  basePath := RA3Root+'cab\material';

  for i := 0 to 7 do
  begin
    CabModelIDs[i] := 0;
    CabTextureIDs[i] := 0;

    matPath := basePath + IntToStr(i) + '\';

    if not DirectoryExists(matPath) then
      Continue;

    modelPath := matPath + 'main.dmd';
    if FileExists(modelPath) then
      CabModelIDs[i] := LoadModel(modelPath, 0, False);

    texPath := '';
    if FileExists(matPath + 'ra3_19_RGBA.bmp') then texPath := matPath + 'ra3_19_RGBA.bmp'
    else if FileExists(matPath + 'ra3_20_RGBA.bmp') then texPath := matPath + 'ra3_20_RGBA.bmp'
    else if FileExists(matPath + 'ra3_21_RGBA.bmp') then texPath := matPath + 'ra3_21_RGBA.bmp'
    else if FileExists(matPath + 'ra3_22_RGBA.bmp') then texPath := matPath + 'ra3_22_RGBA.bmp'
    else if FileExists(matPath + 'ra3_23_RGBA.bmp') then texPath := matPath + 'ra3_23_RGBA.bmp'
    else if FileExists(matPath + 'ra3_20_RGBA.png') then texPath := matPath + 'ra3_20_RGBA.png'
    else if FileExists(matPath + 'ra3_20_RGBA.jpg') then texPath := matPath + 'ra3_20_RGBA.jpg';

    if texPath <> '' then
      CabTextureIDs[i] := PLoad(texPath, 0, -1);
  end;
end;

// ============================================================================
// NEWCAB — парсер objects_data.txt + загрузчик моделей
// ============================================================================

// Имена которые УЖЕ обрабатываются в существующем коде (dynamic) с собственной
// hover-логикой и/или анимацией — пропускаем при загрузке newcab чтобы не было
// двойного рендера.
function IsNewCabHandledExternally(const N: AnsiString): Boolean;
begin
  Result :=
       (N = 'controller_driver')
    or (N = 'controller_braking')
    or (N = 'button_RB')
    or (N = 'button_RBP')
    or (N = 'button_RBS')
    or (N = 'arrow_PM')
    or (N = 'arrow_PM.001')
    or (N = 'arrow_TC1')
    or (N = 'arrow_TC2')
    or (N = 'display_BLOK') // DrawBLOCK supplies the live surface
    or (N = 'arrow_TM');


end;

// Определяем тип элемента по префиксу имени.
function NewCabItemTypeFromName(const N: AnsiString): TNewCabItemType;
begin
  if Pos(AnsiString('button_'), N) = 1 then Result := nciButton
  else if Pos(AnsiString('buttonindicator_'), N) = 1 then Result := nciButton
  else if Pos(AnsiString('toggle_'), N) = 1  then Result := nciToggle
  else if Pos(AnsiString('dimmer_'), N) = 1  then Result := nciDimmer
  else if Pos(AnsiString('azv_'), N) = 1     then Result := nciAzv
  else if Pos('cap_',N)=1 then Result:=nciToggle
  else if Pos(AnsiString('key_'), N) = 1     then Result := nciKey
  else Result := nciGeneric;
end;

// Парсим строку "key: value" возвращаем value (с подрезанием пробелов).
function ExtractAfterColon(const Line: AnsiString): AnsiString;
var
  p: Integer;
begin
  p := Pos(AnsiString(':'), Line);
  if p = 0 then begin Result := ''; Exit; end;
  Result := Copy(Line, p + 1, MaxInt);
  // trim leading/trailing whitespace + CR
  while (Length(Result) > 0) and (Result[1] in [' ', #9, #13]) do Delete(Result, 1, 1);
  while (Length(Result) > 0) and (Result[Length(Result)] in [' ', #9, #13]) do
    SetLength(Result, Length(Result) - 1);
end;

// "1.2345" > 1.2345 (всегда точка как разделитель, как в objects_data.txt).
function ParseFloatDot(const S: AnsiString): Single;
var
  fs: TFormatSettings;
begin
{$IF DECLARED(FormatSettings)}
  fs := FormatSettings;
{$ELSE}
  GetLocaleFormatSettings(0, fs);
{$IFEND}
  fs.DecimalSeparator := '.';
  Result := StrToFloatDef(string(S), 0.0, fs);
end;

// Прочитать UTF-8/ASCII текстовый файл целиком в AnsiString — байт-в-байт.
// objects_data.txt после latinization русских имён состоит только из ASCII,
// так что AnsiString сравнения работают напрямую.
function LoadTextFileBytes(const FileName: string): AnsiString;
var
  fs: TFileStream;
  n: Integer;
begin
  Result := '';
  if not FileExists(FileName) then Exit;
  fs := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
  try
    n := fs.Size;
    if n <= 0 then Exit;
    SetLength(Result, n);
    fs.ReadBuffer(Result[1], n);
  finally
    fs.Free;
  end;
end;

// Разбиение содержимого objects_data.txt на строки по CR/LF.
procedure SplitLinesAnsi(const S: AnsiString; out Lines: array of AnsiString;
                         var LinesCount: Integer);
var
  i, start: Integer;
  cap: Integer;
begin
  LinesCount := 0;
  cap := Length(Lines);
  start := 1;
  for i := 1 to Length(S) do
  begin
    if (S[i] = #10) or (S[i] = #13) then
    begin
      if i > start then
      begin
        if LinesCount < cap then
          Lines[LinesCount] := Copy(S, start, i - start);
        Inc(LinesCount);
      end;
      start := i + 1;
    end;
  end;
  if start <= Length(S) then
  begin
    if LinesCount < cap then
      Lines[LinesCount] := Copy(S, start, Length(S) - start + 1);
    Inc(LinesCount);
  end;
end;

// Преобразование UTF-8 (как лежит в objects_data.txt) в текущую системную ANSI
// кодировку (Win-1251 для русской локали). Это нужно потому что файловые
// имена кириллицей на NTFS пишутся через UTF-16, и при доступе через ANSI API
// (Delphi 2007 string = AnsiString) Windows конвертирует через текущий
// codepage. Если оставить UTF-8 байты — `FileExists` / `LoadModel` не найдут
// файл с русским именем.
function Utf8ToAnsiCp(const s: AnsiString): AnsiString;
var
  ws: WideString;
begin
  if s = '' then
  begin
    Result := '';
    Exit;
  end;
  ws := UTF8Decode(s);
  // Если строка не валидный UTF-8 (например, чисто ASCII с одним
  // hi-bit байтом), UTF8Decode вернёт ''. Тогда оставляем оригинал —
  // он уже в Win-1251 / ASCII.
  if ws = '' then
  begin
    Result := s;
    Exit;
  end;
  Result := AnsiString(ws);
end;

// Финализирует ранее накопленный блок (curName/...) и добавляет его в NewCabItems
// если имя валидное и не помечено как "обрабатывается извне".
procedure FlushNewCabBlock(const curName: AnsiString;
                           const curMatFolder: AnsiString;
                           curX, curY, curZ: Single;
                           curHas: Boolean);
var
  cur: TNewCabItem;
  nameAnsi, folderAnsi: AnsiString;
begin
  if not curHas then Exit;
  if curName = '' then Exit;
  if curMatFolder = '' then Exit;

  // UTF-8 > Win-1251 для совместимости с FindFirst/FileExists/LoadModel.
  nameAnsi   := Utf8ToAnsiCp(curName);
  folderAnsi := Utf8ToAnsiCp(curMatFolder);

  if IsNewCabHandledExternally(nameAnsi) then Exit;

  FillChar(cur, SizeOf(cur), 0);
  cur.Name           := nameAnsi;
  cur.MaterialFolder := folderAnsi;
  cur.X              := curX;
  cur.Y              := curY;
  cur.Z              := curZ;
  cur.BaseZ          := curZ;
  cur.ItemType       := NewCabItemTypeFromName(nameAnsi);
  cur.ModelID        := 0;
  cur.TextureID      := 0;

  SetLength(NewCabItems, Length(NewCabItems) + 1);
  NewCabItems[High(NewCabItems)] := cur;
end;

// Парсим objects_data.txt и заполняем NewCabItems. Поля name + material_folder
// + x/y/z обязательны; original_name / texture / bmp_tex просто игнорируем
// (они для информации Blender-экспорта).
//
// ПАРСИНГ НЕ ЗАВИСИТ ОТ ПУСТЫХ СТРОК между блоками — мой SplitLinesAnsi не
// эмитит их (CRLF трактуется как один разделитель). Поэтому фиксируем блок
// при ВСТРЕЧЕ следующего "name:" — это надёжнее.
procedure LoadNewCabObjectsData(const FileName: string);
var
  raw: AnsiString;
  Lines: array of AnsiString;
  LinesCount, i: Integer;
  curName: AnsiString;
  curMatFolder: AnsiString;
  curX, curY, curZ: Single;
  curHas: Boolean;
  key, val: AnsiString;
  p: Integer;
begin
  raw := LoadTextFileBytes(FileName);
  if raw = '' then Exit;

  SetLength(Lines, Length(raw) div 4 + 16);
  LinesCount := 0;
  SplitLinesAnsi(raw, Lines, LinesCount);

  curName       := '';
  curMatFolder  := '';
  curX := 0; curY := 0; curZ := 0;
  curHas        := False;

  for i := 0 to LinesCount - 1 do
  begin
    if Length(Lines[i]) = 0 then Continue;

    p := Pos(AnsiString(':'), Lines[i]);
    if p = 0 then Continue;
    key := Copy(Lines[i], 1, p - 1);
    val := ExtractAfterColon(Lines[i]);

    if key = 'name' then
    begin
      // Перед началом нового блока — финализируем предыдущий.
      FlushNewCabBlock(curName, curMatFolder, curX, curY, curZ, curHas);

      curName       := val;
      curMatFolder  := '';
      curX := 0; curY := 0; curZ := 0;
      curHas        := True;
    end
    else if key = 'material_folder' then
      curMatFolder := val
    else if key = 'x' then
      curX := ParseFloatDot(val)
    else if key = 'y' then
      curY := ParseFloatDot(val)
    else if key = 'z' then
      curZ := ParseFloatDot(val);
    // 'original_name', 'texture', 'bmp_tex' — игнорируем
  end;

  // Финализируем последний блок (после последнего "name:" нет следующего).
  FlushNewCabBlock(curName, curMatFolder, curX, curY, curZ, curHas);
end;

// Поиск/загрузка текстуры в указанной папке материала. Так как имена .bmp
// в каждой папке разные (ra3_8_RGBA.bmp, ra3_11_RGBA.bmp, display_MFDU_RGBA.bmp,
// и т.д.), ищем ПЕРВЫЙ .bmp/.jpg/.png в папке через FindFirst. Кэшируем
// результат в NewCabFolderTex, чтобы не вызывать LoadTextureFromFile много раз
// для одной и той же папки.
function GetOrLoadFolderTex(const BasePath: string;
                            const Folder: AnsiString): Integer;
var
  i: Integer;
  matPath: string;
  sr: TSearchRec;
  patterns: array[0..3] of string;
  k: Integer;
begin
  // Поиск в кэше
  for i := 0 to High(NewCabFolderTex) do
    if NewCabFolderTex[i].Folder = Folder then
    begin
      Result := NewCabFolderTex[i].TexID;
      Exit;
    end;

  Result  := 0;
  matPath := BasePath + string(Folder) + '\';

  patterns[0] := '*.bmp';
  patterns[1] := '*.jpg';
  patterns[2] := '*.jpeg';
  patterns[3] := '*.png';

  for k := Low(patterns) to High(patterns) do
  begin
    if FindFirst(matPath + patterns[k], faAnyFile, sr) = 0 then
    begin
      try
        Result := PLoad(matPath + sr.Name, 0, -1);
      finally
        FindClose(sr);
      end;
      if Result <> 0 then Break;
    end;
  end;

  // В кэш — даже если 0 (чтобы не пытаться грузить много раз для папки без bmp).
  SetLength(NewCabFolderTex, Length(NewCabFolderTex) + 1);
  NewCabFolderTex[High(NewCabFolderTex)].Folder := Folder;
  NewCabFolderTex[High(NewCabFolderTex)].TexID  := Result;
end;

// Проверка: есть ли уже NewCabItems с таким (Folder, Name).
function FindNewCabItemIdx(const Folder, Name: AnsiString): Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to High(NewCabItems) do
    if (NewCabItems[i].MaterialFolder = Folder) and (NewCabItems[i].Name = Name) then
    begin
      Result := i;
      Exit;
    end;
end;

// Простой логгер для диагностики newcab. Пишет в newcab.log.
procedure NewCabLog(const Msg: AnsiString);
const
  LogPath = 'newcab.log';
var
  fs: TFileStream;
  full: AnsiString;
begin
  full := Msg + #13#10;
  try
    if FileExists(LogPath) then
      fs := TFileStream.Create(LogPath, fmOpenWrite or fmShareDenyNone)
    else
      fs := TFileStream.Create(LogPath, fmCreate or fmShareDenyNone);
    try
      fs.Position := fs.Size;
      if Length(full) > 0 then
        fs.WriteBuffer(full[1], Length(full));
    finally
      fs.Free;
    end;
  except
    // log не критичен
  end;
end;

var Captured:Integer=-1;
{$I RA3Pick.inc}
procedure InitNewCabRA3;
function BasePath:string; begin Result:=RA3Root+'newcab\' end;
var
  i: Integer;
  modelPath, matPath: string;
  srDir, sr: TSearchRec;
  dmdName: AnsiString;
  folderName: AnsiString;
  itemIdx: Integer;
  newItem: TNewCabItem;
  loadedCount, totalCount, withCoordsCount: Integer;
begin
  if RA3_NewCabInitialized then Exit;
  RA3_NewCabInitialized := True;

  if FileExists('newcab.log') then
    DeleteFile('newcab.log');

  NewCabLog('=== InitNewCabRA3 start ===');
  NewCabLog(AnsiString('BasePath: ') + AnsiString(BasePath));

  if not DirectoryExists(BasePath) then
  begin
    NewCabLog('!! BasePath does NOT exist — abort.');
    Exit;
  end;

  SetLength(NewCabItems, 0);
  SetLength(NewCabFolderTex, 0);

  // 1) Парсим координаты + типы + папку материала из objects_data.txt
  LoadNewCabObjectsData(BasePath + 'objects_data.txt');
  NewCabLog(AnsiString('After parse objects_data.txt: NewCabItems = ')
            + AnsiString(IntToStr(Length(NewCabItems))));

  SetLength(PickMeshes,Length(NewCabItems));
  // 2) Для каждого item грузим .dmd и текстуру (по имени папки).
  loadedCount := 0;
  for i := 0 to High(NewCabItems) do
  begin
    modelPath := BasePath + string(NewCabItems[i].MaterialFolder)
                          + '\' + string(NewCabItems[i].Name) + '.dmd';
    if FileExists(modelPath) then
    begin
      NewCabItems[i].ModelID := LoadModel(modelPath, 0, False);
      if NewCabItems[i].ItemType<>nciGeneric then
        ReadPickMesh(PickMeshes[i],NewCabItems[i].Name,modelPath);
      if NewCabItems[i].ModelID <> 0 then Inc(loadedCount) else NewCabLog('RA3 unavailable: '+NewCabItems[i].Name);
    end
    else
    begin
      NewCabItems[i].ModelID := 0;
      NewCabLog(AnsiString('  miss .dmd: ') + AnsiString(modelPath));
    end;

    NewCabItems[i].TextureID := GetOrLoadFolderTex(BasePath,
                                                    NewCabItems[i].MaterialFolder);
  end;
  NewCabLog(AnsiString('Loaded from objects_data.txt: ')
            + AnsiString(IntToStr(loadedCount)) + AnsiString('/')
            + AnsiString(IntToStr(Length(NewCabItems))));
  withCoordsCount := Length(NewCabItems);

  // 3) ДОПОЛНИТЕЛЬНО — обходим ВСЕ подкаталоги newcab и грузим .dmd
  //    которых нет в objects_data.txt (без координат, hover для них не работает).
  if FindFirst(BasePath + '*', faDirectory, srDir) = 0 then
  begin
    try
      repeat
        if (srDir.Name = '.') or (srDir.Name = '..') then Continue;
        if (srDir.Attr and faDirectory) = 0 then Continue;

        folderName := AnsiString(srDir.Name);
        matPath    := BasePath + srDir.Name + '\';

        if FindFirst(matPath + '*.dmd', faAnyFile, sr) = 0 then
        begin
          try
            repeat
              dmdName := AnsiString(ChangeFileExt(string(sr.Name), ''));
              if dmdName = '' then Continue;
              if IsNewCabHandledExternally(dmdName) then Continue;

              itemIdx := FindNewCabItemIdx(folderName, dmdName);
              if itemIdx >= 0 then Continue;

              FillChar(newItem, SizeOf(newItem), 0);
              newItem.Name           := dmdName;
              newItem.MaterialFolder := folderName;
              newItem.X              := 0;
              newItem.Y              := 0;
              newItem.Z              := 0;
              newItem.BaseZ          := 0;
              newItem.ItemType       := NewCabItemTypeFromName(dmdName);
              newItem.ModelID        := LoadModel(matPath + sr.Name, 0, False);
              newItem.TextureID      := GetOrLoadFolderTex(BasePath, folderName);

              SetLength(NewCabItems, Length(NewCabItems) + 1);
              NewCabItems[High(NewCabItems)] := newItem;
            until FindNext(sr) <> 0;
          finally
            FindClose(sr);
          end;
        end;
      until FindNext(srDir) <> 0;
    finally
      FindClose(srDir);
    end;
  end;

  // Финальная статистика.
  totalCount := Length(NewCabItems);
  SetLength(PickMeshes,totalCount);
  ReadMovingMeshes;
  loadedCount := 0;
  for i := 0 to High(NewCabItems) do
    if NewCabItems[i].ModelID <> 0 then Inc(loadedCount) else NewCabLog('RA3 unavailable: '+NewCabItems[i].Name);

  NewCabLog(AnsiString('=== Final stats ==='));
  NewCabLog(AnsiString('Items total:        ') + AnsiString(IntToStr(totalCount)));
  NewCabLog(AnsiString('  with coords (hover): ') + AnsiString(IntToStr(withCoordsCount)));
  NewCabLog(AnsiString('  ModelID loaded OK:   ') + AnsiString(IntToStr(loadedCount)));
  NewCabLog(AnsiString('  Folders cached:      ') + AnsiString(IntToStr(Length(NewCabFolderTex))));

  NewCabLog(AnsiString('--- first 30 items ---'));
  for i := 0 to High(NewCabItems) do
  begin
    if i >= 30 then Break;
    NewCabLog(AnsiString('  [') + AnsiString(IntToStr(i)) + AnsiString('] folder="')
              + NewCabItems[i].MaterialFolder
              + AnsiString('" name="') + NewCabItems[i].Name
              + AnsiString('" model=') + AnsiString(IntToStr(NewCabItems[i].ModelID))
              + AnsiString(' tex=') + AnsiString(IntToStr(NewCabItems[i].TextureID)));
  end;

  NewCabLog(AnsiString('--- folder texture cache ---'));
  for i := 0 to High(NewCabFolderTex) do
    NewCabLog(AnsiString('  folder="') + NewCabFolderTex[i].Folder
              + AnsiString('" texID=') + AnsiString(IntToStr(NewCabFolderTex[i].TexID)));

  // Инициализируем массив состояний 3-позиционных тумблеров
  // The XML animation definition is immutable for a loaded cab.
  SetLength(CabAnimation, Length(NewCabItems));
  SetLength(Toggle3State, Length(NewCabItems));
  for i := 0 to High(Toggle3State) do
  begin
    CabAnimation[i]:=NewCabAnimSpec(NewCabItems[i].Name,NewCabItems[i].ItemType);
    Toggle3State[i] := 0;
    if NewCabItems[i].ItemType = nciAzv then NewCabItems[i].Toggled := True;
    if NewCabItems[i].ItemType = nciDimmer then Toggle3State[i] := 100;
  end;
end;

procedure DrawTelega;
var k:Integer;
begin
  if GearDetail<>0 then begin SetTexture(ShaftTexture);DrawMotion(7,GearDetail) end;
  for k:=0 to 1 do if (GearDetail<>0) and (ShaftMesh[k]<>0) then begin
    glPushMatrix;
    PivotTruck(0,0);
    if k=0 then begin
      glTranslatef(0,5.070125,0.921788);
      glRotatef(-3.336*CarRotation(0),0,1,0)
    end else begin
      glTranslatef(0,7.284867,0.657199);
      glRotatef(1.2*CarRotation(0),0,1,0)
    end;
    if ShaftTexture<>0 then SetTexture(ShaftTexture);
    PDraw(ShaftMesh[k],0,False);
    glPopMatrix
  end;
  if SplitFrame(0) then DrawTruckFrames(0,TelegaTextureID) else DrawSimpleModel(TelegaMotorID, 0, 0, 0, TelegaTextureID);
  glPushMatrix;try BodyPose;
  if tailPass then begin
    DrawSimpleModel(GearModels[5],-StepR,0,0,GearTex[4]);
    DrawSimpleModel(GearModels[6],StepL,0,0,GearTex[4])
  end else begin
    DrawSimpleModel(GearModels[5],-StepL,0,0,GearTex[4]);
    DrawSimpleModel(GearModels[6],StepR,0,0,GearTex[4])
  end;
  DrawSimpleModel(GearModels[7],-LocoLeftDoorXOut,0,0,GearTex[5]);
  DrawSimpleModel(GearModels[8],LocoRightDoorXOut,0,0,GearTex[5]);
  finally glPopMatrix end;
end;

procedure DrawWheels;
const
  X = 0.000053;
  Z = 0.710448;
var
  Y: array[0..3] of Single;
  i: Integer;
begin
  Y[0] := 8.36029;
  Y[1] := 6.21029;
  Y[2] := -6.64924;
  Y[3] := -8.79924;

  for i := 0 to 3 do
  begin
    if WheelModelIDs[i] = 0 then Continue;

    BeginObj3D;

    PositionAxle(0,i,X,Y[i],Z);
    RotateX(CarRotation(i));

    if TelegaTextureID <> 0 then
      SetTexture(TelegaTextureID);

    PDraw(WheelModelIDs[i], 0, False);

    EndObj3D;
  end;
end;

// Шаг анимации локомотивных дверей. Логика 1-в-1 как у вагонной
// (LeftForwardOffset/LeftDoorOffset / DoorForwardOffset/RightDoorOffset),
// только переменные с префиксом Loco и шаг ~3.3? медленнее.
//
// Вызывается из DrawLocoRA3 каждый кадр, чтобы анимация не зависела
// от того рисуются ли вагоны.

procedure DrawKuzovVnesh;
begin
  if KuzovVneshModelID = 0 then Exit;
  BeginObj3D;
    Position3D(0.000004, -1.19806, 2.36327);
    if KuzovVneshTextureID <> 0 then SetTexture(KuzovVneshTextureID);
    DrawMotion(1,KuzovVneshModelID);
  EndObj3D;
end;

// Пассажирские двери (двухстворчатые сдвижные, анимация как у вагонов).
//   passdoor_ll/lr — модельная "левая" сторона  (X = -0.107493)
//   passdoor_rl/rr — модельная "правая" сторона (X = +0.107493)
//
// Local left is -X. DrawTailCab reverses sides once for the rear motor car.
procedure DrawPassDoors;
begin
  if PassDoorTextureID <> 0 then SetTexture(PassDoorTextureID);

  // ll > +Y (внутренний меш у ll смещён в -Y, поэтому при ОТКРЫТИИ
  // нужно толкать пивот в +Y, чтобы створка ушла от центра).
  // lr > -Y (симметрично).
  if PassDoorLLModelID <> 0 then
  begin
    BeginObj3D;
      Position3D(-0.107493 - LocoLeftDoorXOut,
                 -0.000001 + LocoLeftDoorSide,
                 -1.26512);
      if PassDoorTextureID <> 0 then SetTexture(PassDoorTextureID);
      PDraw(PassDoorLLModelID, 0, False);
    EndObj3D;
  end;

  if PassDoorLRModelID <> 0 then
  begin
    BeginObj3D;
      Position3D(-0.107493 - LocoLeftDoorXOut,
                 -0.000001 - LocoLeftDoorSide,
                 -1.26512);
      if PassDoorTextureID <> 0 then SetTexture(PassDoorTextureID);
      PDraw(PassDoorLRModelID, 0, False);
    EndObj3D;
  end;

  // У этой стороны меш половинок ориентирован противоположно ll/lr,
  // поэтому знаки Y тоже противоположные (rl > -Y, rr > +Y при ОТКРЫТИИ).
  if PassDoorRLModelID <> 0 then
  begin
    BeginObj3D;
      Position3D(0.107493 + LocoRightDoorXOut,
                 -0.000001 - LocoRightDoorSide,
                 -1.26512);
      if PassDoorTextureID <> 0 then SetTexture(PassDoorTextureID);
      PDraw(PassDoorRLModelID, 0, False);
    EndObj3D;
  end;

  if PassDoorRRModelID <> 0 then
  begin
    BeginObj3D;
      Position3D(0.107493 + LocoRightDoorXOut,
                 -0.000001 + LocoRightDoorSide,
                 -1.26512);
      if PassDoorTextureID <> 0 then SetTexture(PassDoorTextureID);
      PDraw(PassDoorRRModelID, 0, False);
    EndObj3D;
  end;
end;

procedure DrawLocoRA3;
var
  i: Integer;
begin
  // Шаг анимации локомотивных дверей (независимо от вагонов).

  // Сначала всё что на (0,0,0) — main.dmd корпуса, дисплеи, прочее
  for i := 0 to High(LocoModelIDs) do
  begin
    if LocoModelIDs[i] = 0 then
      Continue;

    BeginObj3D;

    Position3D(0, 0, 0);


    if LocoTextureIDs[i] <> 0 then
      SetTexture(LocoTextureIDs[i]);

    if BodyTags[i]<>7 then DrawMotion(BodyTags[i],LocoModelIDs[i]);

    EndObj3D;
  end;

  // Затем модели с явными пивотами
  DrawAuxiliary(False);
  DrawKuzovVnesh;
  DrawPassDoors;
  ExhaustSocket;
  if not InnerHead then begin
    if SignPower then DrawFrontSign;
    if tailPass then LampGlows(rearFlags,lighting[0]*Ord(Network.CabIndex<>0))
    else LampGlows(frontFlags,lighting[0]*Ord(Network.CabIndex=0))
  end;
end;

procedure DrawCabRA3;
var
  i: Integer;
begin
  for i := 0 to 7 do
  begin
    if CabModelIDs[i] = 0 then
      Continue;

    BeginObj3D;

    Position3D(0, 0, 0);

    if CabTextureIDs[i] <> 0 then
      SetTexture(CabTextureIDs[i]);

    PDraw(CabModelIDs[i], 0, False);

    EndObj3D;
  end;
end;

// ============================================================================
// NEWCAB — hover (hit-test 2D) + click + рендер
// ============================================================================

// Логика ЛКМ: на rising-edge меняем состояние/инициируем press.
var
  LastAirTrace: Cardinal;
  AirTraceInterval: Cardinal = 500;
  NeedNeutral: Boolean;
  LastTraceLine: string;
  LastPanelStatus: Integer = -1;
  EPKSelected: Boolean;
  SpeedSetting: Integer;
  BoardOn, Parked, Emergency, ValveOpen, DisplayPower, StepsOn, MirrorHeat: Boolean;

  LastLeft, LastRight: Boolean;
  LastKeys: array[0..255] of Boolean;
  CabDir: Integer;
  LastKnobX, LastKnobY: Single;
  KnobStart, KnobStep: Integer;
  CabMessage: string;
  MessageUntil, ConfirmUntil: Cardinal;
  ScreenLight: Single = 1;
  Breakers: array[1..31] of Boolean;

procedure NotifyCab(const Msg: string);
begin
  CabMessage := Msg;
  MessageUntil := GetTickCount + 3000;
end;

function Edge(Key: Char): Boolean;
var down: Boolean;
begin
  
  down := IsKeyDownEx(Ord(Key));
  Result := down and not LastKeys[Ord(Key)];
  LastKeys[Ord(Key)] := down;
end;

procedure SetCabDirection(dir: Integer);
begin
  if (Abs(ReadSpeedKPH) >= 0.04) or (GetRRSHandlePos <> 0) then
  begin
    NotifyCab('Реверс: остановитесь, КМ в ноль');
    Exit;
  end;
  if dir > 1 then dir := 1;
  if dir < -1 then dir := -1;
  CabDir := dir;
  NewCabLog(Format('dir=%d',[dir]));
end;

{$I RA3MPSU.inc}
{$I RA3Audio.inc}

function ControlGuard(const name:string):Boolean;
var cap:string;i:Integer;
begin
  Result:=True;
  if (name<>'button_transition') and (name<>'button_recharge') and
     (name<>'button_emergency_management') then Exit;
  cap:='cap_'+Copy(name,8,Length(name));
  for i:=0 to High(NewCabItems) do if NewCabItems[i].Name=cap then begin
    Result:=NewCabItems[i].Toggled and (Abs(NewCabItems[i].SwitchAngle)>75);
    if not Result then NotifyCab('Сначала откройте защитную крышку');
    Exit
  end
end;

procedure CabCommand(const N: string);
begin
  NewCabLog('Command '+N);
  AudibleButton(N);
  if not BoardOn and ((N='button_microphone') or (N='button_start_recording') or (N='button_replay')) then
    NotifyCab('Включите бортовую сеть');
  if (N='button_boardnet_on') and not BoardOn then BoardOn:=Breakers[19];
  if N = 'button_emergency_stop' then
  begin
    Emergency := True;
    ConfirmUntil := 0;
    RequestDiesel(False);
  end;
  if not BoardOn then Exit;
  if ChangingEnds then Exit;
  if N='button_emergency_management' then begin ReserveCommand(4);Exit end;
  if (N='button_microphone') or (N='button_replay') or (N='button_start_recording') then begin
    if not PAEnabled then NotifyCab('Включите «Микрофон RA-3» в меню локомотива')
    else if not PAHasPower then NotifyCab('Нет питания ЦИК. Проверьте АЗВ 17 и 18')
    else if not AudioOK then NotifyCab('Недоступен звуковой выход РА-3')
    else if N<>'button_microphone' then begin
      if N='button_replay' then PAReplay else PAArm;
      NotifyCab(PAStatus)
    end;
    Exit
  end;
  if N='button_transition' then ReserveCommand(1);
  if N='button_recharge' then ReserveCommand(2);
  if N='button_windscreen_washers' then WasherUntil:=GetTickCount+2500;
  if N='buttonindicator_maintaining_speed' then begin
    if HoldSpeed then HoldSpeed:=False
    else if (GetRRSHandlePos=0) and (Abs(ReadSpeedKPH)>=1) and not CabTractionLock and (Air.Handle=0) then begin
      if SpeedSetting=0 then SpeedSetting:=Round(Abs(ReadSpeedKPH));
      HoldSpeed:=True;
    end else NotifyCab('Удержание требует движения, отпуска и КМ в нуле');
  end;
  if (N='button_plus') and (SpeedSetting<120) then Inc(SpeedSetting);
  if (N='button_minus') and (SpeedSetting>0) then Dec(SpeedSetting);
  if N='button_speed_selection' then begin
    SpeedSetting:=Round(Abs(ReadSpeedKPH));
    if SpeedSetting>120 then SpeedSetting:=120;
  end;
  if N = 'buttonindicator_mirror_heating' then MirrorHeat := not MirrorHeat;
  if not Breakers[28] or not ControlAlive then Exit;
  if not EmergencyKey and ((SkifStage<>skReady) or (BusFault<>'')) then Exit;
  if EmergencyKey and (Pos('passdoors',N)>0) then NewCabLog('BUD '+N);
  if N = 'buttonindicator_steps' then StepsOn := not StepsOn;
  if N = 'buttonindicator_close_passdoorsl' then begin if CabSign>0 then LeftDoorsOpen:=False else RightDoorsOpen:=False end;
  if N = 'buttonindicator_close_passdoorsr' then begin if CabSign>0 then RightDoorsOpen:=False else LeftDoorsOpen:=False end;
  if Abs(ReadSpeedKPH) < 0.5 then
  begin
    if N = 'buttonindicator_open_passdoorsl' then begin if CabSign>0 then LeftDoorsOpen:=True else RightDoorsOpen:=True end;
    if N = 'buttonindicator_open_passdoorsr' then begin if CabSign>0 then RightDoorsOpen:=True else LeftDoorsOpen:=True end;
  end;
end;

var HWasDown:Boolean;
    pendingShift:array[0..255] of Boolean;
    lastChord:array[0..255] of Cardinal;
// A click on the cab valve must also reach the route's key consumer.
var RouteEPKAt,RouteDemandAt,RouteTripAt:Cardinal;
    RouteEPKOn:Boolean;
procedure RA3BlockClick;
begin
  DeskSound(cBeep,0.085)
end;
function RA3KeyForRoute(key:Integer;pressed:Boolean):Boolean;
begin
 // Free camera reads raw keys separately. Leave function keys, pause
 // and escape available to the simulator.
 if (key in [VK_SPACE..VK_HELP,Ord('0')..Ord('9'),Ord('A')..Ord('Z'),
     VK_NUMPAD0..VK_DIVIDE,VK_BACK,VK_TAB,VK_RETURN,VK_SHIFT,VK_CONTROL,VK_MENU,
     VK_OEM_1..VK_OEM_3,VK_OEM_4..VK_OEM_7]) and
     (CabInputBlocked or HeldOutsideCab[key]) then begin Result:=False;Exit end;
 // These inputs belong to the railcar. Never operate the host 254/395,
 // old projector, diesel controls or either stock sound in parallel.
 if not InstructorOpen and (key in [VK_SPACE,Ord('B'),Ord('H'),Ord('A'),Ord('D'),
    Ord('W'),Ord('S'),Ord('P'),$DB,$DD,$BA,$DE,$BF,VK_DIVIDE]) then begin
   Result:=False;Exit
 end;
 if Config_MainCamera and not FreecamEnabled and (key in [VK_UP,VK_DOWN])
    and IsKeyDownEx(VK_SHIFT) then begin Result:=False;Exit end;
 if key=90 then begin Result:=pressed or ((RBWindow<>0) and not UpperRB);Exit end;
 if key=77 then begin Result:=pressed or ((RBWindow<>0) and UpperRB);Exit end;
 // Send native N/Shift+N only when
 // the valve actually changes state, including mouse and keyboard toggles.
 Result:=pressed;
 if key=78 then Result:=False;
 if (RouteEPKAt<>0) and (Cardinal(GetTickCount-RouteEPKAt)<180) then begin
   if key=78 then Result:=True;
   if key=VK_SHIFT then Result:=RouteEPKOn
 end
end;
procedure RA3ReleaseKeys;
begin
  FillChar(HeldOutsideCab,SizeOf(HeldOutsideCab),0);
  FillChar(pendingShift,SizeOf(pendingShift),0);
  PendingEPK:=-1
end;
procedure RA3Keyboard(k:Integer;down,shift:Boolean);
begin
 if (k<0) or (k>255) then Exit;
 HeldOutsideCab[k]:=down and CabInputBlocked;
 if not down or HeldOutsideCab[k] or not CabFocused then Exit;
 if k=Ord('N') then begin
   if (GetKeyState(VK_CONTROL)>=0) and not HeldOutsideCab[VK_SHIFT] then PendingEPK:=Ord(shift);
   Exit
 end;
 if not shift then Exit;
 if k=Ord('B') then begin
   if (GetKeyState(VK_CONTROL)<0) and CabFocused then pendingShift[k]:=True
 end else if k in [76,86,74,71,220,72,75] then pendingShift[k]:=True
end;
var CtrlKDown:Boolean;
function ShiftEdge(c:Char):Boolean;
var k:Integer;nowTick:Cardinal;
begin
 k:=Ord(c);nowTick:=GetTickCount;
 Result:=Edge(c) and IsKeyDownEx(VK_SHIFT);
 Result:=CabFocused and (Result or pendingShift[k]);
 pendingShift[k]:=False;
 if Result and (nowTick>=lastChord[k]) and (nowTick-lastChord[k]<125) then Result:=False;
 if Result then begin lastChord[k]:=nowTick;NewCabLog('Shift+'+c) end
end;
var
  CabMouseOwned:array[1..2] of Boolean;
  PanelHovered:Boolean;
  PointerFrame:Cardinal;

function RA3ControlUnderPointer:Boolean;
begin
  Result:=(Cardinal(GetTickCount-PointerFrame)<250) and IsRA3Active and CabFocused and
    ((HoveredNewCabIdx>=0) or (Captured>=0) or HoveredController or HoveredBrake or
     HoveredRB or HoveredRBS or HoveredRBP or DraggingBrake or DraggingController or PanelHovered);
end;

var RightX,RightY,RightItem:Integer;
    RightPanel,RightBrake,RightTap,BrakeTap:Boolean;

procedure RA3CancelMouse;
begin
  pendingShift[Ord('B')]:=False;
  CabMouseOwned[1]:=False;CabMouseOwned[2]:=False;
  RightTap:=False;BrakeTap:=False;ControllerTap:=False;RightController:=False;Captured:=-1;
  DraggingController:=False;DraggingBrake:=False
end;

procedure RA3RightMotion(x,y:Integer);
begin
  // Once a drag starts, crossing or returning to a control cannot re-arm a tap.
  if CabMouseOwned[2] and ((Abs(x-RightX)>4) or (Abs(y-RightY)>4)) then
    CabMouseOwned[2]:=False
end;

procedure RA3MouseEdge(button:Integer;down:Boolean);
begin
  if button=1 then begin
    CabMouseOwned[1]:=down and RA3ControlUnderPointer;
    if down then begin CabMouseOwned[2]:=False;RightTap:=False end;
    Exit
  end;
  if not down then begin
    RightTap:=CabMouseOwned[2] and CabFocused;
    CabMouseOwned[2]:=False;
    Exit
  end;
  RightTap:=False;CabMouseOwned[2]:=False;
  if not RA3ControlUnderPointer or IsKeyDownEx(VK_LBUTTON) then Exit;
  RightX:=Round(MoveXcoord);RightY:=Round(MoveYcoord);
  RightItem:=HoveredNewCabIdx;
  RightController:=(RightItem<0) and HoveredController;
  RightBrake:=(RightItem<0) and HoveredBrake;
  RightPanel:=(RightItem<0) and not RightBrake and PanelHovered;
  CabMouseOwned[2]:=RightBrake or RightPanel or RightController;
  if (RightItem>=0) and (RightItem<Length(NewCabItems)) then
    with NewCabItems[RightItem] do
      CabMouseOwned[2]:=(ItemType in [nciToggle,nciAzv,nciKey]) or
        (Name='button_emergency_stop')
end;

function RA3OwnsMouse(button:Integer):Boolean;
begin
  Result:=CabMouseOwned[button];
end;

var LastPointerTrace:Cardinal;
    PrevPointerLine:string;
    PrevMouseMask:Integer=-1;
procedure TraceCabPointer;
var i,mask:Integer;v:TVertex;pt:TPoint;s:string;
begin
 if (AirTraceInterval<>100) or (ZDSVersion<>55) then Exit;
 mask:=Ord(LastLeft)+2*Ord(LastRight);
 if (mask=PrevMouseMask) and (GetTickCount-LastPointerTrace<250) then Exit;
 LastPointerTrace:=GetTickCount;PrevMouseMask:=mask;
 s:=Format('pointer fov=%.4f/%.4f look=%.4f/%.4f buttons=%d owned=%d',[PDouble($7FDA18)^,PDouble($7FDA20)^,PSingle($9004398)^,PSingle($900439C)^,mask,Ord(CabMouseOwned[1])+2*Ord(CabMouseOwned[2])]);
 i:=HoveredNewCabIdx;
 if i>=0 then s:=s+Format(' hover=%s state=%d/%d',[NewCabItems[i].Name,Ord(NewCabItems[i].Toggled),Toggle3State[i]]);
 for i:=0 to High(NewCabItems) do with NewCabItems[i] do
  if (Name='toggle_cabin_lighting') or (Name='toggle_searchlight') or (Name='toggle_direction_of_movement') or (Name='toggle_remote_control_lighting_M') then begin
    v.x:=x;v.y:=y;v.z:=BaseZ;pt:=Get2DPos(v);
    s:=s+Format(' %s=%d,%d',[Name,pt.x,pt.y])
  end;
 if s<>PrevPointerLine then begin PrevPointerLine:=s;NewCabLog(s) end
end;
var LastSalonMode:Integer;
procedure SwitchSalon(Enabled:Boolean);
begin
 if Enabled then begin
   if SalonMode=3 then SalonMode:=LastSalonMode
 end else begin
   if SalonMode<>3 then LastSalonMode:=SalonMode;
   SalonMode:=3
 end
end;
procedure UpdateNewCabClicks;
var
  i, k, step, count, mx,my: Integer;
  lb, rb, click: Boolean;
  N: string;
  spec: TNewCabAnimSpec;
begin
  // A key held across a switch back to the cab must be released first.
  if CabInputBlocked<>BlockingCab then begin
    BlockingCab:=CabInputBlocked;
    if BlockingCab then begin
      PendingEPK:=-1;
      FillChar(pendingShift,SizeOf(pendingShift),0);
      for k:=VK_BACK to VK_OEM_7 do
        if GetAsyncKeyState(k)<0 then HeldOutsideCab[k]:=True
    end
  end;
  lb := IsKeyDownEx(VK_LBUTTON);
  LastRight:=IsKeyDownEx(VK_RBUTTON);
  PointerFrame:=GetTickCount;
  PanelHovered:=DisplayPower and PanelHit(mx,my);
  if lb and not LastLeft and RA3ControlUnderPointer then CabMouseOwned[1]:=True;
  // Only release over the original control commits an RMB action.
  rb:=RightTap and not lb and CabFocused and (RightItem=HoveredNewCabIdx)
    and ((RightItem>=0) or (RightPanel and PanelHovered));
  ControllerTap:=RightTap and not lb and CabFocused and RightController and HoveredController;
  BrakeTap:=RightTap and not lb and CabFocused and RightBrake and HoveredBrake
    and (HoveredNewCabIdx<0);
  RightTap:=False;
  click:=(lb and not LastLeft) or rb;
  if not lb then Captured:=-1;
  if click and not DraggingController and not DraggingBrake then
  begin
    Captured := HoveredNewCabIdx;
    if (Captured>=0) and not ControlGuard(NewCabItems[Captured].Name) then begin
      Captured:=-1;click:=False;rb:=False
    end;
    LastKnobX := MoveXcoord;
    LastKnobY := MoveYcoord;
    KnobStep := 0;
    if Captured>=0 then begin
      KnobStart := Toggle3State[Captured];
      if NewCabItems[Captured].Name='toggle_direction_of_movement' then KnobStart:=CabDir+1;
    end;
  end;

  LastLeft := lb;

  step := 1;
  if rb then step := -1;
  CabSand := False;
  TakeHeld:=False;StartHeld:=False;StopHeld:=False;OffHeld:=False;
  if ShiftEdge('E') and not ChangingEnds then
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='key_emergency_management' then
      NewCabItems[i].Toggled:=not NewCabItems[i].Toggled;
  if ShiftEdge('F') then
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_glass_heating' then begin
      NewCabItems[i].Toggled:=not GlassHeat;Toggle3State[i]:=Ord(not GlassHeat)
    end;
  if DisplayPower and click and PanelHovered and (Captured<0) and not ChangingEnds then DeskSound(cBeep,0.082);
  if EmergencyKey then begin
    if Edge(Char(VK_NUMPAD4)) then ReserveCommand(4);
    if Edge(Char(VK_NUMPAD5)) then ReserveCommand(5);
  end else
  if DisplayPower and (SkifStage<>skReady) then
    SkifInput(click and (Captured<0) and PanelHovered,rb,mx,my)
  else if DisplayPower and not ChangingEnds then begin
    if PanelPage=1 then begin
      if Edge(Char(VK_LEFT)) then DiagCar:=(DiagCar+BrakeCarCount-1) mod BrakeCarCount;
      if Edge(Char(VK_RIGHT)) then DiagCar:=(DiagCar+1) mod BrakeCarCount
    end;
    for k:=0 to 9 do if Edge(Char(VK_NUMPAD0+k)) then PanelKey(k);
    if (PanelPage=5) and PVUOpen then begin
      if Edge('V') then PVUSelect;
      if PVUEditing then begin
        if Edge(Char(VK_LEFT)) then PVUColumn:=1;
        if Edge(Char(VK_RIGHT)) then PVUColumn:=2;
        if Edge(Char(VK_RETURN)) then PVUCommit
      end
    end;
    if Edge('M') and ((RouteDemandAt=0) or (Cardinal(GetTickCount-RouteDemandAt)>250)) and not Network.VigilancePending and not Network.OverspeedWarn then SetPage((PanelPage+1) mod 10);
    if (PanelPage<>0) and Edge('C') then SetPage(0);
    if PanelPage in [7,9] then begin
      if not IsKeyDownEx(VK_SHIFT) and Edge(Char(VK_UP)) then PanelStep(-1);
      if not IsKeyDownEx(VK_SHIFT) and Edge(Char(VK_DOWN)) then PanelStep(1)
    end;
    if (PanelPage=3) and not IsKeyDownEx(VK_SHIFT) and not IsKeyDownEx(VK_CONTROL) and Edge('K') then SelectPack((PackChoice+1) mod 3);
    if click and (Captured<0) and PanelHovered then begin
      if rb then SetPage(0)
      else if my>=525 then begin
        if mx>=720 then SetPage(0)
        else if PanelPage=3 then begin
          if mx<160 then PanelKey(1) else if mx<320 then PanelKey(3)
          else if mx<480 then PanelKey(2) else if EngineTab<>2 then PanelKey(7)
          else if (EngineTab=2) and (mx<720) then PanelKey(4+(mx-480) div 120)
        end else if (PanelPage=5) and PVUOpen then begin
          if mx<160 then PVUSelect else if mx<320 then PVUCommit
        end else if (PanelPage in [7,9]) and (mx>=560) then PanelStep(2*Ord(mx>=640)-1)
        else if (PanelPage=7) and (mx<480) then PanelKey(1+mx div 240)
        else if not (PanelPage in [7,9]) then SetPage(1+mx div 80)
      end else if (PanelPage=8) and ReservePage and (my>=157) and (my<457) then begin
        ReserveCommand(1+(my-157) div 50)
      end else if (PanelPage=1) and (my>=57) and (my<520) then begin
        DiagCar:=(DiagCar+1) mod BrakeCarCount
      end else if (PanelPage=5) and PVUOpen then begin
        if (my>=199) and (my<291) and (mx>=176) and (mx<624) then begin
          if not PVUEditing then PVUSelect;
          PVUColumn:=1+Ord(mx>=400);PVUSelect
        end
      end else if PanelPage=9 then begin
        if (my>=82) and (my<466) and (LogTop+(my-82) div 24<Length(History)) then
          MoveLog(LogTop+(my-82) div 24-LogIndex)
      end
      else if PanelPage=3 then begin
        if (EngineTab=3) and not FuelPage then begin if (my>=150) and (my<400) then begin
          if mx<270 then SelectPack(0) else if mx<535 then SelectPack(1) else SelectPack(2);
        end else if (my>=405) and (my<=472) then begin
          if (mx>=7) and (mx<392) then PanelHold:=1
          else if (mx>=406) and (mx<791) then PanelHold:=2 end
        end;
      end;
    end;
  end;
  if ShiftEdge(Char(220)) then for i:=0 to High(NewCabItems) do
    if NewCabItems[i].Name='toggle_lighting_salon' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
  if ShiftEdge('J') then for i:=0 to High(NewCabItems) do
    if NewCabItems[i].Name='toggle_maneuvering_warning_lights' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
  if ShiftEdge('G') then for i:=0 to High(NewCabItems) do
    if NewCabItems[i].Name='toggle_buffered_warning_lights' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
  if ShiftEdge('K') then begin
    for i:=0 to High(NewCabItems) do if (NewCabItems[i].Name='toggle_cabin_lighting') and (Toggle3State[i]<2) then Inc(Toggle3State[i])
  end else if IsKeyDownEx(VK_CONTROL) and LastKeys[Ord('K')] and not CtrlKDown then begin
    for i:=0 to High(NewCabItems) do if (NewCabItems[i].Name='toggle_cabin_lighting') and (Toggle3State[i]>0) then Dec(Toggle3State[i])
  end;
  CtrlKDown:=LastKeys[Ord('K')];
  if ShiftEdge('L') then begin
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_remote_control_lighting_M' then NewCabItems[i].Toggled:=True
  end else if IsKeyDownEx(VK_CONTROL) and LastKeys[Ord('L')] then
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_remote_control_lighting_M' then NewCabItems[i].Toggled:=False;
  if ShiftEdge('V') then for i:=0 to High(NewCabItems) do
    if NewCabItems[i].Name='toggle_cabin_lighting' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
  if ShiftEdge('H') then begin
    for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_searchlight' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
  end else if LastKeys[Ord('H')] and not IsKeyDownEx(VK_SHIFT) and not HWasDown then CabCommand('buttonindicator_maintaining_speed');
  HWasDown:=LastKeys[Ord('H')];
  if PendingEPK>=0 then begin
    if CabFocused then for i:=0 to High(NewCabItems) do
      if NewCabItems[i].Name='toggle_EPK' then NewCabItems[i].Toggled:=PendingEPK=1;
    PendingEPK:=-1
  end;
  if pendingShift[Ord('B')] then begin
    pendingShift[Ord('B')]:=False;
    if CabFocused and (Abs(ReadSpeedKPH)<0.1) then
      for i:=0 to High(NewCabItems) do if NewCabItems[i].Name='toggle_parking_brake' then
        NewCabItems[i].Toggled:=not NewCabItems[i].Toggled;
  end;
  if IsKeyDownEx(VK_CONTROL) and IsKeyDownEx(VK_SHIFT) then begin
    if Edge('6') then for i:=0 to High(NewCabItems) do
      if NewCabItems[i].Name='toggle_windscreen_wipers' then Toggle3State[i]:=(Toggle3State[i]+1) mod 3;
    if Edge('7') and (Abs(ReadSpeedKPH)<0.5) then ServiceOpen[0]:=not ServiceOpen[0];
    if Edge('8') and (Abs(ReadSpeedKPH)<0.5) then ServiceOpen[1]:=not ServiceOpen[1];
    if Edge('9') then PassageOpen:=not PassageOpen;
    if Edge('0') then WindowOpen:=not WindowOpen
  end;
  if ShiftEdge('R') then CabCommand('buttonindicator_steps');
  if Edge(Char(VK_BACK)) then ValveOpen:=not IsKeyDownEx(VK_SHIFT);
  if Edge('U') then CabCommand('button_boardnet_on');
  if Edge('W') then SetCabDirection(CabDir + 1);
  if Edge('S') then SetCabDirection(CabDir - 1);
  for i := 0 to High(NewCabItems) do
  begin
    N := NewCabItems[i].Name;
    if N='key_emergency_management' then EmergencyKey:=NewCabItems[i].Toggled;
    if (i=Captured) and lb then begin
      if N='button_diesel_start' then StartHeld:=True;
      if N='button_diesel_stop' then StopHeld:=True;
      if N='button_boardnet_on' then TakeHeld:=True;
      if N='button_boardnet_off' then OffHeld:=True
    end;
    NewCabItems[i].PressTarget := 0;
    if i = Captured then
    begin
      case NewCabItems[i].ItemType of
        nciButton:
          begin
            if lb then NewCabItems[i].PressTarget := NEWCAB_PRESS_DEPTH;
            if click and lb then CabCommand(N);
            if rb and (N = 'button_emergency_stop') and (Abs(ReadSpeedKPH)<0.5)
              and (GetRRSHandlePos=0) then Emergency := False;
            if N = 'button_sand' then CabSand := lb;
          end;
        nciToggle, nciKey, nciAzv:
          begin
            spec := CabAnimation[i];
            count := spec.ValueCount;
            if Abs(MoveXcoord-LastKnobX)>Abs(MoveYcoord-LastKnobY) then
              k := Trunc((MoveXcoord-LastKnobX)/22)
            else k := Trunc((LastKnobY-MoveYcoord)/22);
            if click or (lb and (k<>KnobStep)) then
            begin
              KnobStep := k;
              if click then k:=step;
              if count>2 then
              begin
                // Left clicks follow the detents back from the end stop.
                // Right click and drag remain direct commands.
                if click and lb then begin
                  if KnobStart=0 then NewCabItems[i].Returning:=False;
                  if KnobStart=count-1 then NewCabItems[i].Returning:=True;
                  if NewCabItems[i].Returning then k:=-1;
                end;
                k := KnobStart+k;
                if k<0 then k:=0;
                if k>=count then k:=count-1;
                if N='toggle_direction_of_movement' then SetCabDirection(k-1)
                else begin
                  if (N='toggle_PZD') and (k<>Toggle3State[i]) then SelectPJD(k);
                  Toggle3State[i]:=k
                end;
              end
              else if click then NewCabItems[i].Toggled:=lb and not NewCabItems[i].Toggled
              else if k<>0 then NewCabItems[i].Toggled:=k>0;
              if N='toggle_climate_control_salon' then SwitchSalon(NewCabItems[i].Toggled);
              if NewCabItems[i].ItemType=nciAzv then
              begin
                k:=StrToIntDef(Copy(N,5,Pos('_',Copy(N,5,100))-1),0);
                if (k>=1) and (k<=31) then Breakers[k]:=NewCabItems[i].Toggled;
              end;
            end;
          end;
        nciDimmer:
          begin
            k := Toggle3State[i] + Round(MoveXcoord - LastKnobX);
            if k < 0 then k := 0;
            if k > 100 then k := 100;
            Toggle3State[i] := k;
            LastKnobX := MoveXcoord;
            if N = 'dimmer_brightness_M' then ScreenLight := 0.15+0.0085*k;
          end;
      end;
    end;
    if N='toggle_direction_of_movement' then Toggle3State[i]:=CabDir+1;
    if (N='toggle_reserve') and (i=Captured) and click then BackupMode:=NewCabItems[i].Toggled;

    if N='toggle_climate_control_salon' then NewCabItems[i].Toggled:=SalonMode<>3;
    if N='toggle_glass_heating' then GlassHeat:=NewCabItems[i].Toggled;
    if N='toggle_ventilation_cabin' then Vent:=NewCabItems[i].Toggled or (Toggle3State[i]>0);
    if N='toggle_conditioner_cabin' then Climate:=NewCabItems[i].Toggled or (Toggle3State[i]>0);
    if N='toggle_heater_cabin' then begin HeatLevel:=Toggle3State[i];Heat:=HeatLevel>0 end;
    if N='dimmer_temperature_cabin' then ClimateTarget:=16+0.14*Toggle3State[i];
    if N='dimmer_brightness_MP' then PomLight:=0.15+0.0085*Toggle3State[i];
    if N='toggle_EPK' then begin
      if EPKSelected<>NewCabItems[i].Toggled then NewCabLog('EPK switch='+IntToStr(Ord(NewCabItems[i].Toggled)));
      if EPKSelected<>NewCabItems[i].Toggled then
        begin RouteEPKOn:=NewCabItems[i].Toggled;RouteEPKAt:=GetTickCount end;
      EPKSelected:=NewCabItems[i].Toggled;
      AnalogSignal[106]:=Ord(EPKSelected)
    end;
    if N='toggle_windscreen_wipers' then BladeSpeed:=Toggle3State[i]*Ord(BoardOn and Breakers[26]);
    if N = 'toggle_parking_brake' then Parked := NewCabItems[i].Toggled;
    if (N = 'button_emergency_stop') and Emergency then
      NewCabItems[i].PressTarget := NEWCAB_PRESS_DEPTH;
  end;
  if not Breakers[19] then BoardOn := False;
  if not EmergencyKey and (GetRRSHandlePos <> 0) then ConfirmUntil := 0;
  if not BoardOn or not Breakers[3] or (not Breakers[20] and not EmergencyKey) or Emergency then
    RequestDiesel(False);
  if not Breakers[5] or not Breakers[7] or (not EmergencyKey and (GetRRSHandlePos<>0)) then CancelStarting;
  UpdateMP;
  DeploySteps:=StepsOn and BoardOn and Breakers[28]; AnalogSignal[131] := Ord(DeploySteps);
  AnalogSignal[178] := Ord(MirrorHeat and BoardOn and Breakers[25]);
  AnalogSignal[SIGNAL_DOOR_L_WARN] := Ord(((LeftDoorsOpen and (CabSign>0)) or (RightDoorsOpen and (CabSign<0))) and BoardOn);
  AnalogSignal[SIGNAL_DOOR_R_WARN] := Ord(((RightDoorsOpen and (CabSign>0)) or (LeftDoorsOpen and (CabSign<0))) and BoardOn);
  AnalogSignal[126] := Ord((AnalogSignal[SIGNAL_DOOR_L_WARN]=0) and (((CabSign>0) and (DoorL=0) and (StepL=0)) or ((CabSign<0) and (DoorR=0) and (StepR=0))) and BoardOn and Breakers[28]);
  AnalogSignal[135] := Ord((AnalogSignal[SIGNAL_DOOR_R_WARN]=0) and (((CabSign>0) and (DoorR=0) and (StepR=0)) or ((CabSign<0) and (DoorL=0) and (StepL=0))) and BoardOn and Breakers[28]);
end;

var LastSwitchTick: Cardinal;
var ENTable,ENCount:Integer;

procedure SelectRA3EN(Table:Integer);
begin
  SetAlsEnTable(Table);
  ENTable:=AlsEnTable;
  ENCount:=0
end;

function RA3ENLabel:string;
begin
  Result:='';
  if (AlsEnTable<>0) and BoardOn and Breakers[15] then begin
    Result:=AlsEnCaption;
    if GetALS=5 then begin
      if ENCount>0 then Result:=Result+'  '+IntToStr(ENCount)
      else Result:=Result+'  -'
    end
  end
end;

procedure UpdateRA3EN;
begin
  ENTable:=AlsEnTable;
  ENCount:=0;
  if not BoardOn or not Breakers[15] then Exit;
  RefreshAlsEn;
  ENCount:=GetAlsEnVisibleSignalCount
end;

function LampCode:string;
begin
  Result:='';
  if not BoardOn or not Breakers[15] then Exit;
  case GetALS of
    0: if EPKSelected then Result:='W';
    1: Result:='W';
    2: Result:='R';
    3: Result:='RY';
    4: Result:='Y';
    5: if AlsEnCode<>'' then Result:=AlsEnCode else Result:='G'
  end
end;

function LampVisible(const Name,Code:string):Boolean;
var slot:string; k:Integer;
begin
  Result:=False;
  if Code='' then Exit;
  slot:=Copy(Name,Length('indicator_LS_')+1,3);
  k:=Pos('_',slot);
  if k>0 then SetLength(slot,k-1);
  if Code[1]<>'G' then begin Result:=slot=Code;Exit end;
  if slot='Y' then begin Result:=Code[Length(Code)]='Y';Exit end;
  if Length(slot)<>2 then Exit;
  if (slot[1]<>'G') or not (slot[2] in ['1'..'4']) then Exit;
  k:=Ord(slot[2])-Ord('0');
  if k<=Length(Code) then Result:=Code[k]='G'
end;

function ENPattern:string;
var i:Integer;code:string;
begin
  code:=LampCode;Result:='';
  for i:=1 to Length(code) do
    if code[i]='G' then Result:=Result+#$C7
    else if code[i]='Y' then Result:=Result+#$C6
end;

{$I SignalCheck.inc}
// The supplied DMD is the flat top face only (radius 12.563 mm).
// Its original height is the bottom stop. Leave the bezel fixed.
procedure DrawMicSleeve;
const sides=30;
var i:Integer;oldProgram:GLint;x,y,shade:Single;
begin
  glGetIntegerv(GL_CURRENT_PROGRAM,@oldProgram);
  glPushAttrib(GL_ENABLE_BIT or GL_CURRENT_BIT or GL_LIGHTING_BIT);
  try
    glUseProgram(0);glDisable(GL_LIGHTING);glDisable(GL_TEXTURE_2D);
    glDisable(GL_ALPHA_TEST);glDisable(GL_CULL_FACE);glShadeModel(GL_SMOOTH);
    glBegin(GL_QUAD_STRIP);
    for i:=0 to sides do begin
      x:=Cos(i*2*Pi/sides);y:=Sin(i*2*Pi/sides);
      shade:=0.085-0.032*x-0.010*y;
      glColor3f(0.026,0.026,0.029);
      glVertex3f(0.01256*x,0.01256*y,0.00055-MicTravel);
      glColor3f(shade,shade,1.08*shade);
      glVertex3f(0.01256*x,0.01256*y,0.000647)
    end;
    glEnd;
    // Small illuminated mark, visible even with PBR and hover enabled.
    if PAWaiting or PAOnAir then begin
      if PAOnAir then glColor3f(0.22,0.94,0.43) else glColor3f(1,0.64,0.12);
      glBegin(GL_TRIANGLE_FAN);
      glVertex3f(0,0,0.00085);
      for i:=0 to 16 do glVertex3f(0.00185*Cos(i*Pi/8),0.00185*Sin(i*Pi/8),0.00085);
      glEnd
    end
  finally glPopAttrib;glUseProgram(oldProgram) end
end;

procedure DrawNewCabRA3;
var
  lights:string;
  i: Integer;
  z, animValue: Single;
  sigVal: Single;
  animSpec: TNewCabAnimSpec;
  itemTransform: TNewCabTransform;
  tick: Cardinal;
  dt: Single;
begin
  tick := GetTickCount;
  lights:=LampCode;
  dt := (tick-LastSwitchTick)*0.001;
  LastSwitchTick := tick;
  if dt>0.2 then dt:=0.2;
  // .dmd объекты в newcab экспортированы с ЛОКАЛЬНЫМ пивотом в центре каждого
  // объекта — координаты пивота (X,Y,Z) живут в objects_data.txt. Поэтому
  // рисуем каждый объект в Position3D(X, Y, Z) из его записи. Это работает
  // как у локомотива (DrawArrow / KuzovVnesh / passdoors) и в отличие от
  // old cab/main.dmd где пивот запечён в (0,0,0).
  for i := 0 to High(NewCabItems) do
  begin
    if NewCabItems[i].ModelID = 0 then Continue;

    if (Pos('indicator_LS_',NewCabItems[i].Name)=1) and
       not LampVisible(NewCabItems[i].Name,lights) then Continue;
    // Анимация press: PressOffset > PressTarget. PressOffset применяется
    // как небольшой dz сдвиг — конкретная нажатая кнопка визуально приседает.
    NewCabItems[i].PressOffset := NewCabItems[i].PressOffset
      + (NewCabItems[i].PressTarget - NewCabItems[i].PressOffset) * NEWCAB_PRESS_LERP;

    if (pFrame mod 600=0) and renderPBR and (Pos('indicator_LS_',NewCabItems[i].Name)=1) and diagnose then
      NewCabLog('ALS draw '+NewCabItems[i].Name);
    animSpec := CabAnimation[i];
    FillChar(itemTransform,SizeOf(itemTransform),0);
    animValue := NewCabAnimValue(animSpec, NewCabItems[i], i);
    if (NewCabItems[i].ItemType in [nciToggle,nciAzv,nciKey,nciDimmer]) or
       (Pos('arrow_voltmeter_',NewCabItems[i].Name)=1) then
      animValue := LerpTo(NewCabItems[i].SwitchAngle,animValue,26,dt);
    if animSpec.Mode = ncamNone then
      z := NewCabItems[i].BaseZ + NewCabItems[i].PressOffset
    else
      z := NewCabItems[i].BaseZ;

    // Подсветка индикаторов (buttonindicator_*) от аналоговых сигналов
    sigVal := 0;
    if Copy(string(NewCabItems[i].Name), 1, 16) = 'buttonindicator_' then
    begin
      // Ищем сигнал по имени
      if NewCabItems[i].Name = 'buttonindicator_open_passdoorsl' then
        sigVal := AnalogSignal[SIGNAL_DOOR_L_WARN]
      else if NewCabItems[i].Name = 'buttonindicator_open_passdoorsr' then
        sigVal := AnalogSignal[SIGNAL_DOOR_R_WARN]
      else if NewCabItems[i].Name = 'buttonindicator_close_passdoorsl' then
        sigVal := AnalogSignal[126]
      else if NewCabItems[i].Name = 'buttonindicator_close_passdoorsr' then
        sigVal := AnalogSignal[135]
      else if NewCabItems[i].Name = 'buttonindicator_steps' then
        sigVal := AnalogSignal[131]
      else if NewCabItems[i].Name = 'buttonindicator_maintaining_speed' then
        sigVal := AnalogSignal[SIGNAL_SPEED_HOLD]
      else if NewCabItems[i].Name = 'buttonindicator_mirror_heating' then
        sigVal := AnalogSignal[178];

      // Если сигнал > 0 — индикатор горит зелёным
      if sigVal > 0.5 then
        glColor4f(0, 1, 0, 1)
      else
        glColor4f(0.3, 0.3, 0.3, 1);
    end
    else if (NewCabItems[i].Name='button_microphone') and PAOnAir then glColor4f(0.22,1,0.41,1)
    else if (NewCabItems[i].Name='button_start_recording') and PAArmed then glColor4f(1,0.24,0.12,1)
    else if (NewCabItems[i].Name='button_replay') and PAPlaying then glColor4f(0.28,0.74,1,1)
    else if Pos('indicator_',NewCabItems[i].Name)=1 then begin
      if Pos('indicator_LS_',NewCabItems[i].Name)=1 then sigVal:=1
      else if NewCabItems[i].Name='indicator_KDL' then sigVal:=AnalogSignal[126]
      else if NewCabItems[i].Name='indicator_KDP' then sigVal:=AnalogSignal[135]
      else if NewCabItems[i].Name='indicator_parking_brake' then sigVal:=Ord(Parked)
      else if NewCabItems[i].Name='indicator_active cabin' then sigVal:=Ord(ControlAlive and not ChangingEnds)
      else if NewCabItems[i].Name='indicator_battery' then sigVal:=Ord(Nodes[Network.CabIndex].I110>0)
      else if NewCabItems[i].Name='indicator_overheating_axle_boxes' then sigVal:=Ord(AxleAlarm)
      else if NewCabItems[i].Name='indicator_alarm' then sigVal:=Ord(FireAlarm or AxleAlarm or Emergency or Air.Emergency or Packs[1].Overheat or Packs[2].Overheat or Packs[1].PressureTrip or Packs[2].PressureTrip or ((SkifStage=skReady) and (StartBlock<>'') and (GetRRSHandlePos=0)))
      else if NewCabItems[i].Name='indicator_anxiety' then sigVal:=Ord(Air.Main<5.5)
      else if NewCabItems[i].Name='indicator_SOT' then sigVal:=Ord(BrakesReleased(False))
      else if NewCabItems[i].Name='indicator_SOTH' then sigVal:=Ord(BrakesReleased(True));
      if BoardOn and (sigVal>0) then glColor4f(1,1,1,1) else glColor4f(0.085,0.085,0.085,1)
    end

    else
      glColor4f(1, 1, 1, 1);

    if Pos('indicator_LS_',NewCabItems[i].Name)=1 then begin
      if Pos('_MP',NewCabItems[i].Name)>0 then glColor4f(PomLight,PomLight,PomLight,1) else glColor4f(ScreenLight,ScreenLight,ScreenLight,1);
    end;
    BeginObj3D;
      Position3D(NewCabItems[i].X, NewCabItems[i].Y, z);

      // Сначала базовая ориентация/pivot конкретной модели, затем ось и
      // величина из XML RA-3.
      OrientCabPart(NewCabItems[i].Name);
      ApplyNewCabAnim(animSpec, animValue, itemTransform);
      if NewCabItems[i].Name='button_microphone' then DrawMicSleeve;

      if (NewCabItems[i].Name = 'display_MFDU') and (MFDUTexture <> 0) then
      begin
        glPushAttrib(GL_LIGHTING_BIT or GL_CURRENT_BIT);
        glDisable(GL_LIGHTING);
        BindMFDU;
      end
      else if NewCabItems[i].TextureID <> 0 then
        SetTexture(NewCabItems[i].TextureID);

      if (Pos('indicator_',NewCabItems[i].Name)=1) or (Pos('buttonindicator_',NewCabItems[i].Name)=1) then begin
        glPushAttrib(GL_ENABLE_BIT or GL_POLYGON_BIT);
        glDisable(GL_LIGHTING);glDisable(GL_CULL_FACE);
        glEnable(GL_POLYGON_OFFSET_FILL);glPolygonOffset(-1,-1);
        DrawModel(NewCabItems[i].ModelID,0,False);glPopAttrib
      end else PDraw(NewCabItems[i].ModelID,0,False);
      if (NewCabItems[i].Name='display_MFDU') and (MFDUTexture<>0) then glPopAttrib;
      if NewCabItems[i].ItemType<>nciGeneric then begin
        LerpTo(PickMeshes[i].glow,Ord(HoverMode and NewCabItems[i].Hovered),35,dt);
        if PickPreview=i then HighlightControl(NewCabItems[i].ModelID,1,False)
        else if HoverMode then HighlightControl(NewCabItems[i].ModelID,PickMeshes[i].glow,Captured=i)
      end;
    EndObj3D;
  end;
  glColor4f(1, 1, 1, 1);
end;

function IsKeyDown(Key: Integer): Boolean;
begin
  
  Result := IsKeyDownEx(Key);
end;


var
  lastX: Single;
  MouseDeltaAccum: Single;
  MouseAccum: Single;
  LastValvePosition: Byte = 0;

// ============================================================================
// КОНТРОЛЛЕР РА-3 — портирован 1:1 из RRS v4.0.5 trac-controller.{cpp,h}
// (автор Дмитрий Притыкин, https://gitlab.com/maisvendoo/ra3).
//
// Это state-машина, не "угол прыжками". Состояния mode_pos:
//   0  — выбег (нейтраль)
//   1  — тяга,  trac_level  растёт от 0 до RRS_TRAC_MAX
//  -1  — тормоз, brake_level растёт от 0 до RRS_BRAKE_MAX
//  -2  — экстренное торможение
//
// Алгоритм клавиш A/D ровно как в trac-controller.cpp::stepKeysControl:
//   • Ctrl+D = моментальный сброс в выбег (приоритетная проверка, не
//     конфликтует с обычным D потому что идёт ПЕРВОЙ).
//   • mode_pos=0:    rising-edge A/D переводят в режим, ставят флаг traction
//                    /brake = false (блокировка непрерывного управления до
//                    отпускания клавиши и повторного нажатия).
//   • mode_pos=1:    A с traction=true > +1 шаг trac_level каждые
//                    HANDLE_MOTION_TIME сек (с Shift ? HANDLE_HIGH_SPEED_COEFF).
//                    D > -1 шаг trac_level (или возврат в выбег при 0).
//   • mode_pos=-1:   D с brake=true > +1 brake_level. A > -1 brake_level
//                    (или возврат в выбег при 0). brake_level=90 + новое
//                    нажатие D > переход в экстренное (-2).
//   • mode_pos=-2:   A > возврат в -1 с brake_level=90.
//
// Параметры из cfg/vehicles/ra3-head/trac-controller.xml: "0.1 8 10 10 8.0e-2"
//   handle_motion_time      = 0.1 сек (1 шаг level)
//   handle_high_speed_coeff = 8       (множитель при Shift)
//   trac_min                = 10      (% — минимум при включении тяги)
//   brake_min               = 10
//
// Визуальный угол ControllerAngle вычисляется как
//   handle_pos = (mode_pos*10 + trac_level - brake_level) / 100  ? [-1.1, +1]
//   ControllerAngle = sampled SIGNAL_KM_HANDLE keyframe.
// и передаётся в физику через SetVirtualController(handle_pos * 5).
// ============================================================================
const
  HANDLE_MOTION_TIME      : Single = 0.1;     // сек на 1 шаг level
  HANDLE_HIGH_SPEED_COEFF : Integer = 8;      // Shift ? 8
  RRS_TRAC_MIN            : Integer = 10;     // %
  RRS_BRAKE_MIN           : Integer = 10;
  RRS_TRAC_MAX            : Integer = 90;     // 100 - trac_min
  RRS_BRAKE_MAX           : Integer = 90;     // 100 - brake_min

var
  // RRS state-машина (соответствует trac-controller.h:60-77)
  RRS_mode_pos          : Integer = 0;       // 0 / 1 / -1 / -2
  RRS_mode_pos_old      : Integer = 0;
  RRS_trac_level        : Integer = 0;       // 0..90
  RRS_brake_level       : Integer = 0;       // 0..90
  RRS_traction          : Boolean = False;   // разрешение непрерывного управления в тяге
  RRS_brake             : Boolean = False;   // разрешение непрерывного управления в тормозе
  RRS_old_a_key         : Boolean = False;
  RRS_old_d_key         : Boolean = False;
  RRS_handle_motion_speed: Integer = 0;      // ±1, ±8
  RRS_motion_timer_acc  : Single  = 0.0;     // аккумулятор для шага через HANDLE_MOTION_TIME

  CtrlLastUpdateTick    : Cardinal = 0;

// Публичный геттер handle_pos из RRS state-машины (см. interface).
// Это то самое, что RRS возвращает из TracController::getHandlePosition().
function GetRRSHandlePos: Single;
begin
  Result := (RRS_mode_pos * 10 + RRS_trac_level - RRS_brake_level) / 100.0;
end;

// Шаг уровня — вызывается каждые HANDLE_MOTION_TIME сек.
// Соответствует RRS slotTracLevelProcess + slotBrakeLevelProcess:
//   trac_level  += handle_motion_speed * mode_pos
//   brake_level += handle_motion_speed * mode_pos
procedure StepRRSLevels;
begin
  if RRS_mode_pos = 1 then
  begin
    RRS_trac_level := RRS_trac_level + RRS_handle_motion_speed * RRS_mode_pos;
    if RRS_trac_level < 0 then RRS_trac_level := 0;
    if RRS_trac_level > RRS_TRAC_MAX then RRS_trac_level := RRS_TRAC_MAX;
  end
  else if RRS_mode_pos = -1 then
  begin
    RRS_brake_level := RRS_brake_level + RRS_handle_motion_speed * RRS_mode_pos;
    if RRS_brake_level < 0 then RRS_brake_level := 0;
    if RRS_brake_level > RRS_BRAKE_MAX then RRS_brake_level := RRS_BRAKE_MAX;
  end;
end;

procedure UpdateControllerAndDraw;
var
  lbNow: Boolean;
  aKey, dKey, shiftKey, ctrlKey: Boolean;
  deltaPx: Single;

  now: Cardinal;
  dtSec: Single;
  handle_pos_norm: Single;
begin
  if ControllerModelID = 0 then Exit;

  now := GetTickCount;
  if CtrlLastUpdateTick = 0 then
    dtSec := 0.016
  else
    dtSec := (now - CtrlLastUpdateTick) / 1000.0;
  if dtSec > 0.1 then dtSec := 0.1;
  CtrlLastUpdateTick := now;

  lbNow := IsKeyDownEx(VK_LBUTTON);

  // =========================
  // DRAG START/STOP
  // =========================
  if (Captured < 0) and HoveredController and lbNow and not LastLButtonState then
  begin
    DraggingController := True;
    MouseAccum := 0;
    DragStartX:=MoveXcoord;DragStartY:=MoveYcoord;
    DragAxis:=0;NeutralLatch:=False;
  end;

  if DraggingController and not lbNow then
    DraggingController := False;

  LastLButtonState := lbNow;

  // =========================
  // KEYBOARD — RRS trac-controller.cpp::stepKeysControl 1:1
  // =========================
  aKey     := IsKeyDownEx(Ord('A'));
  dKey     := IsKeyDownEx(Ord('D'));
  shiftKey := IsKeyDown(VK_SHIFT);
  ctrlKey  := IsKeyDown(VK_CONTROL);

  // По умолчанию мотор не двигается (если ничего не нажато)
  RRS_handle_motion_speed := 0;

  // -- Ctrl+D = моментальный сброс в выбег (RRS:71) ---------------------
  // Эта проверка ИДЁТ ПЕРВОЙ — и потому Ctrl+D не конфликтует с обычным
  // D. Когда зажат Ctrl, обычная ветка обработки D не выполняется.
  if (ctrlKey and dKey) or (ControllerTap and (RRS_mode_pos<>-2)) then
  begin
    RRS_mode_pos := 0;
    RRS_handle_motion_speed := 0;
    RRS_brake := False; RRS_brake_level := 0;
    RRS_traction := False; RRS_trac_level := 0;
    RRS_old_a_key := True;  // блокируем непрерывное управление до отпускания
    RRS_old_d_key := True;
  end
  else if RRS_mode_pos = -2 then
  begin
    // -- Экстренное торможение (RRS:81) ---------------------------------
    // Возврат в максимальный уровень торможения по нажатию A
    if aKey then
    begin
      RRS_mode_pos := -1;
      RRS_brake_level := 90;
    end;
  end
  else if RRS_mode_pos = 0 then
  begin
    // -- Контроллер в выбеге (RRS:90) -----------------------------------
    RRS_trac_level := 0;
    RRS_brake_level := 0;
    if dKey and not RRS_old_d_key then
    begin
      RRS_mode_pos := -1;
      RRS_brake := False;  // блокируем непрерывное до 2-го нажатия
    end;
    if aKey and not RRS_old_a_key then
    begin
      RRS_mode_pos := 1;
      RRS_traction := False;
    end;
  end
  else if RRS_mode_pos = -1 then
  begin
    // -- Контроллер в торможении (RRS:104) ------------------------------
    RRS_traction := False;
    if aKey then
    begin
      // Возврат в выбег при brake_level=0
      if RRS_brake_level = 0 then
      begin
        RRS_mode_pos := 0;
        RRS_brake := False;
        RRS_handle_motion_speed := 0;
      end
      else
      begin
        if shiftKey then RRS_handle_motion_speed := HANDLE_HIGH_SPEED_COEFF
        else RRS_handle_motion_speed := 1;
      end;
    end;
    if dKey then
    begin
      if RRS_brake then
      begin
        if shiftKey then RRS_handle_motion_speed := -HANDLE_HIGH_SPEED_COEFF
        else RRS_handle_motion_speed := -1;
      end
      else
        RRS_handle_motion_speed := 0;
      // После максимального уровня торможения переход в экстренное
      // (только новым нажатием клавиши)
      if (RRS_brake_level = 90) and not RRS_old_d_key then
        RRS_mode_pos := -2;
    end
    else
      RRS_brake := True;  // разрешаем после отпускания клавиши
  end
  else if RRS_mode_pos = 1 then
  begin
    // -- Контроллер в тяге (RRS:139) ------------------------------------
    RRS_brake := False;
    if dKey then
    begin
      // Возврат в выбег при trac_level=0
      if RRS_trac_level = 0 then
      begin
        RRS_mode_pos := 0;
        RRS_traction := False;
        RRS_handle_motion_speed := 0;
      end
      else
      begin
        if shiftKey then RRS_handle_motion_speed := -HANDLE_HIGH_SPEED_COEFF
        else RRS_handle_motion_speed := -1;
      end;
    end;
    if aKey then
    begin
      if RRS_traction then
      begin
        if shiftKey then RRS_handle_motion_speed := HANDLE_HIGH_SPEED_COEFF
        else RRS_handle_motion_speed := 1;
      end
      else
        RRS_handle_motion_speed := 0;
    end
    else
      RRS_traction := True;  // разрешаем после отпускания клавиши
  end;

  RRS_old_a_key := aKey;
  RRS_old_d_key := dKey;

  // Ctrl+D remains the quick coast command. N closes the EPK valve.
  // -- ТАЙМЕР: каждые HANDLE_MOTION_TIME сек > 1 шаг level --------------
  // Эквивалент tracTimer/brakeTimer в RRS (timeout=0.1).
  RRS_motion_timer_acc := RRS_motion_timer_acc + dtSec;
  while RRS_motion_timer_acc >= HANDLE_MOTION_TIME do
  begin
    RRS_motion_timer_acc := RRS_motion_timer_acc - HANDLE_MOTION_TIME;
    StepRRSLevels;
  end;

  RRS_mode_pos_old := RRS_mode_pos;

  // =========================
  // MOUSE DRAG — переведено на RRS-state
  // 1 шаг drag (DRAG_PX_PER_STEP пикселей) = 1 единица level (или
  // переход режима 0>1/-1).
  // =========================
  if DraggingController then
  begin
    if DragAxis=0 then begin
      if Max(Abs(MoveXcoord-DragStartX),Abs(MoveYcoord-DragStartY))>=3 then
        DragAxis:=1+Ord(Abs(MoveYcoord-DragStartY)>Abs(MoveXcoord-DragStartX))
    end;
    if DragAxis<>0 then begin
      if DragAxis=1 then deltaPx:=MoveXcoord-DragStartX else deltaPx:=DragStartY-MoveYcoord;
      DragStartX:=MoveXcoord;DragStartY:=MoveYcoord;
      if not NeutralLatch then MouseAccum:=MouseAccum+deltaPx*DRAG_PX_PER_STEP/2.0
    end;

    // вправо (тяга)
    while MouseAccum >= DRAG_PX_PER_STEP do
    begin
      if RRS_mode_pos = 0 then
      begin
        RRS_mode_pos := 1;
        RRS_traction := True;
      end
      else if RRS_mode_pos = 1 then
      begin
        if RRS_trac_level < RRS_TRAC_MAX then
          RRS_trac_level := RRS_trac_level + 1;
      end
      else if RRS_mode_pos = -1 then
      begin
        if RRS_brake_level > 0 then
          RRS_brake_level := RRS_brake_level - 1
        else
          begin RRS_mode_pos:=0;NeutralLatch:=True;MouseAccum:=0;Break end;
      end
      else if RRS_mode_pos = -2 then
      begin
        RRS_mode_pos := -1;
        RRS_brake_level := 90;
      end;
      MouseAccum := MouseAccum - DRAG_PX_PER_STEP;
    end;

    // влево (тормоз)
    while MouseAccum <= -DRAG_PX_PER_STEP do
    begin
      if RRS_mode_pos = 0 then
      begin
        RRS_mode_pos := -1;
        RRS_brake := True;
      end
      else if RRS_mode_pos = -1 then
      begin
        if RRS_brake_level < RRS_BRAKE_MAX then
          RRS_brake_level := RRS_brake_level + 1;
      end
      else if RRS_mode_pos = 1 then
      begin
        if RRS_trac_level > 0 then
          RRS_trac_level := RRS_trac_level - 1
        else
          begin RRS_mode_pos:=0;NeutralLatch:=True;MouseAccum:=0;Break end;
      end;
      MouseAccum := MouseAccum + DRAG_PX_PER_STEP;
    end;
  end;

  // -- ВЫЧИСЛЕНИЕ УГЛА ИЗ handle_pos ------------------------------------
  // RRS handle_pos = (mode_pos*10 + trac_level - brake_level)/100  ? [-1.1, +1]
  handle_pos_norm := (RRS_mode_pos * 10 + RRS_trac_level - RRS_brake_level) / 100.0;
  InitAnimChannels;
  ControllerAngle := EvalAnim(AnimChannels[SIGNAL_KM_HANDLE],handle_pos_norm);

  // =========================
  // DRAW
  // =========================
  BeginObj3D;

    Position3D(CONTROLLER_POS_X, CONTROLLER_POS_Y, CONTROLLER_POS_Z);
    RotateX(ControllerAngle);

    if ControllerTextureID <> 0 then
      SetTexture(ControllerTextureID);

    glColor4f(1,1,1,1);
    PDraw(ControllerModelID,0,False);
    if HoverMode and (HoveredController or DraggingController) then HighlightControl(ControllerModelID,1,DraggingController);

  EndObj3D;
end;

function BrakeDetent(start,delta:Integer):Integer;
begin
  Result:=start+delta;
  if Result<0 then Result:=0;
  if Result>2 then Result:=2;
end;

{$I RA3Track.inc}
var RouteLimitLogged:Boolean;
    LoggedSection,LoggedAspect:Integer;
procedure CheckCabProtection;
var pss,ack:Boolean;limit,current,upcoming,boundary,aspect,native:Integer;dist:Double;
begin
  pss:=False;limit:=0;
  if (ZDSVersion=55) and BoardOn and Breakers[15] then begin
    // Use the simulator vigilance notification. The legacy PSS byte varies with motion.
    ReadRA3Section(GradePicket,GradeForward,current,upcoming,boundary);
    dist:=-1;
    if not GradeForward then Inc(boundary);
    if (boundary>=1) and (boundary<=Length(Pieces)) and (TrackError<400) then
      dist:=Abs(Pieces[boundary-1].StartM-TrackM);
    aspect:=GetALS;native:=NativeSpeedLimit;
    UpdateBlockLimits(EPKSelected,aspect,current,upcoming,native,dist,GetDistanceValue);
    if aspect>0 then limit:=CabMeters.Limit;
    if EPKSelected and (aspect>0) then begin
      if not RouteLimitLogged or (LoggedSection<>current) or (LoggedAspect<>aspect) then begin
        AddToLogFile(EngineLog,Format('RA3 BLOK pk=%d ALS=%d trackRaw=%d nextRaw=%d native=%d limit=%d',
          [GradePicket,aspect,current,upcoming,native,CabMeters.Limit]));
        RouteLimitLogged:=True;LoggedSection:=current;LoggedAspect:=aspect
      end
    end else RouteLimitLogged:=False
  end;
  pss:=pss or RoutePSS or ((RouteDemandAt<>0) and (Cardinal(GetTickCount-RouteDemandAt)<250));
  ack:=IsKeyDownEx(90) or IsKeyDownEx(77) or (RBWindow<>0);
  Network.BlockPower:=BoardOn and Breakers[15];Network.BlockArmed:=EPKSelected;
  Network.BlockPSS:=pss;Network.BlockRB:=ack;Network.BlockLimit:=limit
end;
procedure UpdateBrakeHandle;
var
  incKey,decKey,lb,rb:Boolean;
  delta:Single;
  cmd:Byte;
begin

  lb:=IsKeyDownEx(VK_LBUTTON);
  rb:=BrakeTap;BrakeTap:=False;
  // The keyboard tap can begin and end between two rendered frames.
  incKey:=Edge(Char($DE));
  decKey:=Edge(Char($BA));
  if not DraggingController and (Captured<0) and HoveredBrake then
  begin
    if lb and not LastBrakeLButtonState then
    begin
      DraggingBrake:=True;
      BrakeMoved:=False;
      DragBrakeStartX:=MoveXcoord;
      DragBrakeStartY:=MoveYcoord;
      DragBrakeStartPos:=BrakeControllerPos;
    end;
    if rb and not lb then
      BrakeControllerPos:=BrakeDetent(BrakeControllerPos,-1);
  end;
  if DraggingBrake then
  begin
    delta:=MoveYcoord-DragBrakeStartY;
    if Abs(MoveXcoord-DragBrakeStartX)>Abs(delta) then delta:=MoveXcoord-DragBrakeStartX;
    if Abs(delta)>=22 then BrakeMoved:=True;
    if BrakeMoved then BrakeControllerPos:=BrakeDetent(DragBrakeStartPos,Trunc(delta/22));
    if not lb then begin
      if not BrakeMoved and CabFocused then
        BrakeControllerPos:=BrakeDetent(DragBrakeStartPos,1);
      DraggingBrake:=False;
    end;
  end else begin
    if incKey and not LastBrakeIncKey then BrakeControllerPos:=BrakeDetent(BrakeControllerPos,1);
    if decKey and not LastBrakeDecKey then BrakeControllerPos:=BrakeDetent(BrakeControllerPos,-1);
  end;
  if not DraggingBrake and (Edge(Char($BF)) or Edge(Char(VK_DIVIDE))) then
    BrakeControllerPos:=0;
  LastBrakeIncKey:=incKey;
  LastBrakeDecKey:=decKey;
  LastBrakeLButtonState:=lb;

  CabTractionLock:=CabTractionLock or DoorsUnsafe or LeftDoorsOpen or RightDoorsOpen or (DoorL+DoorR+StepL+StepR>0);
  if GetRRSHandlePos<=0 then NeedNeutral:=False
  else if CabTractionLock or (BrakeControllerPos=2) or Emergency or Parked or LeftDoorsOpen or
    RightDoorsOpen or (DieselState<>dsRunning) then NeedNeutral:=True;
  CabTractionLock:=CabTractionLock or NeedNeutral;
  Air.Handle:=BrakeControllerPos;
  if FirstBreak>=0 then CabTractionLock:=True;
  CheckCabProtection;
  UpdateEPK(EPKSelected,Nodes[Network.CabIndex].EPKTrip or
    ((RouteTripAt<>0) and (Cardinal(GetTickCount-RouteTripAt)<250)),GetRRSHandlePos=0,ReadSpeedKPH);
  if Network.EPKLatched then CabTractionLock:=True;
  Air.Emergency:=Network.EPKLatched or (FirstBreak>=0) or ValveOpen or Emergency or (RRS_mode_pos=-2);
  Air.Parked:=Parked;
  Network.Configured:=True;Network.Board:=BoardOn;
  Network.Purge:=not EmergencyKey and (SkifStage=skBoot);
  Network.CabHVAC:=Vent or Heat or Climate;
  Network.SalonHVAC:=ControlAlive and not EmergencyKey and (SalonMode<>3);
  Network.Lighting:=AnalogSignal[SIGNAL_SALON_LIGHT]>0;
  Network.Fuel:=Breakers[7];Network.Starter:=Breakers[5];
  Network.Gen:=Breakers[6];Network.HighBus:=Breakers[11];
  Network.LowBus:=Breakers[14];Network.Controls:=Breakers[20];
  Air.Powered:=BoardOn and (DieselState=dsRunning);
  cmd:=BrakeControllerPos+1;
  if LastValvePosition<>cmd then
  begin
    NewCabLog(Format('Brake pos=%d TM=%.3f TC=%.3f',
      [BrakeControllerPos+1,GetPressureTMf,GetPressureTCf]));
    if (LastValvePosition<>0) and not Emergency then
      case BrakeControllerPos of
        0: NotifyCab('Кран  1/3  Отпуск');
        1: NotifyCab('Кран  2/3  Перекрыша');
        2: NotifyCab('Кран  3/3  Торможение');
      end;
  end;
  LastValvePosition:=cmd;
end;

procedure DrawControllerBraking;
begin
  if ControllerBrakingModelID=0 then Exit;
  BrakeTargetAngle:=BrakeControllerPos*30.0;
  BrakeControllerAngle:=BrakeTargetAngle;
  BeginObj3D;
  Position3D(BRAKE_POS_X, BRAKE_POS_Y, BRAKE_POS_Z);
  RotateX(-BrakeControllerAngle);
  if ControllerTextureID <> 0 then
    SetTexture(ControllerTextureID);
  glColor4f(1,1,1,1);
  PDraw(ControllerBrakingModelID,0,False);
  if HoverMode and (HoveredBrake or DraggingBrake) then HighlightControl(ControllerBrakingModelID,1,DraggingBrake);
  EndObj3D;
end;

procedure DrawButtons;
begin
  // =========================
  // ПРУЖИНА (важно!)
  // =========================
  RB_Offset := RB_Offset + (RB_Target - RB_Offset) * 0.25;
  RBS_Offset := RBS_Offset + (RBS_Target - RBS_Offset) * 0.25;

  // =========================
  // RB
  // =========================
  glColor4f(1,1,1,1);

  DrawSimpleModel(
    ButtonRBModelID,
    RB_X, RB_Y,
    RB_Z + RB_Offset,
    ControllerTextureID
  );

  // =========================
  RBP_Offset:=RBP_Offset+(RBP_Target-RBP_Offset)*0.25;
  glColor4f(1,1,1,1);
  // =========================
  DrawSimpleModel(
    ButtonRBPModelID,
    RBP_X, RBP_Y, RBP_Z+RBP_Offset,
    ControllerTextureID
  );

  // =========================
  // RBS
  // =========================
  glColor4f(1,1,1,1);

  DrawSimpleModel(
    ButtonRBSModelID,
    RBS_X+0.00206255*RBS_Offset, RBS_Y+0.00258523*RBS_Offset,
    RBS_Z + 0.99999447*RBS_Offset,
    ControllerTextureID
  );
end;


procedure DrawArrow(ModelID: Integer; x, y, z, angle: Single);
begin
  if ModelID = 0 then Exit;

  BeginObj3D;
    Position3D(x, y, z);
    // DMD needles lie in XY. Orient local Z along the dial normal
    // (-0.32559, -0.80437, 0.49697), then rotate clockwise in its plane.
    glRotatef(-22.036,0,0,1);
    glRotatef(60.20,1,0,0);
    if (ModelID = ArrowPMModelID) or (ModelID = ArrowTMModelID) then
      glRotatef(10.792-angle,0,0,1)
    else glRotatef(-0.753-angle,0,0,1);
    glColor4f(1,1,1,1);
    if ArrowTextureID <> 0 then
      SetTexture(ArrowTextureID)
    else
      SetTexture(ControllerTextureID);
    PDraw(ModelID, 0, False);
  if HoverMode and (((ModelID=ButtonRBModelID) and HoveredRB and not HoveredRBP)
     or ((ModelID=ButtonRBPModelID) and HoveredRBP) or ((ModelID=ButtonRBSModelID) and HoveredRBS)) then
    HighlightControl(ModelID,1,IsKeyDownEx(VK_LBUTTON));
  EndObj3D;
end;

// Вспомогательная: плавное движение стрелки
var
  ArrowAngle_PM: Single = 0;
  ArrowAngle_BP: Single = 0;
  ArrowAngle_TC1: Single = 0;
  ArrowAngle_TC2: Single = 0;
  LastGaugeTick: Cardinal;
  GaugeLogged: Boolean;

procedure DrawArrows;
var
  angle,pm,bp,tc1,tc2,dt: Single;
  tick: Cardinal;
begin
  tick := GetTickCount;
  dt := (tick-LastGaugeTick)*0.001;
  if (LastGaugeTick=0) or (dt>0.15) then dt:=0.15;
  LastGaugeTick := tick;

  // Читаем сигналы
  pm  := AnalogSignal[SIGNAL_ARROW_PM];
  bp  := AnalogSignal[SIGNAL_ARROW_BP];
  tc1 := AnalogSignal[SIGNAL_ARROW_BC_FWD];
  tc2 := AnalogSignal[SIGNAL_ARROW_BC_BWD];
  if not GaugeLogged and (bp>0) then
  begin
    NewCabLog(Format('Gauges MPa PM=%.3f TM=%.3f TC=%.3f',[pm*1.2,bp*1.2,tc1*0.6]));
    GaugeLogged := True;
  end;
  // Интерполируем через KeyPoints
  angle := EvalAnim(AnimChannels[SIGNAL_ARROW_PM], pm);
  LerpTo(ArrowAngle_PM, angle, 10.0, dt);

  angle := EvalAnim(AnimChannels[SIGNAL_ARROW_BP], bp);
  LerpTo(ArrowAngle_BP, angle, 10.0, dt);

  angle := EvalAnim(AnimChannels[SIGNAL_ARROW_BC_FWD], tc1);
  LerpTo(ArrowAngle_TC1, angle, 10.0, dt);

  angle := EvalAnim(AnimChannels[SIGNAL_ARROW_BC_BWD], tc2);
  LerpTo(ArrowAngle_TC2, angle, 10.0, dt);

  DrawArrow(ArrowPMModelID,1.164639,10.638266,2.752211,ArrowAngle_PM);
  DrawArrow(ArrowTMModelID,1.164639,10.638266,2.752211,ArrowAngle_BP);
  DrawArrow(ArrowTC1ModelID,1.065274,10.679037,2.751722,ArrowAngle_TC1);
  DrawArrow(ArrowTC2ModelID,1.065274,10.679037,2.751722,ArrowAngle_TC2);
end;

var
  NativeHints: array[158..198] of string;
  HintsLoaded: Boolean;

procedure LoadNativeHints;
var lines: TStringList; i,id,k: Integer; path,line: string;
begin
  HintsLoaded := True;
  lines := TStringList.Create;
  try
    try
      path := ExtractFilePath(ParamStr(0))+'lang\'+ExtractFileName(ReadSettingsValue('Lang'));
      if not FileExists(path) then path := ExtractFilePath(ParamStr(0))+'lang\Russian.lng';
      lines.LoadFromFile(path);
      for i:=0 to lines.Count-1 do
      begin
        line:=lines[i];
        k:=Pos('.',line);
        if k<2 then Continue;
        id:=StrToIntDef(Copy(line,1,k-1),0);
        // Keep driving safety, vigilance and signalling warnings intact.
        case id of
          158,159,160..162,164..190,197,198:
            NativeHints[id]:=Trim(Copy(line,k+1,MaxInt));
        end;
      end;
    except
      NewCabLog('Cannot read native hint labels');
    end;
  finally
    lines.Free;
  end;
end;

function IsRA3NativeHint(const S: string): Boolean;
var i: Integer; t: string;
begin
  Result:=False;
  if (Length(S)<8) or not IsRA3Active then Exit;
  if not HintsLoaded then LoadNativeHints;
  t:=TrimLeft(S);
  // Observe the route warnings without suppressing or replacing either message.
  if (NativeHints[158]<>'') and (Pos(NativeHints[158],t)=1) then RouteDemandAt:=GetTickCount;
  if (NativeHints[159]<>'') and (Pos(NativeHints[159],t)=1) then RouteTripAt:=GetTickCount;
  for i:=160 to High(NativeHints) do
    if (NativeHints[i]<>'') and (Pos(NativeHints[i],t)=1) then
    begin
      Result:=True;
      Exit;
    end;
  Result:=(Pos('Поставьте кран 395',t)=1) or
          (Pos('главный/быстродействующий выключен',t)=1) or
          (Pos('Поднимите токопри',t)=1);
end;

function ControlCaption(const n:string):string;
const az:array[1..31] of string=(
 'Подогрев ТФ1 МТУ','Подогрев ТФ2 МТУ','Управление МТУ','Питание ГМП','Стартер',
 'Генератор','Топливный насос','ПЖД 1','ПЖД 2','Торможение','110 В управления',
 'Потребители','МФДУ','24 В управления','БЛОК','КВАРЦ','ЦИК П','ЦИК Л',
 'Бортовая сеть','Цепи управления','Прожектор','Буферные фонари','Радиостанция',
 'Дополнительное оборудование','Обогрев зеркал','Стеклоочистители','Розетка 24 В',
 'Управление дверями','АСОТП','Резерв 1','Резерв 2');
var k:Integer;
begin
 Result:='';
 if Pos('azv_',n)=1 then begin
   k:=StrToIntDef(Copy(n,5,Pos('_',Copy(n,5,100))-1),0);
   if (k>=1) and (k<=31) then Result:='АЗВ '+IntToStr(k)+'   '+az[k];
   Exit
 end;
 if n='buttonindicator_maintaining_speed' then Result:='Поддержание скорости';
 if n='buttonindicator_open_passdoorsr' then Result:='Открыть правые двери [Y]';
 if n='buttonindicator_close_passdoorsr' then Result:='Закрыть правые двери [Shift+Y]';
 if n='buttonindicator_open_passdoorsl' then Result:='Открыть левые двери [T]';
 if n='buttonindicator_close_passdoorsl' then Result:='Закрыть левые двери [Shift+T]';
 if n='buttonindicator_steps' then Result:='Подножки [Shift+R]';
 if n='buttonindicator_mirror_heating' then Result:='Обогрев зеркал';
 if n='button_boardnet_off' then Result:='Отключить бортсеть [I]';
 if n='button_boardnet_on' then Result:='Включить бортсеть [U]';
 if n='button_emergency_stop' then Result:='Аварийный останов';
 if n='button_minus' then Result:='Уменьшить заданную скорость';
 if n='button_plus' then Result:='Увеличить заданную скорость';
 if n='button_speed_selection' then Result:='Задать текущую скорость';
 if n='button_diesel_start' then Result:='Пуск дизеля [P]';
 if n='button_diesel_stop' then Result:='Остановка дизеля [O]';
 if n='button_windscreen_washers' then Result:='Омыватель';
 if n='button_whistle_M' then Result:='Свисток';
 if n='button_whistle_MP' then Result:='Свисток помощника';
 if n='button_emergency_management' then Result:='Аварийное управление';
 if n='button_microphone' then Result:='Микрофон   Удерживайте 0,3 с';
 if n='button_sand' then Result:='Подача песка';
 if n='button_replay' then Result:='Повтор';
 if n='button_start_recording' then Result:='Начать запись';
 if n='button_typhon_M' then Result:='Тифон';
 if n='button_typhon_MP' then Result:='Тифон помощника';
 if n='button_transition' then Result:='Переход';
 if n='button_recharge' then Result:='Подпитка';
 if n='key_emergency_management' then Result:='Ключ аварийного управления [Shift+E]';
 if n='dimmer_brightness_M' then Result:='Яркость дисплея машиниста';
 if n='dimmer_brightness_MP' then Result:='Яркость БИЛ-ПОМ';
 if n='dimmer_temperature_cabin' then Result:='Температура кабины';
end;

function SwitchName(const N:string):string;
begin
  Result := 'Переключатель';
  if N='toggle_searchlight' then Result:='Прожектор'
  else if N='toggle_direction_of_movement' then Result:='Реверсор'
  else if N='toggle_parking_brake' then Result:='Стояночный тормоз'
  else if N='toggle_lighting_salon' then Result:='Освещение салона'
  else if N='cap_recharge' then Result:='Крышка подзарядки'
  else if N='cap_transition' then Result:='Крышка перехода'
  else if N='cap_emergency_management' then Result:='Крышка аварийного управления'
  else if N='toggle_windscreen_wipers' then Result:='Стеклоочистители'
  else if N='toggle_buffered_warning_lights' then Result:='Буферные фонари'
  else if N='toggle_maneuvering_warning_lights' then Result:='Маневровые огни'
  else if N='toggle_cabin_lighting' then Result:='Освещение кабины'
  else if N='toggle_EPK' then Result:='ЭПК'
  else if N='toggle_PZD' then Result:='Подогреватель'
  else if N='toggle_glass_heating' then Result:='Обогрев стекла [Shift+F]'
  else if N='toggle_heater_cabin' then Result:='Отопление кабины'
  else if N='toggle_trolley_lighting' then Result:='Освещение тележек'
  else if N='toggle_climate_control_salon' then Result:='Климат салона'
  else if N='toggle_conditioner_cabin' then Result:='Кондиционер'
  else if N='toggle_ventilation_cabin' then Result:='Вентиляция'
  else if N='toggle_reserve' then Result:='Резерв'
  else if Pos('toggle_remote_control_lighting_',N)=1 then Result:='Подсветка пульта';
end;

function RA3Prompt: string;
const
  direction: array[-1..1] of string = ('назад','нейтраль','вперёд');
  beam: array[0..2] of string = ('выкл','тускло','ярко');
var i,k,nPos: Integer; name, state: string;
begin
  Result:='';
  if FirstBreak>=0 then Result:=Format('Разрыв СА-3 между вагонами %d и %d. Экстренное торможение',[FirstBreak+1,FirstBreak+2])
  else if Network.EPKLatched then Result:='Сработал ЭПК. Остановка, ЭПК включён, контроллер в ноль'
  else if Emergency then Result:='Экстренное торможение. Остановитесь, КМ в ноль, ПКМ по кнопке'
  else if not Breakers[19] then Result:='Включите АЗВ 19 бортсети'
  else if not BoardOn then Result:='Включите бортсеть [U]'
  else if not ControlAlive then Result:='Проверьте питание 24/110 В и АЗВ 11, 14, 20'
  else if not Breakers[13] then Result:='Включите АЗВ 13 МФДУ'
  else if ChangingEnds then Result:='ПЕРЕХОД. Удерживайте U 1-2 с во второй кабине'
  else if EmergencyKey then Result:='БУДо. Аварийное управление [Shift+E]. Перед пуском проверьте нейтраль'
  else if SkifStage<>skReady then Result:=BootTip
  else if not (Breakers[3] and Breakers[5] and Breakers[7] and Breakers[20]) then
    Result:='Проверьте АЗВ 3, 5, 7 и 20'
  else if DieselState=dsPriming then Result:='Подача топлива. Оставьте КМ в нуле'
  else if DieselState=dsCranking then Result:='Работает стартер. Дождитесь запуска'
  else if DieselState=dsOff then
  begin
    if GetRRSHandlePos<>0 then Result:='Установите КМ в ноль [Ctrl+D]'
    else if StartBlock<>'' then Result:=StartBlock
    else if GetDieselRPM>45 then Result:='Дождитесь остановки дизеля'
    else if (ConfirmUntil<>0) and (Integer(ConfirmUntil-GetTickCount)>0) then
      Result:='Повторите ПУСК [P]'
    else Result:='ПУСК [P] дважды по 1-2 с, интервал до 5 с';
  end
  else if not EPKSelected then Result:='Включите ЭПК [Shift+N]'
  else if not Breakers[28] then Result:='Включите АЗВ 28 контроля дверей'
  else if not Breakers[4] then Result:='Включите АЗВ 4 гидропередачи'
  else if LeftDoorsOpen or RightDoorsOpen then Result:='Закройте двери [Shift+T / Shift+Y]'
  else if Air.WagonBrakeFault then Result:='Самоторможение вагонов [F9, №30]'
  else if Parked then Result:='Отпустите стояночный тормоз [Ctrl+Shift+B]'
  else if ParkingApplied then Result:='Отпуск стояночного тормоза'
  else if (CabDir=0) and (GetRRSHandlePos<>0) then Result:='Перед выбором направления поставьте КМ в ноль [Ctrl+D]'
  else if CabDir=0 then Result:='Выберите направление [W вперёд / S назад]'
  else if NeedNeutral then Result:='Сбросьте КМ в ноль [Ctrl+D или ПКМ на КМ]'
  else if (Air.Handle<>0) and (CylinderMax>=ContactPressure) then Result:='Отпуск [/] или кран в положение 1'
  else if HoldingBrake then Result:='Удержание. Для трогания задайте тягу [A]'
  else if (CylinderMax>=ContactPressure) and (GetRRSHandlePos>0) then Result:=Format('Отпуск тормозов. ТЦ %.2f',[CylinderMax])
  else if GetPressureTCf>0.25 then Result:='Тормозные цилиндры под давлением'
  else if GetRRSHandlePos=0 then Result:='КМ в нуле. Тяга [A]  Тормоз [D]'
  else Result:=Format('КМ %d%%   Выбег [Ctrl+D]',[Round(GetRRSHandlePos*100)]);
  if (MessageUntil<>0) and (Integer(MessageUntil-GetTickCount)>0) then Result:=CabMessage;
  i:=HoveredNewCabIdx;
  if Captured>=0 then i:=Captured;
  if (i>=0) and (i<Length(NewCabItems)) and (NewCabItems[i].ItemType<>nciToggle) then begin
    name:=NewCabItems[i].Name;state:=ControlCaption(name);
    if state<>'' then begin
      case NewCabItems[i].ItemType of
        nciDimmer:begin
          if name='dimmer_temperature_cabin' then state:=state+Format('   %.1f °C',[ClimateTarget])
          else state:=state+'   '+IntToStr(Toggle3State[i])+'%';
          state:=state+'   ЛКМ + движение мыши'
        end;
        nciKey,nciAzv:if NewCabItems[i].Toggled then state:=state+'   вкл' else state:=state+'   выкл';
        nciButton:begin
          if name='button_sand' then state:=state+'   удерживайте ЛКМ'
          else if name='buttonindicator_mirror_heating' then begin
            if MirrorHeat then state:=state+'   вкл' else state:=state+'   выкл'
          end
        end
      end;
      Result:=state
    end
  end;
  if (i>=0) and (i<Length(NewCabItems)) and (NewCabItems[i].ItemType=nciToggle) then
  begin
    name:=NewCabItems[i].Name;
    nPos:=NewCabAnimSpec(name,nciToggle).ValueCount;
    k:=Toggle3State[i];
    if name='toggle_direction_of_movement' then state:=direction[CabDir]
    else if name='toggle_searchlight' then state:=beam[k]
    else if name='toggle_heater_cabin' then begin
      case k of 0:state:='выкл';1:state:='ступень I';2:state:='ступень II' end
    end
    else if name='toggle_PZD' then begin
      case k of 0:state:='выкл';1:state:='своя кабина';2:state:='обе головы' end
    end
    else if nPos>2 then state:=Format('%d из %d',[k+1,nPos])
    else if NewCabItems[i].Toggled then state:='вкл' else state:='выкл';
    if Pos('cap_',name)=1 then begin
      if NewCabItems[i].Toggled then state:='открыта' else state:='закрыта'
    end;
    Result:=SwitchName(name)+'   '+state;
    if nPos>2 then Result:=Result+'   ЛКМ шаг / ПКМ назад' else Result:=Result+'   ЛКМ переключить';
  end;
  if (HoveredBrake or DraggingBrake) and not Emergency and (RRS_mode_pos<>-2) then
    case BrakeControllerPos of
      0: Result:='Кран  1/3  Отпуск';
      1: Result:='Кран  2/3  Перекрыша';
      2: Result:='Кран  3/3  Торможение';
    end;
  if (i<0) and HoveredController then Result:=Format('Контроллер   %d%%   ЛКМ + движение мыши',[Round(GetRRSHandlePos*100)]);
  if (i<0) and HoveredRB then Result:='Рукоятка бдительности [Пробел]';
  if (i<0) and HoveredRBS then Result:='РБС [Пробел]';
  if (i<0) and HoveredRBP then Result:='РБ помощника [Пробел]';
  if (MessageUntil<>0) and (Integer(MessageUntil-GetTickCount)>0) then Result:=CabMessage;
  if PAOnAir or PAWaiting or PAPlaying then Result:=PAStatus;
  if AxleAlarm then Result:='Перегрев буксы';
  if FireAlarm then Result:='АСОТП. Пожар';
  if Emergency then Result:='Экстренное торможение. КМ в ноль, ПКМ по кнопке';
  if FirstBreak>=0 then Result:=Format('Разрыв СА-3 между вагонами %d и %d. Экстренное торможение',[FirstBreak+1,FirstBreak+2]);
  Result:='РА-3   '+Result;
end;

procedure InitRA3;
begin
  if not IsRA3Active then Exit;
  InitCabRA3;
  InitNewCabRA3;
  InitLocoRA3;
  if diagnose and not RA3_WagonInitialized then PLog('start middle');
  InitWagonRA3;
  InitDynamicRA3;
  WriteRA3CameraInit;
end;

// Флаг "предыдущее состояние IsRA3Active" — чтобы детектировать момент
// ВХОДА в РА-3 (False > True). На этом моменте автоматически:
//   1) Перезапускаем камеру (CAM_INIT_X/Y/Z) если опция MainCamera в кфг
//   2) Включаем РА-3 booster (если ещё не активен)
// Раньше это делалось вручную через Alt+Z — теперь автоматически.
var
  RA3_PrevActive: Boolean = False;

// Синхронизация состояний тогглов newcab > AnalogSignal
// Вызывается каждый кадр после UpdateNewCabClicks
{$I RA3MFDU.inc}
{$I Destination.inc}
procedure TraceAir;
var line: string;
begin
  if (LastAirTrace=0) and (SysUtils.GetEnvironmentVariable('RA3_TRACE')='1') then AirTraceInterval:=100;
  if GetTickCount-LastAirTrace<AirTraceInterval then Exit;
  LastAirTrace:=GetTickCount;
  line:=Format('pos=%d km=%.2f lock=%d v=%.3f zds=%.0f F=%.2f PM=%.2f TM=%.3f TC=%.3f/%.3f',
    [Air.Handle+1,GetRRSHandlePos,Ord(CabTractionLock),ReadSpeedKPH,GetSpeedValue2,
     GetLocSection36,Air.Main,Air.Pipe,CylinderMax,CylinderMin]);
  line:=line+Format(' D1=%d/%d D2=%d/%d EPK=%d ALS=%s',
    [Ord(Packs[1].DieselState),Round(PackRPM(1)),Ord(Packs[2].DieselState),Round(PackRPM(2)),Ord(EPKSelected),LampCode]);
  if RA3NumberSelected then
    line:=line+Format(' line=%.4f coord=%s',[ReadLineSpeed,GetCoordinatesFormatted]);
  if AirTraceInterval=100 then line:=line+Format(' pk=%d grade=%.2f valve=%d',[GradePicket,RouteGrade,Ord(ValveOpen)]);
  if (AirTraceInterval=100) and (TrainLast=2) then line:=line+Format(' cars=%.4f/%.4f/%.4f gaps=%.3f/%.3f sa3=%.2f/%.2f bogie=%.3f/%.3f/%.3f',[CarState[0].V,CarState[1].V,CarState[2].V,1000*(CarState[0].Travel-CarState[1].Travel),1000*(CarState[1].Travel-CarState[2].Travel),CarState[0].Joint,CarState[1].Joint,TruckYaw[0,0],TruckYaw[1,0],TruckYaw[2,0]]);
  if (AirTraceInterval=100) and (TrainLast=2) then line:=line+Format(' bp=%.3f/%.3f/%.3f cyl=%.3f/%.3f/%.3f bus=%.2f/%.2f/%.2f gen=%.0f/%.0f',[Nodes[0].BP,Nodes[1].BP,Nodes[2].BP,Nodes[0].TC[1],Nodes[1].TC[0],Nodes[2].TC[0],Nodes[0].U110,Nodes[1].U110,Nodes[2].U110,Nodes[0].GenV,Nodes[2].GenV]);
  if (AirTraceInterval=100) and (_addrLocoAngZ<>0) then line:=line+Format(' fit=%d/%d/%d x=%.3f/%.3f/%.3f yaw=%.3f/%.3f host=%.3f',[Ord(RailFit[0].Valid),Ord(RailFit[1].Valid),Ord(RailFit[2].Valid),RailFit[0].Bogie[0].Origin.X,RailFit[1].Lateral,RailFit[2].Lateral,RailFit[1].Heading,RailFit[2].Heading,PDouble(_addrLocoAngZ)^]);
  if AirTraceInterval=100 then line:=line+Format(' fan=%.0f gear=%d',[FanRPM[0],GearDetail]);
  if AirTraceInterval=100 then line:=line+Format(' anim=%.1f/%.1f/%.1f/%.1f/%.2f doors=%.2f/%.2f/%.2f volts=%.2f/%.2f',[ServiceAngle[0],ServiceAngle[1],PassageAngle,BladeAngle,WindowSlide,DoorMotion[0].l,DoorMotion[1].l,DoorMotion[2].l,Nodes[0].U24,Nodes[0].U110]);
  if AirTraceInterval=100 then line:=line+Format(' parent=%.4f slope=%.4f dz=%.4f/%.4f',[RA3ParentPitch,RailFit[0].Slope,RailFit[1].Height,RailFit[2].Height]);
  if AirTraceInterval=100 then line:=line+Format(' direct=%d linklost=%d sparefault=%d cab=%d',[Ord(Network.Direct),Ord(Nodes[Network.CabIndex].LinkLost),Ord(Nodes[Network.CabIndex].SpareFault),Network.CabIndex]);
  if AirTraceInterval=100 then line:=line+Format(' axleSpanErrMM=%.2f/%.2f/%.2f',[RailFit[0].CheckMM,RailFit[1].CheckMM,RailFit[2].CheckMM]);
  if AirTraceInterval=100 then line:=line+Format(' acceleration=%.3f limit=%d target=%d',[CabMeters.Acceleration,CabMeters.Limit,CabMeters.Target]);
  if AirTraceInterval=100 then line:=line+Format(' track=%.2f err=%.2f liveSeg=%d meshAxles=%d',[TrackM,Sqrt(TrackError),LiveIndex,MeshAxles]);
  if (AirTraceInterval=100) and (TrainLast>=1) then with CarState[0] do
    line:=line+Format(' slip=%.4f ax=%.4f/%.4f/%.4f/%.4f swayMM=%.3f rollDeg=%.4f pitchDeg=%.4f heaveMM=%.3f break=%d',[PeakSlip,Axle[0].Slip,Axle[1].Slip,Axle[2].Slip,Axle[3].Slip,1000*Sway.X,Roll.X*180/Pi,Pitch.X*180/Pi,1000*Heave.X,FirstBreak]);
  if line<>LastTraceLine then NewCabLog('air '+IntToStr(LastAirTrace)+' '+line);
  LastTraceLine:=line;
end;

procedure ResetPanelControls;
var i: Integer;
begin
  PAStop(True);ResetAux;SignPower:=False;
  RA3CancelMouse;PickPrevious:=-1;
  FillChar(CarGrade,SizeOf(CarGrade),0);FillChar(TruckYaw,SizeOf(TruckYaw),0);
  ProfileName:=''; SetLength(Pieces,0); RouteGrade:=0; ValveOpen:=False;
  PanelPage:=0; PackChoice:=0; HoldSpeed:=False;
  MPFault:=''; TempCab:=25.1;
  EmergencyKey:=False;PrevKey:=False;GlassHeat:=False;
  Desks[0].Saved:=False;Desks[1].Saved:=False;ChangingEnds:=False;TailKnown:=False;BackupMode:=False;ReservePage:=False;FuelPage:=False;
  FillChar(HeatRequest,SizeOf(HeatRequest),0);ResetJournal;WasControlAlive:=False;SetSkif(skOff);
  StartDown:=0;StopDown:=0;OffDown:=0;ControlAlive:=False;DisplayPower:=False;
  FillChar(PrevRunning,SizeOf(PrevRunning),0);FillChar(PrevConverter,SizeOf(PrevConverter),0);
  RouteDemandAt:=0;RouteTripAt:=0;RouteEPKAt:=0; EPKSelected:=False;ResetAir; Air.Active:=True; NeedNeutral:=False; BrakeControllerPos:=0;
  SpeedSetting:=0; LastValvePosition:=0; DraggingBrake:=False;
  StepsOn := True;
  MirrorHeat := False;
  LeftDoorsOpen := False;
  RightDoorsOpen := False;
  FillChar(FanRPM,SizeOf(FanRPM),0);
  RRSXmlAxes:=SysUtils.GetEnvironmentVariable('RA3_RRS_AXES')='1';
  FillChar(DoorMotion,SizeOf(DoorMotion),0);
  FillChar(ServiceOpen,SizeOf(ServiceOpen),0);FillChar(ServiceAngle,SizeOf(ServiceAngle),0);
  WindowOpen:=False;WindowSlide:=0;PassageOpen:=False;PassageAngle:=0;
  BladeSpeed:=0;BladePhase:=0;BladeAngle:=0;DoorsUnsafe:=False;
  DoorL:=0;DoorR:=0;StepL:=0;StepR:=0;DeploySteps:=False;GearTick:=0;
  ScreenLight := 1;
  for i := 0 to High(NewCabItems) do begin
    NewCabItems[i].Returning := False;
    NewCabItems[i].Toggled := NewCabItems[i].ItemType=nciAzv;
    Toggle3State[i] := 0;
    if NewCabItems[i].ItemType=nciDimmer then Toggle3State[i] := 100;
    if NewCabItems[i].Name='dimmer_temperature_cabin' then Toggle3State[i]:=36;
  end;
end;

// MPSU bits: left white, right white, left red, upper red pair.
function MarkerFlags(direction:Integer;tail:Boolean):Integer;
begin
 Result:=0;
 if not BoardOn or not Breakers[22] or (bufferMode=0) then Exit;
 if EmergencyKey and (tail or (direction=0)) then begin
   if tail and (bufferMode=2) then Result:=12;
   Exit
 end;
 if bufferMode=1 then begin
   if direction=0 then Result:=12 else if direction>0 then Result:=2 else Result:=1;
 end else if direction<1 then Result:=12
 else if bufferPattern=1 then Result:=3
 else if bufferPattern=2 then Result:=6
end;
procedure SyncToggleSignals;
var
  i: Integer;
begin
  for i := 0 to High(NewCabItems) do
  begin
    if NewCabItems[i].ItemType <> nciToggle then Continue;

    // Сопоставляем имя тумблера с сигналом
    if NewCabItems[i].Name = 'toggle_searchlight' then
    begin
      // 3-позиционный: 0>0.0, 1>0.5, 2>1.0
      if i < Length(Toggle3State) then
        AnalogSignal[SIGNAL_SPOTLIGHT] := Toggle3State[i] * 0.5;
    end
    else if NewCabItems[i].Name='toggle_maneuvering_warning_lights' then bufferMode:=Toggle3State[i]
    else if NewCabItems[i].Name='toggle_buffered_warning_lights' then bufferPattern:=Toggle3State[i]
    else if NewCabItems[i].Name = 'toggle_lighting_salon' then
      AnalogSignal[SIGNAL_SALON_LIGHT] := Toggle3State[i]*0.5
    else if NewCabItems[i].Name = 'toggle_parking_brake' then
      AnalogSignal[130] := Ord(NewCabItems[i].Toggled)
    else if NewCabItems[i].Name = 'toggle_glass_heating' then
      AnalogSignal[64] := Ord(NewCabItems[i].Toggled)
    else if NewCabItems[i].Name = 'toggle_cabin_lighting' then
      AnalogSignal[SIGNAL_CAB_LIGHT] := Toggle3State[i]*0.5
    else if NewCabItems[i].Name='toggle_remote_control_lighting_MP' then
      AssistLamp:=Ord(NewCabItems[i].Toggled and BoardOn and Breakers[12])
    else if NewCabItems[i].Name='toggle_trolley_lighting' then
      TruckLamp:=Ord(NewCabItems[i].Toggled and BoardOn and Breakers[22])
    else if NewCabItems[i].Name = 'toggle_remote_control_lighting_M' then
      AnalogSignal[SIGNAL_PULT_LIGHT] := Ord(NewCabItems[i].Toggled);
  end;
end;

{$I ConsistCheck.inc}
{$I ZoomCheck.inc}
{$I RA3Glass.inc}
procedure InspectDriver;
var buf:Pointer;bytesNeeded:Integer;
begin
 bytesNeeded:=sceneW*sceneH*4;
 if bytesNeeded<=0 then Exit;
 GetMem(buf,bytesNeeded);
 try
  glReadPixels(0,0,sceneW,sceneH,GL_RGBA,GL_UNSIGNED_BYTE,buf);
  with TFileStream.Create(PRoot+'driver.rgba',fmCreate) do
  try WriteBuffer(buf^,bytesNeeded) finally Free end;
  NewCabLog(Format('driver %d %d cam %.2f %.2f %.2f yaw %.2f',[sceneW,sceneH,PSingle(ADDR_CAM_X)^,PSingle(ADDR_CAM_Y)^,PSingle(ADDR_CAM_Z)^,PSingle($9004398)^]))
 finally FreeMem(buf) end
end;

// Inactive end: draw physical parts only. Do not tick controls, duplicate
// the active instruments or replace the projection used by pointer picking.
// The BI front is a separate model. With power off, close the same
// aperture without drawing the powered keypad, labels or indicators.
procedure DrawRA3DarkBlock;
const
  left=-0.117728; right=0.117226; face=0.00131841;
  top=0.260002; bottom=0.076778;
var oldProgram,oldUnit:GLint;
begin
  glGetIntegerv(GL_CURRENT_PROGRAM,@oldProgram);
  glGetIntegerv(GL_ACTIVE_TEXTURE,@oldUnit);
  glPushAttrib(GL_ENABLE_BIT or GL_TEXTURE_BIT or GL_CURRENT_BIT or GL_DEPTH_BUFFER_BIT);
  glPushMatrix;
  try
    ApplyRA3BlockTransform(0,0,0,0);
    glUseProgram(0);
    glActiveTexture(GL_TEXTURE0);
    glDisable(GL_TEXTURE_2D);glDisable(GL_LIGHTING);glDisable(GL_FOG);
    glDisable(GL_BLEND);glDisable(GL_ALPHA_TEST);glDisable(GL_CULL_FACE);
    glEnable(GL_DEPTH_TEST);glDepthMask(True);glDepthFunc(GL_LEQUAL);
    glColor3f(0,0,0);
    glBegin(GL_QUADS);
    glVertex3f(right,face,top);glVertex3f(left,face,top);
    glVertex3f(left,face,bottom);glVertex3f(right,face,bottom);
    glEnd;
  finally
    glPopMatrix;glPopAttrib;
    glActiveTexture(oldUnit);glUseProgram(oldProgram)
  end
end;

procedure DrawParkedDesk;
var m:array[0..15] of Single; i:Integer; dx,dy,dz:Single;
begin
  glGetFloatv(GL_MODELVIEW_MATRIX,@m[0]);
  dx:=m[12]+10.5*m[4]+2.65*m[8];
  dy:=m[13]+10.5*m[5]+2.65*m[9];
  dz:=m[14]+10.5*m[6]+2.65*m[10];
  if dx*dx+dy*dy+dz*dz>32*32 then Exit;
  cabPass:=True;
  glPushAttrib(GL_CURRENT_BIT or GL_TEXTURE_BIT);
  try
    glColor4f(1,1,1,1);DrawCabRA3;
    for i:=0 to High(NewCabItems) do with NewCabItems[i] do
      if (ModelID<>0) and (Pos('indicator_',Name)<>1) then begin
        BeginObj3D;
        Position3D(X,Y,Z);OrientCabPart(Name);
        SetTexture(TextureID);
        if Name='display_MFDU' then glColor4f(0.04,0.04,0.04,1);
        PDraw(ModelID,0,False);
        glColor4f(1,1,1,1);
        EndObj3D
      end;
    if RA3NumberSelected then DrawRA3DarkBlock;
    SetTexture(ControllerTextureID);
    if ControllerModelID<>0 then begin
      BeginObj3D;Position3D(CONTROLLER_POS_X,CONTROLLER_POS_Y,CONTROLLER_POS_Z);
      PDraw(ControllerModelID,0,False);EndObj3D
    end;
    if ControllerBrakingModelID<>0 then begin
      BeginObj3D;Position3D(BRAKE_POS_X,BRAKE_POS_Y,BRAKE_POS_Z);
      PDraw(ControllerBrakingModelID,0,False);EndObj3D
    end
  finally glPopAttrib;cabPass:=False end
end;

procedure SecureParkedTrain;
var i:Integer;
begin
  // Ignore the small velocity accumulated by ZDS while loading on a grade.
  Parked:=Abs(ReadLineSpeed)<0.14;
  Air.Parked:=Parked;
  if Parked then for i:=0 to High(Nodes) do Nodes[i].ParkPipe:=0;
  for i:=0 to High(NewCabItems) do
    if NewCabItems[i].Name='toggle_parking_brake' then NewCabItems[i].Toggled:=Parked
end;

procedure DrawRA3;
var
  tNow, yNow: Boolean;
  isActive, justEntered: Boolean;
begin
  isActive := IsRA3Active;
  justEntered := isActive and not RA3_PrevActive;
  RA3_PrevActive := isActive;

  if not isActive then begin if PAOnAir or PAPlaying or PAArmed or PAWaiting or (PARecorded>0) then PAStop(True);Exit end;

  // -- АВТОИНИЦИАЛИЗАЦИЯ ПРИ ВХОДЕ В РА-3 -------------------------------
  if justEntered then
  begin
    // 1) Перезапуск основной камеры — только если опция MainCamera в кфг
    //    включена. Сбрасываем флаг RA3_CameraWritten, чтобы WriteRA3CameraInit
    //    в InitRA3 (вызывается ниже) применила CAM_INIT_X/Y/Z заново.
    if Config_MainCamera then
      RA3_CameraWritten := False;

    // 2) Автоматический запуск РА-3 бустера. ToggleRA3Booster включает физику,
    //    запись в SilaTyagi и дефолтные настройки (TractionScale=0.008,
    //    SpeedLimit=120 км/ч). Если уже был активен — не трогаем.
    if not IsRA3BoosterActive then
      ToggleRA3Booster;
  end;

  InitRA3;
  if justEntered then
  begin
      FillChar(PaneReady,SizeOf(PaneReady),0);
      FillChar(IcePane,SizeOf(IcePane),0);FillChar(FogPane,SizeOf(FogPane),0);
      FillChar(GlassDust,SizeOf(GlassDust),0);ResetCabWater;
      filmTime:=WeatherSeconds;water:=0;LastIceReport:=0;
      InitRA3Physics;
    LastPanelStatus := -1;
    FillChar(Breakers, SizeOf(Breakers), 1);
    ResetPanelControls;
    SecureParkedTrain;
    FillChar(Exhaust,SizeOf(Exhaust),0);ExhaustStamp:=WeatherSeconds;
    FillChar(StoredSlide,SizeOf(StoredSlide),0);
    FillChar(StoredService,SizeOf(StoredService),0);
    FillChar(StoredOpen,SizeOf(StoredOpen),0);
    LastSalonMode:=0;SalonMode:=0;AssistLamp:=0;TruckLamp:=0;
    BoardOn := False;
    SelectRA3EN(0);
    Emergency := False;
    CabDir := 0;
    ConfirmUntil := 0;
    RequestDiesel(False);
    RRS_mode_pos := 0;
    RRS_trac_level := 0;
    RRS_brake_level := 0;
  end;
  UpdateRA3Seat;
  if (CabSign<0) and TailKnown then SetViewEnd(False);
  FillAnalogSignals;
  glPushMatrix;
  try
    RenderCar:=0;CabPose;SyncHoverModeWithSettings;UpdateNewCabHover
  finally glPopMatrix end;
  tNow := IsKeyDown(Ord('T'));
  if tNow and not LastTState then
    if IsKeyDown(VK_SHIFT) then CabCommand('buttonindicator_close_passdoorsl')
    else CabCommand('buttonindicator_open_passdoorsl');
  LastTState := tNow;
  yNow := IsKeyDown(Ord('Y'));
  if yNow and not LastYState then
    if IsKeyDown(VK_SHIFT) then CabCommand('buttonindicator_close_passdoorsr')
    else CabCommand('buttonindicator_open_passdoorsr');
  LastYState := yNow;

  UpdateNewCabClicks;TraceCabPointer;
  StepGear;
  SyncToggleSignals;
  if IsRA3BoosterActive then UpdateRouteGrade;
  UpdateBrakeHandle;
  if IsRA3BoosterActive then
  begin
    SetVirtualController(GetRRSHandlePos * 5.0);
    CabReverser := CabSign*CabDir;
    // The section reports the normalized handle. DriveKN supplies the wheel forces.
    if RouteReady then begin
      if CabTractionLock or (GetRRSHandlePos<=0) or (DieselState<>dsRunning) then
        PSingle($09110678+180)^:=0
      else PSingle($09110678+180)^:=GetRRSHandlePos
    end;
  end else ClearVirtualController;
  
  MixRA3;
  TraceAir;
  UpdateRA3EN;
  UpdateMFDU;
  UpdateFrontSign;
  if LastPanelStatus <> (Ord(DisplayPower)*10+Ord(DieselState)) then
  begin
    LastPanelStatus := Ord(DisplayPower)*10+Ord(DieselState);
    NewCabLog(Format('MFDU power=%d diesel=%d texture=%d',[Ord(DisplayPower),Ord(DieselState),ScreenTex]));
  end;

  if (lighting[0]<>AnalogSignal[SIGNAL_SPOTLIGHT]*Ord(BoardOn and Breakers[21])) or
     (lighting[1]<>AnalogSignal[SIGNAL_CAB_LIGHT]*Ord(BoardOn and Breakers[12])) then
     NewCabLog(Format('RA3 light beam=%.1f cab=%.1f',[AnalogSignal[SIGNAL_SPOTLIGHT]*Ord(BoardOn and Breakers[21]),AnalogSignal[SIGNAL_CAB_LIGHT]*Ord(BoardOn and Breakers[12])]));
  lighting[0]:=AnalogSignal[SIGNAL_SPOTLIGHT]*Ord(BoardOn and Breakers[21]);
  lighting[1]:=AnalogSignal[SIGNAL_CAB_LIGHT]*Ord(BoardOn and Breakers[12]);
  lighting[2]:=AnalogSignal[SIGNAL_PULT_LIGHT]*Ord(BoardOn and Breakers[12]);
  if (frontFlags<>MarkerFlags(CabSign*CabDir,CabSign<0)) or (rearFlags<>MarkerFlags(-CabSign*CabDir,CabSign>0)) or
     (lighting[3]<>AnalogSignal[SIGNAL_SALON_LIGHT]*Ord(BoardOn)) then
    NewCabLog(Format('RA3 markers=%d/%d saloon=%.1f',[MarkerFlags(CabSign*CabDir,CabSign<0),MarkerFlags(-CabSign*CabDir,CabSign>0),AnalogSignal[SIGNAL_SALON_LIGHT]*Ord(BoardOn)]));
  frontFlags:=MarkerFlags(CabSign*CabDir,CabSign<0);rearFlags:=MarkerFlags(-CabSign*CabDir,CabSign>0);
  lighting[3]:=AnalogSignal[SIGNAL_SALON_LIGHT]*Ord(BoardOn);
  GlazingCount:=0;
  if not renderPBR then WeatherOutside(ReadSpeedKPH/3.6);
  ActivePulse:=Sin(DieselPhase[1+Ord(Network.CabIndex>0)]); PBegin;
  try
  cabPass:=True;
  RenderCar:=0;
  glPushMatrix;try CabPose;
  DrawCabRA3;
  // newcab hover/click уже обновлены выше (перед SyncToggleSignals)
  recordParts:=True;
  CheckSignalModels;
  try DrawNewCabRA3 finally recordParts:=False;cabPass:=False end;
  RenderCar:=0;
  if RA3NumberSelected then begin
    if BoardOn and Breakers[15] then DrawBLOCK(0,0,0,0)
    else DrawRA3DarkBlock
  end;
  finally glPopMatrix end;
  glPushMatrix;
  try
    BodyPose;DrawLocoRA3;
    if Network.CabIndex<>0 then DrawParkedDesk
  finally glPopMatrix end;
  DrawTelega;
  DrawWheels;
  DrawWagonRA3;
  RenderCar:=0;
  with DoorMotion[0] do begin
    LocoLeftDoorXOut:=outL;LocoRightDoorXOut:=outR;
    LocoLeftDoorSide:=sideL;LocoRightDoorSide:=sideR;
    StepL:=sl;StepR:=sr
  end;
  cabPass:=True;
  glPushMatrix;try CabPose;
  UpdateControllerAndDraw;
  DrawControllerBraking;
  UpdateButtonsHoverAndClick;
  DrawButtons;

  DrawArrows;
  finally glPopMatrix end;
  cabPass:=False;
  DrawExhaust;
  CabGlass; InspectConsist;
  InspectLight;
  finally cabPass:=False;PEnd end;
  // Пользовательские 3D-тексты + гизмо. Используем общую процедуру с
  // per-frame дедуплексом — её же зовут хуки для других локомотивов
  // (HookKLUB / DrawKPD3 / DrawBLOCK), и за кадр случится только один рендер.
  RenderCustomTextsAndGizmoForFrame;
  if (AirTraceInterval=100) and (pFrame mod 20=0) and FileExists(PRoot+'inspect_driver.txt') then begin
    if SysUtils.DeleteFile(PRoot+'inspect_driver.txt') then InspectDriver
  end
end;

procedure ApplyRA3BlockTransform(x, y, z, AngZ: Single);
begin
  if RA3NumberSelected then begin
    // Align the centre and the two in-plane axes of the working screen.
    // The local BI screen ranges from -117.728 to 117.226 mm horizontally.
    Position3D(0.535629,10.771316,2.716470);
    RotateX(32.06914);
    glScalef(0.964265,1,0.940016);
    Position3D(0.000251,-0.00131841,-0.168390)
  end else begin
    Position3D(AngZ-0.93,z+0.65,y-0.32);
    RotateX(35)
  end;
end;

initialization
  if ZDSVersion = 54 then
  begin
    ADDR_CAM_X := 0;
    ADDR_CAM_Y := 0;
    ADDR_CAM_Z := 0;
    _addrLocoAngle := 0;
    _addrLocoAngZ := 0;
    _addrLocSecPtrSlot := 0;
    NSVETOFORS_ADDR := 0;
    POEZD_PTR_ADDR := 0;
  end
  else
  begin
    ADDR_CAM_X := $9008028;
    ADDR_CAM_Y := $900802C;
    ADDR_CAM_Z := $9008030;
    _addrLocoAngle := $09110D3C;
    _addrLocoAngZ := $09007C5C;
    _addrLocSecPtrSlot := $0074AEA0;
    NSVETOFORS_ADDR := $091D4EA8;
    POEZD_PTR_ADDR := $0074B52C;
  end;

finalization
  StopRA3Audio;
  ReleaseFrontSign;
  ReleasePanel;
end.
