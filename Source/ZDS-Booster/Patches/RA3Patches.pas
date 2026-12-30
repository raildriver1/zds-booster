//----------------------------------------------------------------------------//
// RA3Patches.pas — одно- и покадровые патчи памяти, специфичные для RA-3.    //
//                                                                            //
// 2. Camera anchor (привязка камеры в кабине RA-3)                          //
//    Адреса $9008028 / $900802C / $9008030 — это XYZ позиции игровой         //
//    камеры в кабине RA-3 (32-bit float, лежат смежно). Freecam (DrawFunc3D)//
//    использует РОВНО ЭТИ ЖЕ адреса для своих перемещений по миру, поэтому //
//    жёсткий per-frame lock вырубал freecam подчистую.                       //
//                                                                            //
//    Поведение сейчас:                                                       //
//      * Freecam OFF → каждый кадр пишем "якорные" значения, чтобы любые    //
//        side-эффекты (физика / шейдеры / модели приборов) видели стабильную//
//        позицию X=0.55 / Y=9.8 / Z=2.9.                                    //
//      * Freecam ON  → НЕ трогаем — freecam свободно двигает камеру.        //
//      * Edge OFF→ON → один раз ставим якорь, чтобы freecam стартовал       //
//        ровно из кабины, а не там где случайно осталась камера.            //
//      * Edge ON→OFF → один раз ставим якорь, чтобы выход из freecam       //
//        возвращал камеру в кабину.                                          //
//                                                                            //
//    Состояние freecam читается из глобала FreecamEnabled (DrawFunc3D.pas). //
//                                                                            //
// Никаких NOP-патчей по машинному коду — только запись в data, через         //
// IsBadReadPtr/IsBadWritePtr защиту: пока симулятор не загрузил трассу,     //
// ничего не делаем (no-op), как только адреса валидны — патч применяется.   //
//----------------------------------------------------------------------------//
unit RA3Patches;

interface

uses Windows, SysUtils, EngineUtils, DrawFunc3D, RA3, RA3Physics, RA3Air;

procedure ApplyRA3PerFrame;

implementation

const
  // Heap-адреса камеры RA-3 (3 × 32-bit float, последовательно).
  ADDR_CAM_X       = $9008028;
  ADDR_CAM_Y       = $900802C;
  ADDR_CAM_Z       = $9008030;

  CAM_INIT_X: Single = 0.5500000119;
  CAM_INIT_Y: Single = 9.800003052;
  CAM_INIT_Z: Single = 2.9;

var
  PrevFreecamState: Boolean = False;

procedure WriteCameraAnchor;
begin
  if Network.CabIndex>0 then begin AnchorRearCab;Exit end;
  PSingle(ADDR_CAM_X)^ := CAM_INIT_X;
  PSingle(ADDR_CAM_Y)^ := CAM_INIT_Y;
  PSingle(ADDR_CAM_Z)^ := CAM_INIT_Z;
end;

procedure LockCameraPosition;
var
  EdgeChange: Boolean;
begin
  if IsBadWritePtr(Pointer(ADDR_CAM_X), 4) then Exit;
  if IsBadWritePtr(Pointer(ADDR_CAM_Y), 4) then Exit;
  if IsBadWritePtr(Pointer(ADDR_CAM_Z), 4) then Exit;

  // Edge detection: однократная запись якоря на любой смене состояния
  // freecam (OFF→ON или ON→OFF).
  EdgeChange := FreecamEnabled <> PrevFreecamState;
  PrevFreecamState := FreecamEnabled;

  if FreecamEnabled then
  begin
    // Freecam активен — он сам пишет в эти адреса каждый кадр, не мешаем.
    // Только на сам момент перехода OFF→ON прокинем якорь, чтобы freecam
    // стартовал из кабины.
    if EdgeChange then WriteCameraAnchor;
  end
  else
  begin
    // Freecam выключен — держим якорь каждый кадр. Это перебивает любые
    // случайные записи от игры/freecam-патчей, которые могли остаться.
    WriteCameraAnchor;
  end;
end;

procedure ApplyRA3PerFrame;
begin
  if not IsRA3Active then begin if Air.Active then ResetAir; Exit end;
  IndependentDMU:=RA3NumberSelected;
  StepRA3Physics;
  LockCameraPosition;  // anchor когда freecam OFF, edge-trigger при on/off
end;

end.
