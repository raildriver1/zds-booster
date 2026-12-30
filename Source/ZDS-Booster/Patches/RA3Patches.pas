// RA3 uses ZDS cab coordinates. Initialize once in DrawRA3 and restore
// the saved pose in ProcessFreecam. The active rear cab also follows the track.
unit RA3Patches;

interface

uses DrawFunc3D, RA3, RA3Physics, RA3Air;

procedure ApplyRA3PerFrame;

implementation

procedure ApplyRA3PerFrame;
begin
  if not IsRA3Active then begin if Air.Active then ResetAir; Exit end;
  IndependentDMU:=RA3NumberSelected;
  StepRA3Physics;
end;

end.
