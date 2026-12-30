type
  TSpring=record X,D:Double end;
  TWheel=record Rim,Angle,Slip,Load,Contact,Grip:Double end;
  TCarState=record
    V,Travel,Mass,Inertia,Force,Joint,Accel:Double;
    Axle:array[0..3] of TWheel;
    Primary:array[0..1] of TSpring;
    Sway,Roll,Pitch,Heave:TSpring;
    Broken:Boolean
  end;
var CarState:array[0..64] of TCarState;
    CarGrade,CarCurve:array[0..64] of Double;
    DriveKN:array[1..4] of Double;
    TrainLast:Integer=-1;
    FirstBreak:Integer=-1;
    JointLimitKN:Double=2500;
    AdhesionScale:Double=1;
    SandScale:Double=1;
    PeakSlip:Double=0;
    NetContact:Double=0;
    RailReport:record
      Mass,Acceleration,Profile,Rolling,Traction,Braking,Resultant,Tension:Double
    end;

