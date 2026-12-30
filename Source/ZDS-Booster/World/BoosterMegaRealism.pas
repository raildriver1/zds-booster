unit BoosterMegaRealism;

interface

uses SysUtils;

const
  MEGA_REALISM_DEFAULT_CITY = 2;
  MEGA_REALISM_CITY_COUNT = 21;
type
  TAstroVec = record X,Y,Z:Single end;
  TSunState = record
    SunDir,MoonDir: TAstroVec;
    Illum: Double;
    Elevation, Light: Double;
    Morning: Boolean;
    Layer, Alpha: Integer; // night, civil twilight, horizon, day
  end;

const ShadowMetres:array[0..2] of Integer=(30,70,140);
var
  AstroFlags:Integer=63; // Sun, shadows, cloud, moon, moonlight, white balance
  AstroQuality:Integer=0;
  AstroRange:Integer=1;
  AstroView:array[0..15] of Single;
  AstroReady:Boolean;
function MegaRealismValidCity(CityIndex: Integer): Integer;
function SolarState(City: Integer; LocalDate: TDateTime; Seconds: Integer): TSunState;
function TodaySun(City, Seconds: Integer): TSunState;
function MegaRealismSunriseMinutes(CityIndex: Integer): Integer;
function MegaRealismSunsetMinutes(CityIndex: Integer): Integer;

implementation
uses Math;

type TCity = record Lat, Lon: Double; Zone: Integer end;
const
  // Same order as CheatMenu. East longitude, current local UTC offset.
  Cities: array[0..20] of TCity = (
    (Lat:54.71; Lon:20.51; Zone:2), // Kaliningrad
    (Lat:59.94; Lon:30.32; Zone:3), // Saint Petersburg
    (Lat:55.7558; Lon:37.6173; Zone:3), // Moscow
    (Lat:51.66; Lon:39.20; Zone:3), // Voronezh
    (Lat:48.71; Lon:44.51; Zone:3), // Volgograd
    (Lat:47.23; Lon:39.72; Zone:3), // Rostov
    (Lat:56.33; Lon:44.00; Zone:3), // Nizhny Novgorod
    (Lat:55.796; Lon:49.109; Zone:3), // Kazan
    (Lat:53.20; Lon:50.10; Zone:4), // Samara
    (Lat:54.74; Lon:55.97; Zone:5), // Ufa
    (Lat:55.16; Lon:61.40; Zone:5), // Chelyabinsk
    (Lat:56.84; Lon:60.61; Zone:5), // Yekaterinburg
    (Lat:58.01; Lon:56.25; Zone:5), // Perm
    (Lat:54.99; Lon:73.37; Zone:6), // Omsk
    (Lat:55.03; Lon:82.92; Zone:7), // Novosibirsk
    (Lat:56.01; Lon:92.87; Zone:7), // Krasnoyarsk
    (Lat:52.29; Lon:104.28; Zone:8), // Irkutsk
    (Lat:52.03; Lon:113.50; Zone:9), // Chita
    (Lat:50.29; Lon:127.53; Zone:9), // Blagoveshchensk
    (Lat:48.48; Lon:135.07; Zone:10), // Khabarovsk
    (Lat:43.12; Lon:131.89; Zone:10)); // Vladivostok

function MegaRealismValidCity(CityIndex: Integer): Integer;
begin
  Result := CityIndex;
  if (Result < 0) or (Result > High(Cities)) then Result := MEGA_REALISM_DEFAULT_CITY;
end;

function Smooth(X: Double): Double;
begin
  if X <= 0 then Result := 0 else if X >= 1 then Result := 1
  else Result := X*X*(3-2*X);
end;

function SolarState(City: Integer; LocalDate: TDateTime; Seconds: Integer): TSunState;
const R = Pi/180;
var D,G,Q,L,E,Decl,H,A,Pos,Sidereal,T,Node,Peri,M,Elong,U,MX,MY,MZ: Double;
begin
  // USNO approximate solar coordinates, https://aa.usno.navy.mil/faq/sun_approx
  with Cities[MegaRealismValidCity(City)] do
  begin
    D := Trunc(LocalDate)-36526.5 + (Seconds/3600-Zone)/24;
    G := (357.529+0.98560028*D)*R;
    Q := (280.459+0.98564736*D)*R;
    L := Q+(1.915*Sin(G)+0.020*Sin(2*G))*R;
    E := (23.439-0.00000036*D)*R;
    Decl := ArcSin(Sin(E)*Sin(L));
    H := (Seconds/240-180-Zone*15+Lon)*R + Q - ArcTan2(Cos(E)*Sin(L),Cos(L));
    Result.Morning := Sin(H)<0;
    A := ArcSin(Sin(Lat*R)*Sin(Decl)+Cos(Lat*R)*Cos(Decl)*Cos(H))/R;
    // Equatorial -> local east, north, up. Lunar elements and leading
    // perturbations after https://stjarnhimlen.se/comp/ppcomp.html
    Result.SunDir.X := -Cos(Decl)*Sin(H);
    Result.SunDir.Y := Sin(Decl)*Cos(Lat*R)-Cos(Decl)*Cos(H)*Sin(Lat*R);
    Result.SunDir.Z := Sin(A*R);
    Sidereal := H+ArcTan2(Cos(E)*Sin(L),Cos(L));
    T := D+1.5;
    Node := (125.1228-0.0529538083*T)*R;
    Peri := (318.0634+0.1643573223*T)*R;
    M := (115.3654+13.0649929509*T)*R;
    Elong := M+Peri+Node-Q;
    U := M+Peri+(6.289*Sin(M)+0.214*Sin(2*M)-1.274*Sin(M-2*Elong)
       +0.658*Sin(2*Elong)-0.186*Sin(G)-0.114*Sin(2*(M+Peri)))*R;
    MX := Cos(Node)*Cos(U)-Sin(Node)*Sin(U)*Cos(5.1454*R);
    MY := Sin(Node)*Cos(U)+Cos(Node)*Sin(U)*Cos(5.1454*R);
    MZ := Sin(U)*Sin(5.1454*R);
    Result.Illum := EnsureRange((1-MX*Cos(L)-MY*Sin(L))*0.5,0.0,1.0);
    Decl := ArcSin(MY*Sin(E)+MZ*Cos(E));
    H := Sidereal-ArcTan2(MY*Cos(E)-MZ*Sin(E),MX);
    with Result.MoonDir do begin
      X := -Cos(Decl)*Sin(H);
      Y := Sin(Decl)*Cos(Lat*R)-Cos(Decl)*Cos(H)*Sin(Lat*R);
      Z := Sin(Decl)*Sin(Lat*R)+Cos(Decl)*Cos(H)*Cos(Lat*R)-0.0166;
      T := Sqrt(X*X+Y*Y+Z*Z);
      X:=X/T; Y:=Y/T; Z:=Z/T;
    end;

  end;
  Result.Elevation := A;
  // Artistic mapping: night at end of civil twilight, horizon at apparent sunset.
  if A < -0.833 then Pos := Smooth((A+6)/5.167)
  else if A < 3 then Pos := 1+Smooth((A+0.833)/3.833)
  else Pos := 2+Smooth((A-3)/5);
  Result.Layer := Trunc(Pos);
  Result.Alpha := Round(Frac(Pos)*255);
  Result.Light := Smooth((A+6)/14);
end;

var LastDate: TDateTime;
    LastCity, LastSec: Integer;
    Cached: TSunState;
    EventDate: TDateTime;
    EventCity, Rise, Fall: Integer;

function TodaySun(City, Seconds: Integer): TSunState;
var T: TDateTime;
begin
  T := Date;
  if (T<>LastDate) or (City<>LastCity) or (Seconds<>LastSec) then
  begin
    Cached := SolarState(City,T,Seconds);
    LastDate := T; LastCity := City; LastSec := Seconds;
  end;
  Result := Cached;
end;

procedure Events(City: Integer);
var T: TDateTime;
  function Crossing(Morning: Boolean): Integer;
  var Lo, Hi, Mid: Integer;
  begin
    if Morning then begin Lo:=0; Hi:=43200 end
    else begin Lo:=43200; Hi:=86400 end;
    while Hi-Lo>1 do
    begin
      Mid := (Lo+Hi) div 2;
      if (SolarState(City,T,Mid).Elevation >= -0.833)=Morning then Hi:=Mid else Lo:=Mid;
    end;
    Result := (Hi+30) div 60;
  end;
begin
  T:=Date;
  if (EventDate=T) and (EventCity=City) then Exit;
  Rise:=Crossing(True); Fall:=Crossing(False);
  EventDate:=T; EventCity:=City;
end;

function MegaRealismSunriseMinutes(CityIndex: Integer): Integer;
begin Events(CityIndex); Result:=Rise end;

function MegaRealismSunsetMinutes(CityIndex: Integer): Integer;
begin Events(CityIndex); Result:=Fall end;
end.
