unit BoosterMegaRealism;

// ----------------------------------------------------------------------------
// "Mega realism": real sunrise / sunset times for 21 Russian cities.
//
// Tables hold the time for the 15th day of every month; the value for the
// current date is linearly interpolated between the two nearest 15ths.
// Extracted from DrawFunc3D.pas (was two near-identical 45-line functions).
// ----------------------------------------------------------------------------

interface

const
  MEGA_REALISM_DEFAULT_CITY = 2; // Moskva

// Clamps a city index to the table range (falls back to Moscow).
function MegaRealismValidCity(CityIndex: Integer): Integer;
// Sunrise / sunset for today's local date, minutes after midnight.
function MegaRealismSunriseMinutes(CityIndex: Integer): Integer;
function MegaRealismSunsetMinutes(CityIndex: Integer): Integer;

implementation

uses Windows;

// Data: dateandtime.info, 15th day of each month, 2026 (local timezone).
const
  MEGA_REALISM_CITY_COUNT = 21;

type
  TMRTable = array[0..MEGA_REALISM_CITY_COUNT-1, 1..12] of Byte;

const
  // Sunrise hour per city per month [cityIndex, month 1..12]
  // Source: dateandtime.info, 15th of each month, 2026
  MRSunriseH: TMRTable = (
    (8, 7, 6, 5, 4, 4, 4, 5, 6, 7, 8, 8),     // Kaliningrad
    (9, 8, 7, 5, 4, 3, 4, 5, 6, 7, 8, 9),     // Sankt-Peterburg
    (8, 7, 6, 5, 4, 3, 4, 5, 6, 7, 8, 8),     // Moskva
    (8, 7, 6, 5, 4, 4, 4, 5, 5, 6, 7, 8),     // Voronezh
    (7, 7, 6, 5, 4, 3, 4, 4, 5, 6, 7, 7),     // Volgograd
    (8, 7, 6, 5, 4, 4, 4, 5, 5, 6, 7, 8),     // Rostov-na-Donu
    (8, 7, 6, 4, 3, 3, 3, 4, 5, 6, 7, 8),     // Nizhniy Novgorod
    (8, 7, 5, 4, 3, 2, 3, 4, 5, 6, 7, 8),     // Kazan
    (8, 7, 6, 5, 4, 4, 4, 5, 6, 7, 8, 8),     // Samara
    (9, 8, 7, 6, 5, 4, 4, 5, 6, 7, 8, 9),     // Ufa
    (9, 8, 7, 5, 4, 4, 4, 5, 6, 7, 8, 9),     // Chelyabinsk
    (9, 8, 7, 5, 4, 4, 4, 5, 6, 7, 8, 9),     // Ekaterinburg
    (9, 8, 7, 6, 4, 4, 4, 5, 6, 7, 9, 9),     // Perm
    (9, 8, 7, 6, 4, 4, 4, 5, 6, 7, 8, 9),     // Omsk
    (9, 8, 7, 6, 5, 4, 5, 6, 7, 7, 9, 9),     // Novosibirsk
    (9, 8, 7, 5, 4, 4, 4, 5, 6, 7, 8, 9),     // Krasnoyarsk
    (9, 8, 7, 6, 5, 4, 4, 5, 6, 7, 8, 9),     // Irkutsk
    (9, 8, 7, 5, 4, 4, 4, 5, 6, 7, 8, 9),     // Chita
    (8, 8, 7, 6, 5, 5, 5, 6, 6, 7, 8, 8),     // Blagoveshchensk
    (8, 8, 7, 6, 5, 4, 5, 5, 6, 7, 8, 8),     // Khabarovsk
    (8, 8, 7, 6, 5, 5, 5, 6, 6, 7, 8, 8)      // Vladivostok
  );

  // Sunrise minute per city per month
  MRSunriseM: TMRTable = (
    (51, 59, 52, 35, 31, 0, 21, 13, 10, 7, 8, 54),     // Kaliningrad
    (45, 36, 15, 41, 20, 35, 3, 13, 26, 37, 56, 55),    // Sankt-Peterburg
    (49, 53, 44, 24, 17, 44, 6, 1, 1, 0, 4, 52),        // Moskva
    (22, 37, 37, 26, 30, 4, 22, 8, 58, 47, 41, 23),     // Voronezh
    (49, 9, 15, 11, 20, 58, 15, 55, 38, 22, 10, 47),    // Volgograd
    (3, 25, 33, 32, 44, 24, 40, 17, 58, 39, 24, 0),     // Rostov-na-Donu
    (26, 29, 19, 57, 48, 14, 36, 33, 35, 35, 41, 31),   // Nizhniy Novgorod
    (3, 7, 58, 38, 31, 58, 19, 15, 15, 14, 18, 7),      // Kazan
    (45, 57, 53, 39, 40, 11, 31, 19, 13, 5, 3, 47),     // Samara
    (30, 37, 30, 13, 9, 38, 59, 51, 48, 45, 46, 33),    // Ufa
    (10, 17, 9, 50, 45, 13, 34, 28, 26, 23, 26, 13),    // Chelyabinsk
    (23, 25, 13, 49, 39, 3, 26, 25, 28, 30, 37, 28),    // Ekaterinburg
    (48, 46, 30, 3, 50, 11, 35, 38, 44, 49, 1, 54),     // Perm
    (22, 28, 21, 3, 58, 26, 47, 41, 38, 35, 38, 24),    // Omsk
    (44, 50, 43, 24, 20, 48, 9, 2, 0, 57, 0, 46),       // Novosibirsk
    (9, 13, 3, 42, 35, 1, 23, 19, 19, 19, 24, 13),      // Krasnoyarsk
    (5, 18, 17, 5, 7, 40, 59, 45, 36, 27, 23, 5),       // Irkutsk
    (14, 21, 14, 56, 52, 21, 41, 34, 31, 28, 30, 16),   // Chita
    (56, 16, 22, 17, 26, 4, 20, 0, 44, 28, 16, 54),     // Blagoveshchensk
    (46, 7, 13, 9, 19, 57, 13, 52, 36, 19, 6, 44),      // Khabarovsk
    (41, 10, 24, 30, 49, 32, 46, 17, 51, 25, 4, 36)     // Vladivostok
  );

  // Sunset hour per city per month
  MRSunsetH: TMRTable = (
    (16, 17, 18, 19, 20, 21, 21, 20, 18, 17, 16, 16),  // Kaliningrad
    (16, 17, 19, 20, 21, 22, 22, 20, 19, 17, 16, 15),  // Sankt-Peterburg
    (16, 17, 18, 19, 20, 21, 21, 20, 18, 17, 16, 15),  // Moskva
    (16, 17, 18, 19, 20, 20, 20, 19, 18, 17, 16, 16),  // Voronezh
    (16, 17, 18, 18, 19, 20, 20, 19, 18, 17, 16, 16),  // Volgograd
    (16, 17, 18, 19, 19, 20, 20, 19, 18, 17, 16, 16),  // Rostov-na-Donu
    (15, 17, 18, 19, 20, 20, 20, 19, 18, 17, 15, 15),  // Nizhniy Novgorod
    (15, 16, 17, 18, 19, 20, 20, 19, 18, 16, 15, 15),  // Kazan
    (16, 17, 18, 19, 20, 21, 20, 20, 18, 17, 16, 16),  // Samara
    (17, 18, 19, 20, 21, 21, 21, 20, 19, 18, 17, 16),  // Ufa
    (16, 17, 18, 19, 20, 21, 21, 20, 19, 17, 16, 16),  // Chelyabinsk
    (16, 17, 18, 20, 21, 21, 21, 20, 19, 17, 16, 16),  // Ekaterinburg
    (17, 18, 19, 20, 21, 22, 22, 21, 19, 18, 16, 16),  // Perm
    (17, 18, 19, 20, 21, 21, 21, 20, 19, 18, 17, 16),  // Omsk
    (17, 18, 19, 20, 21, 22, 21, 21, 19, 18, 17, 16),  // Novosibirsk
    (16, 17, 18, 19, 20, 21, 21, 20, 19, 17, 16, 16),  // Krasnoyarsk
    (17, 18, 19, 20, 20, 21, 21, 20, 19, 18, 17, 16),  // Irkutsk
    (17, 18, 19, 20, 20, 21, 21, 20, 19, 18, 16, 16),  // Chita
    (17, 18, 19, 19, 20, 21, 21, 20, 19, 18, 17, 17),  // Blagoveshchensk
    (17, 18, 19, 19, 20, 21, 20, 20, 19, 18, 17, 17),  // Khabarovsk
    (18, 18, 19, 19, 20, 20, 20, 20, 19, 18, 17, 17)   // Vladivostok
  );

  // Sunset minute per city per month
  MRSunsetM: TMRTable = (
    (42, 44, 41, 40, 37, 16, 6, 11, 55, 40, 36, 11),   // Kaliningrad
    (30, 49, 0, 15, 29, 23, 6, 52, 21, 51, 30, 52),     // Sankt-Peterburg
    (28, 33, 32, 34, 34, 15, 4, 6, 48, 30, 23, 56),     // Moskva
    (42, 37, 27, 19, 8, 43, 35, 47, 38, 30, 33, 13),    // Voronezh
    (33, 22, 6, 52, 36, 6, 0, 17, 15, 13, 22, 6),       // Volgograd
    (57, 44, 26, 9, 50, 18, 13, 33, 34, 34, 46, 31),    // Rostov-na-Donu
    (59, 6, 6, 10, 11, 54, 43, 43, 23, 3, 55, 26),      // Nizhniy Novgorod
    (42, 47, 46, 48, 48, 29, 19, 20, 2, 44, 37, 10),    // Kazan
    (51, 49, 42, 38, 31, 8, 59, 7, 56, 44, 44, 21),     // Samara
    (20, 22, 19, 19, 15, 55, 45, 49, 34, 18, 14, 49),   // Ufa
    (56, 59, 57, 58, 55, 36, 25, 29, 12, 56, 50, 24),   // Chelyabinsk
    (50, 58, 59, 5, 8, 52, 40, 38, 17, 56, 46, 16),     // Ekaterinburg
    (0, 12, 17, 26, 32, 19, 6, 0, 35, 11, 57, 25),      // Perm
    (9, 12, 9, 9, 7, 47, 37, 41, 24, 8, 3, 38),         // Omsk
    (31, 33, 31, 31, 29, 9, 59, 3, 46, 30, 25, 59),     // Novosibirsk
    (45, 51, 51, 54, 54, 36, 25, 26, 7, 49, 41, 13),    // Krasnoyarsk
    (19, 15, 6, 0, 50, 26, 18, 28, 19, 9, 11, 49),      // Irkutsk
    (3, 5, 2, 2, 58, 38, 29, 33, 17, 2, 57, 32),        // Chita
    (38, 28, 12, 59, 42, 13, 7, 24, 22, 20, 29, 12),    // Blagoveshchensk
    (31, 20, 4, 49, 32, 2, 57, 15, 13, 11, 21, 4),      // Khabarovsk
    (2, 42, 18, 54, 28, 53, 50, 16, 23, 30, 49, 38)     // Vladivostok
  );

function MegaRealismValidCity(CityIndex: Integer): Integer;
begin
  if (CityIndex >= 0) and (CityIndex < MEGA_REALISM_CITY_COUNT) then
    Result := CityIndex
  else
    Result := MEGA_REALISM_DEFAULT_CITY;
end;

function MRDaysInMonth(mo, yr: Integer): Integer;
begin
  case mo of
    1, 3, 5, 7, 8, 10, 12: Result := 31;
    4, 6, 9, 11: Result := 30;
    2: if (yr mod 4 = 0) and ((yr mod 100 <> 0) or (yr mod 400 = 0))
         then Result := 29 else Result := 28;
  else
    Result := 30;
  end;
end;

function InterpolatedMinutes(const Hours, Minutes: TMRTable; CityIndex: Integer): Integer;
var
  st: TSystemTime;
  ci, mo, day, yr: Integer;
  moA, moB: Integer;
  valA, valB: Integer;
  span, offset, dimA: Integer;
begin
  GetLocalTime(st);
  ci := MegaRealismValidCity(CityIndex);
  mo := st.wMonth; day := st.wDay; yr := st.wYear;
  if (mo < 1) or (mo > 12) then mo := 1;
  if (day < 1) or (day > 31) then day := 15;

  // Exact hit on the 15th - no interpolation
  if day = 15 then
  begin
    Result := Integer(Hours[ci, mo]) * 60 + Integer(Minutes[ci, mo]);
    Exit;
  end;

  if day < 15 then
  begin
    moA := mo - 1; if moA < 1 then moA := 12;
    moB := mo;
    dimA := MRDaysInMonth(moA, yr);
    span := (dimA - 15) + 15;
    offset := (dimA - 15) + day;
  end
  else
  begin
    moA := mo;
    moB := mo + 1; if moB > 12 then moB := 1;
    dimA := MRDaysInMonth(moA, yr);
    span := (dimA - 15) + 15;
    offset := day - 15;
  end;

  valA := Integer(Hours[ci, moA]) * 60 + Integer(Minutes[ci, moA]);
  valB := Integer(Hours[ci, moB]) * 60 + Integer(Minutes[ci, moB]);

  if span <= 0 then span := 30;
  Result := valA + Round((valB - valA) * offset / span);
end;

function MegaRealismSunriseMinutes(CityIndex: Integer): Integer;
begin
  Result := InterpolatedMinutes(MRSunriseH, MRSunriseM, CityIndex);
end;

function MegaRealismSunsetMinutes(CityIndex: Integer): Integer;
begin
  Result := InterpolatedMinutes(MRSunsetH, MRSunsetM, CityIndex);
end;

end.
