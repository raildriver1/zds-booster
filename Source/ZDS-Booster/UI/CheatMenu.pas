unit CheatMenu;

interface
uses
  Windows, SysUtils, Classes, Variables, DrawFunc2D, DrawFunc3D, EngineUtils,
  KlubData, ShellAPI, Math, OpenGL, Advanced3D, CommDlg, RDPlusClient;

type
  TSlider = record
    Value: Single;
    MinValue: Single;
    MaxValue: Single;
    IsDragging: Boolean;
    HoverProgress: Single;
    // Anchor для relative-drag: при клике запоминаем экранный X курсора
    // и текущее value слайдера. HandleSliderDrag дальше считает прирост
    // как (X - DragStartX) / SLIDER_WIDTH * range, без «прыжка» к месту клика.
    DragStartX: Integer;
    DragStartValue: Single;
  end;
  
  TExpandableSection = record
    Expanded: Boolean;
    AnimProgress: Single;
  end;
  
  TWindow = record
    X, Y: Integer;
    Width, Height: Integer;
    IsDragging: Boolean;
    DragOffsetX, DragOffsetY: Integer;
    Title: string;
    Alpha: Single;
    TargetAlpha: Single;
    OriginalX, OriginalY: Integer;
    Scale: Single;
    TargetScale: Single;
    // Transform анимация
    TransformProgress: Single;
    TargetTransformProgress: Single;
    Rotation: Single;
    TargetRotation: Single;
    TranslateY: Single;
    TargetTranslateY: Single;
    // Drag анимация
    DragWidthExpansion: Single;
    TargetDragWidthExpansion: Single;
    ShadowIntensity: Single;
    TargetShadowIntensity: Single;
    OriginalWidth: Integer;
    // "Paper-drag" feel: окно немного отстаёт в наклоне за курсором,
    // как лист бумаги, который держишь сверху и тянешь.
    // PrevDragX — X-курсор в прошлом кадре (валидно только при IsDragging),
    // DragVelX  — сглаженная горизонтальная velocity курсора (low-pass).
    PrevDragX: Integer;
    DragVelX: Single;
    // Анимация появления
    SpawnDelay: Single;
  end;

  // ЯЗЫКИ
  TLanguage = (langRussian, langUkrainian, langEnglish);

  TCheatSettings = record
    // Общая яркость (глобальная)
    BrightnessSlider: TSlider;
    
    // Render
    Freecam: Boolean;
    FreecamSection: TExpandableSection;
    BasespeedSlider: TSlider;
    FastspeedSlider: TSlider;
    TurnspeedSlider: TSlider;
    
    MainCamera: Boolean;
    MainCameraSection: TExpandableSection;
    StepForwardSlider: TSlider;
    NewViewAngle: Boolean;              
    ViewAngleSlider: TSlider;           
    CameraSensitivity: Boolean;         
    CameraSensitivitySlider: TSlider;   
    UnlockCamera: Boolean;

    // Освещение
    Lighting: Boolean;
    LightingSection: TExpandableSection;
    MainLightIntensitySlider: TSlider;      
    AdditionalLightIntensitySlider: TSlider; 
    CabinBrightnessSlider: TSlider;         
    CabinContrastSlider: TSlider;           
    SunOrbitRadiusSlider: TSlider;          
    SunHeightSlider: TSlider;               
    
    // World
    MaxVisibleDistance: Boolean;
    MaxVisibleDistanceSection: TExpandableSection;
    MaxVisibleDistanceSlider: TSlider;
    ShowWires: Boolean;        
    ShowDistantModels: Boolean;  
    ShowTrafficLights: Boolean; 
    
    NewSky: Boolean;

    // Подмена внутриигрового AbsoluteTime на системное время Windows
    // (toggle в WORLD-вкладке). Зеркалит InitSystemTimeEnable.
    SystemTimeEnable: Boolean;

    // Мега-реализм: рассвет/закат по реальному городу и месяцу
    MegaRealism: Boolean;
    MegaRealismCityIndex: Integer;

    // Visual — engine-level post-process toggles (ZDS-Booster).
    FXAAEnable: Boolean;
    BloomEnable: Boolean;
    BloomFogSuppress: Boolean;  // suppress bloom on fog-whitened horizon
    // PostFX render-graph (Phase 1 + Phase 2). Each toggle is mirrored to
    // its Init* global in Variables.pas which PostFX.pas re-reads every
    // frame, so flips are visible immediately with no restart.
    PostFXEnable: Boolean;     // master switch for the whole chain
    TonemapEnable: Boolean;    // ACES Filmic curve + sRGB roundtrip
    SharpenEnable: Boolean;    // CAS contrast-adaptive sharpening
    VignetteEnable: Boolean;   // corner darkening
    GrainEnable: Boolean;      // film-grain noise
    SSAOEnable: Boolean;       // screen-space ambient occlusion
    FogEnable: Boolean;        // depth-based atmospheric fog
    DOFEnable: Boolean;        // depth of field
    PostFXSection,SkyFXSection: TExpandableSection;
    SavedLighting: Integer;

    // Locomotive
    NewClubPositions: Boolean;
    DeveloperMenu: Boolean;
    DeveloperSection: TExpandableSection;
    RA3Hover: Boolean;
    Block160: Boolean;
    FreecamCollisionEnabled: Boolean;
    FreecamWalkEnabled: Boolean;
    FreeWalkSection: TExpandableSection;
    NewSkySection, WeatherSection: TExpandableSection;
    // 0 = WASD, 1 = Стрелочки
    FreecamControlMode: Integer;
    // Кнопка временного отключения коллизии: 0 = Откл, 1 = Shift, 2 = Ctrl
    CollisionDisableKey: Integer;
  end;

  // Источник значения для кастомного 3D-текста — соответствует функциям из KlubData.
  TKlubSource = (
    ksSpeed, ksDistance, ksCurrentDate, ksCurrentTime, ksLimitSpeed,
    ksPressureTM, ksPressureUR, ksPressureTC, ksTrackNumber, ksCoords,
    ksAccel, ksTrafficLightsSeq, ksLimitSpeedValue, ksSpeedValue2,
    ksCurrentStation, ksChannel, ksTrackWithDir, ksTargetType, ksBrakeFactor, ksUserText
  );

  // Группа (папка) для пользовательских 3D-текстов. Работает как "слой-папка"
  // в Photoshop: содержит имя, позицию (parent transform), expand/collapse.
  // Элементы внутри группы наследуют её трансформ (их координаты становятся
  // локальными относительно группы).
  TCustomTextGroup = record
    Name: string;           // имя папки (для UI, напр. "Drawblock", "Панель КЛУБа")
    X, Y, Z: Single;       // позиция группы в локальной системе кабины
    RX, RY, RZ: Single;    // углы поворота группы
    Scale: Single;          // масштаб группы
    Expanded: Boolean;      // раскрыта ли папка в DevEditor
    AnimProgress: Single;   // 0..1 анимация expand/collapse
  end;

  // Один пользовательский 3D-текст в кабине РА-3.
  // Локальные координаты кабины (как в DrawTextSimple/DrawAllInfoFields).
  TCustomText3D = record
    Name: string;       // произвольное имя элемента (только для UI, в рендере не используется)
    Source: TKlubSource;
    X, Y, Z: Single;
    RX, RY, RZ: Single; // углы в градусах
    Scale: Single;
    Visible: Boolean;
    Color: Cardinal;    // COLORREF, $FFFFFF = белый. Применяется в DrawCustomTextsRA3.
    GroupIdx: Integer;   // -1 = корневой уровень, >=0 = индекс в CustomTextGroups
  end;

procedure InitCheatMenu; stdcall;
procedure DrawCheatMenu; stdcall;
procedure HandleMenuClick(X, Y: Integer); stdcall;
procedure HandleMenuHover(X, Y: Integer); stdcall;
procedure HandleMenuMouseUp; stdcall;
procedure ToggleMenu; stdcall;
procedure ApplyMenuPatch;
procedure RemoveMenuPatch;
function PAPanelOpen:Boolean;
function IsRA3HoverEnabled: Boolean;

// Кастомные 3D-тексты в кабине РА-3 (Меню разработчика > Custom Texts).
// Вызывать из RA3.DrawRA3 — рендерит все видимые элементы из CustomTexts.
function HasRA3BlockText(AField: TKlubSource): Boolean;
procedure DrawCustomTextsRA3;

// Гизмо «как в Блендере» для редактирования выбранного текста — стрелки
// (Translate), кольца (Rotate) или кубики (Scale). Рисуется при наличии
// выбранного элемента (даже без F12-меню). Зовётся из RA3.DrawRA3 после
// DrawCustomTextsRA3.
procedure DrawGizmoRA3;
// Per-frame стейт-машина (hover/click/drag/release) — зовётся из RA3.DrawRA3
// до DrawGizmoRA3. Сам управляет ApplyMenuPatch/RemoveMenuPatch.
procedure UpdateGizmoFrameRA3;
// True если мышь над хэндлом гизмо или идёт drag — РА-3 использует это для
// удержания патча.
function IsGizmoActive: Boolean;

// Универсальная точка входа: рендерит кастомные тексты + гизмо ОДИН РАЗ
// за кадр в текущей cabin-local матрице. Безопасно вызывать из любого
// hook'а DLL (HookKLUB, DrawKPD3, DrawBLOCK, DrawRA3) — внутренний
// per-frame дедуплекс гарантирует один рендер в кадр.
procedure RenderCustomTextsAndGizmoForFrame; stdcall;

function GetFreecamBasespeed: Single; stdcall;
function GetFreecamFastspeed: Single; stdcall;
function GetFreecamTurnspeed: Single; stdcall;

procedure LoadConfig; stdcall;

implementation

uses
  EngineCore, CameraUnlock, FreecamWorldAnchor, CustomImages3D, // EngineCore только в implementation — иначе circular reference
  BoosterConfigText, BoosterDraw2D, BoosterMegaRealism, RA3PA, WeatherFX, RA3;

const
  FREECAM_CONTROL_COUNT = 2;
  FreecamControlNames: array[0..FREECAM_CONTROL_COUNT-1] of string = (
    'WASD', 'Стрелочки'
  );

  COLLISION_DISABLE_COUNT = 3;
  CollisionDisableNames: array[0..COLLISION_DISABLE_COUNT-1] of string = (
    'Откл', 'Shift', 'Ctrl'
  );

  MEGA_REALISM_CITY_COUNT = 21;
  MegaRealismCityNames: array[0..MEGA_REALISM_CITY_COUNT-1] of string = (
    'Калининград', 'Санкт-Петербург', 'Москва', 'Воронеж',
    'Волгоград', 'Ростов-на-Дону', 'Нижний Новгород', 'Казань',
    'Самара', 'Уфа', 'Челябинск', 'Екатеринбург',
    'Пермь', 'Омск', 'Новосибирск', 'Красноярск',
    'Иркутск', 'Чита', 'Благовещенск', 'Хабаровск', 'Владивосток'
  );

var
  MenuVisible: Boolean = False;
  Settings: TCheatSettings;
  RenderWindow, WorldWindow, LocomotiveWindow, MenuWindow: TWindow;
  // Время прошлого кадра анимаций в секундах (QueryPerformanceCounter).
  // GetTickCount тикает с шагом ~15.6 мс, из-за чего DeltaTime скакал
  // 0/15/16 мс и анимации окон заметно дёргались на 120+ Гц.
  LastFrameTime: Double = 0;
  // DeltaTime последнего кадра — нужен HoverFor для плавной подсветки.
  FrameDeltaTime: Single = 0.016;
  
  // === ПЕРЕМЕННЫЕ ДЛЯ ЯЗЫКА ===
  CurrentLanguage: TLanguage = langRussian;
  
  // === ПЕРЕМЕННЫЕ ДЛЯ АНИМАЦИИ МЕНЮ ===
  MenuAnimationProgress: Single = 0.0;
  MenuTargetProgress: Single = 0.0;
  MenuAnimationSpeed: Single = 12.0;
  // Таймер от момента открытия — используется для каскадного появления окон (SpawnDelay)
  MenuOpenTimer: Single = 0.0;

  // === ОПТИМИЗАЦИЯ: Ограничение частоты применения настроек ===
  LastApplyTime: Cardinal = 0;
  ApplyInterval: Cardinal = 100;
  PendingApply: Boolean = False;
  
  // === ОПТИМИЗАЦИЯ: Ограничение частоты чтения конфига ===
  // Раз в ConfigReadInterval проверяем только «штамп» файла (время записи +
  // размер, без открытия). Полный LoadConfig — лишь когда файл реально
  // изменился (например, Alt+X в DrawFunc3D.SaveConfigLocal). Раньше при
  // открытом меню файл парсился целиком 5 раз в секунду > микрофризы.
  LastConfigReadTime: Cardinal = 0;
  ConfigReadInterval: Cardinal = 250;
  ConfigFileStamp: Int64 = 0;
  
  // Переменные для патча "Новые позиции КЛУБ"
  ClubPositionsPatched: Boolean = False;
  SpeedXAddr: Cardinal;
  AllowedSpeedAddr: Cardinal;
  ShuntingSpeedAddr: Cardinal;
  TrainSpeedAddr: Cardinal;
  TimeAddr: Cardinal;
  NumberAccelAddr: Cardinal;
  ReverseAddr: Cardinal;
  AdditionalAddr: Cardinal;
  RadiusAddr: Cardinal;
  
  // Адреса для освещения
  MainLightAddr: Cardinal;        
  AdditionalLightAddr: Cardinal;  
  SunOrbitAddr: Cardinal;         
  SunHeightAddr: Cardinal;        
  
  // Оригинальные значения освещения
  OrigMainLightValue: Single;
  OrigAdditionalLightValue: Single;
  OrigSunOrbitValue: Single;
  OrigSunHeightValue: Single;
  LightingValuesRead: Boolean = False;
  
  // Адреса для дальности (3 группы)
  WireAddrs: array[0..1] of Cardinal;        
  DistantModelAddr: Cardinal;                
  TrafficLightAddrs: array[0..2] of Cardinal; 
  
  // Оригинальные значения дальности
  OrigWireValues: array[0..1] of Single;
  OrigDistantModelValue: Single;
  OrigTrafficLightValues: array[0..2] of Single;
  DistanceValuesRead: Boolean = False;

  // Переменные для патча "Новый угол обзора"
  ViewAnglePatched: Boolean = False;
  ViewAngleNopAddr1: Cardinal;        
  ViewAngleNopAddr2: Cardinal;        
  ViewAngleSliderAddr: Cardinal;      
  OrigViewAngleBytes1: array[0..5] of Byte; 
  OrigViewAngleBytes2: array[0..6] of Byte; 
  OrigViewAngleValue: Single;
  ViewAngleValuesRead: Boolean = False;

  // Переменные для чувствительности камеры
  CameraSensitivityAddr: Cardinal;    
  OrigCameraSensitivityValue: Single;
  CameraSensitivityValuesRead: Boolean = False;

  // ОРИГИНАЛЬНЫЕ ЗНАЧЕНИЯ
  OrigSpeedXValue: array[0..3] of Byte = ($58, $39, $34, $BC);
  OrigAllowedSpeedValue: array[0..3] of Byte = ($58, $39, $34, $BC);
  OrigShuntingSpeedValue: array[0..3] of Byte = ($96, $43, $8B, $3D);
  OrigTrainSpeedValue: array[0..3] of Byte = ($96, $43, $8B, $3D);
  OrigTimeValue: array[0..3] of Byte = ($31, $08, $AC, $3C);
  OrigNumberAccelValue: array[0..3] of Byte = ($0A, $D7, $A3, $3C);
  OrigReverseValue: array[0..3] of Byte = ($0A, $D7, $A3, $BB);
  OrigAdditionalValue: array[0..3] of Byte = ($7F, $6A, $3C, $3D);
  OrigRadiusValue: array[0..9] of Byte = ($0A, $D7, $A3, $70, $3D, $0A, $D7, $A3, $F7, $BF);
  
  // НОВЫЕ ЗНАЧЕНИЯ
  NewSpeedXValue: array[0..3] of Byte = ($7B, $12, $83, $BB);
  NewAllowedSpeedValue: array[0..3] of Byte = ($7B, $12, $83, $BB);
  NewShuntingSpeedValue: array[0..3] of Byte = ($BD, $CA, $A1, $3D);
  NewTrainSpeedValue: array[0..3] of Byte = ($5A, $E3, $A5, $3D);
  NewTimeValue: array[0..3] of Byte = ($46, $60, $E5, $3C);
  NewNumberAccelValue: array[0..3] of Byte = ($91, $C2, $F5, $3C);
  NewReverseValue: array[0..3] of Byte = ($74, $12, $03, $3B);
  NewAdditionalValue: array[0..3] of Byte = ($E9, $FD, $54, $3D);
  NewRadiusValue: array[0..9] of Byte = ($00, $00, $00, $00, $00, $00, $00, $00, $00, $00);

  // Переменные для патча меню
  MenuCallAddr: Cardinal;
  OrigMenuCallBytes: array[0..4] of Byte;
  MenuCallPatched: Boolean = False;

const
  ITEM_HEIGHT = 32;
  MARGIN = 16;
  HEADER_HEIGHT = 42;
  SLIDER_WIDTH = 180;
  BUTTON_SIZE = 24;
  CHECKBOX_SIZE = 18;
  CORNER_RADIUS = 12.0;
  DRAG_EXPANSION = 25.0; // Расширение окна при перетаскивании

  // Dark palette (macOS-like). ВНИМАНИЕ: DrawFunc2D принимает COLORREF
  // ($BBGGRR), поэтому hex ниже записан в BGR, а в комментарии — привычный
  // #RRGGBB. Раньше палитра была записана в RGB и «системный синий» на
  // экране выходил оранжевым, а «оранжевый» — синим.
  COLOR_BACKGROUND      = $201C1B;  // #1B1C20 тело окна
  COLOR_SURFACE         = $2D2725;  // #25272D панели секций
  COLOR_SURFACE_VARIANT = $3A3330;  // #30333A кнопки / треки
  COLOR_HEADER_TOP      = $3A332F;  // #2F333A заголовок окна (верх градиента)
  COLOR_HEADER_BOTTOM   = $2E2926;  // #26292E заголовок окна (низ градиента)
  COLOR_PRIMARY         = $FF840A;  // #0A84FF systemBlue
  COLOR_PRIMARY_VARIANT = $DB6A0A;  // #0A6ADB systemBlue (темнее)
  COLOR_PRIMARY_HOVER   = $FF9C40;  // #409CFF systemBlue (светлее)
  COLOR_ACCENT          = $58D130;  // #30D158 systemGreen (toggle ON)
  COLOR_ACCENT_HOVER    = $6FDE4A;  // #4ADE6F
  COLOR_ON_SURFACE      = $F7F2F2;  // #F2F2F7 основной текст
  COLOR_ON_PRIMARY      = $FFFFFF;  // белый
  COLOR_BORDER          = $433C3A;  // #3A3C43 разделители
  COLOR_BORDER_LIGHT    = $5E5653;  // #53565E контуры
  COLOR_SUCCESS         = $58D130;  // #30D158
  COLOR_WARNING         = $0A9FFF;  // #FF9F0A systemOrange
  COLOR_LINK            = $FFB564;  // #64B5FF ссылки
  COLOR_SHADOW          = $000000;
  COLOR_TOGGLE_OFF      = $4A423F;  // #3F424A трек выключенного тумблера
  COLOR_SECONDARY_LABEL = $938E8E;  // #8E8E93 вторичный текст

  PANEL_RADIUS  = 10;  // скругление панелей секций
  BUTTON_RADIUS = 6;   // скругление кнопок / полей

// === МАССИВЫ ТЕКСТОВ ДЛЯ РАЗНЫХ ЯЗЫКОВ ===
type
  TLanguageTexts = record
    // Заголовки окон
    RenderTitle: string;
    WorldTitle: string;
    LocomotiveTitle: string;
    MenuTitle: string;
    
    // Основные элементы
    FreeCameraText: string;
    MainCameraText: string;
    MaxDistanceText: string;
    NewSkyText: string;
    MegaRealismText: string;
    SystemTimeText: string;
    Block160Text: string;
    CollisionText: string;
    FreeWalkText: string;
    CollisionDisableText: string;
    FXAAText: string;
    BloomText: string;
    BloomFogSuppressText: string;
    PostFXText: string;
    TonemapText: string;
    SharpenText: string;
    VignetteText: string;
    GrainText: string;
    SSAOText: string;
    FogText: string;
    DOFText: string;
    ClubFixesText: string;
    DeveloperMenuText: string;
    RA3HoverText: string;

    // Подэлементы
    BaseSpeedText: string;
    FastSpeedText: string;
    StepForwardText: string;
    NewZoomText: string;
    SensitivityText: string;
    UnlockCameraText: string;
    ValueText: string;
    DistanceText: string;
    WiresText: string;
    DistantModelsText: string;
    TrafficLightsText: string;
    
    // Языки
    LanguageText: string;
    RussianText: string;
    UkrainianText: string;
    EnglishText: string;
    
    // Информация
    InfoText: string;
  end;

const
  LanguageTexts: array[TLanguage] of TLanguageTexts = (
    // Русский
    (
      RenderTitle: 'RENDER';
      WorldTitle: 'WORLD';
      LocomotiveTitle: 'LOCOMOTIVE';
      MenuTitle: 'MENU';
      FreeCameraText: 'Свободная Камера';
      MainCameraText: 'Основная Камера';
      MaxDistanceText: 'Макс. дальность';
      NewSkyText: 'Новая логика неба';
      MegaRealismText: 'Мега реализм';
      SystemTimeText: 'Системное время';
      Block160Text: '160 БЛОК';
      CollisionText: 'Коллизия DMD';
      FreeWalkText: 'Свободная Ходьба';
      CollisionDisableText: 'Откл. коллизии';
      FXAAText: 'Сглаживание FXAA';
      BloomText: 'Свечение (Bloom)';
      BloomFogSuppressText: 'Подавл. свеч. в дымке';
      PostFXText: 'Графич. эффекты';
      TonemapText: 'Кинокорректор (ACES)';
      SharpenText: 'Резкость (CAS)';
      VignetteText: 'Виньетка';
      GrainText: 'Зернистость';
      SSAOText: 'Объёмная тень (SSAO)';
      FogText: 'Атмосферная дымка';
      DOFText: 'Глубина резкости';
      ClubFixesText: 'Исправления БИЛ-В';
      DeveloperMenuText: 'Gizmo режим';
      RA3HoverText: 'RA3 подсветка';
      BaseSpeedText: 'Базовая скорость';
      FastSpeedText: 'Скорость с Shift';
      StepForwardText: 'Шаг вперёд';
      NewZoomText: 'Новый Zoom';
      SensitivityText: 'Чувствительность';
      UnlockCameraText: 'Unlock камера';
      ValueText: 'Значение';
      DistanceText: 'Дальность (м.)';
      WiresText: 'Провода';
      DistantModelsText: 'Дальние модели';
      TrafficLightsText: 'Светофоры';
      LanguageText: 'Язык интерфейса';
      RussianText: 'Русский';
      UkrainianText: 'Українська';
      EnglishText: 'English';
      InfoText: 'ZDS-Booster v1.3 | vk.com/raildriver';
    ),
    // Украинский
    (
      RenderTitle: 'RENDER';
      WorldTitle: 'WORLD';
      LocomotiveTitle: 'LOCOMOTIVE';
      MenuTitle: 'MENU';
      FreeCameraText: 'Вільна Камера';
      MainCameraText: 'Основна Камера';
      MaxDistanceText: 'Макс. відстань';
      NewSkyText: 'Нова логіка неба';
      MegaRealismText: 'Мега реалізм';
      SystemTimeText: 'Системний час';
      Block160Text: '160 БЛОК';
      CollisionText: 'Колізія DMD';
      FreeWalkText: 'Вільна Ходьба';
      CollisionDisableText: 'Відкл. колізії';
      FXAAText: 'Згладжування FXAA';
      BloomText: 'Сяйво (Bloom)';
      BloomFogSuppressText: 'Пригніч. сяйва в імлі';
      PostFXText: 'Граф. ефекти';
      TonemapText: 'Кінокорекція (ACES)';
      SharpenText: 'Різкість (CAS)';
      VignetteText: 'Віньєтка';
      GrainText: 'Зернистість';
      SSAOText: 'Об''ємна тінь (SSAO)';
      FogText: 'Атмосферна імла';
      DOFText: 'Глибина різкості';
      ClubFixesText: 'Виправлення БІЛ-В';
      DeveloperMenuText: 'Gizmo режим';
      RA3HoverText: 'RA3 підсвітка';
      BaseSpeedText: 'Базова швидкість';
      FastSpeedText: 'Швидкість з Shift';
      StepForwardText: 'Крок вперед';
      NewZoomText: 'Новий Zoom';
      SensitivityText: 'Чутливість';
      UnlockCameraText: 'Unlock камера';
      ValueText: 'Значення';
      DistanceText: 'Відстань (м.)';
      WiresText: 'Проводи';
      DistantModelsText: 'Далекі моделі';
      TrafficLightsText: 'Світлофори';
      LanguageText: 'Мова інтерфейсу';
      RussianText: 'Русский';
      UkrainianText: 'Українська';
      EnglishText: 'English';
      InfoText: 'ZDS-Booster v1.3 | t.me/raildrive';
    ),
    // Английский
    (
      RenderTitle: 'RENDER';
      WorldTitle: 'WORLD';
      LocomotiveTitle: 'LOCOMOTIVE';
      MenuTitle: 'MENU';
      FreeCameraText: 'Free Camera';
      MainCameraText: 'Main Camera';
      MaxDistanceText: 'Max Distance';
      NewSkyText: 'New Sky Logic';
      MegaRealismText: 'Mega Realism';
      SystemTimeText: 'System Time';
      Block160Text: '160 BLOCK';
      CollisionText: 'DMD Collision';
      FreeWalkText: 'Free Walk';
      CollisionDisableText: 'Disable collision';
      FXAAText: 'FXAA Antialiasing';
      BloomText: 'Bloom Glow';
      BloomFogSuppressText: 'Bloom Fog Suppress';
      PostFXText: 'Graphics FX';
      TonemapText: 'Filmic Tonemap (ACES)';
      SharpenText: 'Sharpen (CAS)';
      VignetteText: 'Vignette';
      GrainText: 'Film Grain';
      SSAOText: 'Ambient Occlusion';
      FogText: 'Atmospheric Fog';
      DOFText: 'Depth of Field';
      ClubFixesText: 'BIL-V Fixes';
      DeveloperMenuText: 'Gizmo mode';
      RA3HoverText: 'RA3 Highlight';
      BaseSpeedText: 'Base Speed';
      FastSpeedText: 'Shift Speed';
      StepForwardText: 'Step Forward';
      NewZoomText: 'New Zoom';
      SensitivityText: 'Sensitivity';
      UnlockCameraText: 'Unlock Camera';
      ValueText: 'Value';
      DistanceText: 'Distance (m.)';
      WiresText: 'Wires';
      DistantModelsText: 'Distant Models';
      TrafficLightsText: 'Traffic Lights';
      LanguageText: 'Interface Language';
      RussianText: 'Русский';
      UkrainianText: 'Українська';
      EnglishText: 'English';
      InfoText: 'ZDS-Booster v1.3 | t.me/raildrive';
    )
  );

// === ФУНКЦИЯ ПОЛУЧЕНИЯ ТЕКСТА ===
function GetText(TextType: string): string;
begin
  if TextType = 'RenderTitle' then Result := LanguageTexts[CurrentLanguage].RenderTitle
  else if TextType = 'WorldTitle' then Result := LanguageTexts[CurrentLanguage].WorldTitle
  else if TextType = 'LocomotiveTitle' then Result := LanguageTexts[CurrentLanguage].LocomotiveTitle
  else if TextType = 'MenuTitle' then Result := LanguageTexts[CurrentLanguage].MenuTitle
  else if TextType = 'FreeCameraText' then Result := LanguageTexts[CurrentLanguage].FreeCameraText
  else if TextType = 'MainCameraText' then Result := LanguageTexts[CurrentLanguage].MainCameraText
  else if TextType = 'MaxDistanceText' then Result := LanguageTexts[CurrentLanguage].MaxDistanceText
  else if TextType = 'NewSkyText' then Result := LanguageTexts[CurrentLanguage].NewSkyText
  else if TextType = 'MegaRealismText' then Result := LanguageTexts[CurrentLanguage].MegaRealismText
  else if TextType = 'SystemTimeText' then Result := LanguageTexts[CurrentLanguage].SystemTimeText
  else if TextType = 'Block160Text' then Result := LanguageTexts[CurrentLanguage].Block160Text
  else if TextType = 'CollisionText' then Result := LanguageTexts[CurrentLanguage].CollisionText
  else if TextType = 'FreeWalkText' then Result := LanguageTexts[CurrentLanguage].FreeWalkText
  else if TextType = 'CollisionDisableText' then Result := LanguageTexts[CurrentLanguage].CollisionDisableText
  else if TextType = 'FXAAText' then Result := LanguageTexts[CurrentLanguage].FXAAText
  else if TextType = 'BloomText' then Result := LanguageTexts[CurrentLanguage].BloomText
  else if TextType = 'BloomFogSuppressText' then Result := LanguageTexts[CurrentLanguage].BloomFogSuppressText
  else if TextType = 'PostFXText' then Result := LanguageTexts[CurrentLanguage].PostFXText
  else if TextType = 'TonemapText' then Result := LanguageTexts[CurrentLanguage].TonemapText
  else if TextType = 'SharpenText' then Result := LanguageTexts[CurrentLanguage].SharpenText
  else if TextType = 'VignetteText' then Result := LanguageTexts[CurrentLanguage].VignetteText
  else if TextType = 'GrainText' then Result := LanguageTexts[CurrentLanguage].GrainText
  else if TextType = 'SSAOText' then Result := LanguageTexts[CurrentLanguage].SSAOText
  else if TextType = 'FogText' then Result := LanguageTexts[CurrentLanguage].FogText
  else if TextType = 'DOFText' then Result := LanguageTexts[CurrentLanguage].DOFText
  else if TextType = 'ClubFixesText' then Result := LanguageTexts[CurrentLanguage].ClubFixesText
  else if TextType = 'DeveloperMenuText' then Result := LanguageTexts[CurrentLanguage].DeveloperMenuText
  else if TextType = 'RA3HoverText' then Result := LanguageTexts[CurrentLanguage].RA3HoverText
  else if TextType = 'BaseSpeedText' then Result := LanguageTexts[CurrentLanguage].BaseSpeedText
  else if TextType = 'FastSpeedText' then Result := LanguageTexts[CurrentLanguage].FastSpeedText
  else if TextType = 'StepForwardText' then Result := LanguageTexts[CurrentLanguage].StepForwardText
  else if TextType = 'NewZoomText' then Result := LanguageTexts[CurrentLanguage].NewZoomText
  else if TextType = 'SensitivityText' then Result := LanguageTexts[CurrentLanguage].SensitivityText
  else if TextType = 'ValueText' then Result := LanguageTexts[CurrentLanguage].ValueText
  else if TextType = 'DistanceText' then Result := LanguageTexts[CurrentLanguage].DistanceText
  else if TextType = 'WiresText' then Result := LanguageTexts[CurrentLanguage].WiresText
  else if TextType = 'DistantModelsText' then Result := LanguageTexts[CurrentLanguage].DistantModelsText
  else if TextType = 'TrafficLightsText' then Result := LanguageTexts[CurrentLanguage].TrafficLightsText
  else if TextType = 'LanguageText' then Result := LanguageTexts[CurrentLanguage].LanguageText
  else if TextType = 'RussianText' then Result := LanguageTexts[CurrentLanguage].RussianText
  else if TextType = 'UkrainianText' then Result := LanguageTexts[CurrentLanguage].UkrainianText
  else if TextType = 'EnglishText' then Result := LanguageTexts[CurrentLanguage].EnglishText
  else if TextType = 'InfoText' then Result := LanguageTexts[CurrentLanguage].InfoText
  else Result := TextType;
end;

// === ВСПОМОГАТЕЛЬНЫЕ ФУНКЦИИ ===
function Min(A, B: Integer): Integer;
begin
  if A < B then Result := A else Result := B;
end;

function Max(A, B: Integer): Integer;
begin
  if A > B then Result := A else Result := B;
end;

function MinF(A, B: Single): Single;
begin
  if A < B then Result := A else Result := B;
end;

function MaxF(A, B: Single): Single;
begin
  if A > B then Result := A else Result := B;
end;

function LerpF(A, B, T: Single): Single;
begin
  Result := A + (B - A) * T;
end;

// Экспоненциальное приближение Current к Target, не зависящее от FPS.
function Approach(Current, Target, Speed, DeltaTime: Single): Single;
var
  K: Single;
begin
  K := 1.0 - Exp(-Speed * DeltaTime);
  Result := Current + (Target - Current) * K;
  if Abs(Target - Result) < 0.002 then Result := Target;
end;

function LerpColor(ColorA, ColorB: Integer; T: Single): Integer;
var
  RA, GA, BA: Byte;
  RB, GB, BB: Byte;
  RT, GT, BT: Byte;
begin
  // Извлекаем компоненты цвета A
  RA := ColorA and $FF;
  GA := (ColorA shr 8) and $FF;
  BA := (ColorA shr 16) and $FF;
  
  // Извлекаем компоненты цвета B
  RB := ColorB and $FF;
  GB := (ColorB shr 8) and $FF;
  BB := (ColorB shr 16) and $FF;
  
  // Интерполируем каждый компонент
  RT := Round(RA + (RB - RA) * T);
  GT := Round(GA + (GB - GA) * T);
  BT := Round(BA + (BB - BA) * T);
  
  // Собираем результирующий цвет
  Result := RT or (GT shl 8) or (BT shl 16);
end;

function EaseOutBack(T: Single): Single;
var
  c1, c3: Single;
begin
  c1 := 1.70158;
  c3 := c1 + 1;
  Result := 1 + c3 * Power(T - 1, 3) + c1 * Power(T - 1, 2);
end;

function EaseOutCubic(T: Single): Single;
begin
  T := T - 1;
  Result := 1 + T * T * T;
end;

function EaseInOutQuart(T: Single): Single;
begin
  if T < 0.5 then
    Result := 8 * T * T * T * T
  else
    Result := 1 - Power(-2 * T + 2, 4) / 2;
end;

function EaseOutElastic(T: Single): Single;
var
  c4: Single;
begin
  c4 := (2 * PI) / 3;
  
  if T = 0 then
    Result := 0
  else if T = 1 then
    Result := 1
  else
    Result := Power(2, -10 * T) * Sin((T * 10 - 0.75) * c4) + 1;
end;

function GetFreecamBasespeed: Single; stdcall;
begin
  Result := Settings.BasespeedSlider.Value;
end;

function GetFreecamFastspeed: Single; stdcall;
begin
  Result := Settings.FastspeedSlider.Value;
end;

function GetFreecamTurnspeed: Single; stdcall;
begin
  Result := Settings.TurnspeedSlider.Value;
end;

// Современная отрисовка текста с тенью
procedure DrawModernText(X, Y: Integer; Text: string; Color: Integer; Alpha: Integer = 255; Size: Single = 0.8);
begin
  // Subtle text shadow (Apple-style: barely visible, just for readability)
  DrawText2D(0, X, Y + 1, Text, COLOR_SHADOW, Alpha div 6, Size);
  // Main text
  DrawText2D(0, X, Y, Text, Color, Alpha, Size);
end;

// Кнопка / поле: скруглённый прямоугольник с тонким контуром.
procedure DrawStyledRect(X, Y, Width, Height: Integer; Color: Integer; Alpha: Integer; Filled: Boolean; BorderColor: Integer = 0);
var
  R: Integer;
begin
  R := BUTTON_RADIUS;
  if R > Height div 3 then R := Height div 3;
  if Filled then
    DrawRoundRect2D(X, Y, Width, Height, R, Color, Alpha);
  DrawRoundRectOutline2D(X, Y, Width, Height, R, BorderColor, Alpha div 2);
end;

// Мягкая тень окна: одна заливка + градиентное кольцо (2 draw call'а
// вместо пяти полупрозрачных прямоугольников).
procedure DrawShadow(X, Y, Width, Height: Integer; Alpha: Integer; Intensity: Single = 1.0);
begin
  DrawSoftShadow2D(X, Y, Width, Height, Round(CORNER_RADIUS),
    Round(6 + 12 * Intensity), Round(3 + 5 * Intensity),
    COLOR_SHADOW, Round(Alpha * 0.55));
end;

// Панель раскрытой секции (фон под слайдерами / чекбоксами).
procedure DrawSectionPanel(X, Y, Width, Height: Integer; Alpha: Integer);
var
  R: Integer;
begin
  if Height <= 0 then Exit;
  R := PANEL_RADIUS;
  if R > Height div 2 then R := Height div 2;
  DrawRoundRect2D(X, Y, Width, Height, R, COLOR_SURFACE, Alpha);
  DrawRoundRectOutline2D(X, Y, Width, Height, R, COLOR_BORDER, Alpha div 2);
end;

// Панель Dev Editor'а: заливка + контур со скруглением.
procedure DrawPanel(X, Y, Width, Height: Integer; FillColor, FillAlpha,
  BorderColor, BorderAlpha: Integer);
var
  R: Integer;
begin
  R := BUTTON_RADIUS;
  if R > Height div 3 then R := Height div 3;
  DrawRoundRect2D(X, Y, Width, Height, R, FillColor, FillAlpha);
  DrawRoundRectOutline2D(X, Y, Width, Height, R, BorderColor, BorderAlpha);
end;

function InRect(X, Y, RX, RY, RW, RH: Integer): Boolean;
begin
  Result := (X >= RX) and (X <= RX + RW) and (Y >= RY) and (Y <= RY + RH);
end;

function FormatValue(Value: Single): string;
var
  OldSep: Char;
begin
  // Принудительно пишем точку как разделитель — иначе на русской локали
  // получим "0,5" и при следующей загрузке поплывёт парсинг.
  OldSep := DecimalSeparator;
  try
    DecimalSeparator := '.';
    if Value >= 1000 then
      Result := IntToStr(Round(Value))
    else if Value = Round(Value) then
      Result := IntToStr(Round(Value))
    else
    begin
      // 6 знаков после точки — хватает для шагов 0.001 и мельче.
      // Убираем хвостовые нули чтобы конфиг не раздувался.
      Result := Format('%.6f', [Value]);
      while (Length(Result) > 1) and (Result[Length(Result)] = '0') and
            (Result[Length(Result) - 1] <> '.') do
        Delete(Result, Length(Result), 1);
    end;
  finally
    DecimalSeparator := OldSep;
  end;
end;

// Парсинг дробного значения из конфига — принимаем и точку, и запятую.
function ParseFloat(const S: string; DefaultValue: Single): Single;
var
  OldSep: Char;
  Normalized: string;
begin
  Normalized := StringReplace(S, ',', '.', [rfReplaceAll]);
  OldSep := DecimalSeparator;
  try
    DecimalSeparator := '.';
    Result := StrToFloatDef(Normalized, DefaultValue);
  finally
    DecimalSeparator := OldSep;
  end;
end;

// ===========================================================================
//  CUSTOM 3D TEXTS (Меню разработчика > Custom Texts)
// ===========================================================================

const
  KLUB_SOURCE_COUNT = Ord(High(TKlubSource))+1;
  CUSTOM_TEXT_DEFAULT_SCALE = 0.007;

var
  CustomTexts: array of TCustomText3D;
  CustomTextGroups: array of TCustomTextGroup;
  CustomTextSelectedIdx: Integer = -1;
  CustomGroupSelectedIdx: Integer = -1;  // выбранная группа в DevEditor (-1 = нет)

  // Слайдеры редактора — общие, переиспользуются для текущего выбранного текста.
  CustomXSlider, CustomYSlider, CustomZSlider: TSlider;
  CustomRXSlider, CustomRYSlider, CustomRZSlider: TSlider;
  CustomScaleSlider: TSlider;

type
  // Какой объект сейчас редактируется гизмо/UI:
  //   gtkNone  — ничего не выделено
  //   gtkText  — выделен CustomTexts[CustomTextSelectedIdx]
  //   gtkImage — выделен CustomImages[CustomImageSelectedIdx]
  //   gtkGroup — выделена CustomTextGroups[CustomGroupSelectedIdx]
  // Гизмо и UI работают через этот target — в коде не должно остаться
  // прямых обращений CustomTexts[CustomTextSelectedIdx], кроме save/load.
  TGizmoTargetKind = (gtkNone, gtkText, gtkImage, gtkGroup);

var
  GizmoTargetKind: TGizmoTargetKind = gtkNone;

type
  TGizmoMode = (gmTranslate, gmRotate, gmScale);

const
  GIZMO_AXIS_NONE      = -1;
  GIZMO_AXIS_X         = 0;
  GIZMO_AXIS_Y         = 1;
  GIZMO_AXIS_Z         = 2;
  GIZMO_AXIS_VIEW      = 3;      // центральный «свободный» хэндл (drag в плоскости экрана)
  GIZMO_PICK_RADIUS    = 22;     // px — порог попадания мышью в хэндл оси
  GIZMO_PICK_CENTER_R  = 14;     // px — порог попадания в центральный хэндл
  GIZMO_ARROW_LEN      = 0.06;   // длина стрелки в локальных координатах кабины
  GIZMO_ROTATE_RADIUS  = 0.05;   // радиус кругов
  GIZMO_BOX_TRANSLATE  = 0.006;  // размер кубика на конце для translate
  GIZMO_BOX_SCALE      = 0.011;  // больше для scale, чтоб отличать визуально
  GIZMO_BOX_CENTER     = 0.013;  // размер центрального кубика (free-move) — не используется
  GIZMO_RING_SAMPLES   = 32;     // точек на кольце (для пика ротации)
  // Снап-шаги (зажми Shift во время drag)
  GIZMO_SNAP_TRANSLATE = 0.005;  // 5 мм по локальной системе кабины
  GIZMO_SNAP_ROTATE    = 5.0;    // 5° на щелчок
  GIZMO_SNAP_SCALE     = 0.05;   // шаг 0.05? по масштабу
  // Множитель чувствительности при зажатом Ctrl (precision-режим)
  GIZMO_PRECISION_FACTOR = 0.2;

var
  GizmoMode: TGizmoMode = gmTranslate;
  GizmoActiveAxis: Integer = GIZMO_AXIS_NONE;   // 0/1/2/3 во время drag, иначе -1
  HoveredGizmoAxis: Integer = GIZMO_AXIS_NONE;  // 0/1/2/3 если мышь над хэндлом
  GizmoDragging: Boolean = False;
  GizmoLastLMB: Boolean = False;                // для rising-edge детекта клика
  GizmoLastEsc: Boolean = False;                // для rising-edge детекта Esc
  GizmoPatchActive: Boolean = False;            // мы ли держим ApplyMenuPatch
  GizmoDragMouseStartX, GizmoDragMouseStartY: Integer;
  // На начало драга: для translate — стартовые X/Y/Z, для rotate — стартовые RX/RY/RZ.
  GizmoDragValueStart: array[0..2] of Single;
  GizmoDragScaleStart: Single;
  // Полный снимок трансформа на начало drag — для отмены по Esc.
  GizmoCancelX, GizmoCancelY, GizmoCancelZ: Single;
  GizmoCancelRX, GizmoCancelRY, GizmoCancelRZ: Single;
  GizmoCancelScale: Single;
  // Для rotate: angular tracking в стиле Блендера — мышь крутится вокруг центра гизмо.
  GizmoRotPrevAngle: Single;   // последний просэмплированный угол atan2 от центра (рад)
  GizmoRotAccum: Single;       // сумма приращений с unwrap'ом (рад) от начала драга
  GizmoRotStartAngle: Single;  // угол курсора в момент начала драга — для рисовки арки
  // Кэш экранных позиций — заполняется в DrawGizmoRA3, читается в PickGizmoAxis.
  DragModel, DragProjection:TGLMatrixd4;
  DragViewport:TGLVectori4;
  DragDepth:GLdouble;
  DragBasisReady:Boolean;
  PendingText:Integer=-1;
  GizmoOriginScreen: TPoint;
  GizmoTipScreen: array[0..2] of TPoint;        // концы осей translate/scale
  GizmoRingScreen: array[0..2, 0..GIZMO_RING_SAMPLES - 1] of TPoint; // 3 кольца ? 32 точки
  GizmoCacheValid: Boolean = False;

// ===========================================================================
//  DEV EDITOR (полноэкранный редактор кастомных текстов)
// ===========================================================================
// Включается тумблером в меню разработчика. Когда активен, 4 стандартных окна
// прячутся и вместо них рисуется фуллскрин-редактор: список карточек, в каждой —
// Source-combobox, X/Y/Z/RX/RY/RZ/Scale с +/? кнопками, color-swatch, Visible,
// Delete. Поддержка hover/scroll/выделения. При выделении карточки гизмо
// работает на её тексте — ровно как раньше.

const
  DE_PAD_X            = 20;     // отступ слева/справа от края экрана
  DE_PAD_Y            = 12;
  DE_HEADER_H         = 56;     // верхняя плашка с заголовком и кнопкой Back
  DE_TOOLBAR_H        = 44;     // тулбар с Add Text + counter
  DE_CARD_H           = 76;     // высота одной карточки (с местом под column-labels)
  DE_CARD_GAP         = 6;
  DE_SCROLLBAR_W      = 12;
  DE_BTN_SMALL        = 22;     // -/+ кнопки (квадратные)

  DE_CELL_GAP         = 6;      // промежуток между соседними ячейками
  // Внутренняя ширина ячейки = btn + 2 + val + 2 + btn = 22+2+78+2+22 = 126
  // С промежутком DE_CELL_GAP — общий шаг = 132 px

  DE_SOURCE_W = 168;
  DE_IDX_W            = 38;     // ширина колонки #N
  DE_SWATCH_W = 60;
  DE_VISIBLE_W        = 38;
  DE_DELETE_W         = 38;
  DE_COMBO_DROP_H     = 22;     // высота строки в выпадашке combobox
  DE_PICKER_SIZE      = 28;     // сторона цветного квадратика в палитре
  DE_PICKER_COLS      = 6;      // 6?3 = 18 цветов
  DE_PICKER_ROWS      = 3;
  DE_AUTO_REPEAT_DELAY = 350;   // мс до начала auto-repeat для +/-
  DE_AUTO_REPEAT_RATE  = 50;    // мс между тиками

  // Коды hot-spot'ов (button id внутри карточки), одно из ниже:
  DE_HOT_NONE     = 0;
  DE_HOT_SOURCE   = 1;
  DE_HOT_X_MINUS  = 10; DE_HOT_X_PLUS  = 11;
  DE_HOT_Y_MINUS  = 12; DE_HOT_Y_PLUS  = 13;
  DE_HOT_Z_MINUS  = 14; DE_HOT_Z_PLUS  = 15;
  DE_HOT_RX_MINUS = 20; DE_HOT_RX_PLUS = 21;
  DE_HOT_RY_MINUS = 22; DE_HOT_RY_PLUS = 23;
  DE_HOT_RZ_MINUS = 24; DE_HOT_RZ_PLUS = 25;
  DE_HOT_S_MINUS  = 30; DE_HOT_S_PLUS  = 31;
  DE_HOT_COLOR    = 40;
  DE_HOT_VISIBLE  = 41;
  DE_HOT_DELETE   = 42;
  // Value-поля внутри ячейки (между [-] и [+]). Клик активирует text-input.
  DE_HOT_X_VAL    = 50; DE_HOT_Y_VAL  = 51; DE_HOT_Z_VAL  = 52;
  DE_HOT_RX_VAL   = 53; DE_HOT_RY_VAL = 54; DE_HOT_RZ_VAL = 55;
  DE_HOT_S_VAL    = 56;
  // Поле "Имя элемента" над index'ом — клик активирует text-input для Name.
  DE_HOT_NAME     = 60;
  DE_HOT_BACK     = 100;
  DE_HOT_ADD      = 101;
  DE_HOT_MODE_T   = 110;  // Move / Translate
  DE_HOT_MODE_R   = 111;  // Rotate
  DE_HOT_MODE_S   = 112;  // Scale
  // Edit mode переключатель — TEXTS vs IMAGES (см. DEEditMode).
  DE_HOT_TAB_TEXTS  = 130;
  DE_HOT_TAB_IMAGES = 131;
  // Browse-кнопка внутри image-карточки — открывает GetOpenFileName
  // и заменяет текстуру у выбранной картинки.
  DE_HOT_IMG_BROWSE = 140;
  // Apply (Save) — явное сохранение текущего состояния на диск.
  DE_HOT_APPLY      = 150;

  DE_GROUP_H          = 36;     // высота заголовка группы-папки (без контролов)
  DE_GROUP_H_SEL      = 66;    // высота заголовка группы когда выбрана (с XYZ/RX/RY/RZ/S)
  DE_GROUP_INDENT     = 24;     // отступ слева для элементов внутри группы

  // Хотспоты групп
  DE_HOT_GRP_EXPAND = 160;     // раскрыть/свернуть
  DE_HOT_GRP_NAME   = 161;     // клик по имени группы > rename
  DE_HOT_GRP_DELETE = 162;     // удалить группу (элементы > корень)
  DE_HOT_ADD_GROUP  = 103;     // кнопка «+ Add Group» в тулбаре
  // Хотспоты value-контролов группы (XYZ/RXRYRZ/Scale):
  // Используем те же ID, что у текстов (DE_HOT_X_MINUS..DE_HOT_S_VAL),
  // но обработчик различает по HitGroup vs HitCard.

  // Шаги +/? (одиночный клик)
  GizmoPosSteps:array[0..3] of Double=(0.001,0.005,0.01,0.05);
  GizmoRotSteps:array[0..3] of Double=(0.1,0.5,1.0,5.0);
  GizmoScaleSteps:array[0..3] of Double=(0.001,0.005,0.01,0.05);

type
  // Display list — визуальный порядок строк в DevEditor.
  // Сначала группы (с их детьми), потом корневые элементы.
  TDEDisplayKind = (dekGroup, dekText);
  TDEDisplayItem = record
    Kind: TDEDisplayKind;
    DataIdx: Integer;   // индекс в CustomTextGroups (dekGroup) или CustomTexts (dekText)
    YPos: Integer;      // абсолютная Y-координата строки (без учёта scroll)
    ItemH: Integer;     // высота строки
    Indent: Integer;    // отступ слева (0 = корень, DE_GROUP_INDENT = внутри группы)
  end;

  // Какой массив сейчас редактируется в DevEditor — тексты или картинки.
  TDEEditMode = (demTexts, demImages);

  // Что сейчас редактирует пользователь через text input (textbox-режим).
  //   tikNone  — ничего, обычный режим
  //   tikValue — числовое поле (X/Y/Z/RX/RY/RZ/Size); buffer — Float
  //   tikName  — имя элемента карточки; buffer — произвольная строка
  TDETextInputKind = (tikNone, tikValue, tikName);

var
  DEEditMode: TDEEditMode = demTexts;

  // === TEXT INPUT STATE (textbox-mode) ===
  // Активен когда пользователь кликнул на value-поле или Name. В этом режиме
  // клавиатурный ввод идёт в DETextInputBuffer; Enter/click-outside применяют,
  // Esc отменяет.
  DETextInputActive: Boolean = False;
  DETextInputKind: TDETextInputKind = tikNone;
  DETextInputCardIdx: Integer = -1;
  DETextInputHotspot: Integer = 0;       // для tikValue — DE_HOT_X_VAL и т.п.
  DETextInputBuffer: string = '';
  // True если содержимое visually «выделено» (как сразу после клика). Любой
  // ввод символа / Backspace / paste тогда заменяет весь buffer. Снимается
  // при первом не-навигационном keystroke, восстанавливается через Ctrl+A.
  DETextInputAllSelected: Boolean = False;
  DETextInputCursorBlinkStart: Cardinal = 0;
  // last-fire-timestamps для каждого VK кода, для key-repeat (delay>rate).
  DETextInputKeyLastFire: array[0..255] of Cardinal;
  DETextInputKeyFirstFire: array[0..255] of Cardinal;

  DevEditorVisible: Boolean = False;
  // Запоминает, в каком режиме был юзер последний раз: True = в DevEditor
  // (зашёл через "Open Full Dev Editor" / клик «Меню разработчика»), False =
  // в обычном меню. F12 при закрытом UI открывает запомненный режим;
  // BACK TO MENU сбрасывает обратно в False.
  DevEditorIsLastMode: Boolean = False;
  DE_VAL_W:Integer=78;
  DE_CELL_W:Integer=132;
  GizmoPosIndex:Integer=0;
  GizmoRotIndex:Integer=0;
  GizmoScaleIndex:Integer=0;
  DevEditorScrollY: Integer = 0;             // px смещение прокрутки списка
  DevEditorMaxScroll: Integer = 0;           // вычисляется в Draw, читается в HandleClick
  DevEditorViewportTop: Integer = 0;         // вычисляется в Draw — y нач. области списка
  DevEditorViewportBottom: Integer = 0;
  DevEditorScrollbarDragging: Boolean = False;
  DevEditorScrollbarDragOffsetY: Integer = 0;
  // hover: индекс карточки и hot-spot ID внутри неё (0 = карточка целиком/пусто)
  DevEditorHoveredCard: Integer = -1;
  DevEditorHoveredHotspot: Integer = DE_HOT_NONE;
  // Hover для группы (-1 = ни одна группа не hover'ится)
  DevEditorHoveredGroupIdx: Integer = -1;
  DevEditorHoveredGroupHotspot: Integer = DE_HOT_NONE;
  // Display list для текстового режима (группы + элементы)
  DEDisplayList: array of TDEDisplayItem;
  DEDisplayCount: Integer = 0;
  DEDisplayContentH: Integer = 0;  // суммарная высота контента для скролла
  // Combobox state
  DevEditorComboboxOpen: Boolean = False;
  DevEditorComboboxCardIdx: Integer = -1;
  // Color picker state
  DevEditorColorPickerOpen: Boolean = False;
  DevEditorColorPickerCardIdx: Integer = -1;
  // Auto-repeat для +/- кнопок: какой hot-spot зажат, на какой карточке, и когда last-fire
  DevEditorBtnHeldHotspot: Integer = DE_HOT_NONE;
  DevEditorBtnHeldCardIdx: Integer = -1;
  DevEditorBtnHeldStartTime: Cardinal = 0;
  DevEditorBtnLastFireTime: Cardinal = 0;
  // Палитра для color picker (18 цветов)
  DevEditorPalette: array[0..17] of Cardinal = (
    $FFFFFF, $C0C0C0, $808080, $404040, $0000FF, $00FF00,
    $FF0000, $00FFFF, $FF00FF, $FFFF00, $0080FF, $00FF80,
    $8000FF, $FF8000, $80FF80, $80FFFF, $FF80FF, $FF8080
  );
  // Drag & drop: перетаскивание текстового элемента между группами
  DEDragStartIdx: Integer = -1;   // индекс в CustomTexts (-1 = нет drag)
  DEDragStartMY: Integer = 0;     // мышь Y при начале drag
  DEDragging: Boolean = False;    // true = активное перетаскивание
  DEDragDropTarget: Integer = -2; // -2 = нет цели, -1 = корень, >=0 = индекс группы

procedure DrawDevEditor; forward;
procedure HandleDevEditorClick(MX, MY: Integer); forward;
procedure HandleDevEditorMouseUp; forward;
procedure UpdateDevEditorPerFrame; forward;
function DevEditorPointInUI(MX, MY: Integer): Boolean; forward;

// Forward — определения ниже в этом же файле; гизмо-обработчики используют их раньше.
procedure SaveConfig; forward;
function PointInAnyMenuWindow(X, Y: Integer): Boolean; forward;

function KlubSourceName(S: TKlubSource): string;
begin
  case S of
    ksUserText:          Result := 'Свой текст';
    ksSpeed:             Result := 'Speed';
    ksDistance:          Result := 'Distance';
    ksCurrentDate:       Result := 'Date';
    ksCurrentTime:       Result := 'Time';
    ksLimitSpeed:        Result := 'Limit Speed';
    ksPressureTM:        Result := 'Pressure TM';
    ksPressureUR:        Result := 'Pressure UR';
    ksPressureTC:        Result := 'Pressure TC';
    ksTrackNumber:       Result := 'Track #';
    ksCoords:            Result := 'Coords';
    ksAccel:             Result := 'Accel';
    ksBrakeFactor:       Result := 'Brake factor';
    ksTrafficLightsSeq:  Result := 'Lights Seq';
    ksLimitSpeedValue:   Result := 'Limit (int)';
    ksSpeedValue2:       Result := 'Speed (f)';
    ksCurrentStation:    Result := 'Station';
    ksChannel:           Result := 'Channel';
    ksTrackWithDir:      Result := 'Track Dir';
    ksTargetType:        Result := 'Target Type';
  else
    Result := '?';
  end;
end;

// Безопасное чтение значения KlubData — все исключения проглатываем.
function GetKlubSourceValue(S: TKlubSource): string;
begin
  try
    case S of
      ksSpeed:             Result := GetSpeed;
      ksDistance:          Result := GetDistance;
      ksCurrentDate:       Result := GetCurrentDate;
      ksCurrentTime:       Result := GetCurrentTime;
      ksLimitSpeed:        Result := GetLimitSpeed;
      ksPressureTM:        Result := GetPressureTM;
      ksPressureUR:        Result := GetPressureUR;
      ksPressureTC:        Result := GetPressureTC;
      ksTrackNumber:       Result := GetTrackNumber;
      ksCoords:            Result := GetCoordinatesFormatted;
      ksAccel:             Result := GetAcceleration;
      ksBrakeFactor:       Result := '0.67'; // Same fixed value as the original BLOK display.
      ksTrafficLightsSeq:  Result := GetTrafficLightsSequence;
      ksLimitSpeedValue:   Result := IntToStr(GetLimitSpeedValue);
      ksSpeedValue2:       Result := Format('%.2f', [GetSpeedValue2]);
      ksCurrentStation:    Result := GetCurrentStation;
      ksChannel:           Result := GetChannel;
      ksTrackWithDir:      Result := GetTrackWithDirection;
      ksTargetType:        Result := GetTargetType;
    else
      Result := '';
    end;
  except
    Result := '';
  end;
end;
 
// The existing per-locomotive Name field stores a label or a display template.
// Keep previous source ordinals and legacy name-only metadata unchanged.
function GizmoNextStop(ShowDistance:Boolean):string;
var Name:string; M:Integer;
begin
 Result:='--';
 if not NextStationByPicket(Name,M) then Exit;
 if ShowDistance then Result:='~'+IntToStr(M)+'м' else if Length(Name)>9 then Result:=Copy(Name,1,8)+'.' else Result:=Name
end;

function WidgetValue(const W: TCustomText3D): string;
  procedure Expand(const Tag: string; Kind: TKlubSource);
  begin
    if Pos(Tag,Result)>0 then
      Result:=StringReplace(Result,Tag,GetKlubSourceValue(Kind),[rfReplaceAll]);
  end;
begin
  if W.Source<>ksUserText then begin Result:=GetKlubSourceValue(W.Source);Exit end;
  Result:=W.Name;
  Expand('{DATE}',ksCurrentDate);
  Expand('{TRACK}',ksTrackNumber);
  if Pos('{HHMM}',Result)>0 then Result:=StringReplace(Result,'{HHMM}',Copy(GetCurrentTime,1,5),[rfReplaceAll]);
  if Pos('{TARGET}',Result)>0 then Result:=StringReplace(Result,'{TARGET}',IntToStr(GetTargetSpeedValue),[rfReplaceAll]);
  if Pos('{STOP}',Result)>0 then Result:=StringReplace(Result,'{STOP}',GizmoNextStop(False),[rfReplaceAll]);
  if Pos('{TOSTOP}',Result)>0 then Result:=StringReplace(Result,'{TOSTOP}',GizmoNextStop(True),[rfReplaceAll]);
  Expand('{UR}',ksPressureUR);
  Expand('{TM}',ksPressureTM);
  Expand('{TC}',ksPressureTC);
  Expand('{V}',ksSpeed);
  Expand('{LIMIT}',ksLimitSpeed);
  Expand('{TIME}',ksCurrentTime);
  Expand('{DIST}',ksDistance);
end;


// Сброс range/значений редакторных слайдеров.
procedure InitCustomTextSliders;
  procedure InitS(var S: TSlider; Min, Max, Val: Single);
  begin
    S.Value := Val;
    S.MinValue := Min;
    S.MaxValue := Max;
    S.HoverProgress := 0.0;
    S.IsDragging := False;
  end;
begin
  InitS(CustomXSlider,    -1.0,   1.0,  0.0);
  InitS(CustomYSlider,    -1.0,   1.0,  0.0);
  InitS(CustomZSlider,    -0.5,   1.0,  0.2);
  InitS(CustomRXSlider, -180.0, 180.0, -90.0); // дефолт как в DrawTextSimple
  InitS(CustomRYSlider, -180.0, 180.0,  0.0);
  InitS(CustomRZSlider, -180.0, 180.0,  0.0);
  InitS(CustomScaleSlider, 0.001, 0.05, CUSTOM_TEXT_DEFAULT_SCALE);
end;

procedure SyncSlidersFromSelected;
begin
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  with CustomTexts[CustomTextSelectedIdx] do
  begin
    CustomXSlider.Value     := X;
    CustomYSlider.Value     := Y;
    CustomZSlider.Value     := Z;
    CustomRXSlider.Value    := RX;
    CustomRYSlider.Value    := RY;
    CustomRZSlider.Value    := RZ;
    CustomScaleSlider.Value := Scale;
  end;
end;

// =====================================================================
//  GIZMO TARGET: единая точка чтения/записи трансформа выбранного объекта
// =====================================================================
// Идея: гизмо и UI обращаются к выбранному объекту только через эти helper'ы.
// Они автоматически "переключают" целевой массив (CustomTexts vs CustomImages)
// в зависимости от GizmoTargetKind. Это даёт нам один гизмо для двух типов
// объектов без копирования всей gizmo-логики.

function GT_Valid: Boolean;
begin
  case GizmoTargetKind of
    gtkText:  Result := (CustomTextSelectedIdx  >= 0) and (CustomTextSelectedIdx  < Length(CustomTexts));
    gtkImage: Result := (CustomImageSelectedIdx >= 0) and (CustomImageSelectedIdx < Length(CustomImages));
    gtkGroup: Result := (CustomGroupSelectedIdx >= 0) and (CustomGroupSelectedIdx < Length(CustomTextGroups));
  else
    Result := False;
  end;
end;

function GT_X: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].X;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].X;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].X;
  end;
end;

procedure GT_SetX(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].X := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].X := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].X := V;
  end;
end;

function GT_Y: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].Y;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].Y;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].Y;
  end;
end;

procedure GT_SetY(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].Y := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].Y := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].Y := V;
  end;
end;

function GT_Z: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].Z;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].Z;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].Z;
  end;
end;

procedure GT_SetZ(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].Z := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].Z := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].Z := V;
  end;
end;

function GT_RX: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].RX;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].RX;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].RX;
  end;
end;

procedure GT_SetRX(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].RX := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].RX := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].RX := V;
  end;
end;

function GT_RY: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].RY;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].RY;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].RY;
  end;
end;

procedure GT_SetRY(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].RY := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].RY := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].RY := V;
  end;
end;

function GT_RZ: Single;
begin
  Result := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  Result := CustomTexts[CustomTextSelectedIdx].RZ;
    gtkImage: Result := CustomImages[CustomImageSelectedIdx].RZ;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].RZ;
  end;
end;

procedure GT_SetRZ(V: Single);
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:  CustomTexts[CustomTextSelectedIdx].RZ := V;
    gtkImage: CustomImages[CustomImageSelectedIdx].RZ := V;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].RZ := V;
  end;
end;

// "Псевдо-Scale" — единый коэффициент масштаба, видимый гизмо. Для текста
// это T.Scale напрямую. Для картинки — sqrt(W*H), что даёт «равномерный»
// размер; SetScale тогда пропорционально мутирует W и H, сохраняя aspect.
function GT_Scale: Single;
begin
  Result := 1.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText: Result := CustomTexts[CustomTextSelectedIdx].Scale;
    gtkImage:
    begin
      Result := Sqrt(CustomImages[CustomImageSelectedIdx].Width *
                     CustomImages[CustomImageSelectedIdx].Height);
      if Result < 0.0001 then Result := 0.0001;
    end;
    gtkGroup: Result := CustomTextGroups[CustomGroupSelectedIdx].Scale;
  end;
end;

procedure GT_SetScale(V: Single);
var
  Old, K: Single;
begin
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText: CustomTexts[CustomTextSelectedIdx].Scale := V;
    gtkImage:
    begin
      Old := GT_Scale;
      if Old < 0.0001 then Old := 0.0001;
      K := V / Old;
      CustomImages[CustomImageSelectedIdx].Width  := CustomImages[CustomImageSelectedIdx].Width  * K;
      CustomImages[CustomImageSelectedIdx].Height := CustomImages[CustomImageSelectedIdx].Height * K;
    end;
    gtkGroup: CustomTextGroups[CustomGroupSelectedIdx].Scale := V;
  end;
end;

// Center-offset для гизмо. Origin = (X+HalfW, Y+HalfH) в локальной системе
// после поворотов. Для текстов — половина ширины строки и высоты глифа,
// для картинок — половина Width/Height.
procedure GT_GetCenterOffset(out HalfW, HalfH: Single);
var
  S: string;
  L: Integer;
begin
  HalfW := 0.0;
  HalfH := 0.0;
  if not GT_Valid then Exit;
  case GizmoTargetKind of
    gtkText:
    begin
      S := WidgetValue(CustomTexts[CustomTextSelectedIdx]);
      L := Length(S); if L < 1 then L := 1;
      // Глиф ? 0.55 em wide, 0.7 em tall (em = font baseline-to-baseline).
      HalfW := L * 0.55 * 0.5 * CustomTexts[CustomTextSelectedIdx].Scale;
      HalfH := 0.35 * CustomTexts[CustomTextSelectedIdx].Scale;
    end;
    gtkImage:
    begin
      // У картинки origin DrawPlane уже в центре — наши X/Y/Z это и есть центр.
      // Поэтому смещение нулевое.
      HalfW := 0.0;
      HalfH := 0.0;
    end;
    gtkGroup:
    begin
      // У группы origin — это её позиция, центр-офсет нулевой.
      HalfW := 0.0;
      HalfH := 0.0;
    end;
  end;
end;

procedure GT_SelectText(Idx: Integer);
begin
  CustomTextSelectedIdx := Idx;
  CustomImageSelectedIdx := -1;
  CustomGroupSelectedIdx := -1;
  if (Idx >= 0) and (Idx < Length(CustomTexts)) then
    GizmoTargetKind := gtkText
  else
    GizmoTargetKind := gtkNone;
end;

procedure GT_SelectImage(Idx: Integer);
begin
  CustomImageSelectedIdx := Idx;
  CustomTextSelectedIdx := -1;
  CustomGroupSelectedIdx := -1;
  if (Idx >= 0) and (Idx < Length(CustomImages)) then
    GizmoTargetKind := gtkImage
  else
    GizmoTargetKind := gtkNone;
end;

procedure GT_SelectGroup(Idx: Integer);
begin
  CustomGroupSelectedIdx := Idx;
  CustomTextSelectedIdx := -1;
  CustomImageSelectedIdx := -1;
  if (Idx >= 0) and (Idx < Length(CustomTextGroups)) then
    GizmoTargetKind := gtkGroup
  else
    GizmoTargetKind := gtkNone;
end;

procedure GT_DeselectAll;
begin
  CustomTextSelectedIdx := -1;
  CustomImageSelectedIdx := -1;
  CustomGroupSelectedIdx := -1;
  GizmoTargetKind := gtkNone;
end;

procedure WriteSlidersToSelected;
begin
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  with CustomTexts[CustomTextSelectedIdx] do
  begin
    X     := CustomXSlider.Value;
    Y     := CustomYSlider.Value;
    Z     := CustomZSlider.Value;
    RX    := CustomRXSlider.Value;
    RY    := CustomRYSlider.Value;
    RZ    := CustomRZSlider.Value;
    Scale := CustomScaleSlider.Value;
  end;
end;

// True если хоть один слайдер из редакторных сейчас перетаскивается.
function AnyCustomSliderDragging: Boolean;
begin
  Result := CustomXSlider.IsDragging or CustomYSlider.IsDragging or CustomZSlider.IsDragging or
            CustomRXSlider.IsDragging or CustomRYSlider.IsDragging or CustomRZSlider.IsDragging or
            CustomScaleSlider.IsDragging;
end;

// True если хоть один обычный слайдер меню сейчас перетаскивается.
function AnyMenuSliderDragging: Boolean;
begin
  Result := Settings.BrightnessSlider.IsDragging or
            Settings.BasespeedSlider.IsDragging or
            Settings.FastspeedSlider.IsDragging or
            Settings.TurnspeedSlider.IsDragging or
            Settings.StepForwardSlider.IsDragging or
            Settings.MaxVisibleDistanceSlider.IsDragging or
            Settings.ViewAngleSlider.IsDragging or
            Settings.CameraSensitivitySlider.IsDragging;
end;

// =====================================================================
//  Per-loco конфиги кастомных текстов
//  Путь: data\<loc_name>\<loc_number>\raildriver\custom_texts.cfg
// =====================================================================
// Каждое сочетание (тип локомотива ? LocNum) получает свой файл с массивом
// CustomTexts. При смене локо/состава — прозрачно перезагружаем (раз в кадр
// в DrawCheatMenu). При изменении CustomTexts (Add/Delete/гизмо/+/-) пишем
// туда же — SaveConfig после сохранения zdbooster.cfg ещё пишет per-loco файл.
// Глобальный zdbooster.cfg остаётся для обратной совместимости (он содержит
// настройки бустера + тексты как fallback при первом запуске на этой кабине).

var
  // Кэш — чтобы детектить смену локомотива и перезагрузиться один раз.
  LastLocoIdent: string = '';
  // Throttling: GetLocNum читает settings.ini И пишет лог каждый раз — нельзя
  // дёргать каждый кадр. Проверяем смену локо раз в LOCO_CHECK_INTERVAL мс.
  LastLocoCheckTime: Cardinal = 0;
const
  LOCO_CHECK_INTERVAL = 2000; // 2 секунды между проверками смены локо

function ResolveLocoFolder(const Num: string): string;
var
  LocType: Integer;
begin
  try
    LocType := GetLocomotiveTypeFromMemory;
    Result := GetLocomotiveFolder(LocType);
  except
    Result := '';
  end;
  if Result = '' then Result := 'unknown';
end;

function ResolveLocoNumber: string;
begin
  try
    Result := GetLocNum;
  except
    Result := '';
  end;
  if Result = '' then Result := '000';
end;

function GetCurrentLocoIdent: string;
var
  Folder, Num: string;
begin
  try
    Num := ResolveLocoNumber;
    Folder := ResolveLocoFolder(Num);
    Result := Folder + '|' + Num;
  except
    // Если что-то пошло не так — возвращаем пусто, тогда reload не сработает.
    Result := '';
  end;
end;

function GetCustomTextsConfigPath: string;
var
  Folder, Num: string;
begin
  // Формат пути: data\<loc_name>\<loc_number>\raildriver\custom_texts.cfg
  //   <loc_number> — номер из settings.ini (LocNum), нормализован до непустой строки.
  //   custom_texts.cfg — фиксированное имя файла внутри per-loco/per-num папки.
  try
    Num := ResolveLocoNumber;
    Folder := ResolveLocoFolder(Num);
    Result := 'data\' + Folder + '\' + Num + '\raildriver\custom_texts.cfg';
  except
    Result := '';
  end;
end;

// Аналогичный путь для 3D-картинок (CustomImages3D). Хранятся в той же
// per-loco директории, рядом с custom_texts.cfg, но в отдельном файле
// custom_images.cfg — чтобы не смешивать форматы и не путать парсеры.
function GetCustomImagesConfigPath: string;
var
  Folder, Num: string;
begin
  try
    Num := ResolveLocoNumber;
    Folder := ResolveLocoFolder(Num);
    Result := 'data\' + Folder + '\' + Num + '\raildriver\custom_images.cfg';
  except
    Result := '';
  end;
end;

// Создаёт директорию (со всеми родителями).
function EnsureDirExists(const Path: string): Boolean;
var
  Dir: string;
begin
  Result := False;
  Dir := ExtractFilePath(Path);
  if Dir = '' then begin Result := True; Exit; end;
  if DirectoryExists(Dir) then begin Result := True; Exit; end;
  Result := ForceDirectories(Dir);
end;

// Сохраняем CustomTexts в per-loco файл. Формат тот же, что в SaveConfig
// для совместимости логики парсинга.
procedure SaveCustomTextsForCurrentLoco;
var
  Path: string;
  F: TextFile;
  i: Integer;
begin
  Path := GetCustomTextsConfigPath;
  if Path = '' then Exit;
  if not EnsureDirExists(Path) then Exit;
  try
    AssignFile(F, Path);
    Rewrite(F);
    try
      WriteLn(F, '# ZDSimulator Booster — Custom texts for this loco/LocNum.');
      WriteLn(F, '# Auto-generated. Edit via in-game F12 > Меню разработчика.');
      WriteLn(F, 'custom_text_count: ' + IntToStr(Length(CustomTexts)));
      for i := 0 to Length(CustomTexts) - 1 do
      begin
        WriteLn(F, 'ct' + IntToStr(i) + '_name: '   + CustomTexts[i].Name);
        WriteLn(F, 'ct' + IntToStr(i) + '_source: ' + IntToStr(Integer(CustomTexts[i].Source)));
        WriteLn(F, 'ct' + IntToStr(i) + '_x: '      + FormatValue(CustomTexts[i].X));
        WriteLn(F, 'ct' + IntToStr(i) + '_y: '      + FormatValue(CustomTexts[i].Y));
        WriteLn(F, 'ct' + IntToStr(i) + '_z: '      + FormatValue(CustomTexts[i].Z));
        WriteLn(F, 'ct' + IntToStr(i) + '_rx: '     + FormatValue(CustomTexts[i].RX));
        WriteLn(F, 'ct' + IntToStr(i) + '_ry: '     + FormatValue(CustomTexts[i].RY));
        WriteLn(F, 'ct' + IntToStr(i) + '_rz: '     + FormatValue(CustomTexts[i].RZ));
        WriteLn(F, 'ct' + IntToStr(i) + '_scale: '  + FormatValue(CustomTexts[i].Scale));
        WriteLn(F, 'ct' + IntToStr(i) + '_color: '  + IntToStr(Integer(CustomTexts[i].Color)));
        if CustomTexts[i].Visible then
          WriteLn(F, 'ct' + IntToStr(i) + '_visible: 1')
        else
          WriteLn(F, 'ct' + IntToStr(i) + '_visible: 0');
        WriteLn(F, 'ct' + IntToStr(i) + '_groupidx: ' + IntToStr(CustomTexts[i].GroupIdx));
      end;
      // Группы
      WriteLn(F, 'custom_group_count: ' + IntToStr(Length(CustomTextGroups)));
      for i := 0 to Length(CustomTextGroups) - 1 do
      begin
        WriteLn(F, 'grp' + IntToStr(i) + '_name: '     + CustomTextGroups[i].Name);
        WriteLn(F, 'grp' + IntToStr(i) + '_x: '        + FormatValue(CustomTextGroups[i].X));
        WriteLn(F, 'grp' + IntToStr(i) + '_y: '        + FormatValue(CustomTextGroups[i].Y));
        WriteLn(F, 'grp' + IntToStr(i) + '_z: '        + FormatValue(CustomTextGroups[i].Z));
        WriteLn(F, 'grp' + IntToStr(i) + '_rx: '       + FormatValue(CustomTextGroups[i].RX));
        WriteLn(F, 'grp' + IntToStr(i) + '_ry: '       + FormatValue(CustomTextGroups[i].RY));
        WriteLn(F, 'grp' + IntToStr(i) + '_rz: '       + FormatValue(CustomTextGroups[i].RZ));
        WriteLn(F, 'grp' + IntToStr(i) + '_scale: '    + FormatValue(CustomTextGroups[i].Scale));
        if CustomTextGroups[i].Expanded then
          WriteLn(F, 'grp' + IntToStr(i) + '_expanded: 1')
        else
          WriteLn(F, 'grp' + IntToStr(i) + '_expanded: 0');
      end;
    finally
      CloseFile(F);
    end;
  except
    // Не валим программу из-за проблем с записью.
  end;
end;

// Загружаем CustomTexts из per-loco файла. Если файла нет — оставляем как есть
// (т.е. содержимое последнего LoadConfig'а / то что было в предыдущей кабине).
// Возвращает True если файл был и загрузка прошла.
function LoadCustomTextsForCurrentLoco: Boolean;
var
  Path, Line, Key, Value: string;
  F: TextFile;
  ColonPos, CTCount, CTIdx, SrcVal, USCorePos: Integer;
  CTPrefix: string;
  GrpIdx, GrpCount: Integer;
  GrpPrefix: string;
begin
  Result := False;
  Path := GetCustomTextsConfigPath;
  if Path = '' then Exit;
  if not FileExists(Path) then Exit;
  try
    AssignFile(F, Path);
    Reset(F);
    try
      // Очищаем текущие тексты и группы перед загрузкой нового набора.
      SetLength(CustomTexts, 0);
      SetLength(CustomTextGroups, 0);
      CustomTextSelectedIdx := -1;
      while not Eof(F) do
      begin
        ReadLn(F, Line);
        Line := Trim(Line);
        if (Line = '') or (Line[1] = '#') or (Line[1] = ';') then Continue;
        ColonPos := Pos(':', Line);
        if ColonPos < 1 then Continue;
        Key := LowerCase(Trim(Copy(Line, 1, ColonPos - 1)));
        Value := Trim(Copy(Line, ColonPos + 1, Length(Line)));

        if Key = 'custom_text_count' then
        begin
          CTCount := StrToIntDef(Value, 0);
          if CTCount < 0 then CTCount := 0;
          if CTCount > 256 then CTCount := 256;
          SetLength(CustomTexts, CTCount);
          for CTIdx := 0 to CTCount - 1 do
          begin
            CustomTexts[CTIdx].Name    := '';
            CustomTexts[CTIdx].Source  := ksSpeed;
            CustomTexts[CTIdx].X       := 0.0;
            CustomTexts[CTIdx].Y       := 0.0;
            CustomTexts[CTIdx].Z       := 0.2;
            CustomTexts[CTIdx].RX      := -90.0;
            CustomTexts[CTIdx].RY      := 0.0;
            CustomTexts[CTIdx].RZ      := 0.0;
            CustomTexts[CTIdx].Scale   := CUSTOM_TEXT_DEFAULT_SCALE;
            CustomTexts[CTIdx].Visible := True;
            CustomTexts[CTIdx].Color   := $FFFFFF;
            CustomTexts[CTIdx].GroupIdx := -1;
          end;
        end
        else if Key = 'custom_group_count' then
        begin
          GrpCount := StrToIntDef(Value, 0);
          if GrpCount < 0 then GrpCount := 0;
          if GrpCount > 64 then GrpCount := 64;
          SetLength(CustomTextGroups, GrpCount);
          for GrpIdx := 0 to GrpCount - 1 do
          begin
            CustomTextGroups[GrpIdx].Name := 'Group ' + IntToStr(GrpIdx);
            CustomTextGroups[GrpIdx].X := 0.0;
            CustomTextGroups[GrpIdx].Y := 0.0;
            CustomTextGroups[GrpIdx].Z := 0.0;
            CustomTextGroups[GrpIdx].RX := 0.0;
            CustomTextGroups[GrpIdx].RY := 0.0;
            CustomTextGroups[GrpIdx].RZ := 0.0;
            CustomTextGroups[GrpIdx].Scale := 1.0;
            CustomTextGroups[GrpIdx].Expanded := True;
            CustomTextGroups[GrpIdx].AnimProgress := 1.0;
          end;
        end
        else if (Length(Key) > 2) and (Copy(Key, 1, 2) = 'ct') then
        begin
          USCorePos := Pos('_', Key);
          if USCorePos < 4 then Continue;
          CTIdx := StrToIntDef(Copy(Key, 3, USCorePos - 3), -1);
          if (CTIdx < 0) or (CTIdx >= Length(CustomTexts)) then Continue;
          CTPrefix := Copy(Key, USCorePos + 1, Length(Key));
          if CTPrefix = 'source' then
          begin
            SrcVal := StrToIntDef(Value, 0);
            if (SrcVal >= 0) and (SrcVal < KLUB_SOURCE_COUNT) then
              CustomTexts[CTIdx].Source := TKlubSource(SrcVal);
          end
          else if CTPrefix = 'name'    then CustomTexts[CTIdx].Name    := Value
          else if CTPrefix = 'color'   then CustomTexts[CTIdx].Color   := Cardinal(StrToIntDef(Value, $FFFFFF))
          else if CTPrefix = 'x'       then CustomTexts[CTIdx].X       := ParseFloat(Value, 0.0)
          else if CTPrefix = 'y'       then CustomTexts[CTIdx].Y       := ParseFloat(Value, 0.0)
          else if CTPrefix = 'z'       then CustomTexts[CTIdx].Z       := ParseFloat(Value, 0.2)
          else if CTPrefix = 'rx'      then CustomTexts[CTIdx].RX      := ParseFloat(Value, -90.0)
          else if CTPrefix = 'ry'      then CustomTexts[CTIdx].RY      := ParseFloat(Value, 0.0)
          else if CTPrefix = 'rz'      then CustomTexts[CTIdx].RZ      := ParseFloat(Value, 0.0)
          else if CTPrefix = 'scale'   then CustomTexts[CTIdx].Scale   := ParseFloat(Value, CUSTOM_TEXT_DEFAULT_SCALE)
          else if CTPrefix = 'visible' then CustomTexts[CTIdx].Visible := (Value = '1')
          else if CTPrefix = 'groupidx' then CustomTexts[CTIdx].GroupIdx := StrToIntDef(Value, -1);
        end
        // Группы — ключи вида grpN_xxx
        else if (Length(Key) > 3) and (Copy(Key, 1, 3) = 'grp') then
        begin
          USCorePos := Pos('_', Key);
          if USCorePos < 5 then Continue;
          GrpIdx := StrToIntDef(Copy(Key, 4, USCorePos - 4), -1);
          if (GrpIdx < 0) or (GrpIdx >= Length(CustomTextGroups)) then Continue;
          GrpPrefix := Copy(Key, USCorePos + 1, Length(Key));
          if GrpPrefix = 'name'       then CustomTextGroups[GrpIdx].Name   := Value
          else if GrpPrefix = 'x'     then CustomTextGroups[GrpIdx].X      := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'y'     then CustomTextGroups[GrpIdx].Y      := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'z'     then CustomTextGroups[GrpIdx].Z      := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'rx'    then CustomTextGroups[GrpIdx].RX     := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'ry'    then CustomTextGroups[GrpIdx].RY     := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'rz'    then CustomTextGroups[GrpIdx].RZ     := ParseFloat(Value, 0.0)
          else if GrpPrefix = 'scale' then CustomTextGroups[GrpIdx].Scale  := ParseFloat(Value, 1.0)
          else if GrpPrefix = 'expanded' then CustomTextGroups[GrpIdx].Expanded := (Value = '1');
        end;
      end;
      // Валидируем GroupIdx — если указывает за границы массива групп, сбрасываем
      for CTIdx := 0 to Length(CustomTexts) - 1 do
        if (CustomTexts[CTIdx].GroupIdx >= Length(CustomTextGroups)) then
          CustomTexts[CTIdx].GroupIdx := -1;
      Result := True;
    finally
      CloseFile(F);
    end;
  except
    // Игнорим — оставим текущие тексты.
  end;
  if (CustomTextSelectedIdx >= Length(CustomTexts)) then
    CustomTextSelectedIdx := -1;
  CustomGroupSelectedIdx := -1;
end;

// Per-frame: проверяем, не сменился ли локомотив. Если да — загружаем
// его конфиг с диска. Зовётся из DrawCheatMenu.
// Throttle: GetLocNum дорогой (читает settings.ini + пишет лог) — поэтому
// реально проверяем смену не чаще раза в LOCO_CHECK_INTERVAL мс.
procedure CheckLocoChangeAndReloadTexts;
var
  Cur: string;
  Now_: Cardinal;
begin
  Now_ := GetTickCount;
  if (LastLocoCheckTime <> 0) and (Now_ - LastLocoCheckTime < LOCO_CHECK_INTERVAL) then
    Exit;
  LastLocoCheckTime := Now_;
  Cur := GetCurrentLocoIdent;
  if Cur = '' then Exit; // не смогли определить — пропускаем
  if Cur = LastLocoIdent then Exit;
  if LastLocoIdent<>'' then begin
    SetLength(CustomTexts,0);
    SetLength(CustomTextGroups,0);
    PendingText:=-1;
  end;
  LastLocoIdent := Cur;
  // Сначала сбрасываем выбор — индексы старых объектов невалидны для нового
  // загруженного списка, и GizmoTargetKind должен начинаться с gtkNone.
  GT_DeselectAll;
  LoadCustomTextsForCurrentLoco;
  // Параллельно подгружаем 3D-картинки для этой кабины. Если файла нет —
  // CustomImages3D просто очистит свой список (старые картинки не должны
  // «висеть» в новой кабине — у них координаты в другой системе).
  try
    if not LoadCustomImagesFromFile(GetCustomImagesConfigPath) then
      ClearAllCustomImages;
  except
    // Не валим CheckLoco — даже если IO упало, движок должен жить.
  end;
end;

procedure AddCustomText;
var
  N: Integer;
  T: TCustomText3D;
begin
  N := Length(CustomTexts);
  T.Name := '';
  T.Source := ksSpeed;
  T.X := 0.0;
  T.Y := 0.0;
  T.Z := 0.2;
  T.RX := -90.0; // как в DrawTextSimple — текст лежит на «полу» кабины
  T.RY := 0.0;
  T.RZ := 0.0;
  T.Scale := CUSTOM_TEXT_DEFAULT_SCALE;
  T.Visible := True;
  T.Color := $FFFFFF; // белый по умолчанию
  T.GroupIdx := -1;   // корневой уровень
  SetLength(CustomTexts, N + 1);
  CustomTexts[N] := T;
  GT_SelectText(N);
  GizmoMode:=gmTranslate;
  GizmoCacheValid:=False;
  PendingText:=N;
  SyncSlidersFromSelected;
end;

procedure DeleteSelectedCustomText;
var
  i: Integer;
begin
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  for i := CustomTextSelectedIdx to Length(CustomTexts) - 2 do
    CustomTexts[i] := CustomTexts[i + 1];
  SetLength(CustomTexts, Length(CustomTexts) - 1);
  if Length(CustomTexts) = 0 then
    CustomTextSelectedIdx := -1
  else if CustomTextSelectedIdx >= Length(CustomTexts) then
    CustomTextSelectedIdx := Length(CustomTexts) - 1;
  if CustomTextSelectedIdx >= 0 then
    SyncSlidersFromSelected;
end;

procedure CycleSelectedSource(Delta: Integer);
var
  V: Integer;
begin
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  V := Integer(CustomTexts[CustomTextSelectedIdx].Source) + Delta;
  // wrap-around
  while V < 0 do Inc(V, KLUB_SOURCE_COUNT);
  V := V mod KLUB_SOURCE_COUNT;
  CustomTexts[CustomTextSelectedIdx].Source := TKlubSource(V);
end;

// Write3D живёт в DGLEngine.dll (см. DGLEngine.dpr exports). DrawFunc3D держит
// собственную приватную обёртку DrawText3D, поэтому подключаем Write3D напрямую.
procedure Write3DExt(FontID: Integer; Text: PChar); stdcall; external 'DGLEngine.dll' name 'Write3D';

// Рендер всех видимых пользовательских текстов в локальной системе координат
// кабины РА-3. Вызывается из RA3.DrawRA3 каждый кадр.
// All positions use the current cab modelview, independent of the instrument or data source.
function OnViewPlane(px,py:Integer;depth:Double;out v:TVertex):Boolean;
var x,y,z:GLdouble;
begin
 Result:=gluUnProject(px,DragViewport[3]-1-py,depth,DragModel,DragProjection,DragViewport,@x,@y,@z)<>0;
 if Result then begin v.X:=x;v.Y:=y;v.Z:=z end
end;
procedure ReadViewBasis;
begin
 glGetDoublev(GL_MODELVIEW_MATRIX,@DragModel);
 glGetDoublev(GL_PROJECTION_MATRIX,@DragProjection);
 glGetIntegerv(GL_VIEWPORT,@DragViewport)
end;
procedure SpawnTextInView;
var eye,ray:TVertex;len,h:Double;idx:Integer;
begin
 idx:=PendingText; PendingText:=-1;
 if (idx<0) or (idx>High(CustomTexts)) or (idx<>CustomTextSelectedIdx) then Exit;
 ReadViewBasis;
 if not OnViewPlane(DragViewport[2] div 2,DragViewport[3] div 2,0,eye) then Exit;
 if not OnViewPlane(DragViewport[2] div 2,DragViewport[3] div 2,0.8,ray) then Exit;
 ray.X:=ray.X-eye.X;ray.Y:=ray.Y-eye.Y;ray.Z:=ray.Z-eye.Z;
 h:=Hypot(ray.X,ray.Y); len:=Hypot(h,ray.Z);
 if len<1E-7 then Exit;
 with CustomTexts[idx] do begin
   X:=eye.X+0.26*ray.X/len;Y:=eye.Y+0.26*ray.Y/len;Z:=eye.Z+0.26*ray.Z/len;
   RX:=-90-ArcTan2(ray.Z,h)*180/Pi;
   RZ:=0;RY:=0
 end;
 SyncSlidersFromSelected;SaveConfig
end;

function HasRA3BlockText(AField: TKlubSource): Boolean;
var i: Integer;
begin
  Result := False;
  // Only free labels on the left readout area of the RA3 display replace its text.
  for i := 0 to High(CustomTexts) do
    with CustomTexts[i] do
      if Visible and (Scale > 0) and (Source = AField) and (GroupIdx < 0)
         and (X >= 0.409) and (X <= 0.461)
         and (Z >= 2.718) and (Z <= 2.766)
         and (Abs(Y - 10.7768 - (Z - 2.7418)*0.7) < 0.012) then
      begin Result := True; Exit end;
end;
procedure DrawCustomTextsRA3;
var
  i, g: Integer;
  S: string;
  Buf: PChar;
  Grp: TCustomTextGroup;
begin
  if PendingText>=0 then SpawnTextInView;
  if Length(CustomTexts) = 0 then Exit;
  for i := 0 to Length(CustomTexts) - 1 do
  begin
    if not CustomTexts[i].Visible then Continue;
    // Legacy, unplaced Add Text template. Keep it editable in Gizmo.
    with CustomTexts[i] do
      if (CustomTextSelectedIdx<>i) and (GroupIdx=-1) and (Name='') and
         (Source=ksSpeed) and (Color=$FFFFFF) and
         (Abs(X)<1E-6) and (Abs(Y)<1E-6) and (Abs(Z-0.2)<1E-6) and
         (Abs(RX+90)<1E-6) and (Abs(RY)<1E-6) and (Abs(RZ)<1E-6) and
         (Abs(Scale-CUSTOM_TEXT_DEFAULT_SCALE)<1E-6) then Continue;
    S := WidgetValue(CustomTexts[i]);
    if S = '' then Continue;
    g := CustomTexts[i].GroupIdx;
    if (g >= 0) and (g < Length(CustomTextGroups)) then
    begin
      // Рендерим с родительским transform группы:
      // BeginObj > group transform > BeginObj > local transform > end > end
      Grp := CustomTextGroups[g];
      BeginObj3D;
      glDisable(GL_LIGHTING);
      Position3D(Grp.X, Grp.Y, Grp.Z);
      RotateX(Grp.RX);
      RotateY(Grp.RY);
      RotateZ(Grp.RZ);
      Scale3D(Grp.Scale);
      // Вложенный объект — локальный transform элемента
      BeginObj3D;
      Position3D(CustomTexts[i].X, CustomTexts[i].Y, CustomTexts[i].Z);
      RotateX(CustomTexts[i].RX);
      RotateY(CustomTexts[i].RY);
      RotateZ(CustomTexts[i].RZ);
      Scale3D(CustomTexts[i].Scale);
      Color3D(Integer(CustomTexts[i].Color), 255, False, 0.0);
      SetTexture(0);
      Buf := PChar(S);
      Write3DExt(0, Buf);
      EndObj3D;
      glEnable(GL_LIGHTING);
      EndObj3D;
    end
    else
    begin
      // Корневой элемент (без группы) — как раньше
      BeginObj3D;
      glDisable(GL_LIGHTING);
      Position3D(CustomTexts[i].X, CustomTexts[i].Y, CustomTexts[i].Z);
      RotateX(CustomTexts[i].RX);
      RotateY(CustomTexts[i].RY);
      RotateZ(CustomTexts[i].RZ);
      Scale3D(CustomTexts[i].Scale);
      Color3D(Integer(CustomTexts[i].Color), 255, False, 0.0);
      SetTexture(0);
      Buf := PChar(S);
      Write3DExt(0, Buf);
      glEnable(GL_LIGHTING);
      EndObj3D;
    end;
  end;
end;

// =====================================================================
//  Per-frame дедуплекс — флаг сбрасывается в DrawCheatMenu (раз в кадр).
// =====================================================================
var
  CustomTextsRenderedThisFrame: Boolean = False;

procedure RenderCustomTextsAndGizmoForFrame; stdcall;
begin
  if CustomTextsRenderedThisFrame then Exit;
  CustomTextsRenderedThisFrame := True;
  // Защита от любых проблем с матрицей/состоянием GL — не валим DLL.
  try
    // 3D-картинки рисуем ДО текстов и гизмо: они визуально «фон» в кабине,
    // а текст и гизмо должны оверлеиться поверх. CustomImages3D сам сохраняет
    // и восстанавливает GL-state (BLEND/ALPHA_TEST/LIGHTING).
    CustomImages3D.DrawCustomImages3D;
    DrawCustomTextsRA3;
    UpdateGizmoFrameRA3;
    DrawGizmoRA3;
  except
    // Игнорируем — рендер кабины должен продолжаться.
  end;
end;

// ===========================================================================
//  3D-ГИЗМО (Translate / Rotate / Scale)
// ===========================================================================

// Цвет хэндла гизмо: ярко-синий при активном drag'е (мышь зажата на оси),
// осветлённый при hover, стандартный по оси иначе.
// Серия свапов курсор-feedback'а: жёлтый-синий, потом зел-син, потом снова син-зел.
// Чистый итог = только первый свап: drag = синий, X = красный, Y = зелёный, Z = синий.
// Статические цвета осей не трогаем.
// COLORREF: low byte = R, mid = G, high = B.
function GizmoAxisColor(AxisIdx: Integer): Integer;
var
  IsActive, IsHover: Boolean;
begin
  IsActive := GizmoDragging and (AxisIdx = GizmoActiveAxis);
  IsHover  := (not GizmoDragging) and (AxisIdx = HoveredGizmoAxis);
  if IsActive then
  begin
    Result := $FF0000; // ярко-синий — активная ось при drag
    Exit;
  end;
  if IsHover then
  begin
    // Осветлённые подсветки — feedback ДО клика.
    case AxisIdx of
      GIZMO_AXIS_X:    Result := $7F7FFF; // светлый красный
      GIZMO_AXIS_Y:    Result := $7FFF7F; // светлый зелёный
      GIZMO_AXIS_Z:    Result := $FFCF7F; // светлый синий
      GIZMO_AXIS_VIEW: Result := $FFFFFF; // белый
    else
      Result := $FFFFFF;
    end;
    Exit;
  end;
  case AxisIdx of
    GIZMO_AXIS_X:    Result := $0000FF; // красный
    GIZMO_AXIS_Y:    Result := $00FF00; // зелёный
    GIZMO_AXIS_Z:    Result := $FF0000; // синий
    GIZMO_AXIS_VIEW: Result := $A0A0A0; // серый — пассивный центр
  else
    Result := $FFFFFF;
  end;
end;

// Чтение модификаторов — Shift = snap, Ctrl = precision (раз в 5 медленнее).
function GizmoShiftHeld: Boolean;
begin
  Result := (GetAsyncKeyState(VK_SHIFT) and $8000) <> 0;
end;

function GizmoCtrlHeld: Boolean;
begin
  Result := (GetAsyncKeyState(VK_CONTROL) and $8000) <> 0;
end;

// Округление к ближайшему кратному Step. Step должен быть > 0.
function GizmoSnap(V, Step: Single): Single;
begin
  if Step <= 0 then Result := V
  else Result := Round(V / Step) * Step;
end;

// Безопасное форматирование Single для overlay: всегда DecimalSeparator='.',
// округление до Decimals цифр, без Format()-специфичного парсинга.
// На русской локали Format('%.3f', [0.5]) даёт '0,5' и в каких-то местах
// дальше парсится через StrToFloat > EConvertError. Здесь мы всё контролируем.
function FormatGizmoFloat(V: Single; Decimals: Integer): string;
var
  OldSep: Char;
  DotPos, IntLen: Integer;
begin
  OldSep := DecimalSeparator;
  try
    DecimalSeparator := '.';
    if Decimals < 0 then Decimals := 0;
    if Decimals > 8 then Decimals := 8;
    Result := FloatToStrF(V, ffFixed, 15, Decimals);
    // Подстраховка — на случай если FloatToStrF всё-таки вписал запятую.
    if Pos(',', Result) > 0 then
      Result := StringReplace(Result, ',', '.', [rfReplaceAll]);
    // Формат **.*** — ограничиваем целую часть до 2 символов (не считая знака).
    // Если число >= 100 или <= -100, усекаем до 99.999/-99.999 визуально.
    DotPos := Pos('.', Result);
    if DotPos = 0 then DotPos := Length(Result) + 1;
    if (V < 0) then IntLen := DotPos - 2 // минус + цифры
    else IntLen := DotPos - 1;
    // Pad: если целая часть 1 цифра, добавляем пробел спереди для выравнивания.
    if (V >= 0) and (IntLen < 2) then
      Result := ' ' + Result;
  finally
    DecimalSeparator := OldSep;
  end;
end;

// "+0.123" / "-0.456" — подписанная версия для углов/смещений.
function FormatGizmoFloatSigned(V: Single; Decimals: Integer): string;
begin
  if V >= 0 then
    Result := '+' + FormatGizmoFloat(V, Decimals)
  else
    Result := FormatGizmoFloat(V, Decimals);
end;

// 2D-оверлей гизмо: значение во время drag + индикатор арки для rotate +
// маленький значок текущего режима. Рисуется в отдельном Begin2D/End2D,
// после того как 3D-часть гизмо уже отрисована. Безопасно вызывать всегда —
// сам решает, что показывать. Полностью обёрнут в try/except, чтобы любой
// сбой форматирования / OpenGL-операции не валил DLL.
procedure DrawGizmoOverlay2D;
var
  S, DegSym: string;
  TX, TY: Integer;
  StartX, StartY, CurX, CurY: Integer;
  Ang0, Ang1, ArcA, ArcB: Single;
  ArcSegments, i: Integer;
  ModeLetter: string;
  ModeColor: Integer;
  PadX, PadY: Integer;
  Begin2DActive: Boolean;
begin
  if not GizmoCacheValid then Exit;
  if not GT_Valid then Exit;
  // Знак градуса берём как одиночный байт CP1251 (B0). Если шрифт не умеет —
  // в любом случае не упадёт.
  DegSym := Chr(176);
  Begin2DActive := False;

  try
    Begin2D;
    Begin2DActive := True;
    if GizmoMode=gmTranslate then begin
      DrawRectangle2D(GizmoOriginScreen.X-11,GizmoOriginScreen.Y-11,22,22,$101010,240,False);
      DrawRectangle2D(GizmoOriginScreen.X-10,GizmoOriginScreen.Y-10,20,20,$FFFFFF,255,False);
      if HoveredGizmoAxis=GIZMO_AXIS_VIEW then
        DrawRectangle2D(GizmoOriginScreen.X-8,GizmoOriginScreen.Y-8,16,16,$51FFFF,255,False)
    end;

    // 1) Лейбл режима у origin'а — постоянная подсказка, что сейчас активно.
    case GizmoMode of
      gmTranslate: begin ModeLetter := 'MOVE';   ModeColor := $00BFFF; end;
      gmRotate:    begin ModeLetter := 'ROTATE'; ModeColor := $00FF80; end;
      gmScale:     begin ModeLetter := 'SCALE';  ModeColor := $FF80FF; end;
    else
      ModeLetter := ''; ModeColor := $FFFFFF;
    end;
    if ModeLetter <> '' then
    begin
      TX := GizmoOriginScreen.X + 18;
      TY := GizmoOriginScreen.Y - 26;
      DrawText2D(0, TX + 1, TY + 1, ModeLetter, $000000, 100, 0.55);
      DrawText2D(0, TX,     TY,     ModeLetter, ModeColor, 200, 0.55);
    end;

    // 2) Индикатор арки и стартовой/текущей радиальных линий — только во время rotate-drag.
    if GizmoDragging and (GizmoMode = gmRotate) and
       (GizmoActiveAxis >= 0) and (GizmoActiveAxis <= 2) then
    begin
      StartX := GizmoOriginScreen.X + Round(Cos(GizmoRotStartAngle) * 57.2);
      StartY := GizmoOriginScreen.Y + Round(Sin(GizmoRotStartAngle) * 57.2);
      Ang0 := GizmoRotStartAngle;
      Ang1 := Ang0 + GizmoRotAccum;
      CurX := GizmoOriginScreen.X + Round(Cos(Ang1) * 57.2);
      CurY := GizmoOriginScreen.Y + Round(Sin(Ang1) * 57.2);

      // Заливка арки — лучи, расходящиеся от origin'а; полупрозрачный синий.
      ArcSegments := 48;
      ArcA := Ang0;
      ArcB := Ang1;
      // Если оборотов больше одного — нормализуем визуально к одному обороту,
      // иначе арка превратится в кашу. Сама величина угла останется честной в тексте.
      if Abs(ArcB - ArcA) > 2 * PI then
      begin
        if ArcB > ArcA then ArcB := ArcA + 2 * PI - 0.001
        else ArcB := ArcA - 2 * PI + 0.001;
      end;
      glDisable(GL_TEXTURE_2D);
      glEnable(GL_BLEND);
      glBlendFunc(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA);
      glColor4ub($00, $00, $FF, 70); // синий (свап вернул из зелёного)
      glBegin(GL_TRIANGLE_FAN);
        glVertex2f(GizmoOriginScreen.X + 0.0, GizmoOriginScreen.Y + 0.0);
        for i := 0 to ArcSegments do
        begin
          Ang0 := ArcA + (ArcB - ArcA) * i / ArcSegments;
          glVertex2f(
            GizmoOriginScreen.X + Cos(Ang0) * 57.2,
            GizmoOriginScreen.Y + Sin(Ang0) * 57.2);
        end;
      glEnd;
      glColor4ub(255, 255, 255, 255);
      glEnable(GL_TEXTURE_2D);

      // Лучи: стартовый — белый, текущий — синий (свап вернул из зелёного).
      DrawLine2D(GizmoOriginScreen.X, GizmoOriginScreen.Y, StartX, StartY, $FFFFFF, 180, 1.5, True);
      DrawLine2D(GizmoOriginScreen.X, GizmoOriginScreen.Y, CurX,   CurY,   $FF0000, 230, 2.0, True);
    end;

    // 3) Численный readout во время drag — рядом с курсором мыши.
    if GizmoDragging then
    begin
      S := '';
      case GizmoMode of
        gmTranslate:
          case GizmoActiveAxis of
            GIZMO_AXIS_X:    S := 'X: '   + FormatGizmoFloat(GT_X, 4);
            GIZMO_AXIS_Y:    S := 'Y: '   + FormatGizmoFloat(GT_Y, 4);
            GIZMO_AXIS_Z:    S := 'Z: '   + FormatGizmoFloat(GT_Z, 4);
            GIZMO_AXIS_VIEW: S := 'XYZ: ' + FormatGizmoFloat(GT_X, 3) + ' / ' +
                                            FormatGizmoFloat(GT_Y, 3) + ' / ' +
                                            FormatGizmoFloat(GT_Z, 3);
          end;
        gmRotate:
          // Свап Y-Z: показываем тот угол, который реально меняется кольцом.
          case GizmoActiveAxis of
            GIZMO_AXIS_X: S := 'RX: ' + FormatGizmoFloatSigned(GT_RX, 1) + DegSym;
            GIZMO_AXIS_Y: S := 'RZ: ' + FormatGizmoFloatSigned(GT_RZ, 1) + DegSym;
            GIZMO_AXIS_Z: S := 'RY: ' + FormatGizmoFloatSigned(GT_RY, 1) + DegSym;
          end;
        gmScale:
          S := 'Scale: ' + FormatGizmoFloat(GT_Scale, 3) + 'x';
      end;
      if GizmoShiftHeld then S := S + '   [snap]';
      if GizmoCtrlHeld  then S := S + '   [precise]';

      if S <> '' then
      begin
        TX := Round(MoveXcoord) + 18;
        TY := Round(MoveYcoord) + 18;
        // Полупрозрачный плашечный фон под текст для читаемости.
        PadX := 6; PadY := 4;
        DrawRectangle2D(TX - PadX, TY - PadY,
          Length(S) * 8 + PadX * 2, 18 + PadY, $000000, 160, True);
        DrawRectangle2D(TX - PadX, TY - PadY,
          Length(S) * 8 + PadX * 2, 18 + PadY, $FFFFFF, 60, False);
        DrawText2D(0, TX + 1, TY + 1, S, $000000, 200, 0.65);
        DrawText2D(0, TX,     TY,     S, $FFFFFF, 255, 0.65);
      end;
    end
    else if HoveredGizmoAxis <> GIZMO_AXIS_NONE then
    begin
      // Лёгкая подсказка при наведении (без drag).
      TX := GizmoOriginScreen.X + 18;
      TY := GizmoOriginScreen.Y + 6;
      DrawText2D(0, TX + 1, TY + 1, 'Shift=snap  Ctrl=precise  Esc=cancel',
        $000000, 90, 0.45);
      DrawText2D(0, TX,     TY,     'Shift=snap  Ctrl=precise  Esc=cancel',
        $C0C0C0, 180, 0.45);
    end;
  except
    // Любой сбой в overlay — глотаем, чтобы не валить рендер кабины.
    // Это чисто косметика, без неё гизмо всё равно работает.
  end;
  if Begin2DActive then End2D;
end;

procedure DrawGizmoRA3;
var
  V: TVertex;
  i: Integer;
  Theta, R, BoxSize: Single;
  RingV: array[0..GIZMO_RING_SAMPLES - 1] of TVertex;
  HalfWWorld, HalfHWorld: Single;
  PosX, PosY, PosZ, RotX, RotY, RotZ: Single;
  g: Integer;
  Grp: TCustomTextGroup;
begin
  // ВАЖНО: гизмо рисуется всегда, когда есть выбранный объект (текст ИЛИ
  // картинка) — даже без F12-меню, чтобы можно было редактировать прямо в кабине.
  if not GT_Valid then
  begin
    GizmoCacheValid := False;
    Exit;
  end;

  // Снэпшот трансформа выбранного объекта (одно чтение через GT_*).
  PosX := GT_X;  PosY := GT_Y;  PosZ := GT_Z;
  RotX := GT_RX; RotY := GT_RY; RotZ := GT_RZ;

  // === ВСЁ В ОДНОМ BeginObj3D: матрица не «гуляет» между объектами. ===
  BeginObj3D;
  glDisable(GL_LIGHTING);
  glDisable(GL_DEPTH_TEST);

  // ---- Origin гизмо = визуальный центр объекта ----
  // GT_GetCenterOffset возвращает half-width / half-height в локальных
  // world-units. Для текста — на основе текущей строки и Scale, для
  // картинки — 0 (DrawPlane уже центрирует quad на (X,Y,Z)).
  GT_GetCenterOffset(HalfWWorld, HalfHWorld);

  // Если выбранный текст принадлежит группе — сначала применяем групповой
  // трансформ, чтобы гизмо оказалось на том же месте, где рендерится элемент.
  // Оси гизмо после undo-rotation будут в group-space: drag X двигает локальный X
  // элемента вдоль оси X группы — визуально совпадает.
  if (GizmoTargetKind = gtkText) and (CustomTextSelectedIdx >= 0) and
     (CustomTextSelectedIdx < Length(CustomTexts)) then
  begin
    g := CustomTexts[CustomTextSelectedIdx].GroupIdx;
    if (g >= 0) and (g < Length(CustomTextGroups)) then
    begin
      Grp := CustomTextGroups[g];
      Position3D(Grp.X, Grp.Y, Grp.Z);
      RotateX(Grp.RX); RotateY(Grp.RY); RotateZ(Grp.RZ);
      Scale3D(Grp.Scale);
    end;
  end;

  // Матричный трюк: T(anchor) * R * T(local_offset) * R^-1.
  // > origin сдвинут на R * (HalfW, HalfH, 0), а оси остаются в parent-space.
  Position3D(PosX, PosY, PosZ);
  RotateX(RotX); RotateY(RotY); RotateZ(RotZ);
  glTranslatef(HalfWWorld, HalfHWorld, 0);
  RotateZ(-RotZ); RotateY(-RotY); RotateX(-RotX);

  SetTexture(0);

  // -----------------------------------------------------------------------
  // СНАЧАЛА — кэшируем все экранные позиции (Get2DPos нельзя звать внутри
  // glBegin/glEnd — это UB в OpenGL, gluProject возвращает мусор).
  // -----------------------------------------------------------------------
  V.X := 0; V.Y := 0; V.Z := 0;
  GizmoOriginScreen := Get2DPos(V);

  if (GizmoMode = gmTranslate) or (GizmoMode = gmScale) then
  begin
    V.X := GIZMO_ARROW_LEN; V.Y := 0; V.Z := 0;
    GizmoTipScreen[GIZMO_AXIS_X] := Get2DPos(V);
    V.X := 0; V.Y := GIZMO_ARROW_LEN; V.Z := 0;
    GizmoTipScreen[GIZMO_AXIS_Y] := Get2DPos(V);
    V.X := 0; V.Y := 0; V.Z := GIZMO_ARROW_LEN;
    GizmoTipScreen[GIZMO_AXIS_Z] := Get2DPos(V);
  end
  else // gmRotate
  begin
    R := GIZMO_ROTATE_RADIUS;
    // Кольцо X (плоскость YZ)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      V.X := 0; V.Y := R * Cos(Theta); V.Z := R * Sin(Theta);
      GizmoRingScreen[GIZMO_AXIS_X, i] := Get2DPos(V);
    end;
    // Кольцо Y (плоскость XZ)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      V.X := R * Cos(Theta); V.Y := 0; V.Z := R * Sin(Theta);
      GizmoRingScreen[GIZMO_AXIS_Y, i] := Get2DPos(V);
    end;
    // Кольцо Z (плоскость XY)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      V.X := R * Cos(Theta); V.Y := R * Sin(Theta); V.Z := 0;
      GizmoRingScreen[GIZMO_AXIS_Z, i] := Get2DPos(V);
    end;
  end;

  // -----------------------------------------------------------------------
  // ТЕПЕРЬ — рендерим всё без вызовов Get2DPos.
  // -----------------------------------------------------------------------
  if (GizmoMode = gmTranslate) or (GizmoMode = gmScale) then
  begin
    // Линии-оси (чуть толще оригинальных — лучше видно издалека).
    Color3D(GizmoAxisColor(GIZMO_AXIS_X), 255, False, 0.0);
    DrawLine(0, 0, 0, GIZMO_ARROW_LEN, 0, 0, 3.5, True);
    Color3D(GizmoAxisColor(GIZMO_AXIS_Y), 255, False, 0.0);
    DrawLine(0, 0, 0, 0, GIZMO_ARROW_LEN, 0, 3.5, True);
    Color3D(GizmoAxisColor(GIZMO_AXIS_Z), 255, False, 0.0);
    DrawLine(0, 0, 0, 0, 0, GIZMO_ARROW_LEN, 3.5, True);

    // Кубики на концах. glPushMatrix/glPopMatrix вокруг каждого, чтобы
    // glTranslatef'ы НЕ суммировались (DrawCube сам делает push/scale/pop).
    if GizmoMode = gmTranslate then BoxSize := GIZMO_BOX_TRANSLATE
    else BoxSize := GIZMO_BOX_SCALE;

    // Активный/hover-кубик чуть больше — даём тактильный feedback.
    Color3D(GizmoAxisColor(GIZMO_AXIS_X), 255, False, 0.0);
    glPushMatrix;
      glTranslatef(GIZMO_ARROW_LEN, 0, 0);
      if (GizmoActiveAxis = GIZMO_AXIS_X) or (HoveredGizmoAxis = GIZMO_AXIS_X) then
        DrawCube(BoxSize * 1.35, BoxSize * 1.35, BoxSize * 1.35)
      else
        DrawCube(BoxSize, BoxSize, BoxSize);
    glPopMatrix;

    Color3D(GizmoAxisColor(GIZMO_AXIS_Y), 255, False, 0.0);
    glPushMatrix;
      glTranslatef(0, GIZMO_ARROW_LEN, 0);
      if (GizmoActiveAxis = GIZMO_AXIS_Y) or (HoveredGizmoAxis = GIZMO_AXIS_Y) then
        DrawCube(BoxSize * 1.35, BoxSize * 1.35, BoxSize * 1.35)
      else
        DrawCube(BoxSize, BoxSize, BoxSize);
    glPopMatrix;

    Color3D(GizmoAxisColor(GIZMO_AXIS_Z), 255, False, 0.0);
    glPushMatrix;
      glTranslatef(0, 0, GIZMO_ARROW_LEN);
      if (GizmoActiveAxis = GIZMO_AXIS_Z) or (HoveredGizmoAxis = GIZMO_AXIS_Z) then
        DrawCube(BoxSize * 1.35, BoxSize * 1.35, BoxSize * 1.35)
      else
        DrawCube(BoxSize, BoxSize, BoxSize);
    glPopMatrix;

    // Центральный «свободный» хэндл убран — он перекрывал сам редактируемый
    // текстовый элемент. Free-move через GIZMO_AXIS_VIEW тоже отключён в
    // PickGizmoAxis ниже.
  end
  else // gmRotate
  begin
    R := GIZMO_ROTATE_RADIUS;
    // Активное/hover-кольцо толще — лучше видно, что выбрано.
    glLineWidth(2.0);

    // Кольцо X (YZ)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      RingV[i].X := 0; RingV[i].Y := R * Cos(Theta); RingV[i].Z := R * Sin(Theta);
    end;
    Color3D(GizmoAxisColor(GIZMO_AXIS_X), 255, False, 0.0);
    if (GizmoActiveAxis = GIZMO_AXIS_X) or (HoveredGizmoAxis = GIZMO_AXIS_X) then
      glLineWidth(3.5)
    else
      glLineWidth(2.0);
    glBegin(GL_LINE_LOOP);
      for i := 0 to GIZMO_RING_SAMPLES - 1 do
        glVertex3f(RingV[i].X, RingV[i].Y, RingV[i].Z);
    glEnd;

    // Кольцо Y (XZ)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      RingV[i].X := R * Cos(Theta); RingV[i].Y := 0; RingV[i].Z := R * Sin(Theta);
    end;
    Color3D(GizmoAxisColor(GIZMO_AXIS_Y), 255, False, 0.0);
    if (GizmoActiveAxis = GIZMO_AXIS_Y) or (HoveredGizmoAxis = GIZMO_AXIS_Y) then
      glLineWidth(3.5)
    else
      glLineWidth(2.0);
    glBegin(GL_LINE_LOOP);
      for i := 0 to GIZMO_RING_SAMPLES - 1 do
        glVertex3f(RingV[i].X, RingV[i].Y, RingV[i].Z);
    glEnd;

    // Кольцо Z (XY)
    for i := 0 to GIZMO_RING_SAMPLES - 1 do
    begin
      Theta := i * 2 * PI / GIZMO_RING_SAMPLES;
      RingV[i].X := R * Cos(Theta); RingV[i].Y := R * Sin(Theta); RingV[i].Z := 0;
    end;
    Color3D(GizmoAxisColor(GIZMO_AXIS_Z), 255, False, 0.0);
    if (GizmoActiveAxis = GIZMO_AXIS_Z) or (HoveredGizmoAxis = GIZMO_AXIS_Z) then
      glLineWidth(3.5)
    else
      glLineWidth(2.0);
    glBegin(GL_LINE_LOOP);
      for i := 0 to GIZMO_RING_SAMPLES - 1 do
        glVertex3f(RingV[i].X, RingV[i].Y, RingV[i].Z);
    glEnd;

    glLineWidth(1.0);
  end;

  glEnable(GL_DEPTH_TEST);
  glEnable(GL_LIGHTING);
  EndObj3D;

  GizmoCacheValid := True;

  // 2D-оверлей: цифры/арка/подсказки. Безопасно вызывать после EndObj3D —
  // Begin2D/End2D сами восстанавливают состояние GL.
  DrawGizmoOverlay2D;
end;

// Квадрат расстояния от точки до отрезка в 2D — для широкого пика по оси.
function DistPointToSegmentSq(PX, PY, AX, AY, BX, BY: Integer): Integer;
var
  ABX, ABY, APX, APY: Integer;
  LenSq, Num: Integer;
  CX, CY: Integer;
begin
  ABX := BX - AX;
  ABY := BY - AY;
  APX := PX - AX;
  APY := PY - AY;
  LenSq := ABX * ABX + ABY * ABY;
  if LenSq = 0 then
  begin
    Result := APX * APX + APY * APY;
    Exit;
  end;
  Num := APX * ABX + APY * ABY;
  if Num <= 0 then
  begin
    Result := APX * APX + APY * APY;
    Exit;
  end;
  if Num >= LenSq then
  begin
    Result := (PX - BX) * (PX - BX) + (PY - BY) * (PY - BY);
    Exit;
  end;
  CX := AX + (ABX * Num) div LenSq;
  CY := AY + (ABY * Num) div LenSq;
  Result := (PX - CX) * (PX - CX) + (PY - CY) * (PY - CY);
end;

function PointDistSq(const P: TPoint; X, Y: Integer): Integer;
begin
  Result := Sqr(P.X - X) + Sqr(P.Y - Y);
end;

// Какую ось гизмо мышь сейчас «накрывает». Приоритет: центральный хэндл
// (только в translate) > оси/кольца. Translate/Scale — пик по линии origin>tip.
// Rotate — пик по ближайшей точке кольца (32 семпла на каждое).
function PickGizmoAxis(MX, MY: Integer): Integer;
var
  i, j, d, bestD, best: Integer;
begin
  Result := GIZMO_AXIS_NONE;
  if not GizmoCacheValid then Exit;

  if (GizmoMode=gmTranslate) and
     (Hypot(MX-GizmoOriginScreen.X,MY-GizmoOriginScreen.Y)<=GIZMO_PICK_CENTER_R+5) then
  begin Result:=GIZMO_AXIS_VIEW;Exit end;

  best := GIZMO_AXIS_NONE;
  bestD := GIZMO_PICK_RADIUS * GIZMO_PICK_RADIUS;

  if (GizmoMode = gmTranslate) or (GizmoMode = gmScale) then
  begin
    for i := 0 to 2 do
    begin
      d := DistPointToSegmentSq(MX, MY,
        GizmoOriginScreen.X, GizmoOriginScreen.Y,
        GizmoTipScreen[i].X, GizmoTipScreen[i].Y);
      if d < bestD then
      begin
        bestD := d;
        best := i;
      end;
    end;
  end
  else // gmRotate
  begin
    for i := 0 to 2 do
      for j := 0 to GIZMO_RING_SAMPLES - 1 do
      begin
        d := PointDistSq(GizmoRingScreen[i, j], MX, MY);
        if d < bestD then
        begin
          bestD := d;
          best := i;
        end;
      end;
  end;
  Result := best;
end;

procedure GizmoStartDrag(MX, MY, AxisIdx: Integer);
var cx,cy:GLdouble;
begin
  if not GT_Valid then Exit;

  DragBasisReady:=False;
  if (AxisIdx=GIZMO_AXIS_VIEW) and (GizmoTargetKind=gtkText) and (CustomTexts[CustomTextSelectedIdx].GroupIdx<0) then begin
    ReadViewBasis;
    DragBasisReady:=gluProject(GT_X,GT_Y,GT_Z,DragModel,DragProjection,DragViewport,@cx,@cy,@DragDepth)<>0
  end;
  GizmoDragging := True;
  GizmoActiveAxis := AxisIdx;
  GizmoDragMouseStartX := MX;
  GizmoDragMouseStartY := MY;

  // Полный снимок трансформа на начало drag — чтобы Esc мог откатить всё.
  // Через GT_* — работает и с текстами, и с картинками.
  GizmoCancelX     := GT_X;
  GizmoCancelY     := GT_Y;
  GizmoCancelZ     := GT_Z;
  GizmoCancelRX    := GT_RX;
  GizmoCancelRY    := GT_RY;
  GizmoCancelRZ    := GT_RZ;
  GizmoCancelScale := GT_Scale;

  if GizmoMode = gmTranslate then
  begin
    // X/Y/Z по обычной оси либо по центру (free-move) — и в том и в другом
    // случае запоминаем стартовые позиции по всем трём осям.
    GizmoDragValueStart[0] := GT_X;
    GizmoDragValueStart[1] := GT_Y;
    GizmoDragValueStart[2] := GT_Z;
  end
  else if GizmoMode = gmRotate then
  begin
    GizmoDragValueStart[0] := GT_RX;
    GizmoDragValueStart[1] := GT_RY;
    GizmoDragValueStart[2] := GT_RZ;
    // Инициализация angular tracking: запоминаем угол от центра гизмо до курсора.
    GizmoRotStartAngle := ArcTan2(MY - GizmoOriginScreen.Y, MX - GizmoOriginScreen.X);
    GizmoRotPrevAngle := GizmoRotStartAngle;
    GizmoRotAccum := 0.0;
  end
  else // gmScale
    GizmoDragScaleStart := GT_Scale;
end;

// Возвращает мировой сдвиг по оси axis_idx (0/1/2) для текущего курсора.
// Считает signed-projection экранного дельта (DX,DY) на screen-axis.
// Применяет Ctrl-precision и Shift-snap.
function GizmoTranslateDelta(AxisIdx, DX, DY: Integer): Single;
var
  AxisVecX, AxisVecY: Single;
  AxisLenSq, DotI: Single;
  WorldDelta: Single;
begin
  Result := 0.0;
  if (AxisIdx < 0) or (AxisIdx > 2) then Exit;
  AxisVecX := GizmoTipScreen[AxisIdx].X - GizmoOriginScreen.X;
  AxisVecY := GizmoTipScreen[AxisIdx].Y - GizmoOriginScreen.Y;
  AxisLenSq := AxisVecX * AxisVecX + AxisVecY * AxisVecY;
  if AxisLenSq < 4 then Exit;
  DotI := DX * AxisVecX + DY * AxisVecY;
  // pixels_along / axis_len, затем * world_per_pixel = (1/axis_len) * GIZMO_ARROW_LEN
  WorldDelta := (DotI / AxisLenSq) * GIZMO_ARROW_LEN;
  if GizmoCtrlHeld  then WorldDelta := WorldDelta * GIZMO_PRECISION_FACTOR;
  if GizmoShiftHeld then WorldDelta := GizmoSnap(WorldDelta, GIZMO_SNAP_TRANSLATE);
  Result := WorldDelta;
end;

procedure GizmoApplyDrag(MX, MY: Integer);
var
  DX, DY: Integer;
  WorldDelta, AngleDelta, ScaleFactor, NewScale: Single;
  AxisVecX, AxisVecY, AxisLenSq, DotI, PixelsAlongAxis: Single;
  // Для view-handle (free-2D translate): выбираем 2 наиболее «экранных» оси
  // (с наибольшей длиной screen-проекции), решаем 2x2 систему, третья = 0.
  Sx0, Sy0, Sx1, Sy1, Sx2, Sy2: Single;
  Len0, Len1, Len2: Single;
  AxA, AxB, AxSkip: Integer;
  Det, A, B: Single;
  DeltaA, DeltaB: Single;
  DAxis: array[0..2] of Single;
  va,vb:TVertex;
begin
  if (GizmoActiveAxis = GIZMO_AXIS_NONE) or (not GT_Valid) then Exit;
  if not GizmoCacheValid then Exit;

  DX := MX - GizmoDragMouseStartX;
  DY := MY - GizmoDragMouseStartY;
  if DragBasisReady and (GizmoActiveAxis=GIZMO_AXIS_VIEW) and (GizmoMode=gmTranslate) then begin
    if GizmoCtrlHeld then begin DX:=Round(DX*GIZMO_PRECISION_FACTOR); DY:=Round(DY*GIZMO_PRECISION_FACTOR) end;
    if OnViewPlane(GizmoDragMouseStartX,GizmoDragMouseStartY,DragDepth,va) and
       OnViewPlane(GizmoDragMouseStartX+DX,GizmoDragMouseStartY+DY,DragDepth,vb) then begin
      DAxis[0]:=vb.X-va.X; DAxis[1]:=vb.Y-va.Y; DAxis[2]:=vb.Z-va.Z;
      if GizmoShiftHeld then for AxA:=0 to 2 do DAxis[AxA]:=GizmoSnap(DAxis[AxA],GIZMO_SNAP_TRANSLATE);
      GT_SetX(GizmoCancelX+DAxis[0]); GT_SetY(GizmoCancelY+DAxis[1]); GT_SetZ(GizmoCancelZ+DAxis[2])
    end;
    Exit
  end;

  case GizmoMode of
    gmTranslate:
    begin
      if GizmoActiveAxis = GIZMO_AXIS_VIEW then
      begin
        // Free-move в плоскости экрана: пропускаем ось, наиболее
        // «уходящую от камеры» (с наименьшей длиной screen-проекции),
        // решаем 2x2-систему по двум оставшимся.
        Sx0 := GizmoTipScreen[0].X - GizmoOriginScreen.X;
        Sy0 := GizmoTipScreen[0].Y - GizmoOriginScreen.Y;
        Sx1 := GizmoTipScreen[1].X - GizmoOriginScreen.X;
        Sy1 := GizmoTipScreen[1].Y - GizmoOriginScreen.Y;
        Sx2 := GizmoTipScreen[2].X - GizmoOriginScreen.X;
        Sy2 := GizmoTipScreen[2].Y - GizmoOriginScreen.Y;
        Len0 := Sx0 * Sx0 + Sy0 * Sy0;
        Len1 := Sx1 * Sx1 + Sy1 * Sy1;
        Len2 := Sx2 * Sx2 + Sy2 * Sy2;
        if (Len0 <= Len1) and (Len0 <= Len2) then
        begin AxSkip := 0; AxA := 1; AxB := 2; end
        else if (Len1 <= Len0) and (Len1 <= Len2) then
        begin AxSkip := 1; AxA := 0; AxB := 2; end
        else
        begin AxSkip := 2; AxA := 0; AxB := 1; end;

        // 2x2: [SxA SxB; SyA SyB] * [a b]' = [DX DY]'
        Det := (GizmoTipScreen[AxA].X - GizmoOriginScreen.X) *
               (GizmoTipScreen[AxB].Y - GizmoOriginScreen.Y) -
               (GizmoTipScreen[AxA].Y - GizmoOriginScreen.Y) *
               (GizmoTipScreen[AxB].X - GizmoOriginScreen.X);
        if Abs(Det) < 4.0 then
        begin
          // Выродившийся случай (две оси почти параллельны) — fallback на одну ось.
          DeltaA := GizmoTranslateDelta(AxA, DX, DY);
          DAxis[AxA] := DeltaA; DAxis[AxB] := 0; DAxis[AxSkip] := 0;
        end
        else
        begin
          A := (DX * (GizmoTipScreen[AxB].Y - GizmoOriginScreen.Y) -
                DY * (GizmoTipScreen[AxB].X - GizmoOriginScreen.X)) / Det;
          B := (DY * (GizmoTipScreen[AxA].X - GizmoOriginScreen.X) -
                DX * (GizmoTipScreen[AxA].Y - GizmoOriginScreen.Y)) / Det;
          DeltaA := A * GIZMO_ARROW_LEN;
          DeltaB := B * GIZMO_ARROW_LEN;
          if GizmoCtrlHeld then
          begin
            DeltaA := DeltaA * GIZMO_PRECISION_FACTOR;
            DeltaB := DeltaB * GIZMO_PRECISION_FACTOR;
          end;
          if GizmoShiftHeld then
          begin
            DeltaA := GizmoSnap(DeltaA, GIZMO_SNAP_TRANSLATE);
            DeltaB := GizmoSnap(DeltaB, GIZMO_SNAP_TRANSLATE);
          end;
          DAxis[AxA] := DeltaA; DAxis[AxB] := DeltaB; DAxis[AxSkip] := 0;
        end;
        GT_SetX(GizmoDragValueStart[0] + DAxis[0]);
        GT_SetY(GizmoDragValueStart[1] + DAxis[1]);
        GT_SetZ(GizmoDragValueStart[2] + DAxis[2]);
      end
      else
      begin
        WorldDelta := GizmoTranslateDelta(GizmoActiveAxis, DX, DY);
        case GizmoActiveAxis of
          GIZMO_AXIS_X: GT_SetX(GizmoDragValueStart[0] + WorldDelta);
          GIZMO_AXIS_Y: GT_SetY(GizmoDragValueStart[1] + WorldDelta);
          GIZMO_AXIS_Z: GT_SetZ(GizmoDragValueStart[2] + WorldDelta);
        end;
      end;
    end;
    gmRotate:
    begin
      // Угол курсора от центра гизмо (в экранных пикселях). Каждый тик берём
      // приращение прошлого угла, делаем unwrap (через ±?), и аккумулируем.
      // Так драг следует за круговым движением мыши — как в Блендере.
      AngleDelta := ArcTan2(MY - GizmoOriginScreen.Y, MX - GizmoOriginScreen.X) - GizmoRotPrevAngle;
      if AngleDelta >  PI then AngleDelta := AngleDelta - 2 * PI;
      if AngleDelta < -PI then AngleDelta := AngleDelta + 2 * PI;
      // Ctrl: дельта медленнее на каждый тик — мышь движется быстрее, поворот тонкий.
      if GizmoCtrlHeld then AngleDelta := AngleDelta * GIZMO_PRECISION_FACTOR;
      GizmoRotAccum := GizmoRotAccum + AngleDelta;
      GizmoRotPrevAngle := ArcTan2(MY - GizmoOriginScreen.Y, MX - GizmoOriginScreen.X);
      // Преобразуем накопленный угол в градусы — наши RX/RY/RZ в градусах.
      AngleDelta := GizmoRotAccum * 180.0 / PI;
      // Snap: применяется к итоговому offset'у, а не к каждому приращению,
      // иначе при Ctrl/мелких движениях ничего не двигалось бы.
      if GizmoShiftHeld then AngleDelta := GizmoSnap(AngleDelta, GIZMO_SNAP_ROTATE);
      // Свап ротации Y-Z: клик по зелёному (Y) кольцу крутит RZ, по синему (Z)
      // кольцу — RY. Это даёт ожидаемое визуальное поведение для текстов
      // с базовым RX = -90 (когда текст лежит на полу кабины).
      case GizmoActiveAxis of
        GIZMO_AXIS_X: GT_SetRX(GizmoDragValueStart[0] + AngleDelta);
        GIZMO_AXIS_Y: GT_SetRZ(GizmoDragValueStart[2] + AngleDelta);
        GIZMO_AXIS_Z: GT_SetRY(GizmoDragValueStart[1] + AngleDelta);
      end;
    end;
    gmScale:
    begin
      // Двойной режим:
      //  • signed projection вдоль ScreenAxis выбранной оси
      //    (drag tip-кубика наружу = больше, внутрь к центру = меньше).
      //  • с Ctrl/Shift — поведение «как у translate».
      // ScaleFactor = 1 + проекция_в_пикс / длина_оси_в_пикс
      //             = 1 + DotI / AxisLenSq
      if (GizmoActiveAxis >= 0) and (GizmoActiveAxis <= 2) then
      begin
        AxisVecX := GizmoTipScreen[GizmoActiveAxis].X - GizmoOriginScreen.X;
        AxisVecY := GizmoTipScreen[GizmoActiveAxis].Y - GizmoOriginScreen.Y;
        AxisLenSq := AxisVecX * AxisVecX + AxisVecY * AxisVecY;
        if AxisLenSq < 4 then Exit;
        DotI := DX * AxisVecX + DY * AxisVecY;
        PixelsAlongAxis := DotI / AxisLenSq;
        ScaleFactor := 1.0 + PixelsAlongAxis;
      end
      else
      begin
        // Fallback (на всякий случай) — старая горизонтальная логика.
        ScaleFactor := 1.0 + DX * 0.005;
      end;

      if GizmoCtrlHeld then
        ScaleFactor := 1.0 + (ScaleFactor - 1.0) * GIZMO_PRECISION_FACTOR;
      if GizmoShiftHeld then
        ScaleFactor := GizmoSnap(ScaleFactor, GIZMO_SNAP_SCALE);
      if ScaleFactor < 0.05 then ScaleFactor := 0.05;
      NewScale := GizmoDragScaleStart * ScaleFactor;
      if NewScale < 0.0005 then NewScale := 0.0005;
      GT_SetScale(NewScale);
    end;
  end;
  // Слайдеры в Locomotive окне есть только для текстов; если выбран текст —
  // зеркалим. Для картинок UI пока через карточки в DevEditor (нет слайдеров).
  if GizmoTargetKind = gtkText then
    SyncSlidersFromSelected;
end;

// Откат drag'а — восстанавливаем все поля по снэпшоту, который сделали
// в GizmoStartDrag. Зовётся из UpdateGizmoFrameRA3 при нажатии Esc.
procedure GizmoCancelDrag;
begin
  if not GizmoDragging then Exit;
  if GT_Valid then
  begin
    GT_SetX(GizmoCancelX);
    GT_SetY(GizmoCancelY);
    GT_SetZ(GizmoCancelZ);
    GT_SetRX(GizmoCancelRX);
    GT_SetRY(GizmoCancelRY);
    GT_SetRZ(GizmoCancelRZ);
    GT_SetScale(GizmoCancelScale);
    if GizmoTargetKind = gtkText then
      SyncSlidersFromSelected;
  end;
  GizmoDragging := False;
  GizmoActiveAxis := GIZMO_AXIS_NONE;
end;

// Per-frame state machine — копия паттерна РА-3 контроллера. Вызывается из RA3.DrawRA3
// каждый кадр; читает мышь напрямую (MoveXcoord/MoveYcoord + GetAsyncKeyState),
// поэтому работает БЕЗ открытого F12-меню. Сама зовёт ApplyMenuPatch/RemoveMenuPatch
// при hover/drag — точно как UpdateHover для контроллера.
procedure UpdateGizmoFrameRA3;
var
  MX, MY: Integer;
  LMB, EscNow: Boolean;
begin
  // Нет выбранного объекта (текст или картинка) — погасить всё.
  if not GT_Valid then
  begin
    HoveredGizmoAxis := GIZMO_AXIS_NONE;
    if GizmoDragging then
    begin
      GizmoDragging := False;
      GizmoActiveAxis := GIZMO_AXIS_NONE;
    end;
    // ZDS-Booster: hover-патч ($743B9E NOP) для гизмо отключён.
    GizmoLastLMB := False;
    GizmoLastEsc := False;
    Exit;
  end;

  if not GizmoCacheValid then
  begin
    HoveredGizmoAxis := GIZMO_AXIS_NONE;
    Exit;
  end;

  MX := Round(MoveXcoord);
  MY := Round(MoveYcoord);
  HoveredGizmoAxis := PickGizmoAxis(MX, MY);
  LMB := (GetAsyncKeyState(VK_LBUTTON) and $8000) <> 0;
  EscNow := (GetAsyncKeyState(VK_ESCAPE) and $8000) <> 0;

  if not GizmoDragging and not MenuVisible and EscNow and not GizmoLastEsc then begin
    GT_DeselectAll; GizmoCacheValid:=False;HoveredGizmoAxis:=-1;Exit
  end;
  // Esc во время drag > откат.
  if GizmoDragging and EscNow and (not GizmoLastEsc) then
  begin
    GizmoCancelDrag;
    SaveConfig;
    GizmoLastEsc := EscNow;
    GizmoLastLMB := LMB;
    Exit;
  end;
  GizmoLastEsc := EscNow;

  // Rising edge > старт drag'а (если не над окном меню).
  // DevEditor — полноэкранный оверлей, но гизмо должно работать даже когда он
  // открыт, иначе пользователь видит гизмо но не может его таскать.
  if (not GizmoDragging) and LMB and (not GizmoLastLMB) and (HoveredGizmoAxis <> GIZMO_AXIS_NONE) then
  begin
    if MenuVisible and PointInAnyMenuWindow(MX, MY) then
    begin
      // Клик попал в окно меню — пускай его обработает соответствующий код.
    end
    else
    begin
      GizmoStartDrag(MX, MY, HoveredGizmoAxis);
    end;
  end;

  // Продолжение drag'а — каждый тик пересчитываем трансформ, НО НЕ пишем
  // на диск (это давало 60fps ? 3 файла = заметные лаги при перетаскивании).
  // Дрифт от LoadConfigThrottled парируется через тот же GizmoDragging флаг —
  // сама функция LoadConfigThrottled рано выходит во время drag (см. её код).
  if GizmoDragging and LMB then
    GizmoApplyDrag(MX, MY);

  // Falling edge > конец drag'а. Один SaveConfig сейчас фиксирует итоговый
  // трансформ на диск.
  if GizmoDragging and (not LMB) then
  begin
    GizmoDragging := False;
    GizmoActiveAxis := GIZMO_AXIS_NONE;
    SaveConfig;
  end;

  // ZDS-Booster: hover-патч игрового меню ($743B9E NOP) для гизмо отключён.

  GizmoLastLMB := LMB;
end;

function IsGizmoActive: Boolean;
begin
  Result := GizmoDragging or (HoveredGizmoAxis <> GIZMO_AXIS_NONE);
end;

// Функция записи float значения в память
procedure WriteFloatToMemory(Address: Cardinal; Value: Single);
var
  OldProtect: Cardinal;
  FloatBytes: array[0..3] of Byte absolute Value;
  i: Integer;
begin
  try
    if VirtualProtect(Pointer(Address), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(Address + i)^ := FloatBytes[i];
      VirtualProtect(Pointer(Address), 4, OldProtect, OldProtect);
    end;
  except
    // Игнорируем ошибки
  end;
end;

// Функция чтения float значения из памяти
function ReadFloatFromMemory(Address: Cardinal): Single;
var
  OldProtect: Cardinal;
  FloatBytes: array[0..3] of Byte;
  i: Integer;
begin
  Result := 0.0;
  try
    if VirtualProtect(Pointer(Address), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        FloatBytes[i] := PByte(Address + i)^;
      VirtualProtect(Pointer(Address), 4, OldProtect, OldProtect);
      Result := PSingle(@FloatBytes[0])^;
    end;
  except
    // Игнорируем ошибки
  end;
end;

// Чтение оригинальных значений освещения
procedure ReadOriginalLightingValues;
begin
  if LightingValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Читаем оригинальные значения освещения...');
  OrigMainLightValue := ReadFloatFromMemory(MainLightAddr);
  OrigAdditionalLightValue := ReadFloatFromMemory(AdditionalLightAddr);
  OrigSunOrbitValue := ReadFloatFromMemory(SunOrbitAddr);
  OrigSunHeightValue := ReadFloatFromMemory(SunHeightAddr);
  LightingValuesRead := True;
  AddToLogFile(EngineLog, 'Оригинальные значения освещения сохранены');
end;

// Чтение оригинального значения угла обзора
procedure ReadOriginalViewAngleValues;
begin
  if ViewAngleValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Читаем оригинальные значения угла обзора...');
  OrigViewAngleValue := ReadFloatFromMemory(ViewAngleSliderAddr);
  ViewAngleValuesRead := True;
  AddToLogFile(EngineLog, 'Оригинальные значения угла обзора сохранены');
end;

// Чтение оригинального значения чувствительности камеры
procedure ReadOriginalCameraSensitivityValues;
begin
  if CameraSensitivityValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Читаем оригинальные значения чувствительности камеры...');
  OrigCameraSensitivityValue := ReadFloatFromMemory(CameraSensitivityAddr);
  CameraSensitivityValuesRead := True;
  AddToLogFile(EngineLog, 'Оригинальные значения чувствительности камеры сохранены');
end;

// Применение чувствительности камеры
procedure ApplyCameraSensitivity;
begin
  if not Settings.MainCamera or not Settings.CameraSensitivity then Exit;
  
  AddToLogFile(EngineLog, 'Применяем чувствительность камеры...');
  WriteFloatToMemory(CameraSensitivityAddr, Settings.CameraSensitivitySlider.Value);
  AddToLogFile(EngineLog, 'Чувствительность камеры применена');
end;

// Восстановление чувствительности камеры
procedure RestoreCameraSensitivity;
begin
  if not CameraSensitivityValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Восстанавливаем чувствительность камеры...');
  WriteFloatToMemory(CameraSensitivityAddr, OrigCameraSensitivityValue);
  AddToLogFile(EngineLog, 'Чувствительность камеры восстановлена');
end;

// Применение патча угла обзора
procedure ApplyViewAnglePatch;
var
  OldProtect: Cardinal;
  NopBytes1: array[0..5] of Byte;
  NopBytes2: array[0..6] of Byte;
  BytesWritten: Cardinal;
  i: Integer;
begin
  if ViewAnglePatched then Exit;
  
  if not Settings.MainCamera or not Settings.NewViewAngle then Exit;
  
  try
    AddToLogFile(EngineLog, 'Применяем патч угла обзора...');
    
    if not ReadProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr1), @OrigViewAngleBytes1[0], 6, BytesWritten) then
    begin
      AddToLogFile(EngineLog, 'Ошибка чтения оригинальных байтов угла обзора (адрес 1)');
      Exit;
    end;
    
    if not ReadProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr2), @OrigViewAngleBytes2[0], 6, BytesWritten) then
    begin
      AddToLogFile(EngineLog, 'Ошибка чтения оригинальных байтов угла обзора (адрес 2)');
      Exit;
    end;
    
    for i := 0 to 5 do
      NopBytes1[i] := $90;
    
    for i := 0 to 6 do
      NopBytes2[i] := $90;
    
    if VirtualProtect(Pointer(ViewAngleNopAddr1), 6, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr1), @NopBytes1[0], 6, BytesWritten) then
        AddToLogFile(EngineLog, 'Патч угла обзора (адрес 1) успешно применен')
      else
      begin
        AddToLogFile(EngineLog, 'Ошибка записи патча угла обзора (адрес 1)');
        Exit;
      end;
      VirtualProtect(Pointer(ViewAngleNopAddr1), 6, OldProtect, OldProtect);
    end
    else
    begin
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись патча угла обзора (адрес 1)');
      Exit;
    end;
    
    if VirtualProtect(Pointer(ViewAngleNopAddr2), 6, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr2), @NopBytes2[0], 6, BytesWritten) then
      begin
        ViewAnglePatched := True;
        WriteFloatToMemory(ViewAngleSliderAddr, Settings.ViewAngleSlider.Value);
        AddToLogFile(EngineLog, 'Патч угла обзора (адрес 2) успешно применен');
      end
      else
        AddToLogFile(EngineLog, 'Ошибка записи патча угла обзора (адрес 2)');
      VirtualProtect(Pointer(ViewAngleNopAddr2), 6, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись патча угла обзора (адрес 2)');
      
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Исключение при применении патча угла обзора: ' + E.Message);
      ViewAnglePatched := False;
    end;
  end;
end;

// Восстановление патча угла обзора
procedure RemoveViewAnglePatch;
var
  OldProtect: Cardinal;
  BytesWritten: Cardinal;
begin
  if not ViewAnglePatched then Exit;
  
  try
    AddToLogFile(EngineLog, 'Восстанавливаем патч угла обзора...');
    
    if VirtualProtect(Pointer(ViewAngleNopAddr1), 6, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr1), @OrigViewAngleBytes1[0], 6, BytesWritten) then
        AddToLogFile(EngineLog, 'Патч угла обзора (адрес 1) успешно восстановлен')
      else
        AddToLogFile(EngineLog, 'Ошибка восстановления патча угла обзора (адрес 1)');
      VirtualProtect(Pointer(ViewAngleNopAddr1), 6, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись при восстановлении патча угла обзора (адрес 1)');
    
    // Only 6 bytes were saved/NOPed at address 2 (mov dword ptr [eax],0Ah).
    // Writing 7 put OrigViewAngleBytes2[6] = 0 over the A1 opcode of the
    // next instruction ($723852 in 55.008) and broke the game's zoom code.
    if VirtualProtect(Pointer(ViewAngleNopAddr2), 6, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(ViewAngleNopAddr2), @OrigViewAngleBytes2[0], 6, BytesWritten) then
      begin
        ViewAnglePatched := False;
        WriteFloatToMemory(ViewAngleSliderAddr, OrigViewAngleValue);
        AddToLogFile(EngineLog, 'Патч угла обзора (адрес 2) успешно восстановлен');
      end
      else
        AddToLogFile(EngineLog, 'Ошибка восстановления патча угла обзора (адрес 2)');
      VirtualProtect(Pointer(ViewAngleNopAddr2), 6, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись при восстановлении патча угла обзора (адрес 2)');
      
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Исключение при восстановлении патча угла обзора: ' + E.Message);
    end;
  end;
end;

// Чтение оригинальных значений дальности
procedure ReadOriginalDistanceValues;
var
  i: Integer;
begin
  if DistanceValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Читаем оригинальные значения дальности...');
  
  for i := 0 to 1 do
    OrigWireValues[i] := ReadFloatFromMemory(WireAddrs[i]);
  
  OrigDistantModelValue := ReadFloatFromMemory(DistantModelAddr);
  
  for i := 0 to 2 do
    OrigTrafficLightValues[i] := ReadFloatFromMemory(TrafficLightAddrs[i]);
  
  DistanceValuesRead := True;
  AddToLogFile(EngineLog, 'Оригинальные значения дальности сохранены');
end;

// Восстановление дефолтных значений освещения
procedure RestoreOriginalLightingValues;
begin
  if not LightingValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Восстанавливаем дефолтные значения освещения...');
  
  WriteFloatToMemory(MainLightAddr, OrigMainLightValue);
  WriteFloatToMemory(AdditionalLightAddr, OrigAdditionalLightValue);
  
  WriteFloatToMemory($482824, 9000.0);
  WriteFloatToMemory($48A7A8, 9000.0);
  
  WriteFloatToMemory($48282C, 8000.0);
  WriteFloatToMemory($48A7B0, 8000.0);
  WriteFloatToMemory($48DBC4, 8000.0);
  
  WriteFloatToMemory(SunOrbitAddr, OrigSunOrbitValue);
  WriteFloatToMemory(SunHeightAddr, OrigSunHeightValue);
  
  AddToLogFile(EngineLog, 'Дефолтные значения освещения восстановлены');
end;

// Восстановление оригинальных значений дальности
procedure RestoreOriginalDistanceValues;
var
  i: Integer;
begin
  if not DistanceValuesRead then Exit;
  
  AddToLogFile(EngineLog, 'Восстанавливаем оригинальные значения дальности...');
  
  for i := 0 to 1 do
    WriteFloatToMemory(WireAddrs[i], OrigWireValues[i]);
  
  WriteFloatToMemory(DistantModelAddr, OrigDistantModelValue);
  
  for i := 0 to 2 do
    WriteFloatToMemory(TrafficLightAddrs[i], OrigTrafficLightValues[i]);
  
  AddToLogFile(EngineLog, 'Оригинальные значения дальности восстановлены');
end;

// Применение настроек освещения
procedure ApplyLightingSettings;
begin
  if not Settings.Lighting then Exit;
  
  AddToLogFile(EngineLog, 'Применяем настройки освещения...');
  
  WriteFloatToMemory(MainLightAddr, Settings.MainLightIntensitySlider.Value);
  WriteFloatToMemory(AdditionalLightAddr, Settings.AdditionalLightIntensitySlider.Value);
  
  WriteFloatToMemory($482824, Settings.CabinBrightnessSlider.Value);
  WriteFloatToMemory($48A7A8, Settings.CabinBrightnessSlider.Value);
  
  WriteFloatToMemory($48282C, Settings.CabinContrastSlider.Value);
  WriteFloatToMemory($48A7B0, Settings.CabinContrastSlider.Value);
  WriteFloatToMemory($48DBC4, Settings.CabinContrastSlider.Value);
  
  WriteFloatToMemory(SunOrbitAddr, Settings.SunOrbitRadiusSlider.Value);
  WriteFloatToMemory(SunHeightAddr, Settings.SunHeightSlider.Value);
  
  AddToLogFile(EngineLog, 'Настройки освещения применены');
end;

// Применение настроек дальности с использованием слайдера
procedure ApplyDistanceSettings;
var
  SliderDistance: Single;
  i: Integer;
begin
  if not Settings.MaxVisibleDistance then 
  begin
    RestoreOriginalDistanceValues;
    Exit;
  end;
  
  SliderDistance := Settings.MaxVisibleDistanceSlider.Value;
  
  AddToLogFile(EngineLog, 'Применяем настройки дальности...');
  
  if Settings.ShowWires then
  begin
    for i := 0 to 1 do
      WriteFloatToMemory(WireAddrs[i], SliderDistance);
  end
  else
  begin
    for i := 0 to 1 do
      WriteFloatToMemory(WireAddrs[i], OrigWireValues[i]);
  end;
  
  if Settings.ShowDistantModels then
    WriteFloatToMemory(DistantModelAddr, SliderDistance)
  else
    WriteFloatToMemory(DistantModelAddr, OrigDistantModelValue);
  
  if Settings.ShowTrafficLights then
  begin
    for i := 0 to 2 do
      WriteFloatToMemory(TrafficLightAddrs[i], SliderDistance);
  end
  else
  begin
    for i := 0 to 2 do
      WriteFloatToMemory(TrafficLightAddrs[i], OrigTrafficLightValues[i]);
  end;
  
  AddToLogFile(EngineLog, 'Настройки дальности применены');
end;

// Отложенное применение настроек
procedure ApplySettingsThrottled;
var
  CurrentTime: Cardinal;
begin
  CurrentTime := GetTickCount;
  
  if (CurrentTime - LastApplyTime) >= ApplyInterval then
  begin
    if Settings.MaxVisibleDistance then
      ApplyDistanceSettings;
    if Settings.MainCamera and Settings.CameraSensitivity then
      ApplyCameraSensitivity;
    
    LastApplyTime := CurrentTime;
    PendingApply := False;
  end
  else
  begin
    PendingApply := True;
  end;
end;

procedure LoadConfig;
var
  F: TextFile;
  Line, Key, Value: string;
  ColonPos: Integer;
  OldFreecamState: Boolean;
  LangValue: Integer;
  FXProfile:Boolean;
  CTCount, CTIdx, SrcVal: Integer;
  CTPrefix: string;
  GrpCount, GrpIdx: Integer;
  GrpPrefix: string;

  // Возвращает True, если Key начинается с 'ctN_' и помещает индекс N в CTIdx,
  // а суффикс (без префикса 'ctN_') — в Out.
  function MatchCT(const K: string; out Idx: Integer; out Suffix: string): Boolean;
  var
    P, J: Integer;
    NumS: string;
  begin
    Result := False;
    if Length(K) < 4 then Exit;
    if (K[1] <> 'c') or (K[2] <> 't') then Exit;
    NumS := '';
    J := 3;
    while (J <= Length(K)) and (K[J] >= '0') and (K[J] <= '9') do
    begin
      NumS := NumS + K[J];
      Inc(J);
    end;
    if (NumS = '') or (J > Length(K)) or (K[J] <> '_') then Exit;
    Idx := StrToIntDef(NumS, -1);
    if Idx < 0 then Exit;
    Suffix := Copy(K, J + 1, Length(K));
    Result := True;
  end;

  // Аналогично MatchCT, но для 'grpN_'.
  function MatchGrp(const K: string; out Idx: Integer; out Suffix: string): Boolean;
  var
    J: Integer;
    NumS: string;
  begin
    Result := False;
    if Length(K) < 5 then Exit;
    if (K[1] <> 'g') or (K[2] <> 'r') or (K[3] <> 'p') then Exit;
    NumS := '';
    J := 4;
    while (J <= Length(K)) and (K[J] >= '0') and (K[J] <= '9') do
    begin
      NumS := NumS + K[J];
      Inc(J);
    end;
    if (NumS = '') or (J > Length(K)) or (K[J] <> '_') then Exit;
    Idx := StrToIntDef(NumS, -1);
    if Idx < 0 then Exit;
    Suffix := Copy(K, J + 1, Length(K));
    Result := True;
  end;
begin
  FXProfile:=False;
  ConfigFileStamp := BoosterFileStamp('zdbooster.cfg');
  if ConfigFileStamp = 0 then Exit;

  OldFreecamState := Settings.Freecam;
  
  try
    AssignFile(F, 'zdbooster.cfg');
    Reset(F);
    
    while not EOF(F) do
    begin
      ReadLn(F, Line);
      Line := SysUtils.Trim(Line);
      ColonPos := Pos(':', Line);
      if ColonPos > 0 then
      begin
        Key := SysUtils.Trim(Copy(Line, 1, ColonPos - 1));
        Value := SysUtils.Trim(Copy(Line, ColonPos + 1, Length(Line)));
        
        // ДОБАВЛЯЕМ ЗАГРУЗКУ ЯЗЫКА
        if Key = 'language' then 
        begin
          LangValue := StrToIntDef(Value, 0);
          if (LangValue >= 0) and (LangValue <= 2) then
            CurrentLanguage := TLanguage(LangValue);
        end;
        
        // Состояния модулей (0/1)
        if Key = 'freecam' then 
        begin
          Settings.Freecam := (Value = '1');
          Config_Freecam := Settings.Freecam;
        end;
        if Key = 'main_camera' then Settings.MainCamera := (Value = '1');
        if Key = 'max_distance' then Settings.MaxVisibleDistance := (Value = '1');
        if Key = 'newsky' then Settings.NewSky := (Value = '1');
        if Key = 'new_club_positions' then Settings.NewClubPositions := (Value = '1');
        if Key='ra3_mic' then PAEnabled:=Value='1';
        if Key='ra3_mic_device' then PADevice:=Value;
        if Key = 'ra3_hover' then Settings.RA3Hover := (Value = '1');
        if Key = 'block160' then begin Settings.Block160 := (Value = '1'); BilBlock160 := Settings.Block160; end;
        if Key = 'freecam_collision' then begin Settings.FreecamCollisionEnabled := (Value = '1'); FreecamCollision := Settings.FreecamCollisionEnabled; end;
        if Key = 'freecam_stationary' then SetStationaryCamera(Value='1');
        if Key = 'freecam_walk' then begin Settings.FreecamWalkEnabled := (Value = '1'); FreecamWalkMode := Settings.FreecamWalkEnabled; end;
        if Key = 'freecam_control_mode' then begin Settings.FreecamControlMode := StrToIntDef(Value, 0); if Settings.FreecamControlMode >= FREECAM_CONTROL_COUNT then Settings.FreecamControlMode := 0; FreecamControlMode := Settings.FreecamControlMode; end;
        if Key = 'collision_disable_key' then begin Settings.CollisionDisableKey := StrToIntDef(Value, 0); if Settings.CollisionDisableKey >= COLLISION_DISABLE_COUNT then Settings.CollisionDisableKey := 0; FreecamCollisionDisableKey := Settings.CollisionDisableKey; end;
        if Key = 'new_view_angle' then Settings.NewViewAngle := (Value = '1');
        if Key = 'camera_sensitivity' then Settings.CameraSensitivity := (Value = '1');
        if Key = 'unlock_camera' then Settings.UnlockCamera := (Value = '1');

        // Чекбоксы дальности
        if Key = 'show_wires' then Settings.ShowWires := (Value = '1');
        if Key = 'show_distant_models' then Settings.ShowDistantModels := (Value = '1');
        if Key = 'show_traffic_lights' then Settings.ShowTrafficLights := (Value = '1');

        // ZDS-Booster: System time override.
        if Key = 'system_time' then begin
          Settings.SystemTimeEnable := (Value = '1');
          InitSystemTimeEnable := Settings.SystemTimeEnable;
        end;

        // MegaRealism
        if Key = 'astro_flags' then AstroFlags:=StrToIntDef(Value,63) and 63;
        if Key = 'astro_saved' then Settings.SavedLighting:=StrToIntDef(Value,63) and 63;
        if Key = 'astro_quality' then AstroQuality:=EnsureRange(StrToIntDef(Value,0),0,2);
        if Key = 'astro_range' then AstroRange:=EnsureRange(StrToIntDef(Value,1),0,2);
        if Key = 'mega_realism' then Settings.MegaRealism := (Value = '1');
        if Key = 'mega_realism_city' then
        begin
          Settings.MegaRealismCityIndex := StrToIntDef(Value, 2);
          if Settings.MegaRealismCityIndex < 0 then Settings.MegaRealismCityIndex := 0;
          if Settings.MegaRealismCityIndex >= MEGA_REALISM_CITY_COUNT then Settings.MegaRealismCityIndex := 0;
        end;

        // ZDS-Booster: PostFX render-graph. Each key maps to both a Settings
        // field (for the menu toggles) and the matching Init*Enable global
        // that PostFX.pas reads on the next frame.
        if Key = 'fxaa' then begin
          Settings.FXAAEnable := (Value = '1');
          InitFXAAEnable := Settings.FXAAEnable;
        end;
        if Key = 'bloom' then begin
          Settings.BloomEnable := (Value = '1');
          InitBloomEnable := Settings.BloomEnable;
        end;
        if Key = 'bloomfogsuppress' then begin
          Settings.BloomFogSuppress := (Value = '1');
          InitBloomFogSuppress := Settings.BloomFogSuppress;
        end;
        if Key = 'fx_profile' then FXProfile:=Value='1';
        if Key = 'postfx' then begin
          Settings.PostFXEnable := (Value = '1');
          InitPostFXEnable := Settings.PostFXEnable;
        end;
        if Key = 'tonemap' then begin
          Settings.TonemapEnable := (Value = '1');
          InitTonemapEnable := Settings.TonemapEnable;
        end;
        if Key = 'sharpen' then begin
          Settings.SharpenEnable := (Value = '1');
          InitSharpenEnable := Settings.SharpenEnable;
        end;
        if Key = 'vignette' then begin
          Settings.VignetteEnable := (Value = '1');
          InitVignetteEnable := Settings.VignetteEnable;
        end;
        if Key = 'grain' then begin
          Settings.GrainEnable := (Value = '1');
          InitGrainEnable := Settings.GrainEnable;
        end;
        if Key = 'ssao' then begin
          Settings.SSAOEnable := (Value = '1');
          InitSSAOEnable := Settings.SSAOEnable;
        end;
        if Key = 'fog' then begin
          Settings.FogEnable := (Value = '1');
          InitFogEnable := Settings.FogEnable;
        end;
        if Key = 'dof' then begin
          Settings.DOFEnable := (Value = '1');
          InitDOFEnable := Settings.DOFEnable;
        end;
        
        // Значения слайдеров (ParseFloat нормализует запятую/точку)
        if Key = 'basespeed' then Settings.BasespeedSlider.Value := ParseFloat(Value, 1.0);
        if Key = 'fastspeed' then Settings.FastspeedSlider.Value := ParseFloat(Value, 2.0);
        if Key = 'turnspeed' then Settings.TurnspeedSlider.Value := ParseFloat(Value, 1.5);
        if Key = 'stepforward' then Settings.StepForwardSlider.Value := ParseFloat(Value, 0.5);
        if Key = 'maxvisibledistance' then Settings.MaxVisibleDistanceSlider.Value := ParseFloat(Value, 1200);
        if Key = 'view_angle' then Settings.ViewAngleSlider.Value := ParseFloat(Value, 3.0);
        if Key = 'camera_sensitivity_value' then Settings.CameraSensitivitySlider.Value := ParseFloat(Value, 5.0);

        // Глобальный слайдер яркости
        if Key = 'brightness' then Settings.BrightnessSlider.Value := ParseFloat(Value, 0.0);

        // Режим гизмо
        if Key='gizmo_pos_step' then GizmoPosIndex:=EnsureRange(StrToIntDef(Value,0),0,3);
        if Key='gizmo_rot_step' then GizmoRotIndex:=EnsureRange(StrToIntDef(Value,0),0,3);
        if Key='gizmo_scale_step' then GizmoScaleIndex:=EnsureRange(StrToIntDef(Value,0),0,3);
        if Key = 'gizmo_mode' then
        begin
          SrcVal := StrToIntDef(Value, 0);
          if (SrcVal >= 0) and (SrcVal <= Integer(High(TGizmoMode))) then
            GizmoMode := TGizmoMode(SrcVal);
        end;

        // --- Кастомные 3D-тексты ---
        // Per-loco система: тексты загружаются из per-loco файла
        // (CheckLocoChangeAndReloadTexts > LoadCustomTextsForCurrentLoco).
        // zdbooster.cfg содержит тексты ТОЛЬКО как fallback при самом первом запуске
        // (когда per-loco файла ещё нет). Если per-loco файл уже загружен
        // (LastLocoIdent <> ''), пропускаем текстовые ключи из глобального cfg.
        if (LastLocoIdent = '') then
        begin
          if Key = 'custom_text_count' then
          begin
            CTCount := StrToIntDef(Value, 0);
            if CTCount < 0 then CTCount := 0;
            if CTCount > 256 then CTCount := 256;
            SetLength(CustomTexts, CTCount);
            for CTIdx := 0 to CTCount - 1 do
            begin
              CustomTexts[CTIdx].Name    := '';
              CustomTexts[CTIdx].Source  := ksSpeed;
              CustomTexts[CTIdx].X       := 0.0;
              CustomTexts[CTIdx].Y       := 0.0;
              CustomTexts[CTIdx].Z       := 0.2;
              CustomTexts[CTIdx].RX      := -90.0;
              CustomTexts[CTIdx].RY      := 0.0;
              CustomTexts[CTIdx].RZ      := 0.0;
              CustomTexts[CTIdx].Scale   := CUSTOM_TEXT_DEFAULT_SCALE;
              CustomTexts[CTIdx].Visible := True;
              CustomTexts[CTIdx].Color   := $FFFFFF;
              CustomTexts[CTIdx].GroupIdx := -1;
            end;
            if CustomTextSelectedIdx >= CTCount then
              CustomTextSelectedIdx := CTCount - 1;
          end
          else if MatchCT(Key, CTIdx, CTPrefix) and (CTIdx < Length(CustomTexts)) then
          begin
            if CTPrefix = 'source' then
            begin
              SrcVal := StrToIntDef(Value, 0);
              if (SrcVal >= 0) and (SrcVal < KLUB_SOURCE_COUNT) then
                CustomTexts[CTIdx].Source := TKlubSource(SrcVal);
            end
            else if CTPrefix = 'name'    then CustomTexts[CTIdx].Name    := Value
            else if CTPrefix = 'color'   then CustomTexts[CTIdx].Color   := Cardinal(StrToIntDef(Value, $FFFFFF))
            else if CTPrefix = 'x'       then CustomTexts[CTIdx].X       := ParseFloat(Value, 0.0)
            else if CTPrefix = 'y'       then CustomTexts[CTIdx].Y       := ParseFloat(Value, 0.0)
            else if CTPrefix = 'z'       then CustomTexts[CTIdx].Z       := ParseFloat(Value, 0.2)
            else if CTPrefix = 'rx'      then CustomTexts[CTIdx].RX      := ParseFloat(Value, -90.0)
            else if CTPrefix = 'ry'      then CustomTexts[CTIdx].RY      := ParseFloat(Value, 0.0)
            else if CTPrefix = 'rz'      then CustomTexts[CTIdx].RZ      := ParseFloat(Value, 0.0)
            else if CTPrefix = 'scale'   then CustomTexts[CTIdx].Scale   := ParseFloat(Value, CUSTOM_TEXT_DEFAULT_SCALE)
            else if CTPrefix = 'visible' then CustomTexts[CTIdx].Visible := (Value = '1')
            else if CTPrefix = 'groupidx' then CustomTexts[CTIdx].GroupIdx := StrToIntDef(Value, -1);
          end;

          // Группы (fallback из zdbooster.cfg)
          if Key = 'custom_group_count' then
          begin
            GrpCount := StrToIntDef(Value, 0);
            if GrpCount < 0 then GrpCount := 0;
            if GrpCount > 64 then GrpCount := 64;
            SetLength(CustomTextGroups, GrpCount);
            for GrpIdx := 0 to GrpCount - 1 do
            begin
              CustomTextGroups[GrpIdx].Name := 'Group ' + IntToStr(GrpIdx);
              CustomTextGroups[GrpIdx].X := 0.0;
              CustomTextGroups[GrpIdx].Y := 0.0;
              CustomTextGroups[GrpIdx].Z := 0.0;
              CustomTextGroups[GrpIdx].RX := 0.0;
              CustomTextGroups[GrpIdx].RY := 0.0;
              CustomTextGroups[GrpIdx].RZ := 0.0;
              CustomTextGroups[GrpIdx].Scale := 1.0;
              CustomTextGroups[GrpIdx].Expanded := True;
              CustomTextGroups[GrpIdx].AnimProgress := 1.0;
            end;
          end
          else if MatchGrp(Key, GrpIdx, GrpPrefix) and (GrpIdx < Length(CustomTextGroups)) then
          begin
            if      GrpPrefix = 'name'     then CustomTextGroups[GrpIdx].Name     := Value
            else if GrpPrefix = 'x'        then CustomTextGroups[GrpIdx].X        := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'y'        then CustomTextGroups[GrpIdx].Y        := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'z'        then CustomTextGroups[GrpIdx].Z        := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'rx'       then CustomTextGroups[GrpIdx].RX       := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'ry'       then CustomTextGroups[GrpIdx].RY       := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'rz'       then CustomTextGroups[GrpIdx].RZ       := ParseFloat(Value, 0.0)
            else if GrpPrefix = 'scale'    then CustomTextGroups[GrpIdx].Scale    := ParseFloat(Value, 1.0)
            else if GrpPrefix = 'expanded' then CustomTextGroups[GrpIdx].Expanded := (Value = '1');
          end;
        end;
      end;
    end;
    CloseFile(F);

    // Older builds auto-saved seven active effects with no visible controls.
    // Migrate that preset once. Keep custom active configurations intact.
    if not FXProfile and (not Settings.PostFXEnable or
       (Settings.FXAAEnable and Settings.BloomEnable and Settings.TonemapEnable and
        Settings.SharpenEnable and Settings.VignetteEnable and Settings.GrainEnable and
        Settings.SSAOEnable and not Settings.FogEnable and not Settings.DOFEnable)) then begin
      Settings.PostFXEnable:=False;InitPostFXEnable:=False;
      Settings.FXAAEnable:=False;InitFXAAEnable:=False;
      Settings.BloomEnable:=False;InitBloomEnable:=False;
      Settings.TonemapEnable:=False;InitTonemapEnable:=False;
      Settings.SharpenEnable:=False;InitSharpenEnable:=False;
      Settings.VignetteEnable:=False;InitVignetteEnable:=False;
      Settings.GrainEnable:=False;InitGrainEnable:=False;
      Settings.SSAOEnable:=False;InitSSAOEnable:=False;
      Settings.FogEnable:=False;InitFogEnable:=False;
      Settings.DOFEnable:=False;InitDOFEnable:=False;
    end;

    // Валидируем GroupIdx текстов
    for CTIdx := 0 to Length(CustomTexts) - 1 do
      if CustomTexts[CTIdx].GroupIdx >= Length(CustomTextGroups) then
        CustomTexts[CTIdx].GroupIdx := -1;

    // Если что-то выбрано, синхронизируем слайдеры (значения изменились на диске).
    if (CustomTextSelectedIdx >= 0) and (CustomTextSelectedIdx < Length(CustomTexts)) then
      SyncSlidersFromSelected;

    MenuFreecamBaseSpeed := Settings.BasespeedSlider.Value;
    MenuFreecamFastSpeed := Settings.FastspeedSlider.Value;
    MenuFreecamTurnSpeed := Settings.TurnspeedSlider.Value;
    stepforward := Settings.StepForwardSlider.Value;
    maxvisibledistance := Settings.MaxVisibleDistanceSlider.Value;
    newsky := Settings.NewSky;

    SetCameraUnlockEnabled(Settings.MainCamera and Settings.UnlockCamera);
    SetCameraZoomEnabled(Settings.MainCamera and Settings.NewViewAngle);
    SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
    SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);

  except on E: Exception do
    AddToLogFile(EngineLog, 'Ошибка чтения конфига: ' + E.Message);
  end;
end;

// Оптимизированное чтение конфига
procedure LoadConfigThrottled;
var
  CurrentTime: Cardinal;
begin
  // Во время gizmo-drag'а НЕ читаем конфиг. Иначе очередной throttle-tick
  // прочитал бы старые значения с диска и затёр бы то, что пользователь
  // активно тянет мышкой (drag живёт только в RAM до falling edge ЛКМ).
  if GizmoDragging then Exit;

  // То же для UI-слайдеров: во время drag'а значения живут в RAM, а чтение
  // cfg раз в 200 мс даёт микрофризы и может откатить значение к старому.
  if AnyMenuSliderDragging or AnyCustomSliderDragging then Exit;

  // Аналогично — не читаем во время auto-repeat +/? кнопок в DevEditor:
  // их шаги пишутся сразу в массив, а LoadConfig их прочитает обратно с диска
  // (старое значение!) и съест приращение.
  if DevEditorBtnHeldHotspot <> DE_HOT_NONE then Exit;

  CurrentTime := GetTickCount;

  if (CurrentTime - LastConfigReadTime) >= ConfigReadInterval then
  begin
    LastConfigReadTime := CurrentTime;
    if BoosterFileStamp('zdbooster.cfg') <> ConfigFileStamp then
      LoadConfig;
  end;
end;

// Принудительное чтение конфига
procedure LoadConfigForced;
begin
  LoadConfig;
  LastConfigReadTime := GetTickCount;
end;

procedure SaveConfig;
var
  F: TextFile;
  I_SAVE: Integer;
begin
  try
    AssignFile(F, 'zdbooster.cfg');
    Rewrite(F);
    
    // ДОБАВЛЯЕМ СОХРАНЕНИЕ ЯЗЫКА
    WriteLn(F, 'language: ' + IntToStr(Integer(CurrentLanguage)));
    
    // Состояния модулей (0/1)
    if Settings.Freecam then WriteLn(F, 'freecam: 1') else WriteLn(F, 'freecam: 0');
    if Settings.MainCamera then WriteLn(F, 'main_camera: 1') else WriteLn(F, 'main_camera: 0');
    if Settings.MaxVisibleDistance then WriteLn(F, 'max_distance: 1') else WriteLn(F, 'max_distance: 0');
    if Settings.NewSky then WriteLn(F, 'newsky: 1') else WriteLn(F, 'newsky: 0');
    if Settings.NewClubPositions then WriteLn(F, 'new_club_positions: 1') else WriteLn(F, 'new_club_positions: 0');
    WriteLn(F,'ra3_mic: ',Ord(PAEnabled));
    WriteLn(F,'ra3_mic_device: ',PADevice);
    if Settings.RA3Hover then WriteLn(F, 'ra3_hover: 1') else WriteLn(F, 'ra3_hover: 0');
    if Settings.Block160 then WriteLn(F, 'block160: 1') else WriteLn(F, 'block160: 0');
    if Settings.FreecamCollisionEnabled then WriteLn(F, 'freecam_collision: 1') else WriteLn(F, 'freecam_collision: 0');
    WriteLn(F,'freecam_stationary: ',Ord(WorldAnchorEnabled));
    if Settings.FreecamWalkEnabled then WriteLn(F, 'freecam_walk: 1') else WriteLn(F, 'freecam_walk: 0');
    WriteLn(F, 'freecam_control_mode: ' + IntToStr(Settings.FreecamControlMode));
    WriteLn(F, 'collision_disable_key: ' + IntToStr(Settings.CollisionDisableKey));
    if Settings.NewViewAngle then WriteLn(F, 'new_view_angle: 1') else WriteLn(F, 'new_view_angle: 0');
    if Settings.CameraSensitivity then WriteLn(F, 'camera_sensitivity: 1') else WriteLn(F, 'camera_sensitivity: 0');
    if Settings.UnlockCamera then WriteLn(F, 'unlock_camera: 1') else WriteLn(F, 'unlock_camera: 0');
    
    // Чекбоксы дальности
    if Settings.ShowWires then WriteLn(F, 'show_wires: 1') else WriteLn(F, 'show_wires: 0');
    if Settings.ShowDistantModels then WriteLn(F, 'show_distant_models: 1') else WriteLn(F, 'show_distant_models: 0');
    if Settings.ShowTrafficLights then WriteLn(F, 'show_traffic_lights: 1') else WriteLn(F, 'show_traffic_lights: 0');

    // ZDS-Booster: System time override (WORLD-вкладка).
    if Settings.SystemTimeEnable then WriteLn(F, 'system_time: 1') else WriteLn(F, 'system_time: 0');

    // MegaRealism
    if Settings.MegaRealism then WriteLn(F, 'mega_realism: 1') else WriteLn(F, 'mega_realism: 0');
    WriteLn(F,'astro_flags: '+IntToStr(AstroFlags));
    WriteLn(F,'astro_saved: '+IntToStr(Settings.SavedLighting));
    WriteLn(F,'astro_quality: '+IntToStr(AstroQuality));
    WriteLn(F,'astro_range: '+IntToStr(AstroRange));
    WriteLn(F, 'mega_realism_city: ' + IntToStr(Settings.MegaRealismCityIndex));

    // Keep legacy post-processing preferences separate from the lighting panel.

    WriteLn(F,'fx_profile: 1');
    if Settings.PostFXEnable    then WriteLn(F, 'postfx: 1')      else WriteLn(F, 'postfx: 0');
    if Settings.FXAAEnable      then WriteLn(F, 'fxaa: 1')        else WriteLn(F, 'fxaa: 0');
    if Settings.BloomEnable     then WriteLn(F, 'bloom: 1')       else WriteLn(F, 'bloom: 0');
    if Settings.BloomFogSuppress then WriteLn(F, 'bloomfogsuppress: 1') else WriteLn(F, 'bloomfogsuppress: 0');
    if Settings.TonemapEnable   then WriteLn(F, 'tonemap: 1')     else WriteLn(F, 'tonemap: 0');
    if Settings.SharpenEnable   then WriteLn(F, 'sharpen: 1')     else WriteLn(F, 'sharpen: 0');
    if Settings.VignetteEnable  then WriteLn(F, 'vignette: 1')    else WriteLn(F, 'vignette: 0');
    if Settings.GrainEnable     then WriteLn(F, 'grain: 1')       else WriteLn(F, 'grain: 0');
    if Settings.SSAOEnable      then WriteLn(F, 'ssao: 1')        else WriteLn(F, 'ssao: 0');
    if Settings.FogEnable       then WriteLn(F, 'fog: 1')         else WriteLn(F, 'fog: 0');
    if Settings.DOFEnable       then WriteLn(F, 'dof: 1')         else WriteLn(F, 'dof: 0');
    
    // Значения слайдеров
    WriteLn(F, 'basespeed: ' + FormatValue(Settings.BasespeedSlider.Value));
    WriteLn(F, 'fastspeed: ' + FormatValue(Settings.FastspeedSlider.Value));
    WriteLn(F, 'turnspeed: ' + FormatValue(Settings.TurnspeedSlider.Value));
    WriteLn(F, 'stepforward: ' + FormatValue(Settings.StepForwardSlider.Value));
    WriteLn(F, 'maxvisibledistance: ' + IntToStr(Round(Settings.MaxVisibleDistanceSlider.Value)));
    WriteLn(F, 'view_angle: ' + FormatValue(Settings.ViewAngleSlider.Value));
    WriteLn(F, 'camera_sensitivity_value: ' + FormatValue(Settings.CameraSensitivitySlider.Value));
    
    // Глобальный слайдер яркости
    WriteLn(F, 'brightness: ' + FormatValue(Settings.BrightnessSlider.Value));

    // Режим гизмо
    WriteLn(F, 'gizmo_mode: ' + IntToStr(Integer(GizmoMode)));
    WriteLn(F,'gizmo_pos_step: ',GizmoPosIndex);
    WriteLn(F,'gizmo_rot_step: ',GizmoRotIndex);
    WriteLn(F,'gizmo_scale_step: ',GizmoScaleIndex);

    // Кастомные 3D-тексты в кабине РА-3
    WriteLn(F, 'custom_text_count: ' + IntToStr(Length(CustomTexts)));
    for I_SAVE := 0 to Length(CustomTexts) - 1 do
    begin
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_name: '   + CustomTexts[I_SAVE].Name);
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_source: ' + IntToStr(Integer(CustomTexts[I_SAVE].Source)));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_x: ' + FormatValue(CustomTexts[I_SAVE].X));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_y: ' + FormatValue(CustomTexts[I_SAVE].Y));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_z: ' + FormatValue(CustomTexts[I_SAVE].Z));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_rx: ' + FormatValue(CustomTexts[I_SAVE].RX));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_ry: ' + FormatValue(CustomTexts[I_SAVE].RY));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_rz: ' + FormatValue(CustomTexts[I_SAVE].RZ));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_scale: ' + FormatValue(CustomTexts[I_SAVE].Scale));
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_color: ' + IntToStr(Integer(CustomTexts[I_SAVE].Color)));
      if CustomTexts[I_SAVE].Visible then
        WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_visible: 1')
      else
        WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_visible: 0');
      WriteLn(F, 'ct' + IntToStr(I_SAVE) + '_groupidx: ' + IntToStr(CustomTexts[I_SAVE].GroupIdx));
    end;

    // Группы кастомных текстов
    WriteLn(F, 'custom_group_count: ' + IntToStr(Length(CustomTextGroups)));
    for I_SAVE := 0 to Length(CustomTextGroups) - 1 do
    begin
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_name: '     + CustomTextGroups[I_SAVE].Name);
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_x: '        + FormatValue(CustomTextGroups[I_SAVE].X));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_y: '        + FormatValue(CustomTextGroups[I_SAVE].Y));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_z: '        + FormatValue(CustomTextGroups[I_SAVE].Z));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_rx: '       + FormatValue(CustomTextGroups[I_SAVE].RX));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_ry: '       + FormatValue(CustomTextGroups[I_SAVE].RY));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_rz: '       + FormatValue(CustomTextGroups[I_SAVE].RZ));
      WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_scale: '    + FormatValue(CustomTextGroups[I_SAVE].Scale));
      if CustomTextGroups[I_SAVE].Expanded then
        WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_expanded: 1')
      else
        WriteLn(F, 'grp' + IntToStr(I_SAVE) + '_expanded: 0');
    end;

    CloseFile(F);
    // Свою же запись не перечитываем в LoadConfigThrottled.
    ConfigFileStamp := BoosterFileStamp('zdbooster.cfg');
  except
    on E: Exception do
    begin
      try CloseFile(F); except end;
      AddToLogFile(EngineLog, 'Ошибка сохранения конфига (CheatMenu): ' + E.Message);
    end;
  end;

  // Зеркалим CustomTexts в per-loco файл data\<folder>\<num>\raildriver\custom_texts.cfg
  // Это основной store: при смене кабины оттуда же подгружается. Глобальный
  // zdbooster.cfg остаётся как fallback / общая конфигурация бустера.
  try
    SaveCustomTextsForCurrentLoco;
  except
    // Не валим SaveConfig из-за per-loco файла.
  end;

  // Аналогично — сохраняем 3D-картинки в custom_images.cfg.
  try
    SaveCustomImagesToFile(GetCustomImagesConfigPath);
  except
    // Не валим SaveConfig.
  end;
end;

// Применение патча КЛУБ
procedure ApplyClubPositionsPatch;
var
  OldProtect: Cardinal;
  i: Integer;
begin
  if ClubPositionsPatched then Exit;
  
  try
    AddToLogFile(EngineLog, 'Применяем КЛУБ патч...');
    
    // Speed X
    if VirtualProtect(Pointer(SpeedXAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(SpeedXAddr + i)^ := NewSpeedXValue[i];
      VirtualProtect(Pointer(SpeedXAddr), 4, OldProtect, OldProtect);
    end;
    
    // Allowed Speed
    if VirtualProtect(Pointer(AllowedSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(AllowedSpeedAddr + i)^ := NewAllowedSpeedValue[i];
      VirtualProtect(Pointer(AllowedSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Shunting Speed
    if VirtualProtect(Pointer(ShuntingSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(ShuntingSpeedAddr + i)^ := NewShuntingSpeedValue[i];
      VirtualProtect(Pointer(ShuntingSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Train Speed
    if VirtualProtect(Pointer(TrainSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(TrainSpeedAddr + i)^ := NewTrainSpeedValue[i];
      VirtualProtect(Pointer(TrainSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Time
    if VirtualProtect(Pointer(TimeAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(TimeAddr + i)^ := NewTimeValue[i];
      VirtualProtect(Pointer(TimeAddr), 4, OldProtect, OldProtect);
    end;
    
    // Number Accel
    if VirtualProtect(Pointer(NumberAccelAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(NumberAccelAddr + i)^ := NewNumberAccelValue[i];
      VirtualProtect(Pointer(NumberAccelAddr), 4, OldProtect, OldProtect);
    end;
    
    // Reverse
    if VirtualProtect(Pointer(ReverseAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(ReverseAddr + i)^ := NewReverseValue[i];
      VirtualProtect(Pointer(ReverseAddr), 4, OldProtect, OldProtect);
    end;
    
    // Additional
    if VirtualProtect(Pointer(AdditionalAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(AdditionalAddr + i)^ := NewAdditionalValue[i];
      VirtualProtect(Pointer(AdditionalAddr), 4, OldProtect, OldProtect);
    end;
    
    // Radius (10 байт)
    if VirtualProtect(Pointer(RadiusAddr), 10, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 9 do
        PByte(RadiusAddr + i)^ := NewRadiusValue[i];
      VirtualProtect(Pointer(RadiusAddr), 10, OldProtect, OldProtect);
    end;
    
    ClubPositionsPatched := True;
    AddToLogFile(EngineLog, 'КЛУБ патч успешно применен');
    
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Ошибка применения КЛУБ патча: ' + E.Message);
      ClubPositionsPatched := False;
    end;
  end;
end;

// Восстановление КЛУБ патча
procedure RemoveClubPositionsPatch;
var
  OldProtect: Cardinal;
  i: Integer;
begin
  if not ClubPositionsPatched then Exit;
  
  try
    AddToLogFile(EngineLog, 'Восстанавливаем оригинальные значения КЛУБ...');
    
    // Speed X
    if VirtualProtect(Pointer(SpeedXAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(SpeedXAddr + i)^ := OrigSpeedXValue[i];
      VirtualProtect(Pointer(SpeedXAddr), 4, OldProtect, OldProtect);
    end;
    
    // Allowed Speed
    if VirtualProtect(Pointer(AllowedSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(AllowedSpeedAddr + i)^ := OrigAllowedSpeedValue[i];
      VirtualProtect(Pointer(AllowedSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Shunting Speed
    if VirtualProtect(Pointer(ShuntingSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(ShuntingSpeedAddr + i)^ := OrigShuntingSpeedValue[i];
      VirtualProtect(Pointer(ShuntingSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Train Speed
    if VirtualProtect(Pointer(TrainSpeedAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(TrainSpeedAddr + i)^ := OrigTrainSpeedValue[i];
      VirtualProtect(Pointer(TrainSpeedAddr), 4, OldProtect, OldProtect);
    end;
    
    // Time
    if VirtualProtect(Pointer(TimeAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(TimeAddr + i)^ := OrigTimeValue[i];
      VirtualProtect(Pointer(TimeAddr), 4, OldProtect, OldProtect);
    end;
    
    // Number Accel
    if VirtualProtect(Pointer(NumberAccelAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(NumberAccelAddr + i)^ := OrigNumberAccelValue[i];
      VirtualProtect(Pointer(NumberAccelAddr), 4, OldProtect, OldProtect);
    end;
    
    // Reverse
    if VirtualProtect(Pointer(ReverseAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(ReverseAddr + i)^ := OrigReverseValue[i];
      VirtualProtect(Pointer(ReverseAddr), 4, OldProtect, OldProtect);
    end;
    
    // Additional
    if VirtualProtect(Pointer(AdditionalAddr), 4, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 3 do
        PByte(AdditionalAddr + i)^ := OrigAdditionalValue[i];
      VirtualProtect(Pointer(AdditionalAddr), 4, OldProtect, OldProtect);
    end;
    
    // Radius (10 байт)
    if VirtualProtect(Pointer(RadiusAddr), 10, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      for i := 0 to 9 do
        PByte(RadiusAddr + i)^ := OrigRadiusValue[i];
      VirtualProtect(Pointer(RadiusAddr), 10, OldProtect, OldProtect);
    end;
    
    ClubPositionsPatched := False;
    AddToLogFile(EngineLog, 'КЛУБ патч успешно удален, оригинальные значения восстановлены');
    
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Ошибка восстановления КЛУБ патча: ' + E.Message);
    end;
  end;
end;

// Применение меню патча
procedure ApplyMenuPatch;
var
  OldProtect: Cardinal;
  BytesWritten: Cardinal;
  NopBytes: array[0..4] of Byte;
begin
  if MenuCallPatched then Exit;
  
  try
    AddToLogFile(EngineLog, 'Применяем меню патч...');
    
    if not ReadProcessMemory(GetCurrentProcess, Pointer(MenuCallAddr), @OrigMenuCallBytes[0], 5, BytesWritten) then
    begin
      AddToLogFile(EngineLog, 'Ошибка чтения оригинальных байтов меню патча');
      Exit;
    end;
    
    NopBytes[0] := $90;
    NopBytes[1] := $90;
    NopBytes[2] := $90;
    NopBytes[3] := $90;
    NopBytes[4] := $90;
    
    if VirtualProtect(Pointer(MenuCallAddr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(MenuCallAddr), @NopBytes[0], 5, BytesWritten) then
      begin
        MenuCallPatched := True;
        AddToLogFile(EngineLog, 'Меню патч успешно применен');
      end
      else
        AddToLogFile(EngineLog, 'Ошибка записи меню патча');
      VirtualProtect(Pointer(MenuCallAddr), 5, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись меню патча');
    
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Исключение при применении меню патча: ' + E.Message);
      MenuCallPatched := False;
    end;
  end;
end;

procedure RemoveMenuPatch;
var
  OldProtect: Cardinal;
  BytesWritten: Cardinal;
begin
  if not MenuCallPatched then Exit;
  
  try
    AddToLogFile(EngineLog, 'Восстанавливаем меню патч...');
    
    if VirtualProtect(Pointer(MenuCallAddr), 5, PAGE_EXECUTE_READWRITE, OldProtect) then
    begin
      if WriteProcessMemory(GetCurrentProcess, Pointer(MenuCallAddr), @OrigMenuCallBytes[0], 5, BytesWritten) then
      begin
        MenuCallPatched := False;
        AddToLogFile(EngineLog, 'Меню патч успешно восстановлен');
      end
      else
        AddToLogFile(EngineLog, 'Ошибка восстановления меню патча');
      VirtualProtect(Pointer(MenuCallAddr), 5, OldProtect, OldProtect);
    end
    else
      AddToLogFile(EngineLog, 'Ошибка получения прав на запись при восстановлении меню патча');
    
  except
    on E: Exception do
    begin
      AddToLogFile(EngineLog, 'Исключение при восстановлении меню патча: ' + E.Message);
    end;
  end;
end;

// Функция трансформации координат с поворотом
// Монотонные часы высокого разрешения для анимаций меню (секунды).
var
  MenuClockFreq: Int64 = 0;

function MenuClockSeconds: Double;
var
  Counter: Int64;
begin
  if MenuClockFreq = 0 then
    if not QueryPerformanceFrequency(MenuClockFreq) then
      MenuClockFreq := -1;
  if (MenuClockFreq > 0) and QueryPerformanceCounter(Counter) then
    Result := Counter / MenuClockFreq
  else
    Result := GetTickCount / 1000.0;
end;

procedure AnimateWindow(var Win: TWindow; DeltaTime: Single; CanAnimate: Boolean; Progress: Single; CenterX, CenterY: Integer);
const
  POS_SPEED  = 10.0;
  FADE_SPEED = 7.0;
  SCALE_SPEED = 11.0;
  ROT_SPEED  = 9.0;
  TY_SPEED   = 9.0;
  DRAG_SPEED = 14.0;
begin
  // Approach() = 1-exp(-speed*dt): та же «скорость» на 60 и на 240 Гц и
  // без перелёта цели на просадках FPS (раньше x += d*speed*dt).
  if CanAnimate then
  begin
    Win.Alpha := Approach(Win.Alpha, Win.TargetAlpha, FADE_SPEED, DeltaTime);
    Win.Scale := Approach(Win.Scale, Win.TargetScale, SCALE_SPEED, DeltaTime);
    Win.Rotation := Approach(Win.Rotation, Win.TargetRotation, ROT_SPEED, DeltaTime);
    Win.TranslateY := Approach(Win.TranslateY, Win.TargetTranslateY, TY_SPEED, DeltaTime);
    Win.TransformProgress := Approach(Win.TransformProgress, Win.TargetTransformProgress, POS_SPEED, DeltaTime);
    Win.ShadowIntensity := Approach(Win.ShadowIntensity, Win.TargetShadowIntensity, FADE_SPEED, DeltaTime);
  end;
  // Ширина при перетаскивании анимируется всегда, независимо от SpawnDelay
  Win.DragWidthExpansion := Approach(Win.DragWidthExpansion, Win.TargetDragWidthExpansion, DRAG_SPEED, DeltaTime);
  // Позиция (центр -> финальная) движется по общему MenuAnimationProgress
  if not Win.IsDragging then
  begin
    Win.X := Round(CenterX + (Win.OriginalX - CenterX) * Progress);
    Win.Y := Round(CenterY + (Win.OriginalY - CenterY) * Progress);
  end;
end;

// Forward — реализация ниже у DrawModernCheckbox/Toggle вместе с другими
// helpers; UpdateAnimations должна вызвать PaperDragTick на каждом кадре.
procedure PaperDragTick(var Win: TWindow); forward;

// Плавное приближение секции к 0/1 (expand/collapse). Скорость та же, что
// была у ручных копий этого кода (5.0/сек), плюс ease при отрисовке.
procedure AnimateSection(var Section: TExpandableSection; DeltaTime: Single);
begin
  if Section.Expanded then
    Section.AnimProgress := Section.AnimProgress + 5.0 * DeltaTime
  else
    Section.AnimProgress := Section.AnimProgress - 5.0 * DeltaTime;
  if Section.AnimProgress < 0 then Section.AnimProgress := 0;
  if Section.AnimProgress > 1 then Section.AnimProgress := 1;
end;

procedure UpdateAnimations;
var
  CurrentTime: Double;
  DeltaTime: Single;
  CenterX, CenterY: Integer;
begin
  CurrentTime := MenuClockSeconds;
  if LastFrameTime = 0 then LastFrameTime := CurrentTime;

  DeltaTime := CurrentTime - LastFrameTime;
  if DeltaTime < 0 then DeltaTime := 0;
  if DeltaTime > 0.1 then DeltaTime := 0.1;
  LastFrameTime := CurrentTime;
  FrameDeltaTime := DeltaTime;

  if PendingApply and ((GetTickCount - LastApplyTime) >= ApplyInterval) then
    ApplySettingsThrottled;

  // Таймер для каскада появления окон: растёт во время открытия, сбрасывается при закрытии
  if MenuVisible then
  begin
    MenuOpenTimer := MenuOpenTimer + DeltaTime;
    if MenuOpenTimer > 10.0 then MenuOpenTimer := 10.0;
  end
  else
    MenuOpenTimer := 0.0;

  // === АНИМАЦИЯ ОБЩЕГО СОСТОЯНИЯ МЕНЮ ===
  MenuAnimationProgress := Approach(MenuAnimationProgress, MenuTargetProgress, MenuAnimationSpeed, DeltaTime);

  CenterX := InitResX div 2;
  CenterY := InitResY div 2;

  // Paper-drag: гасим velocity и обновляем TargetRotation КАЖДЫЙ кадр —
  // даже если курсор не двигается (WM_MOUSEMOVE не приходит). Без этого
  // окно "залипало" под углом до следующего движения.
  PaperDragTick(RenderWindow);
  PaperDragTick(WorldWindow);
  PaperDragTick(LocomotiveWindow);
  PaperDragTick(MenuWindow);

  // При открытии окно начинает анимацию только после своего SpawnDelay; при закрытии — все сразу
  AnimateWindow(RenderWindow,     DeltaTime, (not MenuVisible) or (MenuOpenTimer >= RenderWindow.SpawnDelay),     MenuAnimationProgress, CenterX, CenterY);
  AnimateWindow(WorldWindow,      DeltaTime, (not MenuVisible) or (MenuOpenTimer >= WorldWindow.SpawnDelay),      MenuAnimationProgress, CenterX, CenterY);
  AnimateWindow(LocomotiveWindow, DeltaTime, (not MenuVisible) or (MenuOpenTimer >= LocomotiveWindow.SpawnDelay), MenuAnimationProgress, CenterX, CenterY);
  AnimateWindow(MenuWindow,       DeltaTime, (not MenuVisible) or (MenuOpenTimer >= MenuWindow.SpawnDelay),       MenuAnimationProgress, CenterX, CenterY);
  
  // Анимация секций
  AnimateSection(Settings.FreecamSection, DeltaTime);
  AnimateSection(Settings.MainCameraSection, DeltaTime);
  AnimateSection(Settings.MaxVisibleDistanceSection, DeltaTime);
  AnimateSection(Settings.PostFXSection, DeltaTime);
  AnimateSection(Settings.SkyFXSection, DeltaTime);
  AnimateSection(Settings.DeveloperSection, DeltaTime);
  AnimateSection(Settings.FreeWalkSection, DeltaTime);
  AnimateSection(Settings.NewSkySection, DeltaTime);
  AnimateSection(Settings.WeatherSection, DeltaTime);
end;

procedure InitCheatMenu; stdcall;
begin
  FillChar(Settings, SizeOf(Settings), 0);

  // ZDS-Booster: seed Visual tab state from engine globals.
  Settings.FXAAEnable := InitFXAAEnable;
  Settings.BloomEnable := InitBloomEnable;
  Settings.BloomFogSuppress := InitBloomFogSuppress;
  // Seed system-time toggle from its global.
  Settings.SystemTimeEnable := InitSystemTimeEnable;
  // PostFX (Phase 1 + Phase 2) — seed from Variables.pas defaults.
  Settings.PostFXEnable    := InitPostFXEnable;
  Settings.TonemapEnable   := InitTonemapEnable;
  Settings.SharpenEnable   := InitSharpenEnable;
  Settings.VignetteEnable  := InitVignetteEnable;
  Settings.GrainEnable     := InitGrainEnable;
  Settings.SSAOEnable      := InitSSAOEnable;
  Settings.FogEnable       := InitFogEnable;
  Settings.DOFEnable       := InitDOFEnable;

  // Инициализация ГЛОБАЛЬНОГО слайдера яркости
  Settings.BrightnessSlider.Value := 0.0;
  Settings.BrightnessSlider.MinValue := 0.0;
  Settings.BrightnessSlider.MaxValue := 255.0;
  Settings.BrightnessSlider.HoverProgress := 0.0;
  
  // Инициализация слайдеров FREECAM
  Settings.BasespeedSlider.Value := 0.01;
  Settings.BasespeedSlider.MinValue := 0.01;
  Settings.BasespeedSlider.MaxValue := 1.00;
  Settings.BasespeedSlider.HoverProgress := 0.0;
  
  Settings.FastspeedSlider.Value := 1.5;
  Settings.FastspeedSlider.MinValue := 0.01;
  Settings.FastspeedSlider.MaxValue := 2.0;
  Settings.FastspeedSlider.HoverProgress := 0.0;
  
  Settings.TurnspeedSlider.Value := 1.5;
  Settings.TurnspeedSlider.MinValue := 0.01;
  Settings.TurnspeedSlider.MaxValue := 2.0;
  Settings.TurnspeedSlider.HoverProgress := 0.0;
  
  Settings.StepForwardSlider.Value := 0.5;
  Settings.StepForwardSlider.MinValue := 0.01;
  Settings.StepForwardSlider.MaxValue := 1.0;
  Settings.StepForwardSlider.HoverProgress := 0.0;
  
  Settings.MaxVisibleDistanceSlider.Value := 1200;
  Settings.MaxVisibleDistanceSlider.MinValue := 800;
  // Расширили потолок до 6000м: бустер патчит обе fcomp-инструкции culling'а
  // по $4942CC (700м), плюс перезаписывает константы для проводов / дальних
  // моделей / светофоров. Реально 6000м не «купол» с одного фрейма даст
  // — упрётся ещё в фог/skybox, если есть. Юзер сам подберёт значение.
  Settings.MaxVisibleDistanceSlider.MaxValue := 6000;
  Settings.MaxVisibleDistanceSlider.HoverProgress := 0.0;
  
  // Слайдер угла обзора
  Settings.ViewAngleSlider.Value := 3.0;
  Settings.ViewAngleSlider.MinValue := 0.0;
  Settings.ViewAngleSlider.MaxValue := 7.0;
  Settings.ViewAngleSlider.HoverProgress := 0.0;
  
  // Слайдер чувствительности камеры
  Settings.CameraSensitivitySlider.Value := 5.0;
  Settings.CameraSensitivitySlider.MinValue := 1.0;
  Settings.CameraSensitivitySlider.MaxValue := 9.0;
  Settings.CameraSensitivitySlider.HoverProgress := 0.0;

  // Слайдеры редактора кастомных 3D-текстов
  InitCustomTextSliders;
  SetLength(CustomTexts, 0);
  SetLength(CustomTextGroups, 0);
  CustomTextSelectedIdx := -1;
  CustomGroupSelectedIdx := -1;

  // Определение версии ZDSimulator
  if ZDSVersion = 0 then
    ZDSVersion := DetectZDSVersion;

  // Адреса для угла обзора
  if ZDSVersion = 54 then
  begin
    ViewAngleNopAddr2 := $00707500;
    ViewAngleNopAddr1 := $007075BD;
    ViewAngleSliderAddr := $0049971C;
  end else
  begin
    ViewAngleNopAddr1 := $723909;
    ViewAngleNopAddr2 := $72384C;
    ViewAngleSliderAddr := $725C1C;
  end;

  // Адрес для чувствительности камеры
  if ZDSVersion = 54 then
    CameraSensitivityAddr := $007066AC
  else
    CameraSensitivityAddr := $7229F8;

  // Читаем оригинальные значения
  ReadOriginalViewAngleValues;
  ReadOriginalCameraSensitivityValues;

  // Применяем патчи если нужно
  if Settings.MainCamera and Settings.NewViewAngle then
    ApplyViewAnglePatch;

  if Settings.MainCamera and Settings.CameraSensitivity then
    ApplyCameraSensitivity;

  // Sync freecam globals
  FreecamControlMode := Settings.FreecamControlMode;
  FreecamCollisionDisableKey := Settings.CollisionDisableKey;
  MenuFreecamBaseSpeed := Settings.BasespeedSlider.Value;
  MenuFreecamFastSpeed := Settings.FastspeedSlider.Value;
  MenuFreecamTurnSpeed := Settings.TurnspeedSlider.Value;

  stepforward := Settings.StepForwardSlider.Value;
  maxvisibledistance := Settings.MaxVisibleDistanceSlider.Value;

  // Инициализация адресов
  SpeedXAddr := $00400000 + $84B2B;
  AllowedSpeedAddr := $00400000 + $84D25;
  ShuntingSpeedAddr := $00400000 + $853C6;
  TrainSpeedAddr := $00400000 + $853E0;
  TimeAddr := $00400000 + $854B1;
  NumberAccelAddr := $00400000 + $85979;
  ReverseAddr := $00400000 + $84CA3;
  AdditionalAddr := $00400000 + $85630;
  RadiusAddr := $00400000 + $85F40;

  if ZDSVersion = 54 then
  begin
    SpeedXAddr := $00485FE7;
    AllowedSpeedAddr := $004861E1;
    ShuntingSpeedAddr := $00486882;
    TrainSpeedAddr := $0048689C;
    TimeAddr := $0048696D;
    NumberAccelAddr := $00486E35;
    ReverseAddr := $0048615F;
    AdditionalAddr := $00486AEC;
    RadiusAddr := $004873FC;
  end;
  
  if ZDSVersion = 54 then
    MenuCallAddr := $007270B2
  else
    MenuCallAddr := $743B9E;
  
  // Адреса освещения
  if ZDSVersion = 54 then
  begin
    MainLightAddr := $00483CE4;
    AdditionalLightAddr := $00483CEC;
    SunOrbitAddr := $00495890;
    SunHeightAddr := $00483CF0;
  end else
  begin
    MainLightAddr := $4942AC;
    AdditionalLightAddr := $4942B4;
    SunOrbitAddr := $4942CC;
    SunHeightAddr := $4942B8;
  end;
  
  // Адреса дальности
  if ZDSVersion = 54 then
  begin
    WireAddrs[0] := $00495A0C;
    WireAddrs[1] := $00495A18;
    DistantModelAddr := $00495970;
    TrafficLightAddrs[0] := $0048F058;
    TrafficLightAddrs[1] := $0048F0D8;
    TrafficLightAddrs[2] := $0048F05C;
  end else
  begin
    WireAddrs[0] := $494408;
    WireAddrs[1] := $494414;
    DistantModelAddr := $494358;
    TrafficLightAddrs[0] := $48DB9C;
    TrafficLightAddrs[1] := $48DC1C;
    TrafficLightAddrs[2] := $48DBA0;
  end;
  
  // Читаем оригинальные значения
  ReadOriginalLightingValues;
  ReadOriginalDistanceValues;
  
  // Применяем патчи если нужно
  if Settings.NewClubPositions then
    ApplyClubPositionsPatch;
    
  if Settings.MaxVisibleDistance then
    ApplyDistanceSettings;

  LoadConfig;

  SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
  SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);

  // Инициализация окон с transform анимацией
  RenderWindow.Title := LanguageTexts[CurrentLanguage].RenderTitle;
  RenderWindow.X := 50;
  RenderWindow.Y := 70;
  RenderWindow.Width := 310;
  RenderWindow.OriginalWidth := 310;
  RenderWindow.Height := 120;
  RenderWindow.Alpha := 0.0;
  RenderWindow.TargetAlpha := 1.0;
  RenderWindow.OriginalX := 50;
  RenderWindow.OriginalY := 70;
  RenderWindow.Scale := 0.3;
  RenderWindow.TargetScale := 1.0;
  RenderWindow.TransformProgress := 0.0;
  RenderWindow.TargetTransformProgress := 1.0;
  RenderWindow.Rotation := 0.0;
  RenderWindow.TargetRotation := 0.0;
  RenderWindow.TranslateY := -200.0;
  RenderWindow.TargetTranslateY := 0.0;
  RenderWindow.DragWidthExpansion := 0.0;
  RenderWindow.TargetDragWidthExpansion := 0.0;
  RenderWindow.ShadowIntensity := 0.8;
  RenderWindow.TargetShadowIntensity := 0.8;
  RenderWindow.SpawnDelay := 0.0;
  
  WorldWindow.Title := LanguageTexts[CurrentLanguage].WorldTitle;
  WorldWindow.X := 440;
  WorldWindow.Y := 70;
  WorldWindow.Width := 310;
  WorldWindow.OriginalWidth := 310;
  WorldWindow.Height := 170;
  WorldWindow.Alpha := 0.0;
  WorldWindow.TargetAlpha := 1.0;
  WorldWindow.OriginalX := 440;
  WorldWindow.OriginalY := 70;
  WorldWindow.Scale := 0.3;
  WorldWindow.TargetScale := 1.0;
  WorldWindow.TransformProgress := 0.0;
  WorldWindow.TargetTransformProgress := 1.0;
  WorldWindow.Rotation := 0.0;
  WorldWindow.TargetRotation := 0.0;
  WorldWindow.TranslateY := -150.0;
  WorldWindow.TargetTranslateY := 0.0;
  WorldWindow.DragWidthExpansion := 0.0;
  WorldWindow.TargetDragWidthExpansion := 0.0;
  WorldWindow.ShadowIntensity := 0.8;
  WorldWindow.TargetShadowIntensity := 0.8;
  WorldWindow.SpawnDelay := 0.1;
  
  LocomotiveWindow.Title := LanguageTexts[CurrentLanguage].LocomotiveTitle;
  LocomotiveWindow.X := 830;
  LocomotiveWindow.Y := 70;
  LocomotiveWindow.Width := 310;
  LocomotiveWindow.OriginalWidth := 310;
  LocomotiveWindow.Height := 100;
  LocomotiveWindow.Alpha := 0.0;
  LocomotiveWindow.TargetAlpha := 1.0;
  LocomotiveWindow.OriginalX := 830;
  LocomotiveWindow.OriginalY := 70;
  LocomotiveWindow.Scale := 0.3;
  LocomotiveWindow.TargetScale := 1.0;
  LocomotiveWindow.TransformProgress := 0.0;
  LocomotiveWindow.TargetTransformProgress := 1.0;
  LocomotiveWindow.Rotation := 0.0;
  LocomotiveWindow.TargetRotation := 0.0;
  LocomotiveWindow.TranslateY := -100.0;
  LocomotiveWindow.TargetTranslateY := 0.0;
  LocomotiveWindow.DragWidthExpansion := 0.0;
  LocomotiveWindow.TargetDragWidthExpansion := 0.0;
  LocomotiveWindow.ShadowIntensity := 0.8;
  LocomotiveWindow.TargetShadowIntensity := 0.8;
  LocomotiveWindow.SpawnDelay := 0.2;
  
  MenuWindow.Title := LanguageTexts[CurrentLanguage].MenuTitle;
  MenuWindow.X := 1220;
  MenuWindow.Y := 70;
  MenuWindow.Width := 320;
  MenuWindow.OriginalWidth := 320;
  MenuWindow.Height := 200;
  MenuWindow.Alpha := 0.0;
  MenuWindow.TargetAlpha := 1.0;
  MenuWindow.OriginalX := 1220;
  MenuWindow.OriginalY := 70;
  MenuWindow.Scale := 0.3;
  MenuWindow.TargetScale := 1.0;
  MenuWindow.TransformProgress := 0.0;
  MenuWindow.TargetTransformProgress := 1.0;
  MenuWindow.Rotation := 0.0;
  MenuWindow.TargetRotation := 0.0;
  MenuWindow.TranslateY := -250.0;
  MenuWindow.TargetTranslateY := 0.0;
  MenuWindow.DragWidthExpansion := 0.0;
  MenuWindow.TargetDragWidthExpansion := 0.0;
  MenuWindow.ShadowIntensity := 0.8;
  MenuWindow.TargetShadowIntensity := 0.8;
  MenuWindow.SpawnDelay := 0.3;
end;

// Apple-style chevron button (? collapsed / ? expanded)
procedure DrawModernExpandButton(X, Y: Integer; Expanded: Boolean; Alpha: Integer; HoverProgress: Single = 0.0);
var
  CenterX, CenterY: Integer;
  IconColor: Integer;
begin
  CenterX := X + BUTTON_SIZE div 2;
  CenterY := Y + BUTTON_SIZE div 2;

  IconColor := LerpColor(COLOR_SECONDARY_LABEL, COLOR_PRIMARY, HoverProgress);

  if Expanded then
  begin
    // Chevron down: ?
    DrawLine2D(CenterX - 5, CenterY - 2, CenterX, CenterY + 3, IconColor, Alpha, 2.0, True);
    DrawLine2D(CenterX, CenterY + 3, CenterX + 5, CenterY - 2, IconColor, Alpha, 2.0, True);
  end
  else
  begin
    // Chevron right: ?
    DrawLine2D(CenterX - 2, CenterY - 5, CenterX + 3, CenterY, IconColor, Alpha, 2.0, True);
    DrawLine2D(CenterX + 3, CenterY, CenterX - 2, CenterY + 5, IconColor, Alpha, 2.0, True);
  end;
end;

// Универсальный hover-detection с плавной анимацией. Возвращает 0..1:
// 1.0 когда курсор уже какое-то время внутри прямоугольника (X, Y, W, H).
// Координаты курсора — глобальные MoveXcoord / MoveYcoord (screen-space),
// те же, что используют гизмо и DrawPostFXToggles.
//
// Раньше hover был бинарным (0/1) и подсветка «щёлкала». Теперь для
// каждого прямоугольника в маленьком кэше хранится своё значение, которое
// экспоненциально догоняет цель — ~80 мс на полный переход. Ключ кэша —
// сам прямоугольник: у неподвижных элементов он стабилен между кадрами.
type
  THoverSlot = record
    Key: Int64;
    Value: Single;
    LastFrame: Cardinal;
  end;

const
  HOVER_SLOT_COUNT = 96;
  HOVER_SPEED      = 22.0;
  TOGGLE_SPEED     = 16.0;
  HOVER_TAG_HOVER  = 0;
  HOVER_TAG_TOGGLE = 1;

var
  HoverSlots: array[0..HOVER_SLOT_COUNT - 1] of THoverSlot;
  HoverFrame: Cardinal = 1;

// Анимированное значение 0..1, привязанное к прямоугольнику (X,Y,W,H) и
// тегу. Первое появление — InitValue, далее экспоненциально к Target.
// Кэш на HOVER_SLOT_COUNT слотов; вытесняется самый давно не использованный.
function SmoothValue(Tag, X, Y, W, H: Integer; Target, InitValue, Speed: Single): Single;
var
  I, Slot, Oldest: Integer;
  Key: Int64;
begin
  Key := (Int64(Tag and $F) shl 60) or (Int64(X and $FFFF) shl 44) or
         (Int64(Y and $FFFF) shl 28) or (Int64(W and $3FFF) shl 14) or
         Int64(H and $3FFF);
  Slot := -1;
  Oldest := 0;
  for I := 0 to HOVER_SLOT_COUNT - 1 do
  begin
    if (HoverSlots[I].LastFrame <> 0) and (HoverSlots[I].Key = Key) then
    begin
      Slot := I;
      Break;
    end;
    if HoverSlots[I].LastFrame < HoverSlots[Oldest].LastFrame then
      Oldest := I;
  end;

  if Slot < 0 then
  begin
    Slot := Oldest;
    HoverSlots[Slot].Key := Key;
    HoverSlots[Slot].Value := InitValue;
  end
  else if HoverSlots[Slot].LastFrame <> HoverFrame then
    HoverSlots[Slot].Value := Approach(HoverSlots[Slot].Value, Target,
      Speed, FrameDeltaTime);

  HoverSlots[Slot].LastFrame := HoverFrame;
  Result := HoverSlots[Slot].Value;
end;

function HoverFor(X, Y, W, H: Integer): Single;
var
  MX, MY: Integer;
  Target: Single;
begin
  MX := Round(MoveXcoord);
  MY := Round(MoveYcoord);
  if (MX >= X) and (MX < X + W) and (MY >= Y) and (MY < Y + H) then
    Target := 1.0
  else
    Target := 0.0;
  Result := SmoothValue(HOVER_TAG_HOVER, X, Y, W, H, Target, 0.0, HOVER_SPEED);
end;

function ClampF(V, A, B: Single): Single;
begin
  if V < A then Result := A
  else if V > B then Result := B
  else Result := V;
end;

// "Paper drag" rotation: окно отстаёт в наклоне за курсором, как лист
// бумаги, который держишь сверху и тянешь в сторону.
//
// Логика разнесена на два хука:
//
//   * PaperDragOnMouseMove(Win, X) — вызывается на WM_MOUSEMOVE при
//     активном drag'е. Накапливает мгновенную velocity курсора в
//     Win.DragVelX (с инжекцией свежего DeltaX поверх остатка предыдущей
//     велосити, чтобы быстрые рывки сразу давали большой угол).
//
//   * PaperDragTick(Win) — вызывается каждый кадр в UpdateAnimations.
//     Затухает Win.DragVelX (per-frame damping) и переписывает
//     Win.TargetRotation. Это критично: WM_MOUSEMOVE приходит только
//     когда курсор реально двигается, а нам нужно гасить наклон даже
//     при неподвижном курсоре, иначе окно остаётся "залипшим" под
//     углом до следующего движения.
//
// PAPER_VEL_GAIN     — сколько радиан угла на 1 единицу velocity
// PAPER_VEL_DAMP     — per-frame retention (0..1)
// PAPER_ROT_LIMIT    — максимальный угол в радианах (~20°)
const
  PAPER_VEL_GAIN  = 0.02;
  PAPER_VEL_DAMP  = 0.82;
  PAPER_ROT_LIMIT = 0.35;

procedure PaperDragOnMouseMove(var Win: TWindow; CursorX: Integer);
var
  DeltaX: Integer;
begin
  DeltaX := CursorX - Win.PrevDragX;
  Win.PrevDragX := CursorX;
  // Прибавляем новый дельта поверх существующей velocity — рывок сразу
  // даёт большой угол, повторные рывки в одну сторону усиливают эффект.
  Win.DragVelX := Win.DragVelX + DeltaX;
  // Чтобы рывки не уходили в бесконечность, сразу обрезаем по разумному
  // потолку (effectively limits per-event impact).
  if Win.DragVelX >  60.0 then Win.DragVelX :=  60.0;
  if Win.DragVelX < -60.0 then Win.DragVelX := -60.0;
end;

procedure PaperDragTick(var Win: TWindow);
begin
  if Win.IsDragging then
  begin
    Win.DragVelX := Win.DragVelX * PAPER_VEL_DAMP;
    Win.TargetRotation := ClampF(Win.DragVelX * PAPER_VEL_GAIN,
                                 -PAPER_ROT_LIMIT, PAPER_ROT_LIMIT);
  end
  else
  begin
    Win.DragVelX := 0.0;
  end;
end;

// Checkbox: скруглённый квадрат 18x18 (заливка + галочка когда включён).
procedure DrawModernCheckbox(X, Y: Integer; Text: string; Checked: Boolean; Alpha: Integer; HoverProgress: Single = 0.0);
const
  SZ = 18;
var
  CX, CY: Integer;
  TextColor: Integer;
begin
  CX := X + SZ div 2;
  CY := Y + SZ div 2;

  if Checked then
  begin
    DrawRoundRect2D(X, Y, SZ, SZ, 5,
      LerpColor(COLOR_PRIMARY, COLOR_PRIMARY_HOVER, HoverProgress), Alpha);
    DrawLine2D(CX - 5, CY, CX - 1, CY + 4, COLOR_ON_PRIMARY, Alpha, 2.0, True);
    DrawLine2D(CX - 1, CY + 4, CX + 5, CY - 4, COLOR_ON_PRIMARY, Alpha, 2.0, True);
    TextColor := COLOR_ON_SURFACE;
  end
  else
  begin
    DrawRoundRect2D(X, Y, SZ, SZ, 5, COLOR_SURFACE_VARIANT, Alpha);
    DrawRoundRectOutline2D(X, Y, SZ, SZ, 5,
      LerpColor(COLOR_BORDER_LIGHT, COLOR_PRIMARY, HoverProgress), Alpha);
    TextColor := LerpColor(COLOR_SECONDARY_LABEL, COLOR_ON_SURFACE, 0.6 + 0.4 * HoverProgress);
  end;

  if GetTextWidth(0,Text,0.75)>222 then
    DrawModernText(X+SZ+10,Y,Text,TextColor,Alpha,0.65)
  else DrawModernText(X+SZ+10,Y-1,Text,TextColor,Alpha,0.75);
end;

// Slider: тонкий скруглённый трек, активная часть systemBlue, белый thumb
// с тенью и мягким ореолом при наведении/перетаскивании.
procedure DrawModernSlider(X, Y: Integer; var Slider: TSlider; Text: string; Alpha: Integer; WinScale: Single = 1.0);
var
  Progress, Glow: Single;
  SliderX: Integer;
  ValueText: string;
  ThumbSize: Integer;
  ScaledWidth: Integer;
  TrackY, TrackH, ActiveW: Integer;
begin
  if Alpha <= 0 then Exit;

  ScaledWidth := Round(SLIDER_WIDTH * WinScale);
  if Slider.MaxValue > Slider.MinValue then
    Progress := (Slider.Value - Slider.MinValue) / (Slider.MaxValue - Slider.MinValue)
  else
    Progress := 0;
  if Progress < 0 then Progress := 0;
  if Progress > 1 then Progress := 1;
  SliderX := X + Round(Progress * ScaledWidth);

  ValueText := FormatValue(Slider.Value);
  if Slider.IsDragging then Glow := 1.0 else Glow := Slider.HoverProgress;
  ThumbSize := Round(8 + Glow * 2);

  // Подпись слева, значение — выровнено по правому краю трека.
  DrawModernText(X, Y - 22, Text, COLOR_ON_SURFACE, Alpha, 0.7);
  DrawModernText(X + ScaledWidth - GetTextWidth(0, ValueText, 0.65), Y - 22,
    ValueText, LerpColor(COLOR_SECONDARY_LABEL, COLOR_PRIMARY_HOVER, Glow), Alpha, 0.65);

  TrackH := 4;
  TrackY := Y + 10 - TrackH div 2;
  DrawPill2D(X, TrackY, ScaledWidth, TrackH, COLOR_SURFACE_VARIANT, Alpha);
  ActiveW := Round(Progress * ScaledWidth);
  if ActiveW >= TrackH then
    DrawPill2D(X, TrackY, ActiveW, TrackH, COLOR_PRIMARY, Alpha);

  // Ореол, тень, thumb
  if Glow > 0.01 then
    DrawCircle2D_Fill(SliderX, Y + 10, ThumbSize + 5, COLOR_PRIMARY, Round(Alpha * 0.25 * Glow));
  DrawCircle2D_Fill(SliderX, Y + 11, ThumbSize + 1, COLOR_SHADOW, Alpha div 4);
  DrawCircle2D_Fill(SliderX, Y + 10, ThumbSize, COLOR_ON_PRIMARY, Alpha);
end;

// iOS-style pill toggle. Положение «шарика» и цвет трека анимируются:
// значение 0..1 хранится в общем кэше SmoothValue по координатам тумблера,
// поэтому переключение выглядит как в iOS, а не мгновенным прыжком.
procedure DrawPillToggle(X, Y: Integer; Enabled: Boolean; Alpha: Integer; HoverProgress: Single = 0.0);
const
  TrackW = 44;
  TrackH = 26;
  ThumbR = 10;
var
  TrackR: Integer;
  T, Target: Single;
  TrackColor: Integer;
  ThumbX, ThumbY: Integer;
begin
  TrackR := TrackH div 2;
  if Enabled then Target := 1.0 else Target := 0.0;
  T := SmoothValue(HOVER_TAG_TOGGLE, X, Y, TrackW, TrackH, Target, Target, TOGGLE_SPEED);

  TrackColor := LerpColor(
    LerpColor(COLOR_TOGGLE_OFF, COLOR_BORDER_LIGHT, HoverProgress),
    LerpColor(COLOR_ACCENT, COLOR_ACCENT_HOVER, HoverProgress), T);

  DrawPill2D(X, Y, TrackW, TrackH, TrackColor, Alpha);

  ThumbX := X + TrackR + Round((TrackW - TrackH) * T);
  ThumbY := Y + TrackR;
  DrawCircle2D_Fill(ThumbX, ThumbY + 1, ThumbR + 1, COLOR_SHADOW, Alpha div 4);
  DrawCircle2D_Fill(ThumbX, ThumbY, ThumbR, COLOR_ON_PRIMARY, Alpha);
end;

// Apple-style toggle row: text + pill switch + optional chevron
procedure DrawModernToggle(X, Y: Integer; Text: string; Enabled: Boolean; Alpha: Integer; HasExpandButton: Boolean = False; ExpandButtonX: Integer = 0; Expanded: Boolean = False; HoverProgress: Single = 0.0);
var
  TextColor: Integer;
  RowAlpha: Integer;
begin
  // Subtle row background on hover
  RowAlpha := Round(Alpha * HoverProgress * 0.07);
  if RowAlpha > 0 then
    DrawRoundRect2D(X - 4, Y, 270, ITEM_HEIGHT, 8, COLOR_ON_SURFACE, RowAlpha);

  // Text label (left side)
  TextColor := LerpColor(COLOR_ON_SURFACE, COLOR_ON_PRIMARY, HoverProgress);
  DrawModernText(X + 4, Y + 6, Text, TextColor, Alpha, 0.75);

  // iOS pill toggle (always same X for alignment)
  DrawPillToggle(X + 195, Y + 3, Enabled, Alpha, HoverProgress);

  // Chevron expand button (after pill)
  if HasExpandButton then
    DrawModernExpandButton(ExpandButtonX, Y + 4, Expanded, Alpha, HoverProgress);
end;

// Segmented-control кнопка (pill).
procedure DrawModernLanguageButton(X, Y, Width, Height: Integer; Text: string; Alpha: Integer; Selected: Boolean = False; HoverProgress: Single = 0.0);
var
  BgColor, TextColor: Integer;
  TextX: Integer;
begin
  if Selected then
  begin
    BgColor := LerpColor(COLOR_PRIMARY, COLOR_PRIMARY_HOVER, HoverProgress);
    TextColor := COLOR_ON_PRIMARY;
  end
  else
  begin
    BgColor := LerpColor(COLOR_SURFACE, COLOR_SURFACE_VARIANT, HoverProgress);
    TextColor := LerpColor(COLOR_SECONDARY_LABEL, COLOR_ON_SURFACE, HoverProgress);
  end;

  if Selected then
    DrawSoftShadow2D(X, Y, Width, Height, Height div 2, 6, 2, COLOR_PRIMARY, Alpha div 5);
  DrawPill2D(X, Y, Width, Height, BgColor, Alpha);
  if not Selected then
    DrawRoundRectOutline2D(X, Y, Width, Height, Height div 2,
      LerpColor(COLOR_BORDER, COLOR_BORDER_LIGHT, HoverProgress), Alpha);

  TextX := X + (Width - GetTextWidth(0, Text, 0.75)) div 2;
  DrawModernText(TextX, Y + (Height - 20) div 2, Text, TextColor, Alpha, 0.75);
end;

// === HEADER ICONS (SF Symbols style, drawn with GL primitives) ===
// WindowType: 0=RENDER(camera), 1=WORLD(globe), 2=LOCOMOTIVE(gauge), 3=MENU(gear)
procedure DrawWindowIcon(X, Y, Size: Integer; WindowType: Integer; Color: Integer; Alpha: Integer);
var
  CX, CY, R: Integer;
  i: Integer;
  Angle: Single;
begin
  CX := X + Size div 2;
  CY := Y + Size div 2;
  R := Size div 2 - 2;

  case WindowType of
    0: // Camera / lens icon
    begin
      DrawCircle2D(CX, CY, R, Color, Alpha);
      DrawCircle2D(CX, CY, R - 4, Color, Alpha);
      DrawCircle2D_Fill(CX, CY, 3, Color, Alpha);
      // Small dot top-right (flash indicator)
      DrawCircle2D_Fill(CX + R - 2, CY - R + 2, 2, Color, Alpha);
    end;
    1: // Globe icon
    begin
      DrawCircle2D(CX, CY, R, Color, Alpha);
      // Horizontal line
      DrawLine2D(CX - R, CY, CX + R, CY, Color, Alpha, 1.0, True);
      // Vertical ellipse (meridian) - approximate with lines
      DrawLine2D(CX, CY - R, CX - 3, CY - R div 2, Color, Alpha, 1.0, True);
      DrawLine2D(CX - 3, CY - R div 2, CX - 3, CY + R div 2, Color, Alpha, 1.0, True);
      DrawLine2D(CX - 3, CY + R div 2, CX, CY + R, Color, Alpha, 1.0, True);
      DrawLine2D(CX, CY - R, CX + 3, CY - R div 2, Color, Alpha, 1.0, True);
      DrawLine2D(CX + 3, CY - R div 2, CX + 3, CY + R div 2, Color, Alpha, 1.0, True);
      DrawLine2D(CX + 3, CY + R div 2, CX, CY + R, Color, Alpha, 1.0, True);
    end;
    2: // Speed gauge / train
    begin
      // Arc (top half of circle)
      DrawCircle2D(CX, CY, R, Color, Alpha);
      // Needle pointing upper-right
      DrawLine2D(CX, CY, CX + R - 3, CY - R + 4, Color, Alpha, 2.0, True);
      // Center dot
      DrawCircle2D_Fill(CX, CY, 3, Color, Alpha);
      // Small tick marks
      DrawLine2D(CX - R + 1, CY, CX - R + 4, CY, Color, Alpha, 1.5, True);
      DrawLine2D(CX + R - 1, CY, CX + R - 4, CY, Color, Alpha, 1.5, True);
      DrawLine2D(CX, CY - R + 1, CX, CY - R + 4, Color, Alpha, 1.5, True);
    end;
    3: // Gear / settings icon
    begin
      DrawCircle2D(CX, CY, R - 3, Color, Alpha);
      DrawCircle2D(CX, CY, R - 6, Color, Alpha div 2);
      // 6 gear teeth (small lines radiating out)
      for i := 0 to 5 do
      begin
        Angle := i * (PI / 3);
        DrawLine2D(
          CX + Round((R - 4) * cos(Angle)),
          CY + Round((R - 4) * sin(Angle)),
          CX + Round((R) * cos(Angle)),
          CY + Round((R) * sin(Angle)),
          Color, Alpha, 2.5, True);
      end;
      DrawCircle2D_Fill(CX, CY, 3, Color, Alpha);
    end;
  end;
end;

// Главная функция отрисовки окна с transform эффектами
// Безопасные обёртки над функциями KlubData: если игра ещё не инициализирована,
// чтение по указателям может упасть — возвращаем '—' вместо падения меню.
function SK_Speed: string;       begin try Result := GetSpeed;       except Result := '—'; end; end;
function SK_Limit: string;       begin try Result := GetLimitSpeed;  except Result := '—'; end; end;
function SK_Distance: string;    begin try Result := GetDistance;    except Result := '—'; end; end;
function SK_Track: string;       begin try Result := GetTrackNumber; except Result := '—'; end; end;
function SK_TM: string;          begin try Result := GetPressureTM;  except Result := '—'; end; end;
function SK_UR: string;          begin try Result := GetPressureUR;  except Result := '—'; end; end;
function SK_TC: string;          begin try Result := GetPressureTC;  except Result := '—'; end; end;
function SK_Accel: string;       begin try Result := GetAcceleration; except Result := '—'; end; end;
function SK_Coord: string;       begin try Result := GetCoordinatesFormatted; except Result := '—'; end; end;
function SK_Signal: string;      begin try Result := GetSvetoforValue; except Result := '—'; end; end;
function SK_Target: string;      begin try Result := IntToStr(GetTargetSpeedValue); except Result := '—'; end; end;
function SK_ALS: string;         begin try Result := IntToStr(GetALS); except Result := '—'; end; end;

procedure DrawDevRow(X, Y: Integer; const Caption, Value: string; Alpha: Integer; WinScale: Single);
begin
  DrawModernText(X, Y, Caption, COLOR_SECONDARY_LABEL, Alpha, 0.65 * WinScale);
  DrawModernText(X + Round(90 * WinScale), Y, Value, COLOR_PRIMARY, Alpha, 0.65 * WinScale);
end;

// === Высота Developer-секции ===
// Секция содержит:
//   - 12 строк живых данных KlubData (Speed/Limit/...)
//   - заголовок "Custom Texts" + кнопка [+ Add]
//   - список кастомных текстов (по строке на каждый, с кнопкой удаления)
//   - редактор выбранного текста (источник, Visible, 7 слайдеров)
const
  DEV_LIVE_ROWS       = 12;
  DEV_LIVE_ROW_H      = 18;
  DEV_TOPPAD          = 12;
  DEV_BOTTOMPAD       = 12;
  DEV_HDR_H              = 28;  // "Custom Texts" + Add
  DEV_LIST_ROW_H         = 22;
  DEV_EDITOR_HEADER_H    = 30;  // строка выбора источника <Source>
  DEV_EDITOR_GIZMO_MODE_H = 30; // кнопки режима T/R/S
  DEV_EDITOR_VIS_H       = 26;  // чекбокс Visible
  DEV_EDITOR_SLIDER_H    = 36;  // высота одного слайдера
  DEV_EDITOR_SLIDERS     = 7;
  DEV_EDITOR_DEL_H       = 28;  // кнопка Delete
  DEV_GAP                = 8;
  DEV_GIZMO_BTN_W        = 28;  // ширина кнопки режима

const
  POSTFX_BG_X = MARGIN - 4;
  POSTFX_BG_W = 294;
  FX_STEP = 28;
  FX_PAD = 14;

function GetPostFXContentHeight: Integer;
begin
  Result:=2*FX_PAD+9*FX_STEP-6
end;

function LightingEnabled:Boolean;
begin
  Result:=Settings.NewSky and Settings.MegaRealism and (AstroFlags<>0)
end;

procedure EnableSolarSky;
begin
  if Settings.NewSky and Settings.MegaRealism then Exit;
  Settings.NewSky:=True;
  Settings.MegaRealism:=True;
  SyncConfigFromMenu(Settings.Freecam,Settings.MainCamera,Settings.MaxVisibleDistance,Settings.NewSky);
  SyncMegaRealismConfig(Settings.MegaRealism,Settings.MegaRealismCityIndex)
end;

function GetLightingHeight: Integer;
begin
  Result:=2*FX_PAD+6*FX_STEP-6;
  if LightingEnabled and (AstroFlags and 2<>0) then Inc(Result,56);
  if not (Settings.NewSky and Settings.MegaRealism) then Inc(Result,24)
end;

procedure ToggleLighting;
begin
  if LightingEnabled then begin
    Settings.SavedLighting:=AstroFlags;
    AstroFlags:=0
  end else begin
    EnableSolarSky;
    if AstroFlags=0 then AstroFlags:=Settings.SavedLighting;
    if AstroFlags=0 then AstroFlags:=63;
    Settings.SkyFXSection.Expanded:=True
  end
end;

function GetDeveloperContentHeight: Integer;
var
  H: Integer;
begin
  H := DEV_TOPPAD + DEV_LIVE_ROWS * DEV_LIVE_ROW_H + DEV_GAP;
  H := H + (26 + 8); // кнопка Open Full Dev Editor
  H := H + DEV_HDR_H;
  H := H + Length(CustomTexts) * DEV_LIST_ROW_H;
  if (CustomTextSelectedIdx >= 0) and (CustomTextSelectedIdx < Length(CustomTexts)) then
    H := H + DEV_GAP + DEV_EDITOR_HEADER_H + DEV_EDITOR_GIZMO_MODE_H + DEV_EDITOR_VIS_H +
         DEV_EDITOR_SLIDERS * DEV_EDITOR_SLIDER_H + DEV_EDITOR_DEL_H;
  H := H + DEV_BOTTOMPAD;
  Result := H;
end;

procedure DrawDeveloperValues(X, Y: Integer; Alpha: Integer; WinScale: Single; SectionHeight: Integer);
var
  RowH, CurY, MaxY: Integer;
  i, RowY: Integer;
  SrcName, ValStr: string;
  IsSel: Boolean;
  AddBtnX, AddBtnY: Integer;
begin
  RowH := Round(DEV_LIVE_ROW_H * WinScale);
  CurY := Y;
  MaxY := Y + SectionHeight - Round(8 * WinScale);

  // --- Живые данные KlubData ---
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Speed:',    SK_Speed + ' km/h', Alpha, WinScale);    Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Limit:',    SK_Limit + ' km/h', Alpha, WinScale);    Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Target:',   SK_Target + ' km/h', Alpha, WinScale);   Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Distance:', SK_Distance + ' m', Alpha, WinScale);    Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Track:',    SK_Track, Alpha, WinScale);              Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'TM:',       SK_TM, Alpha, WinScale);                 Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'UR:',       SK_UR, Alpha, WinScale);                 Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'TC:',       SK_TC, Alpha, WinScale);                 Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'ALS:',      SK_ALS, Alpha, WinScale);                Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Accel:',    SK_Accel, Alpha, WinScale);              Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Coords:',   SK_Coord, Alpha, WinScale);              Inc(CurY, RowH); end;
  if CurY <= MaxY then begin DrawDevRow(X, CurY, 'Signal:',   SK_Signal, Alpha, WinScale);             Inc(CurY, RowH); end;

  Inc(CurY, Round(DEV_GAP * WinScale));

  // --- Кнопка Open Dev Editor (фуллскрин) ---
  if CurY > MaxY then Exit;
  DrawStyledRect(X, CurY, Round(190 * WinScale), Round(26 * WinScale),
    COLOR_PRIMARY, Alpha, True, COLOR_PRIMARY_VARIANT);
  DrawModernText(X + Round(20 * WinScale), CurY + Round(6 * WinScale),
    'Open Full Dev Editor', COLOR_ON_PRIMARY, Alpha, 0.7);
  Inc(CurY, Round((26 + 8) * WinScale));

  // --- Заголовок Custom Texts + кнопка [+ Add] ---
  if CurY > MaxY then Exit;
  DrawModernText(X, CurY + Round(6 * WinScale), 'Custom Texts (' + IntToStr(Length(CustomTexts)) + ')',
    COLOR_ON_SURFACE, Alpha, 0.7);
  AddBtnX := X + Round(160 * WinScale);
  AddBtnY := CurY;
  DrawStyledRect(AddBtnX, AddBtnY, Round(36 * WinScale), Round(22 * WinScale),
    COLOR_PRIMARY, Alpha, True, COLOR_PRIMARY_VARIANT);
  DrawModernText(AddBtnX + Round(11 * WinScale), AddBtnY + Round(4 * WinScale),
    '+ Add', COLOR_ON_PRIMARY, Alpha, 0.65);
  Inc(CurY, Round(DEV_HDR_H * WinScale));

  // --- Список текстов ---
  for i := 0 to Length(CustomTexts) - 1 do
  begin
    if CurY > MaxY then Break;
    RowY := CurY;
    IsSel := (i = CustomTextSelectedIdx);
    if IsSel then
      DrawStyledRect(X - Round(4 * WinScale), RowY, Round(196 * WinScale),
        Round(20 * WinScale), COLOR_PRIMARY_VARIANT, Alpha div 2, True, 0);
    if CustomTexts[i].Visible then
      DrawModernText(X, RowY + Round(2 * WinScale), '*', COLOR_ACCENT, Alpha, 0.7)
    else
      DrawModernText(X, RowY + Round(2 * WinScale), '-', COLOR_BORDER_LIGHT, Alpha, 0.7);
    DrawModernText(X + Round(14 * WinScale), RowY + Round(2 * WinScale),
      IntToStr(i + 1) + '. ' + KlubSourceName(CustomTexts[i].Source),
      COLOR_ON_SURFACE, Alpha, 0.65);
    Inc(CurY, Round(DEV_LIST_ROW_H * WinScale));
  end;

  // --- Редактор выбранного текста ---
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  if CurY > MaxY then Exit;
  Inc(CurY, Round(DEV_GAP * WinScale));

  // Строка выбора источника:  [<]   Source: NAME   [>]
  SrcName := KlubSourceName(CustomTexts[CustomTextSelectedIdx].Source);
  ValStr  := WidgetValue(CustomTexts[CustomTextSelectedIdx]);
  // Кнопка <
  DrawStyledRect(X, CurY, Round(22 * WinScale), Round(22 * WinScale),
    COLOR_SURFACE_VARIANT, Alpha, True, COLOR_BORDER_LIGHT);
  DrawModernText(X + Round(8 * WinScale), CurY + Round(4 * WinScale), '<', COLOR_ON_SURFACE, Alpha, 0.7);
  // Имя + текущее значение
  DrawModernText(X + Round(28 * WinScale), CurY + Round(4 * WinScale),
    SrcName + ' = ' + ValStr, COLOR_ACCENT, Alpha, 0.65);
  // Кнопка >
  DrawStyledRect(X + Round(168 * WinScale), CurY, Round(22 * WinScale), Round(22 * WinScale),
    COLOR_SURFACE_VARIANT, Alpha, True, COLOR_BORDER_LIGHT);
  DrawModernText(X + Round(176 * WinScale), CurY + Round(4 * WinScale), '>', COLOR_ON_SURFACE, Alpha, 0.7);
  Inc(CurY, Round(DEV_EDITOR_HEADER_H * WinScale));

  // Кнопки режима гизмо: [T] [R] [S]
  // Активный — primary, неактивные — surface variant.
  if GizmoMode = gmTranslate then
    DrawStyledRect(X, CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_PRIMARY, Alpha, True, COLOR_PRIMARY)
  else
    DrawStyledRect(X, CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_SURFACE_VARIANT, Alpha, True, COLOR_BORDER_LIGHT);
  DrawModernText(X + Round(10 * WinScale), CurY + Round(4 * WinScale), 'T', COLOR_ON_PRIMARY, Alpha, 0.7);

  if GizmoMode = gmRotate then
    DrawStyledRect(X + Round((DEV_GIZMO_BTN_W + 4) * WinScale), CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_PRIMARY, Alpha, True, COLOR_PRIMARY)
  else
    DrawStyledRect(X + Round((DEV_GIZMO_BTN_W + 4) * WinScale), CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_SURFACE_VARIANT, Alpha, True, COLOR_BORDER_LIGHT);
  DrawModernText(X + Round((DEV_GIZMO_BTN_W + 14) * WinScale), CurY + Round(4 * WinScale), 'R', COLOR_ON_PRIMARY, Alpha, 0.7);

  if GizmoMode = gmScale then
    DrawStyledRect(X + Round((2 * (DEV_GIZMO_BTN_W + 4)) * WinScale), CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_PRIMARY, Alpha, True, COLOR_PRIMARY)
  else
    DrawStyledRect(X + Round((2 * (DEV_GIZMO_BTN_W + 4)) * WinScale), CurY, Round(DEV_GIZMO_BTN_W * WinScale), Round(22 * WinScale), COLOR_SURFACE_VARIANT, Alpha, True, COLOR_BORDER_LIGHT);
  DrawModernText(X + Round((2 * (DEV_GIZMO_BTN_W + 4) + 10) * WinScale), CurY + Round(4 * WinScale), 'S', COLOR_ON_PRIMARY, Alpha, 0.7);

  // Подпись справа от кнопок: текущий режим словом
  case GizmoMode of
    gmTranslate: DrawModernText(X + Round(((3 * (DEV_GIZMO_BTN_W + 4)) + 6) * WinScale), CurY + Round(4 * WinScale), 'Move',     COLOR_ACCENT, Alpha, 0.6);
    gmRotate:    DrawModernText(X + Round(((3 * (DEV_GIZMO_BTN_W + 4)) + 6) * WinScale), CurY + Round(4 * WinScale), 'Rotate',   COLOR_ACCENT, Alpha, 0.6);
    gmScale:     DrawModernText(X + Round(((3 * (DEV_GIZMO_BTN_W + 4)) + 6) * WinScale), CurY + Round(4 * WinScale), 'Scale',    COLOR_ACCENT, Alpha, 0.6);
  end;
  Inc(CurY, Round(DEV_EDITOR_GIZMO_MODE_H * WinScale));

  // Чекбокс Visible
  DrawModernCheckbox(X, CurY, 'Visible', CustomTexts[CustomTextSelectedIdx].Visible, Alpha);
  Inc(CurY, Round(DEV_EDITOR_VIS_H * WinScale));

  // 7 слайдеров. У каждого слайдера занимаем DEV_EDITOR_SLIDER_H высоты.
  // DrawModernSlider пишет заголовок выше Y (Y - 22), так что добавляю отступ.
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomXSlider,    'X',  Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomYSlider,    'Y',  Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomZSlider,    'Z',  Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomRXSlider,   'RX', Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomRYSlider,   'RY', Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomRZSlider,   'RZ', Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));
  DrawModernSlider(X, CurY + Round(20 * WinScale), CustomScaleSlider, 'Scale', Alpha, WinScale);
  Inc(CurY, Round(DEV_EDITOR_SLIDER_H * WinScale));

  // Кнопка Delete
  DrawStyledRect(X, CurY, Round(80 * WinScale), Round(22 * WinScale),
    COLOR_WARNING, Alpha, True, COLOR_WARNING);
  DrawModernText(X + Round(20 * WinScale), CurY + Round(4 * WinScale),
    'Delete', COLOR_ON_PRIMARY, Alpha, 0.65);
end;

const
  CityRowH = 27;
  CityColW = 220;
var
  CityOpen, CityVisible: Boolean;
  CityX, CityY, CityW, CityH, ListX, ListY, ListRows, ListCols: Integer;

procedure CityLayout;
var Above, Below, H, Gap: Integer;
begin
  Above := CityY-12;
  Below := InitResY-CityY-CityH-12;
  ListCols := 1;
  repeat
    ListRows := (MEGA_REALISM_CITY_COUNT+ListCols-1) div ListCols;
    H := ListRows*CityRowH+8;
    if (H<=Above) or (H<=Below) or (ListCols>=3) or
       ((ListCols+1)*CityColW+24>InitResX) then Break;
    Inc(ListCols);
  until False;
  ListX := Max(4,Min(CityX,InitResX-ListCols*CityColW-16));
  Gap := 4;
  if (H<=Below) or (Below>=Above) then ListY := CityY+CityH+Gap
  else ListY := CityY-H-Gap;
  ListY := Max(4,Min(ListY,InitResY-H-4));
end;

function CityAt(X,Y: Integer): Integer;
begin
  Result := -1;
  Dec(X,ListX+4); Dec(Y,ListY+4);
  if (X<0) or (Y<0) or (X>=ListCols*CityColW) or (Y>=ListRows*CityRowH) then Exit;
  Result := (X div CityColW)*ListRows + Y div CityRowH;
  if Result>=MEGA_REALISM_CITY_COUNT then Result := -1;
end;

procedure DrawCityField(X,Y,Alpha: Integer; S: Single);
var Edge,CX,CY,D: Integer;
begin
  CityVisible := True;
  CityX:=X; CityY:=Y; CityW:=Round((CityColW+8)*S); CityH:=Round(31*S);
  Edge:=COLOR_SECONDARY_LABEL;
  if CityOpen or InRect(Round(MoveXcoord),Round(MoveYcoord),X,Y,CityW,CityH) then Edge:=COLOR_ACCENT;
  DrawPanel(X,Y,CityW,CityH,COLOR_SURFACE,Alpha,Edge,Alpha);
  DrawText2D(0,X+Round(10*S),Y+Round(2*S),MegaRealismCityNames[Settings.MegaRealismCityIndex],
    COLOR_ON_SURFACE,Alpha,0.68*S);
  CX:=X+CityW-Round(17*S); CY:=Y+CityH div 2;
  D:=2; if CityOpen then D:=-2;
  DrawLine2D(CX-5,CY-D,CX,CY+D,Edge,Alpha,2.0,True);
  DrawLine2D(CX,CY+D,CX+5,CY-D,Edge,Alpha,2.0,True);
end;

var
  MicNames:TStringList;
  MicOpen,MicShown:Boolean;
  MicX,MicY,MicW,MicH,MicTop,MicFirst,MicRows,MicWidth:Integer;
const MicRow=29;
function PAPanelOpen:Boolean;
begin Result:=MenuVisible or DevEditorVisible end;
function MicLabel(const ru,ua,en:string):string;
begin
 case CurrentLanguage of
   langEnglish:Result:=en;
   langUkrainian:Result:=ua;
   else Result:=ru
 end
end;
function MicTitle(const name:string):string;
begin
  Result:=name;
  if name='' then Result:=MicLabel('По умолчанию Windows','Типовий у Windows','Windows default')
end;
// The dropdown is drawn above all four panels. Compute the hit rectangles
// from the same scaled field coordinates as the visible button.
var DestOpen,DestShown:Boolean;
    DestX,DestY,DestW,DestH,DestLeft,DestTop,DestWidth,DestFirst,DestRows,DestPageSize:Integer;
const DestRow=29;
procedure DrawDestinationField(X,Y,Alpha:Integer;S:Single);
var edge,cx,cy:Integer;title:string;
begin
  DestShown:=True;
  DrawText2D(0,X,Y,MicLabel('Станция на табло','Станція на табло','Destination sign'),COLOR_SECONDARY_LABEL,Alpha,0.56*S);
  DestX:=X;DestY:=Y+Round(23*S);DestW:=Round(258*S);DestH:=Round(32*S);
  edge:=COLOR_SECONDARY_LABEL;
  if DestOpen or InRect(Round(MoveXcoord),Round(MoveYcoord),DestX,DestY,DestW,DestH) then edge:=COLOR_ACCENT;
  DrawPanel(DestX,DestY,DestW,DestH,COLOR_SURFACE,Alpha,edge,Alpha);
  title:=RA3DestinationName(RA3DestinationIndex);
  if Length(title)>24 then title:=Copy(title,1,21)+'...';
  DrawText2D(0,X+Round(9*S),DestY+Round(4*S),title,COLOR_ON_SURFACE,Alpha,0.56*S);
  cx:=X+DestW-Round(16*S);cy:=DestY+DestH div 2;
  DrawLine2D(cx-4,cy-2,cx,cy+2,edge,Alpha,2.0,True);
  DrawLine2D(cx,cy+2,cx+4,cy-2,edge,Alpha,2.0,True)
end;
procedure DrawDestinations;
var i,k,x,y,n,bottom,top,c:Integer;title:string;
begin
 if not MenuVisible or not DestShown or (GetAsyncKeyState(VK_ESCAPE)<0) then DestOpen:=False;
 if not DestOpen then Exit;
 n:=RA3DestinationCount;
 bottom:=InitResY-DestY-DestH-16;top:=DestY-16;
 DestRows:=Min(n,Max(1,Min(10,Max(bottom,top) div DestRow)-2));
 if DestFirst>=n then DestFirst:=0;
 DestPageSize:=DestRows;
 DestRows:=Min(DestPageSize,n-DestFirst);
 DestWidth:=Min(376,InitResX-16);
 DestLeft:=Max(4,Min(DestX,InitResX-DestWidth-8));
 DestTop:=DestY+DestH+3;
 if bottom<(DestPageSize+2)*DestRow then DestTop:=Max(4,DestY-(DestRows+2)*DestRow-11);
 x:=DestLeft;
 DrawPanel(x,DestTop,DestWidth,(DestRows+2)*DestRow+8,COLOR_SURFACE,255,COLOR_ACCENT,255);
 for i:=-1 to DestRows do begin
   k:=DestFirst+i;y:=DestTop+4+(i+1)*DestRow;c:=COLOR_ON_SURFACE;
   if i=-1 then begin
     title:='  '+IntToStr(DestFirst+1)+' - '+IntToStr(DestFirst+DestRows)+' / '+IntToStr(n);
     if DestFirst>0 then title:='  <<  '+title;
     c:=COLOR_SECONDARY_LABEL
   end else if i=DestRows then begin
     if k<n then title:='  >>  '+MicLabel('Дальше','Далі','More')
     else title:='  '+MicLabel('Закрыть','Закрити','Close');
     c:=COLOR_SECONDARY_LABEL
   end else begin
     title:=RA3DestinationName(k);
     if k=RA3DestinationIndex then begin
       DrawRoundRect2D(x+4,y,DestWidth-8,DestRow-1,4,COLOR_ACCENT,255);c:=COLOR_SURFACE
     end
   end;
   if InRect(Round(MoveXcoord),Round(MoveYcoord),x+4,y,DestWidth-8,DestRow) then
     DrawRoundRect2D(x+4,y,DestWidth-8,DestRow-1,4,COLOR_ACCENT,85);
   DrawText2D(0,x+12,y+2,title,c,255,(DestWidth-26)/Max(Round((DestWidth-26)/0.60),Round(Length(title)*16.7)))
 end
end;
function DestinationClick(X,Y:Integer):Boolean;
var i:Integer;
begin
 Result:=DestOpen;
 if DestOpen then begin
   DestOpen:=False;
   if not DestShown or not InRect(X,Y,DestLeft+4,DestTop+4,DestWidth-8,(DestRows+2)*DestRow) then Exit;
   i:=(Y-DestTop-4) div DestRow-1;
   if i<0 then begin DestFirst:=Max(0,DestFirst-DestPageSize);DestOpen:=True end
   else if i=DestRows then begin
     if DestFirst+DestRows<RA3DestinationCount then begin Inc(DestFirst,DestRows);DestOpen:=True end
   end else if i<DestRows then RA3SelectDestination(DestFirst+i)
 end else if DestShown and InRect(X,Y,DestX,DestY,DestW,DestH) then begin
   DestOpen:=True;DestRows:=0;DestFirst:=0;
   CityOpen:=False;MicOpen:=False;Result:=True
 end
end;
procedure DrawMicField(X,Y,Alpha:Integer;S:Single);
var edge,cx,cy:Integer;title:string;
begin
  MicShown:=True;MicX:=X;MicY:=Y;MicW:=Round(258*S);MicH:=Round(32*S);
  edge:=COLOR_SECONDARY_LABEL;
  if MicOpen or InRect(Round(MoveXcoord),Round(MoveYcoord),X,Y,MicW,MicH) then edge:=COLOR_ACCENT;
  DrawPanel(X,Y,MicW,MicH,COLOR_SURFACE,Alpha,edge,Alpha);
  title:=MicTitle(PADevice);
  if Length(title)>29 then title:=Copy(title,1,20)+'...'+Copy(title,Length(title)-5,6);
  DrawText2D(0,X+Round(9*S),Y+Round(4*S),title,COLOR_ON_SURFACE,Alpha,0.57*S);
  cx:=X+MicW-Round(16*S);cy:=Y+MicH div 2;
  DrawLine2D(cx-4,cy-2,cx,cy+2,edge,Alpha,2.0,True);
  DrawLine2D(cx,cy+2,cx+4,cy-2,edge,Alpha,2.0,True);
  if MicOpen then begin
    MicWidth:=Min(540,InitResX-16);
    MicRows:=Min(MicNames.Count,Max(3,(Max(Y-16,InitResY-Y-MicH-16)-8) div MicRow));
    MicTop:=Y+MicH+3;
    if MicTop+MicRows*MicRow+8>InitResY then MicTop:=Max(4,Y-MicRows*MicRow-11)
  end
end;
function MicLeft:Integer;
begin Result:=Max(4,Min(MicX,InitResX-MicWidth-8)) end;
procedure DrawMicList;
var i,k,x,y,c:Integer;title:string;
begin
  if not MenuVisible or not MicShown or (GetAsyncKeyState(VK_ESCAPE)<0) then MicOpen:=False;
  if not MicOpen or (MicRows=0) then Exit;
  x:=MicLeft;
  DrawPanel(x,MicTop,MicWidth,MicRows*MicRow+8,COLOR_SURFACE,255,COLOR_ACCENT,255);
  for i:=0 to MicRows-1 do begin
    k:=MicFirst+i;y:=MicTop+4+i*MicRow;
    if k>=MicNames.Count then Break;
    title:=MicTitle(MicNames[k]);c:=COLOR_ON_SURFACE;
    if (i=0) and (MicFirst>0) then title:='   <<'
    else if (i=MicRows-1) and (k<MicNames.Count-1) then title:='   >>'
    else if PADevice=MicNames[k] then begin
      DrawRoundRect2D(x+4,y,MicWidth-8,MicRow-1,4,COLOR_ACCENT,255);c:=COLOR_SURFACE
    end;
    if InRect(Round(MoveXcoord),Round(MoveYcoord),x+4,y,MicWidth-8,MicRow) then
      DrawRoundRect2D(x+4,y,MicWidth-8,MicRow-1,4,COLOR_ACCENT,85);
    DrawText2D(0,x+12,y+2,title,c,255,(MicWidth-26)/Max(Round((MicWidth-26)/0.60),Round(Length(title)*16.7)))
  end
end;
function MicClick(X,Y:Integer):Boolean;
var k,i:Integer;
begin
  Result:=MicOpen;
  if MicOpen then begin
    MicOpen:=False;
    if not MicShown or not InRect(X,Y,MicLeft+4,MicTop+4,MicWidth-8,MicRow*MicRows) then Exit;
    i:=(Y-MicTop-4) div MicRow;
    k:=MicFirst+i;
    if (i=0) and (MicFirst>0) then begin MicFirst:=Max(0,MicFirst-MicRows+2);MicOpen:=True;Exit end;
    if (i=MicRows-1) and (k<MicNames.Count-1) then begin
      MicFirst:=Min(MicNames.Count-MicRows,MicFirst+MicRows-2);MicOpen:=True;Exit
    end;
    if (k>=0) and (k<MicNames.Count) then begin
      PAStop(True);PADevice:=MicNames[k];SaveConfig
    end
  end else if MicShown and InRect(X,Y,MicX,MicY,MicW,MicH) then begin
    if MicNames=nil then MicNames:=TStringList.Create;
    PAEnumerate(MicNames);MicFirst:=0;MicRows:=0;MicOpen:=True;CityOpen:=False;Result:=True
  end
end;
procedure DrawCityList;
var I,X,Y,Hot,C: Integer;
begin
  if not CityVisible or not MenuVisible or (GetAsyncKeyState(VK_ESCAPE)<0) then CityOpen:=False;
  if not CityOpen then Exit;
  CityLayout;
  DrawPanel(ListX,ListY,ListCols*CityColW+8,ListRows*CityRowH+8,COLOR_SURFACE,255,COLOR_ACCENT,255);
  Hot:=CityAt(Round(MoveXcoord),Round(MoveYcoord));
  for I:=0 to MEGA_REALISM_CITY_COUNT-1 do
  begin
    X:=ListX+4+(I div ListRows)*CityColW;
    Y:=ListY+4+(I mod ListRows)*CityRowH;
    C:=COLOR_ON_SURFACE;
    if I=Settings.MegaRealismCityIndex then
    begin
      DrawRoundRect2D(X+1,Y,CityColW-2,CityRowH-1,5,COLOR_ACCENT,255);
      C:=COLOR_SURFACE;
      DrawLine2D(X+CityColW-23,Y+13,X+CityColW-19,Y+17,C,255,2.0,True);
      DrawLine2D(X+CityColW-19,Y+17,X+CityColW-12,Y+9,C,255,2.0,True);
    end
    else if Hot=I then DrawRoundRect2D(X+1,Y,CityColW-2,CityRowH-1,5,COLOR_ACCENT,85);
    DrawText2D(0,X+9,Y+1,MegaRealismCityNames[I],C,255,0.64);
  end;
end;

function CityClick(X,Y: Integer): Boolean;
var I: Integer;
begin
  Result:=CityOpen;
  if CityOpen then
  begin
    CityOpen:=False;
    I:=CityAt(X,Y);
    if CityVisible and (I>=0) and (I<>Settings.MegaRealismCityIndex) then
    begin
      Settings.MegaRealismCityIndex:=I;
      SaveConfig;
      SyncMegaRealismConfig(Settings.MegaRealism,I);
    end;
  end
  else if CityVisible and Settings.MegaRealism and InRect(X,Y,CityX,CityY,CityW,CityH) then
  begin
    CityLayout;
    CityOpen:=True;
    Result:=True;
  end;
end;

const
 AstroRU:array[0..7] of string=('Динамическое Солнце','Динамические тени','Влияние облачности','Фазы Луны','Лунное освещение','Цветовая температура','Качество','Дальность');
 AstroUA:array[0..7] of string=('Динамічне Сонце','Динамічні тіні','Вплив хмарності','Фази Місяця','Місячне світло','Колірна температура','Якість','Відстань');
 AstroEN:array[0..7] of string=('Dynamic Sun','Dynamic shadows','Cloud cover','Moon phases','Moonlight','Color temperature','Quality','Distance');
 Qru:array[0..2] of string=('Низкое','Среднее','Высокое');
 Qua:array[0..2] of string=('Низька','Середня','Висока');
 Qen:array[0..2] of string=('Low','Medium','High');
var AstroShown:Boolean;
    FXLeft,FXTop:Integer;

function AstroText(I:Integer):string;
begin
 case CurrentLanguage of
 langEnglish:Result:=AstroEN[I];
 langUkrainian:Result:=AstroUA[I];
 else Result:=AstroRU[I] end
end;
procedure CollapseGraphics;
begin
  Settings.PostFXSection.Expanded:=False;
  Settings.SkyFXSection.Expanded:=False
end;

function EffectValue(I:Integer):Boolean;
begin
  case I of
    0:Result:=Settings.FXAAEnable;
    1:Result:=Settings.BloomEnable;
    2:Result:=Settings.TonemapEnable;
    3:Result:=Settings.SharpenEnable;
    4:Result:=Settings.VignetteEnable;
    5:Result:=Settings.GrainEnable;
    6:Result:=Settings.SSAOEnable;
    7:Result:=Settings.FogEnable;
    8:Result:=Settings.DOFEnable;
  else Result:=False end
end;

function EffectLabel(I:Integer):string;
begin
  with LanguageTexts[CurrentLanguage] do
    case I of
      0:Result:=FXAAText;
      1:Result:=BloomText;
      2:Result:=TonemapText;
      3:Result:=SharpenText;
      4:Result:=VignetteText;
      5:Result:=GrainText;
      6:Result:=SSAOText;
      7:Result:=FogText;
      8:Result:=DOFText;
    else Result:='' end
end;

procedure SelectEffect(I:Integer);
var J:Integer;Enable:Boolean;
begin
  Enable:=not EffectValue(I);
  case I of
    0:begin Settings.FXAAEnable:=Enable;InitFXAAEnable:=Enable end;
    1:begin Settings.BloomEnable:=Enable;InitBloomEnable:=Enable end;
    2:begin Settings.TonemapEnable:=Enable;InitTonemapEnable:=Enable end;
    3:begin Settings.SharpenEnable:=Enable;InitSharpenEnable:=Enable end;
    4:begin Settings.VignetteEnable:=Enable;InitVignetteEnable:=Enable end;
    5:begin Settings.GrainEnable:=Enable;InitGrainEnable:=Enable end;
    6:begin Settings.SSAOEnable:=Enable;InitSSAOEnable:=Enable end;
    7:begin Settings.FogEnable:=Enable;InitFogEnable:=Enable end;
    8:begin Settings.DOFEnable:=Enable;InitDOFEnable:=Enable end;
  end;
  if Enable or Settings.PostFXEnable then begin
    Settings.PostFXEnable:=False;
    for J:=0 to 8 do if EffectValue(J) then Settings.PostFXEnable:=True
  end;
  InitPostFXEnable:=Settings.PostFXEnable;
  SaveConfig
end;

function LightingCaption:string;
begin
  case CurrentLanguage of
    langEnglish: Result:='Sky and lighting';
    langUkrainian: Result:='Небо та освітлення';
    else Result:='Небо и освещение'
  end
end;

var EffectsShown:Boolean;
    EffectsX,EffectsY:Integer;

procedure EffectsDraw(Left,Top,Alpha:Integer);
var I,Y:Integer;
begin
  EffectsShown:=True;
  EffectsX:=Left;EffectsY:=Top;
  for I:=0 to 8 do begin
    Y:=Top+I*FX_STEP;
    DrawModernCheckbox(Left,Y,EffectLabel(I),EffectValue(I),Alpha,
      HoverFor(Left,Y,258,23))
  end
end;

function EffectsClick(X,Y:Integer):Boolean;
var I:Integer;
begin
  Result:=False;
  if not (EffectsShown and Settings.PostFXSection.Expanded) then Exit;
  for I:=0 to 8 do
    if InRect(X,Y,EffectsX,EffectsY+I*FX_STEP,258,23) then begin
      SelectEffect(I);
      Result:=True;
      Exit
    end
end;

procedure AstroDraw(Left,Top,Alpha:Integer);
var I,X,Y:Integer;T:string;
begin
 AstroShown:=True;
 FXLeft:=Left; FXTop:=Top;
 if not (Settings.NewSky and Settings.MegaRealism) then begin
   case CurrentLanguage of
     langEnglish:T:='Enables New Sky and Mega Realism';
     langUkrainian:T:='Увімкне нове небо та мегареалізм';
     else T:='Включит новое небо и мегареализм'
   end;
   DrawText2D(0,FXLeft,FXTop-3,T,COLOR_SECONDARY_LABEL,Alpha,0.58);
   Inc(FXTop,24)
 end;

 for I:=0 to 5 do begin
   Y:=FXTop+I*FX_STEP;
   DrawModernCheckbox(FXLeft,Y,AstroText(I),LightingEnabled and (AstroFlags and (1 shl I)<>0),Alpha,
       HoverFor(FXLeft,Y,255,23))
 end;
 if not LightingEnabled or (AstroFlags and 2=0) then Exit;
 for I:=0 to 1 do begin
   X:=FXLeft+I*136; Y:=FXTop+6*FX_STEP+2;
   if I=0 then case CurrentLanguage of
     langEnglish:T:=Qen[AstroQuality];
     langUkrainian:T:=Qua[AstroQuality];
     else T:=Qru[AstroQuality] end
   else begin
     T:=IntToStr(ShadowMetres[AstroRange]);
     if CurrentLanguage=langEnglish then T:=T+' m' else T:=T+' м'
   end;
   DrawText2D(0,X,Y,AstroText(6+I),COLOR_SECONDARY_LABEL,Alpha,0.56);
   DrawPanel(X,Y+20,122,26,COLOR_SURFACE,Alpha,
     LerpColor(COLOR_BORDER_LIGHT,COLOR_PRIMARY,HoverFor(X,Y+20,122,26)),Alpha);
   DrawText2D(0,X+9,Y+21,T,COLOR_ON_SURFACE,Alpha,0.63);
   DrawText2D(0,X+102,Y+21,'>',COLOR_PRIMARY,Alpha,0.65)
 end
end;
function AstroClick(X,Y:Integer):Boolean;
var I:Integer;
begin
 Result:=False;
 if not AstroShown or not Settings.SkyFXSection.Expanded then Exit;
 for I:=0 to 5 do
   if InRect(X,Y,FXLeft,FXTop+I*FX_STEP,255,23) then begin
     if not LightingEnabled then begin
       EnableSolarSky;
       AstroFlags:=1 shl I
     end else begin
       Settings.SavedLighting:=AstroFlags;
       AstroFlags:=AstroFlags xor (1 shl I)
     end;
     Result:=True; Break
   end;
 if LightingEnabled and (AstroFlags and 2<>0) then begin
   if InRect(X,Y,FXLeft,FXTop+6*FX_STEP+22,122,26) then begin
     AstroQuality:=(AstroQuality+1) mod 3; Result:=True end;
   if InRect(X,Y,FXLeft+136,FXTop+6*FX_STEP+22,122,26) then begin
     AstroRange:=(AstroRange+1) mod 3; Result:=True end
 end;
 if Result then SaveConfig
end;

{$I WeatherMenu.inc}

procedure DrawTransformWindow(var Win: TWindow; WindowType: Integer);
var
  Alpha: Integer;
  ContentY: Integer;
  SectionHeight: Integer;
  ExpandButtonX: Integer;
  TotalHeight: Integer;
  ScaledWidth, ScaledHeight: Integer;
  ScaledX, ScaledY: Integer;
  OffsetX, OffsetY: Integer;
  HeaderH, WinRadius: Integer;
  CenterX, CenterY: Integer;
begin
  Alpha := Round(Win.Alpha * 255);
  if Alpha <= 0 then Exit;
  
  // === ПРИМЕНЯЕМ МАСШТАБИРОВАНИЕ + АНИМАЦИЮ РАСШИРЕНИЯ ПРИ ПЕРЕТАСКИВАНИИ ===
  ScaledWidth := Round(Win.Width * Win.Scale) + Round(Win.DragWidthExpansion);
  ScaledHeight := Round(Win.Height * Win.Scale);

  // Центрирование масштабированного окна + расширение drag-эффекта по центру
  OffsetX := (Win.Width - Round(Win.Width * Win.Scale)) div 2 - Round(Win.DragWidthExpansion / 2);
  OffsetY := (Win.Height - ScaledHeight) div 2;

  ScaledX := Win.X + OffsetX;
  // TranslateY добавляет вертикальное смещение для анимации "влёта" сверху
  ScaledY := Win.Y + OffsetY + Round(Win.TranslateY);
  
  // Вычисляем динамическую высоту окна
  TotalHeight := HEADER_HEIGHT + MARGIN * 3;
  
  case WindowType of
    0: // RENDER окно
    begin
      TotalHeight := TotalHeight + ITEM_HEIGHT;
      if Settings.FreecamSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(208 * Settings.FreecamSection.AnimProgress) + MARGIN;
      
      TotalHeight := TotalHeight + ITEM_HEIGHT;
      if Settings.MainCameraSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(235 * Settings.MainCameraSection.AnimProgress) + MARGIN;

      // "Графич. эффекты" master toggle + optional expanded section with
      // all 9 post-process toggles. Перенесено сюда из WORLD-окна, чтобы
      // визуально жить рядом с другими render-настройками.
      TotalHeight := TotalHeight + MARGIN + ITEM_HEIGHT;
      if Settings.PostFXSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(GetPostFXContentHeight * Settings.PostFXSection.AnimProgress) + MARGIN;
      TotalHeight := TotalHeight + ITEM_HEIGHT + MARGIN;
      if Settings.SkyFXSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(GetLightingHeight * Settings.SkyFXSection.AnimProgress) + MARGIN;

      // Free Walk (раскрывающийся toggle)
      TotalHeight := TotalHeight + ITEM_HEIGHT + MARGIN;
      if Settings.FreeWalkSection.AnimProgress > 0.01 then
      begin
        TotalHeight := TotalHeight + Round(70 * Settings.FreeWalkSection.AnimProgress);
        if Settings.FreecamCollisionEnabled then
          TotalHeight := TotalHeight + Round(30 * Settings.FreeWalkSection.AnimProgress);
        TotalHeight := TotalHeight + MARGIN;
      end;

    end;
    
    1: // WORLD окно
    begin
      // MaxDistance toggle (+ optional expanded slider section).
      TotalHeight := TotalHeight + ITEM_HEIGHT;
      if Settings.MaxVisibleDistanceSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(180 * Settings.MaxVisibleDistanceSection.AnimProgress) + MARGIN;

      // NewSky (expandable) + SystemTime toggles.
      TotalHeight := TotalHeight + ITEM_HEIGHT + MARGIN;  // NewSky toggle
      if Settings.NewSkySection.AnimProgress > 0.01 then
      begin
        TotalHeight := TotalHeight + Round(70 * Settings.NewSkySection.AnimProgress);
        if Settings.MegaRealism then
          TotalHeight := TotalHeight + Round(18 * Settings.NewSkySection.AnimProgress);
        TotalHeight := TotalHeight + MARGIN;
      end;
      TotalHeight := TotalHeight + ITEM_HEIGHT + MARGIN;  // SystemTime
      Inc(TotalHeight,ITEM_HEIGHT+MARGIN);
      if WeatherHeight>0 then Inc(TotalHeight,WeatherHeight+MARGIN);
    end;
    
    2: // LOCOMOTIVE окно
    begin
      // 160 BLOCK + ClubFixes + DeveloperMenu + RA3Hover
      TotalHeight := TotalHeight + (ITEM_HEIGHT + MARGIN) * 5 + 38;
      if RA3NumberSelected then Inc(TotalHeight,35);
      // Expanded section — высота зависит от количества кастомных текстов и
      // выбранного редактора (см. GetDeveloperContentHeight).
      if Settings.DeveloperSection.AnimProgress > 0.01 then
        TotalHeight := TotalHeight + Round(GetDeveloperContentHeight * Settings.DeveloperSection.AnimProgress) + MARGIN;
    end;
    
    3: // MENU окно
    begin
      TotalHeight := 220;
    end;
  end;
  
  Win.Height := TotalHeight;
  ScaledHeight := Round(Win.Height * Win.Scale);
  OffsetY := (Win.Height - ScaledHeight) div 2;
  ScaledY := Win.Y + OffsetY + Round(Win.TranslateY);
  
  // Центр для трансформации
  CenterX := ScaledX + ScaledWidth div 2;
  CenterY := ScaledY + ScaledHeight div 2;
  
  // === ROTATION ВОКРУГ ЦЕНТРА ===
  // Без push/rotate/pop сюда DrawStyledRect и пр. рисуют axis-aligned, и
  // Win.Rotation никак не виден на экране. Begin2D к этому моменту уже
  // настроил GL_MODELVIEW в screen-space, мы добавляем поверх него:
  //   translate(CenterX,  CenterY)  > опорная точка
  //   rotate    (Rotation, Z)        > собственно поворот
  //   translate(-CenterX, -CenterY) > возвращаем сетку
  // Снимается одним glPopMatrix в самом конце процедуры.
  glPushMatrix;
  if Abs(Win.Rotation) > 0.0001 then
  begin
    glTranslatef(CenterX, CenterY, 0);
    glRotatef(Win.Rotation * 180.0 / PI, 0, 0, 1);
    glTranslatef(-CenterX, -CenterY, 0);
  end;

  // === МЯГКАЯ ТЕНЬ ===
  DrawShadow(ScaledX, ScaledY, ScaledWidth, ScaledHeight, Round(Win.ShadowIntensity * Alpha), Win.ShadowIntensity);

  HeaderH := Round(HEADER_HEIGHT * Win.Scale);
  WinRadius := Round(CORNER_RADIUS * Win.Scale);

  // === ТЕЛО ОКНА (скруглённое) ===
  DrawRoundRect2D(ScaledX, ScaledY, ScaledWidth, ScaledHeight, WinRadius, COLOR_BACKGROUND, Alpha);

  // === ЗАГОЛОВОК: вертикальный градиент, скруглён только сверху ===
  DrawRoundRectGradient2D(ScaledX, ScaledY, ScaledWidth, HeaderH, WinRadius,
    COLOR_HEADER_TOP, COLOR_HEADER_BOTTOM, Alpha, Alpha, True, False);
  // Блик по верхней кромке (эффект «стекла»)
  DrawLine2D(ScaledX + WinRadius, ScaledY + 1, ScaledX + ScaledWidth - WinRadius, ScaledY + 1,
             COLOR_ON_PRIMARY, Alpha div 10, 1.0, False);
  // Разделитель под заголовком
  DrawLine2D(ScaledX, ScaledY + HeaderH, ScaledX + ScaledWidth, ScaledY + HeaderH,
             COLOR_BORDER, Alpha, 1.0, False);

  // Иконка окна на тонированной «плашке»
  DrawRoundRect2D(ScaledX + Round(8 * Win.Scale), ScaledY + Round(7 * Win.Scale),
    Round(28 * Win.Scale), Round(28 * Win.Scale), Round(8 * Win.Scale),
    COLOR_PRIMARY, Alpha div 6);
  DrawWindowIcon(ScaledX + Round(10 * Win.Scale), ScaledY + Round(9 * Win.Scale),
    Round(24 * Win.Scale), WindowType, COLOR_PRIMARY_HOVER, Alpha);

  // Заголовок
  DrawModernText(ScaledX + Round(44 * Win.Scale), ScaledY + Round(12 * Win.Scale), Win.Title, COLOR_ON_SURFACE, Alpha, 0.85);

  // Контур всего окна
  DrawRoundRectOutline2D(ScaledX, ScaledY, ScaledWidth, ScaledHeight, WinRadius, COLOR_BORDER_LIGHT, Alpha div 3);

  ContentY := ScaledY + Round(HEADER_HEIGHT * Win.Scale) + Round(MARGIN * Win.Scale);
  
  case WindowType of
    0: // RENDER окно
    begin
      // Freecam
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].FreeCameraText, Settings.Freecam, Alpha, True, ExpandButtonX, Settings.FreecamSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));
      
      // Freecam секция. Контент сдвинут на CONTENT_TEXT_INSET (= 16)
      // вправо от MARGIN, чтобы ТЕКСТ слайдеров стоял точно под текстом
      // header'а (у DrawModernToggle тоже +16 px паддинг до текста).
      if Settings.FreecamSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(208 * Settings.FreecamSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        if SectionHeight > Round(50 * Win.Scale) then
        begin
          // Базовая скорость (offset 35 so label at Y-22 = 13px from top)
          Settings.BasespeedSlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((35 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(35 * Win.Scale), Settings.BasespeedSlider, LanguageTexts[CurrentLanguage].BaseSpeedText, Alpha, Win.Scale);

          // Быстрая скорость
          Settings.FastspeedSlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((85 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(85 * Win.Scale), Settings.FastspeedSlider, LanguageTexts[CurrentLanguage].FastSpeedText, Alpha, Win.Scale);
        end;

        // Комбобокс управления: WASD / Стрелочки (с hover)
        if SectionHeight > Round(130 * Win.Scale) then
        begin
          if HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(125 * Win.Scale),
                      Round(200 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)) > 0.5 then
            DrawText2D(0, ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(130 * Win.Scale),
              '< ' + FreecamControlNames[Settings.FreecamControlMode] + ' >', COLOR_ON_SURFACE, Alpha, 0.7)
          else
            DrawText2D(0, ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(130 * Win.Scale),
              '< ' + FreecamControlNames[Settings.FreecamControlMode] + ' >', COLOR_SECONDARY_LABEL, Alpha, 0.7);
        end;

        if SectionHeight>=Round(192*Win.Scale) then
          DrawModernCheckbox(ScaledX+Round((MARGIN+16)*Win.Scale),ContentY+Round(169*Win.Scale),
            DetachedCaption[CurrentLanguage],WorldAnchorEnabled,Alpha,
            HoverFor(ScaledX+Round((MARGIN+16)*Win.Scale),ContentY+Round(166*Win.Scale),
              Round(244*Win.Scale),Round(27*Win.Scale)));
        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;
      
      // Main Camera
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].MainCameraText, Settings.MainCamera, Alpha, True, ExpandButtonX, Settings.MainCameraSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));
      
      // Main Camera секция — контент сдвинут на +16 чтобы выровнять текст
      // элементов с текстом header'а (у toggle padding 16 px до текста).
      if Settings.MainCameraSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(235 * Settings.MainCameraSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        if SectionHeight > Round(40 * Win.Scale) then
        begin
          Settings.StepForwardSlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((25 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(25 * Win.Scale), Settings.StepForwardSlider, LanguageTexts[CurrentLanguage].StepForwardText, Alpha, Win.Scale);
        end;

        if SectionHeight > Round(70 * Win.Scale) then
          DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(60 * Win.Scale), LanguageTexts[CurrentLanguage].NewZoomText, Settings.NewViewAngle, Alpha,
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(60 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));

        if (SectionHeight > Round(110 * Win.Scale)) and Settings.NewViewAngle then
        begin
          Settings.ViewAngleSlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((95 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(95 * Win.Scale), Settings.ViewAngleSlider, LanguageTexts[CurrentLanguage].ValueText, Alpha, Win.Scale);
        end;

        if SectionHeight > Round(140 * Win.Scale) then
          DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(130 * Win.Scale), LanguageTexts[CurrentLanguage].SensitivityText, Settings.CameraSensitivity, Alpha,
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(130 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));

        if (SectionHeight > Round(170 * Win.Scale)) and Settings.CameraSensitivity then
        begin
          Settings.CameraSensitivitySlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((165 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(165 * Win.Scale), Settings.CameraSensitivitySlider, LanguageTexts[CurrentLanguage].ValueText, Alpha, Win.Scale);
        end;

        if SectionHeight > Round(205 * Win.Scale) then
          DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(200 * Win.Scale), LanguageTexts[CurrentLanguage].UnlockCameraText, Settings.UnlockCamera, Alpha,
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(200 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY,
        LanguageTexts[CurrentLanguage].PostFXText, Settings.PostFXEnable, Alpha,
        True, ExpandButtonX,
        Settings.PostFXSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      if Settings.PostFXSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(GetPostFXContentHeight * Settings.PostFXSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        if (Win.Scale>0.97) and (SectionHeight>=GetPostFXContentHeight-6) then
          EffectsDraw(ScaledX+POSTFX_BG_X+FX_PAD,ContentY+FX_PAD,Alpha);

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY,
        LightingCaption, LightingEnabled, Alpha,
        True, ExpandButtonX,
        Settings.SkyFXSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      if Settings.SkyFXSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(GetLightingHeight * Settings.SkyFXSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        if (Win.Scale>0.97) and (SectionHeight>=GetLightingHeight-6) then
          AstroDraw(ScaledX+POSTFX_BG_X+FX_PAD,ContentY+FX_PAD,Alpha);

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

      // Free Walk (раскрывающийся toggle)
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].FreeWalkText, Settings.FreecamWalkEnabled, Alpha,
        True, ExpandButtonX, Settings.FreeWalkSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      // Free Walk секция (Коллизия + комбо)
      if Settings.FreeWalkSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(70 * Settings.FreeWalkSection.AnimProgress * Win.Scale);
        if Settings.FreecamCollisionEnabled then
          SectionHeight := SectionHeight + Round(30 * Settings.FreeWalkSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        // Коллизия DMD checkbox
        if SectionHeight > Round(10 * Win.Scale) then
          DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(10 * Win.Scale), LanguageTexts[CurrentLanguage].CollisionText, Settings.FreecamCollisionEnabled, Alpha,
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(10 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));

        // Комбобокс Откл / Shift / Ctrl (с hover, только если коллизия включена)
        if Settings.FreecamCollisionEnabled and (SectionHeight > Round(40 * Win.Scale)) then
        begin
          if HoverFor(ScaledX + Round((MARGIN + 32) * Win.Scale), ContentY + Round(40 * Win.Scale),
                      Round(200 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)) > 0.5 then
            DrawText2D(0, ScaledX + Round((MARGIN + 32) * Win.Scale), ContentY + Round(45 * Win.Scale),
              LanguageTexts[CurrentLanguage].CollisionDisableText + ': < ' + CollisionDisableNames[Settings.CollisionDisableKey] + ' >', COLOR_ON_SURFACE, Alpha, 0.7)
          else
            DrawText2D(0, ScaledX + Round((MARGIN + 32) * Win.Scale), ContentY + Round(45 * Win.Scale),
              LanguageTexts[CurrentLanguage].CollisionDisableText + ': < ' + CollisionDisableNames[Settings.CollisionDisableKey] + ' >', COLOR_SECONDARY_LABEL, Alpha, 0.7);
        end;

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

    end;
    
    1: // WORLD окно
    begin
      // Max Visible Distance
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].MaxDistanceText, Settings.MaxVisibleDistance, Alpha, True, ExpandButtonX, Settings.MaxVisibleDistanceSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));
      
      // Max Visible Distance секция — контент сдвинут на +16 для
      // вертикального выравнивания текста с header.
      if Settings.MaxVisibleDistanceSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(180 * Settings.MaxVisibleDistanceSection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        if SectionHeight > Round(40 * Win.Scale) then
        begin
          Settings.MaxVisibleDistanceSlider.HoverProgress :=
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round((25 - 22) * Win.Scale),
                     Round((SLIDER_WIDTH + 30) * Win.Scale), Round(40 * Win.Scale));
          DrawModernSlider(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(25 * Win.Scale), Settings.MaxVisibleDistanceSlider, LanguageTexts[CurrentLanguage].DistanceText, Alpha, Win.Scale);

          if SectionHeight > Round(70 * Win.Scale) then
          begin
            DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(60 * Win.Scale), LanguageTexts[CurrentLanguage].WiresText, Settings.ShowWires, Alpha,
              HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(60 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));
            DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(90 * Win.Scale), LanguageTexts[CurrentLanguage].DistantModelsText, Settings.ShowDistantModels, Alpha,
              HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(90 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));
          end;
          if SectionHeight > Round(120 * Win.Scale) then
            DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(120 * Win.Scale), LanguageTexts[CurrentLanguage].TrafficLightsText, Settings.ShowTrafficLights, Alpha,
              HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(120 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));
        end;

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;
      
      // New Sky (expandable, with MegaRealism inside)
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].NewSkyText, Settings.NewSky, Alpha,
        True, ExpandButtonX, Settings.NewSkySection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      // NewSky секция (Мега реализм + город)
      if Settings.NewSkySection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(70 * Settings.NewSkySection.AnimProgress * Win.Scale);
        if Settings.MegaRealism then
          SectionHeight := SectionHeight + Round(18 * Settings.NewSkySection.AnimProgress * Win.Scale);

        DrawSectionPanel(ScaledX + Round(POSTFX_BG_X * Win.Scale), ContentY,
          Round(POSTFX_BG_W * Win.Scale), SectionHeight, Alpha);

        // Мега реализм checkbox
        if SectionHeight > Round(10 * Win.Scale) then
          DrawModernCheckbox(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(10 * Win.Scale), LanguageTexts[CurrentLanguage].MegaRealismText, Settings.MegaRealism, Alpha,
            HoverFor(ScaledX + Round((MARGIN + 16) * Win.Scale), ContentY + Round(10 * Win.Scale), Round(200 * Win.Scale), Round(20 * Win.Scale)));

        if Settings.MegaRealism and (SectionHeight >= Round(72*Win.Scale)) then
          begin
            DrawCityField(ScaledX+Round((MARGIN+16)*Win.Scale),ContentY+Round(40*Win.Scale),Alpha,Win.Scale);

          end;

        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

      // System Time — подмена AbsoluteTime симулятора на Windows time.
      // SystemTime.pas читает InitSystemTimeEnable каждый кадр, так что
      // переключение сразу применяется без рестарта.
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].SystemTimeText, Settings.SystemTimeEnable, Alpha,
        False, 0, False,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));
      DrawWeatherSection(ScaledX,ContentY,Alpha,Win.Scale);

    end;

    2: // LOCOMOTIVE окно
    begin
      // 160 БЛОК
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].Block160Text, Settings.Block160, Alpha,
        False, 0, False,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      // Исправления КЛУБ
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].ClubFixesText, Settings.NewClubPositions, Alpha,
        False, 0, False,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      // Меню разработчика (toggle + expand)
      ExpandButtonX := ScaledX + Round(250 * Win.Scale);
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].DeveloperMenuText, Settings.DeveloperMenu, Alpha, True, ExpandButtonX, Settings.DeveloperSection.Expanded,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY, Round((ITEM_HEIGHT + MARGIN) * Win.Scale));

      if Settings.DeveloperSection.AnimProgress > 0.01 then
      begin
        SectionHeight := Round(GetDeveloperContentHeight * Settings.DeveloperSection.AnimProgress * Win.Scale);

        // Фон секции
        DrawSectionPanel(ScaledX + Round((MARGIN + 12) * Win.Scale), ContentY, Round(240 * Win.Scale), SectionHeight, Alpha);

        if Settings.DeveloperMenu and (SectionHeight > Round(30 * Win.Scale)) then
          DrawDeveloperValues(ScaledX + Round((MARGIN + 24) * Win.Scale), ContentY + Round(12 * Win.Scale), Alpha, Win.Scale, SectionHeight);
        Inc(ContentY, SectionHeight + Round(MARGIN * Win.Scale));
      end;

      // RA3 подсветка
      DrawModernToggle(ScaledX + Round(MARGIN * Win.Scale), ContentY, LanguageTexts[CurrentLanguage].RA3HoverText, Settings.RA3Hover, Alpha,
        False, 0, False,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(270 * Win.Scale), Round(ITEM_HEIGHT * Win.Scale)));
      Inc(ContentY,Round((ITEM_HEIGHT+MARGIN)*Win.Scale));
      DrawModernToggle(ScaledX+Round(MARGIN*Win.Scale),ContentY,
        MicLabel('Микрофон RA-3','Мікрофон RA-3','RA-3 microphone'),PAEnabled,Alpha,False,0,False,
        HoverFor(ScaledX+Round(MARGIN*Win.Scale),ContentY,Round(270*Win.Scale),Round(ITEM_HEIGHT*Win.Scale)));
      Inc(ContentY,Round((ITEM_HEIGHT+4)*Win.Scale));
      DrawMicField(ScaledX+Round((MARGIN+5)*Win.Scale),ContentY,Alpha,Win.Scale);
      if RA3NumberSelected then begin
        Inc(ContentY,Round(40*Win.Scale));
        DrawDestinationField(ScaledX+Round((MARGIN+5)*Win.Scale),ContentY,Alpha,Win.Scale)
      end;
    end;
    
    3: // MENU окно
    begin
      // Заголовок языка
      DrawModernText(ScaledX + Round((MARGIN + 24) * Win.Scale), ContentY + Round(15 * Win.Scale), LanguageTexts[CurrentLanguage].LanguageText, COLOR_ON_SURFACE, Alpha, 0.85);
      Inc(ContentY, Round(50 * Win.Scale));
      
      // Кнопки языков в ряд (с hover-подсветкой)
      DrawModernLanguageButton(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale), LanguageTexts[CurrentLanguage].RussianText, Alpha, CurrentLanguage = langRussian,
        HoverFor(ScaledX + Round(MARGIN * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale)));
      DrawModernLanguageButton(ScaledX + Round((MARGIN + 100) * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale), LanguageTexts[CurrentLanguage].UkrainianText, Alpha, CurrentLanguage = langUkrainian,
        HoverFor(ScaledX + Round((MARGIN + 100) * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale)));
      DrawModernLanguageButton(ScaledX + Round((MARGIN + 200) * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale), LanguageTexts[CurrentLanguage].EnglishText, Alpha, CurrentLanguage = langEnglish,
        HoverFor(ScaledX + Round((MARGIN + 200) * Win.Scale), ContentY, Round(90 * Win.Scale), Round(35 * Win.Scale)));
    end;
  end;

  // Снимаем rotation-матрицу: вернёт MODELVIEW в исходное состояние,
  // которое настроил Begin2D, чтобы следующее окно/инфо-бар рисовались
  // без накопления поворотов.
  glPopMatrix;
end;

// Плавающая плашка с версией (pill + мягкая тень), появляется вместе с окнами.
procedure DrawModernInfoBar;
var
  Alpha, BarWidth, BarHeight, BarX, BarY: Integer;
  InfoText: string;
begin
  Alpha := Round(MaxF(RenderWindow.Alpha, MenuWindow.Alpha) * 255);
  if Alpha <= 0 then Exit;

  InfoText := LanguageTexts[CurrentLanguage].InfoText;
  BarHeight := 34;
  BarWidth := GetTextWidth(0, InfoText, 0.75) + 48;
  BarX := 16;
  BarY := InitResY - BarHeight - 16;

  DrawSoftShadow2D(BarX, BarY, BarWidth, BarHeight, BarHeight div 2, 10, 3, COLOR_SHADOW, Alpha div 3);
  DrawPill2D(BarX, BarY, BarWidth, BarHeight, COLOR_SURFACE, Alpha);
  DrawRoundRectOutline2D(BarX, BarY, BarWidth, BarHeight, BarHeight div 2, COLOR_BORDER_LIGHT, Alpha div 3);

  // Акцентная точка с ореолом
  DrawCircle2D_Fill(BarX + 18, BarY + BarHeight div 2, 7, COLOR_PRIMARY, Alpha div 5);
  DrawCircle2D_Fill(BarX + 18, BarY + BarHeight div 2, 4, COLOR_PRIMARY_HOVER, Alpha);

  DrawModernText(BarX + 32, BarY + 8, InfoText, COLOR_ON_SURFACE, Alpha, 0.75);
end;

{$I RailDriverPanel.inc}

procedure DrawCheatMenu; stdcall;
var
  BackgroundAlpha: Integer;
  OverlayColor: Integer;
  AnyWindowVisible: Boolean;
begin
  // Сбрасываем per-frame флаг рендера кастомных текстов СРАЗУ, до early exit.
  // Иначе при закрытом меню тексты отрендерятся один раз и потом флаг
  // больше не сбросится — texts исчезнут.
  // DrawCheatMenu вызывается раз в кадр в конце glDraw — отличное место.
  CustomTextsRenderedThisFrame := False;
  Inc(HoverFrame);
  if HoverFrame = 0 then HoverFrame := 1;

  // Проверяем смену локо/состава и подгружаем per-loco custom_texts.cfg.
  // Внутри throttle на 2 секунды — реально файл читается только при смене кабины.
  CheckLocoChangeAndReloadTexts;

  // Продолжаем рисовать во время анимации закрытия, пока альфа окон не угаснет
  AnyWindowVisible := (RenderWindow.Alpha > 0.01) or (WorldWindow.Alpha > 0.01) or
                      (LocomotiveWindow.Alpha > 0.01) or (MenuWindow.Alpha > 0.01);

  // ZDS-Booster: per-frame sync patch'а игрового hover-обработчика
  // ($743B9E call). ApplyMenuPatch вызывается ТОЛЬКО когда любая наша UI
  // на экране (F12-окна ИЛИ DevEditor); RemoveMenuPatch — когда всё закрыто,
  // чтобы игровой курсор/look-around в кабине работали штатно.
  //
  // Зачем нужно: кроме ToggleMenu есть пути (BACK TO MENU, Open Full Dev
  // Editor, F12-в-DevEditor) где UI открывается без вызова ApplyMenuPatch.
  // Без sync'а игровой обработчик продолжает крутиться поверх DevEditor и
  // падает в EAccessViolation $00721DA2 (hit-test loop с null'овыми
  // глобалами **[0x74b2a8] / *[0x74b198]).
  if (MenuVisible or DevEditorVisible or AnyWindowVisible) then
  begin
    if not MenuCallPatched then ApplyMenuPatch;
  end
  else
  begin
    if MenuCallPatched then RemoveMenuPatch;
  end;

  // Dev Editor живёт независимо от MenuVisible — его собственный тумблер.
  if (not MenuVisible) and (not AnyWindowVisible) and (not DevEditorVisible) then Exit;

  if MenuVisible then
    LoadConfigThrottled;

  UpdateAnimations;

  // Per-frame обновление dev editor'а — hover, scroll, auto-repeat. Работает
  // даже если основное меню закрыто (когда DevEditorVisible).
  UpdateDevEditorPerFrame;

  // Если открыт фуллскрин dev editor — рисуем его ВМЕСТО 4 окон. Сам Begin2D
  // делает внутри, ничего общего с состоянием обычного меню.
  if DevEditorVisible then
  begin
    DrawDevEditor;
    Exit;
  end;

  Begin2D;
  try
    // Современное затемнение фона
    if Settings.BrightnessSlider.Value > 0 then
    begin
      BackgroundAlpha := Round(Settings.BrightnessSlider.Value * RenderWindow.Alpha * 1.0);
      OverlayColor := LerpColor(COLOR_BACKGROUND, COLOR_SHADOW, 0.3);
      DrawRectangle2D(0, 0, InitResX, InitResY, OverlayColor, BackgroundAlpha, True);
    end;
    
    DestShown:=False;MicShown:=False;CityVisible:=False; AstroShown:=False;EffectsShown:=False;
    if RDTab then begin RDPanel;RDTabs;Exit end;
    // Отрисовка окон с transform эффектами
    DrawTransformWindow(RenderWindow, 0);      // RENDER окно
    DrawTransformWindow(WorldWindow, 1);       // WORLD окно  
    DrawTransformWindow(LocomotiveWindow, 2);  // LOCOMOTIVE окно
    DrawTransformWindow(MenuWindow, 3);        // MENU окно
    DrawModernInfoBar;
    RDTabs;
    DrawCityList;DrawMicList;DrawDestinations;
  finally
    End2D;
  end;
end;

// Во время drag слайдера диск не трогаем: только live-значение в RAM.
// Финальный гарантированный SaveConfig делается в HandleMouseUp (см. ниже).
var
  SliderDirty: Boolean = False;

// Старт drag'а — фиксируем якорь курсора и текущее value слайдера.
// Вызывается со всех HandleClick-сайтов вместо «голого» IsDragging := True;
// благодаря этому HandleSliderDrag дальше работает в относительном режиме
// (без рывка значения к точке клика).
procedure StartSliderDrag(var Slider: TSlider; X: Integer);
begin
  Slider.IsDragging     := True;
  Slider.DragStartX     := X;
  Slider.DragStartValue := Slider.Value;
end;

// Оптимизированная функция перетаскивания слайдера.
// Relative-mode: значение меняется на (X - DragStartX) / SLIDER_WIDTH * range,
// поэтому клик в любой части слота НЕ сдвигает элемент — ползёт только
// после реального движения мыши. Это убирает «прыжок» позиции CustomText
// при клике по слайдеру X/Y/Z.
procedure HandleSliderDrag(X: Integer; var Slider: TSlider; SliderX: Integer);
var
  Delta, Range, NewValue, OldValue: Single;
begin
  if not Slider.IsDragging then Exit;

  OldValue := Slider.Value;

  Range := Slider.MaxValue - Slider.MinValue;
  Delta := (X - Slider.DragStartX) / SLIDER_WIDTH * Range;
  NewValue := Slider.DragStartValue + Delta;

  if NewValue < Slider.MinValue then NewValue := Slider.MinValue;
  if NewValue > Slider.MaxValue then NewValue := Slider.MaxValue;

  Slider.Value := NewValue;

  if Abs(Slider.Value - OldValue) > 0.001 then
  begin
    // Синхронизация с глобальными переменными — это live-эффект, должен
    // обновляться каждый кадр без throttle.
    if @Slider = @Settings.BasespeedSlider then
      MenuFreecamBaseSpeed := Settings.BasespeedSlider.Value;
    if @Slider = @Settings.FastspeedSlider then
      MenuFreecamFastSpeed := Settings.FastspeedSlider.Value;
    if @Slider = @Settings.TurnspeedSlider then
      MenuFreecamTurnSpeed := Settings.TurnspeedSlider.Value;
    if @Slider = @Settings.StepForwardSlider then
      stepforward := Settings.StepForwardSlider.Value;
    if @Slider = @Settings.MaxVisibleDistanceSlider then
      maxvisibledistance := Settings.MaxVisibleDistanceSlider.Value;
    if @Slider = @Settings.ViewAngleSlider then
    begin
      if Settings.MainCamera and Settings.NewViewAngle then
        WriteFloatToMemory(ViewAngleSliderAddr, Settings.ViewAngleSlider.Value);
    end;
    if @Slider = @Settings.CameraSensitivitySlider then
    begin
      if Settings.MainCamera and Settings.CameraSensitivity then
        WriteFloatToMemory(CameraSensitivityAddr, Settings.CameraSensitivitySlider.Value);
    end;

    // В drag'е не пишем cfg: SaveConfig дополнительно трогает per-loco
    // тексты/картинки, из-за чего при настройке появляются микрофризы.
    SliderDirty := True;

    if (@Slider <> @Settings.BrightnessSlider) then
      ApplySettingsThrottled;
  end;
end;

procedure HandleMenuHover(X, Y: Integer); stdcall;
begin
  if not MenuVisible then Exit;
  if WeatherDragging then begin
    if (GetAsyncKeyState(VK_LBUTTON)<0) and not RDTab then WeatherDragAt(X)
    else WeatherDragging:=False;
    Exit
  end;
  
  if RDTab then Exit;
  // Обработка драггинга окон с анимацией "подхвата":
  //   - расширение по ширине, усиление тени, "бумажный" наклон по
  //     velocity курсора (см. UpdatePaperDrag). Никакого scale-bump'а:
  //     окно не "подпрыгивает", только плавно наклоняется в сторону
  //     движения и выпрямляется при остановке.
  if RenderWindow.IsDragging then
  begin
    RenderWindow.X := X - RenderWindow.DragOffsetX;
    RenderWindow.Y := Y - RenderWindow.DragOffsetY;
    if RenderWindow.Y < 0 then
      RenderWindow.Y := 0;
    RenderWindow.OriginalX := RenderWindow.X;
    RenderWindow.OriginalY := RenderWindow.Y;
    RenderWindow.TargetDragWidthExpansion := DRAG_EXPANSION;
    RenderWindow.TargetShadowIntensity := 1.8;
    PaperDragOnMouseMove(RenderWindow, X);
    RenderWindow.TargetScale := 1.0;       // без scale-bump
  end
  else
  begin
    RenderWindow.TargetDragWidthExpansion := 0.0;
    RenderWindow.TargetShadowIntensity := 0.8;
    if MenuVisible then
    begin
      RenderWindow.TargetRotation := 0.0;
      RenderWindow.TargetScale := 1.0;
    end;
  end;

  if WorldWindow.IsDragging then
  begin
    WorldWindow.X := X - WorldWindow.DragOffsetX;
    WorldWindow.Y := Y - WorldWindow.DragOffsetY;
    if WorldWindow.Y < 0 then
      WorldWindow.Y := 0;
    WorldWindow.OriginalX := WorldWindow.X;
    WorldWindow.OriginalY := WorldWindow.Y;
    WorldWindow.TargetDragWidthExpansion := DRAG_EXPANSION;
    WorldWindow.TargetShadowIntensity := 1.8;
    PaperDragOnMouseMove(WorldWindow, X);
    WorldWindow.TargetScale := 1.0;
  end
  else
  begin
    WorldWindow.TargetDragWidthExpansion := 0.0;
    WorldWindow.TargetShadowIntensity := 0.8;
    if MenuVisible then
    begin
      WorldWindow.TargetRotation := 0.0;
      WorldWindow.TargetScale := 1.0;
    end;
  end;

  if LocomotiveWindow.IsDragging then
  begin
    LocomotiveWindow.X := X - LocomotiveWindow.DragOffsetX;
    LocomotiveWindow.Y := Y - LocomotiveWindow.DragOffsetY;
    if LocomotiveWindow.Y < 0 then
      LocomotiveWindow.Y := 0;
    LocomotiveWindow.OriginalX := LocomotiveWindow.X;
    LocomotiveWindow.OriginalY := LocomotiveWindow.Y;
    LocomotiveWindow.TargetDragWidthExpansion := DRAG_EXPANSION;
    LocomotiveWindow.TargetShadowIntensity := 1.8;
    PaperDragOnMouseMove(LocomotiveWindow, X);
    LocomotiveWindow.TargetScale := 1.0;
  end
  else
  begin
    LocomotiveWindow.TargetDragWidthExpansion := 0.0;
    LocomotiveWindow.TargetShadowIntensity := 0.8;
    if MenuVisible then
    begin
      LocomotiveWindow.TargetRotation := 0.0;
      LocomotiveWindow.TargetScale := 1.0;
    end;
  end;

  if MenuWindow.IsDragging then
  begin
    MenuWindow.X := X - MenuWindow.DragOffsetX;
    MenuWindow.Y := Y - MenuWindow.DragOffsetY;
    if MenuWindow.Y < 0 then
      MenuWindow.Y := 0;
    MenuWindow.OriginalX := MenuWindow.X;
    MenuWindow.OriginalY := MenuWindow.Y;
    MenuWindow.TargetDragWidthExpansion := DRAG_EXPANSION;
    MenuWindow.TargetShadowIntensity := 1.8;
    PaperDragOnMouseMove(MenuWindow, X);
    MenuWindow.TargetScale := 1.0;
  end
  else
  begin
    MenuWindow.TargetDragWidthExpansion := 0.0;
    MenuWindow.TargetShadowIntensity := 0.8;
    if MenuVisible then
    begin
      MenuWindow.TargetRotation := 0.0;
      MenuWindow.TargetScale := 1.0;
    end;
  end;
  
  // Обработка драггинга слайдеров. Drag-origin совпадает с X, в котором
  // слайдер реально отрисовывается (= MARGIN + 16 внутри expanded секций),
  // иначе при перетаскивании thumb прыгает.
  if Settings.BrightnessSlider.IsDragging then
    HandleSliderDrag(X, Settings.BrightnessSlider, RenderWindow.X + MARGIN + 16);
  if Settings.BasespeedSlider.IsDragging then
    HandleSliderDrag(X, Settings.BasespeedSlider, RenderWindow.X + MARGIN + 16);
  if Settings.FastspeedSlider.IsDragging then
    HandleSliderDrag(X, Settings.FastspeedSlider, RenderWindow.X + MARGIN + 16);
  if Settings.TurnspeedSlider.IsDragging then
    HandleSliderDrag(X, Settings.TurnspeedSlider, RenderWindow.X + MARGIN + 16);
  if Settings.StepForwardSlider.IsDragging then
    HandleSliderDrag(X, Settings.StepForwardSlider, RenderWindow.X + MARGIN + 16);
  if Settings.MaxVisibleDistanceSlider.IsDragging then
    HandleSliderDrag(X, Settings.MaxVisibleDistanceSlider, WorldWindow.X + MARGIN + 16);
  if Settings.ViewAngleSlider.IsDragging then
    HandleSliderDrag(X, Settings.ViewAngleSlider, RenderWindow.X + MARGIN + 16);
  if Settings.CameraSensitivitySlider.IsDragging then
    HandleSliderDrag(X, Settings.CameraSensitivitySlider, RenderWindow.X + MARGIN + 16);

  // Слайдеры редактора кастомных текстов — после изменения пишем в выбранный текст.
  if CustomXSlider.IsDragging then
    HandleSliderDrag(X, CustomXSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomYSlider.IsDragging then
    HandleSliderDrag(X, CustomYSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomZSlider.IsDragging then
    HandleSliderDrag(X, CustomZSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomRXSlider.IsDragging then
    HandleSliderDrag(X, CustomRXSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomRYSlider.IsDragging then
    HandleSliderDrag(X, CustomRYSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomRZSlider.IsDragging then
    HandleSliderDrag(X, CustomRZSlider, LocomotiveWindow.X + MARGIN + 24);
  if CustomScaleSlider.IsDragging then
    HandleSliderDrag(X, CustomScaleSlider, LocomotiveWindow.X + MARGIN + 24);
  if AnyCustomSliderDragging then
    WriteSlidersToSelected;
  // Гизмо живёт в UpdateGizmoFrameRA3 (per-frame), здесь ничего не делаем.
end;

// Клики внутри Developer-секции (когда она раскрыта).
// SectionStartY — Y начала фона секции (он же ContentY в LOCOMOTIVE-блоке после
// прохождения трёх toggle'ов).
procedure HandleDeveloperSectionClick(X, Y, SectionStartY: Integer);
var
  ContentX, CurY: Integer;
  i: Integer;
begin
  ContentX := LocomotiveWindow.X + MARGIN + 24;
  CurY := SectionStartY + DEV_TOPPAD;
  Inc(CurY, DEV_LIVE_ROWS * DEV_LIVE_ROW_H);
  Inc(CurY, DEV_GAP);

  // [Open Full Dev Editor] — переключаемся в фуллскрин-режим
  if InRect(X, Y, ContentX, CurY, 190, 26) then
  begin
    DevEditorVisible := True;
    DevEditorScrollY := 0;
    DevEditorIsLastMode := True;
    Exit;
  end;
  Inc(CurY, 26 + 8);

  // [+ Add] — добавить новый текст
  if InRect(X, Y, ContentX + 160, CurY, 36, 22) then
  begin
    AddCustomText;
    SaveConfig;
    Exit;
  end;
  Inc(CurY, DEV_HDR_H);

  // Список — клик по строке выбирает её для редактирования
  for i := 0 to Length(CustomTexts) - 1 do
  begin
    if InRect(X, Y, ContentX - 4, CurY, 196, 20) then
    begin
      GT_SelectText(i);
      SyncSlidersFromSelected;
      Exit;
    end;
    Inc(CurY, DEV_LIST_ROW_H);
  end;

  // Редактор — только если что-то выбрано
  if (CustomTextSelectedIdx < 0) or (CustomTextSelectedIdx >= Length(CustomTexts)) then Exit;
  Inc(CurY, DEV_GAP);

  // [<] — предыдущий источник
  if InRect(X, Y, ContentX, CurY, 22, 22) then
  begin
    CycleSelectedSource(-1);
    SaveConfig;
    Exit;
  end;
  // [>] — следующий источник
  if InRect(X, Y, ContentX + 168, CurY, 22, 22) then
  begin
    CycleSelectedSource(+1);
    SaveConfig;
    Exit;
  end;
  Inc(CurY, DEV_EDITOR_HEADER_H);

  // Кнопки режима гизмо: T / R / S
  if InRect(X, Y, ContentX, CurY, DEV_GIZMO_BTN_W, 22) then
  begin GizmoMode := gmTranslate; SaveConfig; Exit; end;
  if InRect(X, Y, ContentX + DEV_GIZMO_BTN_W + 4, CurY, DEV_GIZMO_BTN_W, 22) then
  begin GizmoMode := gmRotate; SaveConfig; Exit; end;
  if InRect(X, Y, ContentX + 2 * (DEV_GIZMO_BTN_W + 4), CurY, DEV_GIZMO_BTN_W, 22) then
  begin GizmoMode := gmScale; SaveConfig; Exit; end;
  Inc(CurY, DEV_EDITOR_GIZMO_MODE_H);

  // Visible checkbox
  if InRect(X, Y, ContentX, CurY, 120, CHECKBOX_SIZE + 4) then
  begin
    CustomTexts[CustomTextSelectedIdx].Visible := not CustomTexts[CustomTextSelectedIdx].Visible;
    SaveConfig;
    Exit;
  end;
  Inc(CurY, DEV_EDITOR_VIS_H);

  // 7 слайдеров. Клик в любую часть слота инициирует drag.
  // Через StartSliderDrag, чтобы значение НЕ прыгало к месту клика —
  // далее HandleSliderDrag работает relative от (X, Slider.Value).
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomXSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomYSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomZSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomRXSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomRYSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomRZSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);
  if InRect(X, Y, ContentX, CurY + 15, SLIDER_WIDTH + 30, 30) then
  begin StartSliderDrag(CustomScaleSlider, X); Exit; end;
  Inc(CurY, DEV_EDITOR_SLIDER_H);

  // Delete
  if InRect(X, Y, ContentX, CurY, 80, 22) then
  begin
    DeleteSelectedCustomText;
    SaveConfig;
    Exit;
  end;
end;

// True если клик попал внутрь любого из четырёх окон меню — тогда гизмо
// игнорируем, чтобы не воровать клики у UI.
function PointInAnyMenuWindow(X, Y: Integer): Boolean;
begin
  Result := RDTab or InRect(X,Y,50,14,314,36) or
    InRect(X, Y, RenderWindow.X,     RenderWindow.Y,     RenderWindow.Width,     RenderWindow.Height) or
    InRect(X, Y, WorldWindow.X,      WorldWindow.Y,      WorldWindow.Width,      WorldWindow.Height) or
    InRect(X, Y, LocomotiveWindow.X, LocomotiveWindow.Y, LocomotiveWindow.Width, LocomotiveWindow.Height) or
    InRect(X, Y, MenuWindow.X,       MenuWindow.Y,       MenuWindow.Width,       MenuWindow.Height);
end;

procedure HandleMenuClick(X, Y: Integer); stdcall;
var
  ContentY: Integer;
  FreecamSectionY, MainCameraSectionY, MaxVisibleDistanceSectionY: Integer;
  SectionHeight: Integer;

begin
  // Если открыт фуллскрин Dev Editor — все клики перехватывает он, обычное
  // меню в этом режиме спрятано.
  if DevEditorVisible then
  begin
    HandleDevEditorClick(X, Y);
    Exit;
  end;

  if not MenuVisible then Exit;
  if DestOpen and DestinationClick(X,Y) then Exit;
  if MicOpen and MicClick(X,Y) then Exit;
  if CityClick(X,Y) then Exit;
  if MicClick(X,Y) then Exit;
  if DestinationClick(X,Y) then Exit;
  if EffectsClick(X,Y) or AstroClick(X,Y) then Exit;

  if (RenderWindow.Alpha < 0.1) and (WorldWindow.Alpha < 0.1) and (LocomotiveWindow.Alpha < 0.1) and (MenuWindow.Alpha < 0.1) then Exit;

  // 3D-гизмо обрабатывается в UpdateGizmoFrameRA3 (per-frame), так что здесь
  // ничего не делаем — клик вне окон меню провалится в обычное игровое поведение
  // (или будет перехвачен per-frame state-machine).
  
  if InRect(X,Y,50,14,144,36) then begin RDTab:=False;Exit end;
  if InRect(X,Y,202,14,162,36) then begin RDTab:=True;Exit end;
  if RDTab then begin RDClick(X,Y);Exit end;
  // MENU WINDOW
  if MenuWindow.Alpha > 0.1 then
  begin
    ContentY := MenuWindow.Y + HEADER_HEIGHT + MARGIN;
    
    // Заголовок для драггинга
    if InRect(X, Y, MenuWindow.X, MenuWindow.Y, MenuWindow.Width, HEADER_HEIGHT) then
    begin
      MenuWindow.IsDragging := True;
      MenuWindow.DragOffsetX := X - MenuWindow.X;
      MenuWindow.DragOffsetY := Y - MenuWindow.Y;
      MenuWindow.PrevDragX  := X;     // seed paper-drag velocity tracking
      MenuWindow.DragVelX   := 0.0;
      Exit;
    end;
    
    // Кнопки языков
    Inc(ContentY, 50); // Пропускаем заголовок
    
    // Русский
    if InRect(X, Y, MenuWindow.X + MARGIN, ContentY, 90, 35) then
    begin
      CurrentLanguage := langRussian;
      SaveConfig;
      Exit;
    end;
    
    // Украинский
    if InRect(X, Y, MenuWindow.X + MARGIN + 100, ContentY, 90, 35) then
    begin
      CurrentLanguage := langUkrainian;
      SaveConfig;
      Exit;
    end;
    
    // Английский
    if InRect(X, Y, MenuWindow.X + MARGIN + 200, ContentY, 90, 35) then
    begin
      CurrentLanguage := langEnglish;
      SaveConfig;
      Exit;
    end;
  end;
  
  // RENDER WINDOW
  if RenderWindow.Alpha > 0.1 then
  begin
    ContentY := RenderWindow.Y + HEADER_HEIGHT + MARGIN;
    
    // Заголовок для драггинга
    if InRect(X, Y, RenderWindow.X, RenderWindow.Y, RenderWindow.Width, HEADER_HEIGHT) then
    begin
      RenderWindow.IsDragging := True;
      RenderWindow.DragOffsetX := X - RenderWindow.X;
      RenderWindow.DragOffsetY := Y - RenderWindow.Y;
      RenderWindow.PrevDragX  := X;
      RenderWindow.DragVelX   := 0.0;
      Exit;
    end;
    
    // Freecam expand button
    if InRect(X, Y, RenderWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.FreecamSection.Expanded := not Settings.FreecamSection.Expanded;
      if Settings.FreecamSection.Expanded then CollapseGraphics;
      Exit;
    end;
    
    // Freecam toggle
    if InRect(X, Y, RenderWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.Freecam := not Settings.Freecam;
      if Settings.Freecam then begin CollapseGraphics;Settings.FreecamSection.Expanded := True end;
  
      SaveConfig;
      SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
      SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);
      LoadConfigForced;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);
    
    // Freecam section content
    FreecamSectionY := ContentY;
    if Settings.FreecamSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(208 * Settings.FreecamSection.AnimProgress);
      if SectionHeight > 50 then
      begin
        // Слайдер базовой скорости
        if InRect(X, Y, RenderWindow.X + MARGIN + 16, FreecamSectionY + 25, SLIDER_WIDTH + 30, 30) then
        begin
          StartSliderDrag(Settings.BasespeedSlider, X);
          Exit;
        end;
        // Слайдер быстрой скорости
        if InRect(X, Y, RenderWindow.X + MARGIN + 16, FreecamSectionY + 75, SLIDER_WIDTH + 30, 30) then
        begin
          StartSliderDrag(Settings.FastspeedSlider, X);
          Exit;
        end;
      end;
      // Комбобокс управления: WASD / Стрелочки
      if (SectionHeight > 130) and InRect(X, Y, RenderWindow.X + MARGIN + 16, FreecamSectionY + 120, 200, ITEM_HEIGHT) then
      begin
        Settings.FreecamControlMode := (Settings.FreecamControlMode + 1) mod FREECAM_CONTROL_COUNT;
        FreecamControlMode := Settings.FreecamControlMode;
        SaveConfig;
        Exit;
      end;
      if (SectionHeight>=192) and InRect(X,Y,RenderWindow.X+MARGIN+16,FreecamSectionY+166,244,27) then
      begin
        SetStationaryCamera(not WorldAnchorEnabled);
        SaveConfig;
        Exit
      end;
      Inc(ContentY, SectionHeight + MARGIN);
    end;
    
    // Main Camera expand button
    if InRect(X, Y, RenderWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.MainCameraSection.Expanded := not Settings.MainCameraSection.Expanded;
      if Settings.MainCameraSection.Expanded then CollapseGraphics;
      Exit;
    end;
    
    // Main Camera toggle
    if InRect(X, Y, RenderWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.MainCamera := not Settings.MainCamera;
      if Settings.MainCamera then 
      begin
        CollapseGraphics;
        Settings.MainCameraSection.Expanded := True
      end
      else
      begin
        if ViewAnglePatched then
          RemoveViewAnglePatch;
        RestoreCameraSensitivity;
        SetCameraUnlockEnabled(False);
        SetCameraZoomEnabled(False);
      end;
      
      if Settings.MainCamera then
      begin
        if Settings.NewViewAngle then
          ApplyViewAnglePatch;
        if Settings.CameraSensitivity then
          ApplyCameraSensitivity;
        SetCameraUnlockEnabled(Settings.UnlockCamera);
        SetCameraZoomEnabled(Settings.NewViewAngle);
      end;
        
      SaveConfig;
      SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
      SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);
    
    // Main Camera section
    MainCameraSectionY := ContentY;
    if Settings.MainCameraSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(235 * Settings.MainCameraSection.AnimProgress);
      
      // Клик по слайдеру StepForward
      if (SectionHeight > 40) and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 15, SLIDER_WIDTH + 30, 30) then
      begin
        StartSliderDrag(Settings.StepForwardSlider, X);
        Exit;
      end;
      
      // Клик по галочке "Новый угол обзора"
      if (SectionHeight > 70) and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 60, 200, 20) then
      begin
        Settings.NewViewAngle := not Settings.NewViewAngle;
        
        if Settings.MainCamera and Settings.NewViewAngle then
          ApplyViewAnglePatch
        else
          RemoveViewAnglePatch;
          
        SetCameraZoomEnabled(Settings.MainCamera and Settings.NewViewAngle);
        SaveConfig;
        Exit;
      end;
      
      // Клик по слайдеру угла обзора
      if (SectionHeight > 110) and Settings.NewViewAngle and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 85, SLIDER_WIDTH + 30, 30) then
      begin
        StartSliderDrag(Settings.ViewAngleSlider, X);
        Exit;
      end;
      
      // Галочка чувствительности камеры
      if (SectionHeight > 140) and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 130, 200, 20) then
      begin
        Settings.CameraSensitivity := not Settings.CameraSensitivity;
        
        if Settings.MainCamera and Settings.CameraSensitivity then
          ApplyCameraSensitivity
        else
          RestoreCameraSensitivity;
          
        SaveConfig;
        Exit;
      end;
      
      // Слайдер чувствительности камеры
      if (SectionHeight > 170) and Settings.CameraSensitivity and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 155, SLIDER_WIDTH + 30, 30) then
      begin
        StartSliderDrag(Settings.CameraSensitivitySlider, X);
        Exit;
      end;

      // Галочка высокочастотного RMB-поворота камеры
      if (SectionHeight > 205) and InRect(X, Y, RenderWindow.X + MARGIN + 16, MainCameraSectionY + 200, 200, 20) then
      begin
        Settings.UnlockCamera := not Settings.UnlockCamera;
        SetCameraUnlockEnabled(Settings.MainCamera and Settings.UnlockCamera);
        SaveConfig;
        Exit;
      end;

      Inc(ContentY, SectionHeight + MARGIN);
    end;

    if InRect(X, Y, RenderWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.PostFXSection.Expanded := not Settings.PostFXSection.Expanded;
      if Settings.PostFXSection.Expanded then begin
        Settings.SkyFXSection.Expanded:=False;
        Settings.MainCameraSection.Expanded:=False;
        Settings.FreecamSection.Expanded:=False;
        Settings.FreeWalkSection.Expanded:=False
      end;
      Exit;
    end;

    if InRect(X, Y, RenderWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.PostFXEnable:=not Settings.PostFXEnable;
      InitPostFXEnable:=Settings.PostFXEnable;
      if Settings.PostFXEnable then Settings.PostFXSection.Expanded:=True;
      if Settings.PostFXSection.Expanded then begin
        Settings.SkyFXSection.Expanded:=False;
        Settings.MainCameraSection.Expanded:=False;
        Settings.FreecamSection.Expanded:=False;
        Settings.FreeWalkSection.Expanded:=False
      end;

      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    if Settings.PostFXSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(GetPostFXContentHeight * Settings.PostFXSection.AnimProgress);

      Inc(ContentY, SectionHeight + MARGIN);
    end;

    if InRect(X, Y, RenderWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.SkyFXSection.Expanded := not Settings.SkyFXSection.Expanded;
      if Settings.SkyFXSection.Expanded then begin
        Settings.PostFXSection.Expanded:=False;
        Settings.MainCameraSection.Expanded:=False;
        Settings.FreecamSection.Expanded:=False;
        Settings.FreeWalkSection.Expanded:=False
      end;
      Exit;
    end;

    if InRect(X, Y, RenderWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      ToggleLighting;
      if Settings.SkyFXSection.Expanded then begin
        Settings.PostFXSection.Expanded:=False;
        Settings.MainCameraSection.Expanded:=False;
        Settings.FreecamSection.Expanded:=False;
        Settings.FreeWalkSection.Expanded:=False
      end;

      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    if Settings.SkyFXSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(GetLightingHeight * Settings.SkyFXSection.AnimProgress);

      Inc(ContentY, SectionHeight + MARGIN);
    end;

    // Free Walk expand button
    if InRect(X, Y, RenderWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.FreeWalkSection.Expanded := not Settings.FreeWalkSection.Expanded;
      if Settings.FreeWalkSection.Expanded then CollapseGraphics;
      Exit;
    end;

    // Free Walk toggle
    if InRect(X, Y, RenderWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.FreecamWalkEnabled := not Settings.FreecamWalkEnabled;
      FreecamWalkMode := Settings.FreecamWalkEnabled;
      if Settings.FreecamWalkEnabled then begin CollapseGraphics;Settings.FreeWalkSection.Expanded := True end;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    // Free Walk секция
    if Settings.FreeWalkSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(70 * Settings.FreeWalkSection.AnimProgress);
      if Settings.FreecamCollisionEnabled then
        SectionHeight := SectionHeight + Round(30 * Settings.FreeWalkSection.AnimProgress);

      // Коллизия DMD checkbox
      if (SectionHeight > 10) and InRect(X, Y, RenderWindow.X + MARGIN + 16, ContentY + 5, 200, ITEM_HEIGHT) then
      begin
        Settings.FreecamCollisionEnabled := not Settings.FreecamCollisionEnabled;
        FreecamCollision := Settings.FreecamCollisionEnabled;
        SaveConfig;
        Exit;
      end;

      // Комбобокс Откл / Shift / Ctrl
      if Settings.FreecamCollisionEnabled and (SectionHeight > 40) and
         InRect(X, Y, RenderWindow.X + MARGIN + 32, ContentY + 35, 200, ITEM_HEIGHT) then
      begin
        Settings.CollisionDisableKey := (Settings.CollisionDisableKey + 1) mod COLLISION_DISABLE_COUNT;
        FreecamCollisionDisableKey := Settings.CollisionDisableKey;
        SaveConfig;
        Exit;
      end;

      Inc(ContentY, SectionHeight + MARGIN);
    end;

  end;
  
  // WORLD WINDOW
  if WorldWindow.Alpha > 0.1 then
  begin
    ContentY := WorldWindow.Y + HEADER_HEIGHT + MARGIN;
    
    // Заголовок для драггинга
    if InRect(X, Y, WorldWindow.X, WorldWindow.Y, WorldWindow.Width, HEADER_HEIGHT) then
    begin
      WorldWindow.IsDragging := True;
      WorldWindow.DragOffsetX := X - WorldWindow.X;
      WorldWindow.DragOffsetY := Y - WorldWindow.Y;
      WorldWindow.PrevDragX  := X;
      WorldWindow.DragVelX   := 0.0;
      Exit;
    end;
    
    // Max Visible Distance expand button
    if InRect(X, Y, WorldWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.WeatherSection.Expanded:=False;
      Settings.MaxVisibleDistanceSection.Expanded := not Settings.MaxVisibleDistanceSection.Expanded;
      Exit;
    end;
    
    // Max Visible Distance toggle
    if InRect(X, Y, WorldWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.WeatherSection.Expanded:=False;
      Settings.MaxVisibleDistance := not Settings.MaxVisibleDistance;
      if Settings.MaxVisibleDistance then 
      begin
        Settings.MaxVisibleDistanceSection.Expanded := True;
        ApplyDistanceSettings;
      end
      else
      begin
        RestoreOriginalDistanceValues;
      end;
      
      SaveConfig;
      SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
      SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);
      LastConfigReadTime := GetTickCount;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);
    
    // Max Visible Distance секция
    MaxVisibleDistanceSectionY := ContentY;
    if Settings.MaxVisibleDistanceSection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(180 * Settings.MaxVisibleDistanceSection.AnimProgress);
      if SectionHeight > 40 then
      begin
        // Слайдер дальности
        if InRect(X, Y, WorldWindow.X + MARGIN + 16, MaxVisibleDistanceSectionY + 15, SLIDER_WIDTH + 30, 30) then
        begin
          StartSliderDrag(Settings.MaxVisibleDistanceSlider, X);
          Exit;
        end;
        
        // Чекбоксы
        if (SectionHeight > 70) and InRect(X, Y, WorldWindow.X + MARGIN + 16, MaxVisibleDistanceSectionY + 60, 200, 20) then
        begin
          Settings.ShowWires := not Settings.ShowWires;
          if Settings.MaxVisibleDistance then 
            ApplyDistanceSettings;
          SaveConfig;
          Exit;
        end;
        if (SectionHeight > 100) and InRect(X, Y, WorldWindow.X + MARGIN + 16, MaxVisibleDistanceSectionY + 90, 200, 20) then
        begin
          Settings.ShowDistantModels := not Settings.ShowDistantModels;
          if Settings.MaxVisibleDistance then 
            ApplyDistanceSettings;
          SaveConfig;
          Exit;
        end;
        if (SectionHeight > 130) and InRect(X, Y, WorldWindow.X + MARGIN + 16, MaxVisibleDistanceSectionY + 120, 200, 20) then
        begin
          Settings.ShowTrafficLights := not Settings.ShowTrafficLights;
          if Settings.MaxVisibleDistance then 
            ApplyDistanceSettings;
          SaveConfig;
          Exit;
        end;
      end;
      Inc(ContentY, SectionHeight + MARGIN);
    end;
    
    // NewSky expand button
    if InRect(X, Y, WorldWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) then
    begin
      Settings.WeatherSection.Expanded:=False;
      Settings.NewSkySection.Expanded := not Settings.NewSkySection.Expanded;
      Exit;
    end;

    // New Sky toggle
    if InRect(X, Y, WorldWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.NewSky := not Settings.NewSky;
      Settings.WeatherSection.Expanded:=False;
      if Settings.NewSky then Settings.NewSkySection.Expanded := True;
      SaveConfig;
      SyncConfigFromMenu(Settings.Freecam, Settings.MainCamera, Settings.MaxVisibleDistance, Settings.NewSky);
      SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    // NewSky секция (MegaRealism + city)
    if Settings.NewSkySection.AnimProgress > 0.01 then
    begin
      SectionHeight := Round(70 * Settings.NewSkySection.AnimProgress);
      if Settings.MegaRealism then
        SectionHeight := SectionHeight + Round(18 * Settings.NewSkySection.AnimProgress);

      // MegaRealism checkbox
      if (SectionHeight > 10) and InRect(X, Y, WorldWindow.X + MARGIN + 16, ContentY + 5, 200, ITEM_HEIGHT) then
      begin
        Settings.MegaRealism := not Settings.MegaRealism;
        SaveConfig;
        SyncMegaRealismConfig(Settings.MegaRealism, Settings.MegaRealismCityIndex);
        Exit;
      end;

      Inc(ContentY, SectionHeight + MARGIN);
    end;

    // System Time toggle — пишет в InitSystemTimeEnable, который
    // SystemTime.pas читает на каждый кадр.
    if InRect(X, Y, WorldWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.SystemTimeEnable := not Settings.SystemTimeEnable;
      InitSystemTimeEnable := Settings.SystemTimeEnable;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY,ITEM_HEIGHT+MARGIN);
    if InRect(X,Y,WorldWindow.X,ContentY,WorldWindow.Width,ITEM_HEIGHT+MARGIN+WeatherHeight) then begin
      WeatherMouseDown(X,Y,ContentY);
      Exit
    end;
  end;

  // LOCOMOTIVE WINDOW
  if LocomotiveWindow.Alpha > 0.1 then
  begin
    ContentY := LocomotiveWindow.Y + HEADER_HEIGHT + MARGIN;

    // Заголовок для драггинга
    if InRect(X, Y, LocomotiveWindow.X, LocomotiveWindow.Y, LocomotiveWindow.Width, HEADER_HEIGHT) then
    begin
      LocomotiveWindow.IsDragging := True;
      LocomotiveWindow.DragOffsetX := X - LocomotiveWindow.X;
      LocomotiveWindow.DragOffsetY := Y - LocomotiveWindow.Y;
      LocomotiveWindow.PrevDragX  := X;
      LocomotiveWindow.DragVelX   := 0.0;
      Exit;
    end;

    // 160 БЛОК
    if InRect(X, Y, LocomotiveWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.Block160 := not Settings.Block160;
      BilBlock160 := Settings.Block160;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    // Исправления КЛУБ
    if InRect(X, Y, LocomotiveWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.NewClubPositions := not Settings.NewClubPositions;
      if Settings.NewClubPositions then
        ApplyClubPositionsPatch
      else
        RemoveClubPositionsPatch;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    // Меню разработчика — клик по кнопке expand ИЛИ по toggle:
    //   обе превратились в одно действие — «открыть фуллскрин Dev Editor».
    //   Inline-панель (Speed/Limit/Target/Distance + Custom texts) больше не
    //   разворачиваем — пользователь хочет сразу редактор.
    if InRect(X, Y, LocomotiveWindow.X + 250, ContentY + 6, BUTTON_SIZE, BUTTON_SIZE) or
       InRect(X, Y, LocomotiveWindow.X + MARGIN, ContentY, 220, ITEM_HEIGHT) then
    begin
      Settings.DeveloperMenu := True;
      Settings.DeveloperSection.Expanded := False;
      DevEditorVisible := True;
      DevEditorScrollY := 0;
      DevEditorIsLastMode := True;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY, ITEM_HEIGHT + MARGIN);

    // === Кликабельные зоны внутри Developer-секции — оставлены на случай,
    // если кто-то вручную развернёт inline-панель из конфига. В нормальной
    // работе мы её больше не показываем ===
    if Settings.DeveloperMenu and (Settings.DeveloperSection.AnimProgress > 0.5) then
      HandleDeveloperSectionClick(X, Y, ContentY);
    if Settings.DeveloperSection.AnimProgress>0.01 then Inc(ContentY,Round(GetDeveloperContentHeight*Settings.DeveloperSection.AnimProgress)+MARGIN);
    if InRect(X, Y, LocomotiveWindow.X + MARGIN, ContentY, 250, ITEM_HEIGHT) then
    begin
      Settings.RA3Hover := not Settings.RA3Hover;
      SaveConfig;
      Exit;
    end;
    Inc(ContentY,ITEM_HEIGHT+MARGIN);
    if InRect(X,Y,LocomotiveWindow.X+MARGIN,ContentY,270,ITEM_HEIGHT) then begin
      PAEnabled:=not PAEnabled;
      if not PAEnabled then PAStop(True);
      SaveConfig;Exit
    end;

  end;
end;

function IsRA3HoverEnabled: Boolean;
begin
  Result := Settings.RA3Hover;
end;

// === ОПТИМИЗИРОВАННАЯ ФУНКЦИЯ ОТПУСКАНИЯ МЫШИ ===
procedure HandleMenuMouseUp; stdcall;
begin
  // Dev editor всегда обрабатывает свой mouseUp (release scrollbar drag/auto-repeat),
  // даже если основное меню спрятано.
  if DevEditorVisible then
    HandleDevEditorMouseUp;

  if not MenuVisible then Exit;
  
  // Останавливаем драггинг окон. Сбрасываем paper-drag velocity, иначе
  // при следующем нажатии rotation начнёт с inherit-значения.
  RenderWindow.IsDragging := False;     RenderWindow.DragVelX := 0.0;
  WorldWindow.IsDragging := False;      WorldWindow.DragVelX := 0.0;
  LocomotiveWindow.IsDragging := False; LocomotiveWindow.DragVelX := 0.0;
  MenuWindow.IsDragging := False;       MenuWindow.DragVelX := 0.0;
  
  // Возвращаем размеры окон к нормальным
  RenderWindow.TargetDragWidthExpansion := 0.0;
  WorldWindow.TargetDragWidthExpansion := 0.0;
  LocomotiveWindow.TargetDragWidthExpansion := 0.0;
  MenuWindow.TargetDragWidthExpansion := 0.0;

  // Возвращаем тени к нормальным
  RenderWindow.TargetShadowIntensity := 0.8;
  WorldWindow.TargetShadowIntensity := 0.8;
  LocomotiveWindow.TargetShadowIntensity := 0.8;
  MenuWindow.TargetShadowIntensity := 0.8;

  // Сбрасываем наклон и подъём от перетаскивания — плавный возврат к норме
  RenderWindow.TargetRotation := 0.0;
  WorldWindow.TargetRotation := 0.0;
  LocomotiveWindow.TargetRotation := 0.0;
  MenuWindow.TargetRotation := 0.0;

  RenderWindow.TargetScale := 1.0;
  WorldWindow.TargetScale := 1.0;
  LocomotiveWindow.TargetScale := 1.0;
  MenuWindow.TargetScale := 1.0;
  
  // Останавливаем драггинг слайдеров
  WeatherDragging:=False;
  Settings.BrightnessSlider.IsDragging := False;
  Settings.BasespeedSlider.IsDragging := False;
  Settings.FastspeedSlider.IsDragging := False;
  Settings.TurnspeedSlider.IsDragging := False;
  Settings.StepForwardSlider.IsDragging := False;
  Settings.MaxVisibleDistanceSlider.IsDragging := False;
  Settings.ViewAngleSlider.IsDragging := False;
  Settings.CameraSensitivitySlider.IsDragging := False;

  // Если drag слайдера успел запачкать настройки, но throttle не дал
  // записать на диск — финальный гарантированный save при отпускании.
  if SliderDirty then
  begin
    SaveConfig;
    SliderDirty := False;
  end;

  // Слайдеры редактора кастомных текстов
  if AnyCustomSliderDragging then
  begin
    WriteSlidersToSelected;
    SaveConfig;
  end;
  CustomXSlider.IsDragging := False;
  CustomYSlider.IsDragging := False;
  CustomZSlider.IsDragging := False;
  CustomRXSlider.IsDragging := False;
  CustomRYSlider.IsDragging := False;
  CustomRZSlider.IsDragging := False;
  CustomScaleSlider.IsDragging := False;
  // Гизмо обрабатывает MouseUp сам в UpdateGizmoFrameRA3.

  // Применяем все настройки при отпускании мыши
  if Settings.MaxVisibleDistance then
    ApplyDistanceSettings;
  if Settings.MainCamera and Settings.CameraSensitivity then
    ApplyCameraSensitivity;
end;

procedure ToggleMenu; stdcall;
var
  CenterX, CenterY: Integer;
begin
  DestShown:=False;DestOpen:=False;MicOpen:=False;MicShown:=False;CityOpen:=False; CityVisible:=False; AstroShown:=False;EffectsShown:=False;
  WeatherDragging:=False;
  // === F12-toggle ===
  // Closing with F12 should always return to the standard menu next time.
  DevEditorIsLastMode:=False;
  if DevEditorVisible then begin
    DevEditorVisible:=False;DevEditorScrollY:=0;
    DevEditorComboboxOpen:=False;DEDragging:=False;
    DevEditorBtnHeldCardIdx:=-1;
    SaveConfig
  end;

  MenuVisible := not MenuVisible;
  if MenuVisible then PAStop(False);

  if MenuVisible then
  begin
    ShowCursor(True);
    LoadConfigForced;
    
    LastFrameTime := MenuClockSeconds;
    
    CenterX := InitResX div 2;
    CenterY := InitResY div 2;
    
    MenuAnimationProgress := 0.0;
    MenuTargetProgress := 1.0;
    
    // === RENDER WINDOW ===
    // НЕ ТРОГАЕМ OriginalX и OriginalY!
    RenderWindow.X := CenterX;
    RenderWindow.Y := CenterY;
    RenderWindow.Alpha := 0.0;
    RenderWindow.TargetAlpha := 1.0;
    RenderWindow.Scale := 0.3;
    RenderWindow.TargetScale := 1.0;
    RenderWindow.TransformProgress := 0.0;
    RenderWindow.TargetTransformProgress := 1.0;
    RenderWindow.Rotation := 15.0 * PI / 180.0;
    RenderWindow.TargetRotation := 0.0;
    RenderWindow.TranslateY := -200.0;
    RenderWindow.TargetTranslateY := 0.0;
    RenderWindow.DragWidthExpansion := 0.0;
    RenderWindow.TargetDragWidthExpansion := 0.0;
    RenderWindow.ShadowIntensity := 0.0;
    RenderWindow.TargetShadowIntensity := 0.8;
    RenderWindow.IsDragging := False;
    
    // === WORLD WINDOW ===
    WorldWindow.X := CenterX;
    WorldWindow.Y := CenterY;
    WorldWindow.Alpha := 0.0;
    WorldWindow.TargetAlpha := 1.0;
    WorldWindow.Scale := 0.3;
    WorldWindow.TargetScale := 1.0;
    WorldWindow.TransformProgress := 0.0;
    WorldWindow.TargetTransformProgress := 1.0;
    WorldWindow.Rotation := -10.0 * PI / 180.0;
    WorldWindow.TargetRotation := 0.0;
    WorldWindow.TranslateY := -150.0;
    WorldWindow.TargetTranslateY := 0.0;
    WorldWindow.DragWidthExpansion := 0.0;
    WorldWindow.TargetDragWidthExpansion := 0.0;
    WorldWindow.ShadowIntensity := 0.0;
    WorldWindow.TargetShadowIntensity := 0.8;
    WorldWindow.IsDragging := False;
    
    // === LOCOMOTIVE WINDOW ===
    LocomotiveWindow.X := CenterX;
    LocomotiveWindow.Y := CenterY;
    LocomotiveWindow.Alpha := 0.0;
    LocomotiveWindow.TargetAlpha := 1.0;
    LocomotiveWindow.Scale := 0.3;
    LocomotiveWindow.TargetScale := 1.0;
    LocomotiveWindow.TransformProgress := 0.0;
    LocomotiveWindow.TargetTransformProgress := 1.0;
    LocomotiveWindow.Rotation := 20.0 * PI / 180.0;
    LocomotiveWindow.TargetRotation := 0.0;
    LocomotiveWindow.TranslateY := -100.0;
    LocomotiveWindow.TargetTranslateY := 0.0;
    LocomotiveWindow.DragWidthExpansion := 0.0;
    LocomotiveWindow.TargetDragWidthExpansion := 0.0;
    LocomotiveWindow.ShadowIntensity := 0.0;
    LocomotiveWindow.TargetShadowIntensity := 0.8;
    LocomotiveWindow.IsDragging := False;
    
    // === MENU WINDOW ===
    MenuWindow.X := CenterX;
    MenuWindow.Y := CenterY;
    MenuWindow.Alpha := 0.0;
    MenuWindow.TargetAlpha := 1.0;
    MenuWindow.Scale := 0.3;
    MenuWindow.TargetScale := 1.0;
    MenuWindow.TransformProgress := 0.0;
    MenuWindow.TargetTransformProgress := 1.0;
    MenuWindow.Rotation := -25.0 * PI / 180.0;
    MenuWindow.TargetRotation := 0.0;
    MenuWindow.TranslateY := -250.0;
    MenuWindow.TargetTranslateY := 0.0;
    MenuWindow.DragWidthExpansion := 0.0;
    MenuWindow.TargetDragWidthExpansion := 0.0;
    MenuWindow.ShadowIntensity := 0.0;
    MenuWindow.TargetShadowIntensity := 0.8;
    MenuWindow.IsDragging := False;
    
    ApplyMenuPatch;
  end
  else
  begin
    ShowCursor(False);

    MenuTargetProgress := 0.0;

    // Отпускаем перетаскивание, чтобы окна корректно «улетели» обратно к центру
    RenderWindow.IsDragging := False;
    WorldWindow.IsDragging := False;
    LocomotiveWindow.IsDragging := False;
    MenuWindow.IsDragging := False;

    RenderWindow.TargetAlpha := 0.0;
    RenderWindow.TargetScale := 0.3;
    RenderWindow.TargetTransformProgress := 0.0;
    RenderWindow.TargetRotation := -15.0 * PI / 180.0;
    RenderWindow.TargetTranslateY := -200.0;
    RenderWindow.TargetShadowIntensity := 0.0;
    
    WorldWindow.TargetAlpha := 0.0;
    WorldWindow.TargetScale := 0.3;
    WorldWindow.TargetTransformProgress := 0.0;
    WorldWindow.TargetRotation := 10.0 * PI / 180.0;
    WorldWindow.TargetTranslateY := -150.0;
    WorldWindow.TargetShadowIntensity := 0.0;
    
    LocomotiveWindow.TargetAlpha := 0.0;
    LocomotiveWindow.TargetScale := 0.3;
    LocomotiveWindow.TargetTransformProgress := 0.0;
    LocomotiveWindow.TargetRotation := -20.0 * PI / 180.0;
    LocomotiveWindow.TargetTranslateY := -100.0;
    LocomotiveWindow.TargetShadowIntensity := 0.0;
    
    MenuWindow.TargetAlpha := 0.0;
    MenuWindow.TargetScale := 0.3;
    MenuWindow.TargetTransformProgress := 0.0;
    MenuWindow.TargetRotation := 25.0 * PI / 180.0;
    MenuWindow.TargetTranslateY := -250.0;
    MenuWindow.TargetShadowIntensity := 0.0;

    RemoveMenuPatch;
  end;
end;

// ===========================================================================
//  DEV EDITOR — реализация
// ===========================================================================

// Помощник: True, если точка (X,Y) внутри прямоугольника RX..RX+RW ? RY..RY+RH.
function DEInRect(X, Y, RX, RY, RW, RH: Integer): Boolean;
begin
  Result := (X >= RX) and (X <= RX + RW) and (Y >= RY) and (Y <= RY + RH);
end;

// Заголовок столбца над ячейкой — отцентрирован над полем значения,
// крупнее и контрастнее, чтобы было читаемо.
procedure DEDrawHdrLabel(CenterX, Y: Integer; const Lbl: string; Alpha: Integer);
var
  W: Integer;
begin
  // Грубая оценка ширины текста (px на символ при size=0.6 ? 7).
  W := GetTextWidth(0,Lbl,0.6);
  DrawText2D(0, CenterX - W div 2 + 1, Y + 1, Lbl, COLOR_SHADOW, Alpha div 3, 0.6);
  DrawText2D(0, CenterX - W div 2, Y, Lbl, COLOR_ACCENT, Alpha, 0.6);
end;

// Рисуем «[?] value [+]» ячейку с заголовком над полем значения.
// IsHotMinus/IsHotPlus — для подсветки кнопок при hover.
procedure DEDrawValueCell(X, Y: Integer; const Lbl, ValStr: string;
  Alpha: Integer; IsHotMinus, IsHotPlus: Boolean);
var
  BtnY, ValX, ValTextX, ValTextY: Integer;
  CMinus, CPlus: Integer;
  TextW: Integer;
begin
  BtnY := Y;
  ValX := X + DE_BTN_SMALL + 2;

  // Заголовок столбца (X / Y / Z / RX / RY / RZ / Scale) — над value-полем.
  // Подняли на 3 px ближе к верху карточки.
  DEDrawHdrLabel(ValX + DE_VAL_W div 2, Y - 21, Lbl, Alpha);

  // Кнопка [-] ---------------------------------------------------------------
  if IsHotMinus then CMinus := COLOR_PRIMARY else CMinus := COLOR_SURFACE_VARIANT;
  DrawStyledRect(X, BtnY, DE_BTN_SMALL, DE_BTN_SMALL, CMinus, Alpha, True, COLOR_BORDER);
  // «?» — текст чуть выше центра кнопки.
  DrawText2D(0, X + (DE_BTN_SMALL - 6) div 2, BtnY - 1,
    '-', COLOR_ON_SURFACE, Alpha, 0.7);

  // Поле значения -----------------------------------------------------------
  DrawStyledRect(ValX, BtnY, DE_VAL_W, DE_BTN_SMALL,
    COLOR_SURFACE, Alpha, True, COLOR_BORDER);
  // Центрируем числовой текст (оценка по 7 px/символ при size=0.6).
  TextW := GetTextWidth(0,ValStr,0.6);
  if TextW > DE_VAL_W - 4 then TextW := DE_VAL_W - 4;
  ValTextX := ValX + (DE_VAL_W - TextW) div 2;
  // Подняли значения чуть выше — ближе к верху поля (было +5).
  ValTextY := BtnY;
  DrawText2D(0, ValTextX + 1, ValTextY + 1, ValStr, COLOR_SHADOW, Alpha div 3, 0.6);
  DrawText2D(0, ValTextX,     ValTextY,     ValStr, COLOR_ON_SURFACE, Alpha, 0.6);

  // Кнопка [+] --------------------------------------------------------------
  if IsHotPlus then CPlus := COLOR_PRIMARY else CPlus := COLOR_SURFACE_VARIANT;
  DrawStyledRect(ValX + DE_VAL_W + 2, BtnY, DE_BTN_SMALL, DE_BTN_SMALL,
    CPlus, Alpha, True, COLOR_BORDER);
  DrawText2D(0, ValX + DE_VAL_W + 2 + (DE_BTN_SMALL - 6) div 2, BtnY - 1,
    '+', COLOR_ON_SURFACE, Alpha, 0.7);
end;

// Тестируем, в каком hot-spot'е находится точка (MX,MY) относительно карточки
// с верхним левым углом (CardX, CardY) и шириной CardW. Карточка имеет
// фиксированную раскладку — должна совпадать с DrawDevEditor.
// Возвращает DE_HOT_* код или DE_HOT_NONE.
function DEHotspotAtPoint(MX, MY, CardX, CardY, CardW: Integer): Integer;
var
  CellX, CellY: Integer;
  i: Integer;
  Steps: array[0..6] of Integer;
  StepHotMinus: array[0..6] of Integer;
  StepHotPlus:  array[0..6] of Integer;
  StepHotVal:   array[0..6] of Integer;
begin
  Result := DE_HOT_NONE;
  CellY := CardY + 30;

  // Поле "Name" — над index'ом, в верхней полосе карточки. Высота ~18px.
  // Хитбокс шире чем сам текст (от CardX до начала value-strip), чтобы было
  // удобно попадать мышью.
  if DEInRect(MX, MY, CardX + 4, CardY + 4, DE_IDX_W + DE_SOURCE_W - 4, 20) then
  begin
    Result := DE_HOT_NAME;
    Exit;
  end;

  // Source-combobox / Path-display.
  // В режиме images клик по path не открывает combobox, выделяет карточку.
  if DEInRect(MX, MY, CardX + DE_IDX_W, CellY, DE_SOURCE_W, DE_BTN_SMALL) then
  begin
    if DEEditMode = demImages then
      Result := DE_HOT_NONE  // path не интерактивен; выделение через клик "по пустому"
    else
      Result := DE_HOT_SOURCE;
    Exit;
  end;

  // Семь -/value/+ ячеек по списку. Value-rect между [-] и [+] —
  // отдельный hotspot активирует text-input.
  Steps[0] := DE_HOT_X_MINUS;  StepHotMinus[0] := DE_HOT_X_MINUS;  StepHotPlus[0] := DE_HOT_X_PLUS;  StepHotVal[0] := DE_HOT_X_VAL;
  Steps[1] := DE_HOT_Y_MINUS;  StepHotMinus[1] := DE_HOT_Y_MINUS;  StepHotPlus[1] := DE_HOT_Y_PLUS;  StepHotVal[1] := DE_HOT_Y_VAL;
  Steps[2] := DE_HOT_Z_MINUS;  StepHotMinus[2] := DE_HOT_Z_MINUS;  StepHotPlus[2] := DE_HOT_Z_PLUS;  StepHotVal[2] := DE_HOT_Z_VAL;
  Steps[3] := DE_HOT_RX_MINUS; StepHotMinus[3] := DE_HOT_RX_MINUS; StepHotPlus[3] := DE_HOT_RX_PLUS; StepHotVal[3] := DE_HOT_RX_VAL;
  Steps[4] := DE_HOT_RY_MINUS; StepHotMinus[4] := DE_HOT_RY_MINUS; StepHotPlus[4] := DE_HOT_RY_PLUS; StepHotVal[4] := DE_HOT_RY_VAL;
  Steps[5] := DE_HOT_RZ_MINUS; StepHotMinus[5] := DE_HOT_RZ_MINUS; StepHotPlus[5] := DE_HOT_RZ_PLUS; StepHotVal[5] := DE_HOT_RZ_VAL;
  Steps[6] := DE_HOT_S_MINUS;  StepHotMinus[6] := DE_HOT_S_MINUS;  StepHotPlus[6] := DE_HOT_S_PLUS;  StepHotVal[6] := DE_HOT_S_VAL;

  CellX := CardX + DE_IDX_W + DE_SOURCE_W + 8;
  for i := 0 to 6 do
  begin
    // [-]
    if DEInRect(MX, MY, CellX, CellY, DE_BTN_SMALL, DE_BTN_SMALL) then
    begin Result := StepHotMinus[i]; Exit; end;
    // [+]
    if DEInRect(MX, MY, CellX + DE_BTN_SMALL + 2 + DE_VAL_W + 2, CellY,
      DE_BTN_SMALL, DE_BTN_SMALL) then
    begin Result := StepHotPlus[i]; Exit; end;
    // VALUE — между ними. Активирует text-input.
    if DEInRect(MX, MY, CellX + DE_BTN_SMALL + 2, CellY, DE_VAL_W, DE_BTN_SMALL) then
    begin Result := StepHotVal[i]; Exit; end;
    Inc(CellX, DE_CELL_W);
  end;

  // Color swatch / Browse-кнопка — по той же горизонтальной полосе.
  if DEInRect(MX, MY, CellX, CellY, DE_SWATCH_W - 8, DE_BTN_SMALL) then
  begin
    if DEEditMode = demImages then
      Result := DE_HOT_IMG_BROWSE
    else
      Result := DE_HOT_COLOR;
    Exit;
  end;
  Inc(CellX, DE_SWATCH_W);

  // Visible
  if DEInRect(MX, MY, CellX, CellY, DE_BTN_SMALL, DE_BTN_SMALL) then
  begin Result := DE_HOT_VISIBLE; Exit; end;
  Inc(CellX, DE_VISIBLE_W);

  // Delete
  if DEInRect(MX, MY, CellX, CellY, DE_DELETE_W - 4, DE_BTN_SMALL) then
  begin Result := DE_HOT_DELETE; Exit; end;
end;

// Хотспот внутри value-strip группы (XYZ/RXRYRZ/Scale).
// CellY = CardY + 30 (как у текста). CellX начинается с CardX + 8.
function DEGrpHotspotAtPoint(MX, MY, CardX, CardY: Integer): Integer;
var
  CellX, CellY, i: Integer;
  StepHotMinus: array[0..6] of Integer;
  StepHotPlus:  array[0..6] of Integer;
  StepHotVal:   array[0..6] of Integer;
begin
  Result := DE_HOT_NONE;
  CellY := CardY + 30;
  StepHotMinus[0] := DE_HOT_X_MINUS;  StepHotPlus[0] := DE_HOT_X_PLUS;  StepHotVal[0] := DE_HOT_X_VAL;
  StepHotMinus[1] := DE_HOT_Y_MINUS;  StepHotPlus[1] := DE_HOT_Y_PLUS;  StepHotVal[1] := DE_HOT_Y_VAL;
  StepHotMinus[2] := DE_HOT_Z_MINUS;  StepHotPlus[2] := DE_HOT_Z_PLUS;  StepHotVal[2] := DE_HOT_Z_VAL;
  StepHotMinus[3] := DE_HOT_RX_MINUS; StepHotPlus[3] := DE_HOT_RX_PLUS; StepHotVal[3] := DE_HOT_RX_VAL;
  StepHotMinus[4] := DE_HOT_RY_MINUS; StepHotPlus[4] := DE_HOT_RY_PLUS; StepHotVal[4] := DE_HOT_RY_VAL;
  StepHotMinus[5] := DE_HOT_RZ_MINUS; StepHotPlus[5] := DE_HOT_RZ_PLUS; StepHotVal[5] := DE_HOT_RZ_VAL;
  StepHotMinus[6] := DE_HOT_S_MINUS;  StepHotPlus[6] := DE_HOT_S_PLUS;  StepHotVal[6] := DE_HOT_S_VAL;
  CellX := CardX + 8;
  for i := 0 to 6 do
  begin
    if DEInRect(MX, MY, CellX, CellY, DE_BTN_SMALL, DE_BTN_SMALL) then
    begin Result := StepHotMinus[i]; Exit; end;
    if DEInRect(MX, MY, CellX + DE_BTN_SMALL + 2 + DE_VAL_W + 2, CellY,
      DE_BTN_SMALL, DE_BTN_SMALL) then
    begin Result := StepHotPlus[i]; Exit; end;
    if DEInRect(MX, MY, CellX + DE_BTN_SMALL + 2, CellY, DE_VAL_W, DE_BTN_SMALL) then
    begin Result := StepHotVal[i]; Exit; end;
    Inc(CellX, DE_CELL_W);
  end;
end;

// Применить шаг +/? к выбранной карточке.
procedure DEApplyStep(CardIdx, Hotspot: Integer; Sign: Integer);
begin
  if (CardIdx < 0) or (CardIdx >= Length(CustomTexts)) then Exit;
  case Hotspot of
    DE_HOT_X_MINUS, DE_HOT_X_PLUS:   CustomTexts[CardIdx].X  := CustomTexts[CardIdx].X  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Y_MINUS, DE_HOT_Y_PLUS:   CustomTexts[CardIdx].Y  := CustomTexts[CardIdx].Y  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Z_MINUS, DE_HOT_Z_PLUS:   CustomTexts[CardIdx].Z  := CustomTexts[CardIdx].Z  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_RX_MINUS, DE_HOT_RX_PLUS: CustomTexts[CardIdx].RX := CustomTexts[CardIdx].RX + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RY_MINUS, DE_HOT_RY_PLUS: CustomTexts[CardIdx].RY := CustomTexts[CardIdx].RY + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RZ_MINUS, DE_HOT_RZ_PLUS: CustomTexts[CardIdx].RZ := CustomTexts[CardIdx].RZ + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_S_MINUS, DE_HOT_S_PLUS:
    begin
      CustomTexts[CardIdx].Scale := CustomTexts[CardIdx].Scale + Sign * GizmoScaleSteps[GizmoScaleIndex];
      if CustomTexts[CardIdx].Scale < 0.0005 then CustomTexts[CardIdx].Scale := 0.0005;
    end;
  end;
  if CardIdx = CustomTextSelectedIdx then SyncSlidersFromSelected;
end;

// +/- для значений группы (аналог DEApplyStep для CustomTextGroups).
procedure DEApplyStepGroup(GrpIdx, Hotspot: Integer; Sign: Integer);
begin
  if (GrpIdx < 0) or (GrpIdx >= Length(CustomTextGroups)) then Exit;
  case Hotspot of
    DE_HOT_X_MINUS, DE_HOT_X_PLUS:   CustomTextGroups[GrpIdx].X  := CustomTextGroups[GrpIdx].X  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Y_MINUS, DE_HOT_Y_PLUS:   CustomTextGroups[GrpIdx].Y  := CustomTextGroups[GrpIdx].Y  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Z_MINUS, DE_HOT_Z_PLUS:   CustomTextGroups[GrpIdx].Z  := CustomTextGroups[GrpIdx].Z  + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_RX_MINUS, DE_HOT_RX_PLUS: CustomTextGroups[GrpIdx].RX := CustomTextGroups[GrpIdx].RX + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RY_MINUS, DE_HOT_RY_PLUS: CustomTextGroups[GrpIdx].RY := CustomTextGroups[GrpIdx].RY + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RZ_MINUS, DE_HOT_RZ_PLUS: CustomTextGroups[GrpIdx].RZ := CustomTextGroups[GrpIdx].RZ + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_S_MINUS, DE_HOT_S_PLUS:
    begin
      CustomTextGroups[GrpIdx].Scale := CustomTextGroups[GrpIdx].Scale + Sign * GizmoScaleSteps[GizmoScaleIndex];
      if CustomTextGroups[GrpIdx].Scale < 0.0005 then CustomTextGroups[GrpIdx].Scale := 0.0005;
    end;
  end;
end;

// True если хот-спот это +/- кнопка (поддерживает auto-repeat при удержании).
function DEIsRepeatableHotspot(H: Integer): Boolean;
begin
  Result :=
    (H = DE_HOT_X_MINUS) or (H = DE_HOT_X_PLUS) or
    (H = DE_HOT_Y_MINUS) or (H = DE_HOT_Y_PLUS) or
    (H = DE_HOT_Z_MINUS) or (H = DE_HOT_Z_PLUS) or
    (H = DE_HOT_RX_MINUS) or (H = DE_HOT_RX_PLUS) or
    (H = DE_HOT_RY_MINUS) or (H = DE_HOT_RY_PLUS) or
    (H = DE_HOT_RZ_MINUS) or (H = DE_HOT_RZ_PLUS) or
    (H = DE_HOT_S_MINUS) or (H = DE_HOT_S_PLUS);
end;

function DEHotspotSign(H: Integer): Integer;
begin
  case H of
    DE_HOT_X_MINUS, DE_HOT_Y_MINUS, DE_HOT_Z_MINUS,
    DE_HOT_RX_MINUS, DE_HOT_RY_MINUS, DE_HOT_RZ_MINUS,
    DE_HOT_S_MINUS: Result := -1;
  else
    Result := 1;
  end;
end;

// =====================================================================
//  TEXT-INPUT helpers (textbox-режим в DevEditor)
// =====================================================================

// Конвертация VK-кода (0..255) в ANSI-символ с учётом текущей раскладки
// и состояния SHIFT/CapsLock. #0 если клавиша не даёт printable-символа.
function DEVKToChar(VK: Integer): AnsiChar;
var
  KbState: TKeyboardState;
  Buf: array[0..2] of AnsiChar;
  Res: Integer;
begin
  Result := #0;
  if not GetKeyboardState(KbState) then Exit;
  Res := ToAscii(VK, MapVirtualKey(VK, 0), KbState, @Buf, 0);
  if Res = 1 then Result := Buf[0];
end;

// True если в этом тике (с учётом delay+rate) клавиша должна "выстрелить".
// Поведение: первый press > fire сразу, +350мс > начать repeat, потом каждые 50мс.
function DEKeyShouldFire(VK: Integer): Boolean;
var
  Now_, FirstFire, LastFire: Cardinal;
  IsDown: Boolean;
begin
  Result := False;
  IsDown := (GetAsyncKeyState(VK) and $8000) <> 0;
  FirstFire := DETextInputKeyFirstFire[VK];
  LastFire  := DETextInputKeyLastFire[VK];
  if not IsDown then
  begin
    DETextInputKeyFirstFire[VK] := 0;
    DETextInputKeyLastFire[VK] := 0;
    Exit;
  end;
  Now_ := GetTickCount;
  // Только что нажали — fire сразу.
  if FirstFire = 0 then
  begin
    DETextInputKeyFirstFire[VK] := Now_;
    DETextInputKeyLastFire[VK] := Now_;
    Result := True;
    Exit;
  end;
  // Repeat: после задержки 350мс — каждые 50мс.
  if (Now_ - FirstFire > 350) and (Now_ - LastFire > 50) then
  begin
    DETextInputKeyLastFire[VK] := Now_;
    Result := True;
  end;
end;

// Чтение строки из системного clipboard (CF_TEXT, ANSI).
function DEClipboardGet: string;
var
  H: THandle;
  P: PAnsiChar;
begin
  Result := '';
  if not OpenClipboard(0) then Exit;
  try
    H := GetClipboardData(CF_TEXT);
    if H = 0 then Exit;
    P := GlobalLock(H);
    if P = nil then Exit;
    try
      Result := string(P);
    finally
      GlobalUnlock(H);
    end;
  finally
    CloseClipboard;
  end;
end;

// Запись строки в clipboard (CF_TEXT, ANSI).
procedure DEClipboardSet(const S: string);
var
  H: THandle;
  P: PAnsiChar;
  L: Integer;
begin
  if not OpenClipboard(0) then Exit;
  try
    EmptyClipboard;
    L := Length(S);
    H := GlobalAlloc(GMEM_MOVEABLE, L + 1);
    if H = 0 then Exit;
    P := GlobalLock(H);
    if P = nil then Exit;
    if L > 0 then Move(PAnsiChar(AnsiString(S))^, P^, L);
    P[L] := #0;
    GlobalUnlock(H);
    SetClipboardData(CF_TEXT, H);
  finally
    CloseClipboard;
  end;
end;

// Открыть text-input на конкретной карточке/поле. Buffer заполняем
// текущим значением — пользователь может стирать или редактировать.
// При активации содержимое сразу «выделено» (AllSelected = True), как в обычном
// textbox: первый ввод символа заменяет всё, Ctrl+C копирует целиком.
procedure DETextInputBegin(Kind: TDETextInputKind; CardIdx, Hotspot: Integer);
var
  V: Single;
  i: Integer;
begin
  DETextInputActive := True;
  DETextInputKind := Kind;
  DETextInputCardIdx := CardIdx;
  DETextInputHotspot := Hotspot;
  DETextInputAllSelected := True;
  DETextInputCursorBlinkStart := GetTickCount;
  FillChar(DETextInputKeyFirstFire, SizeOf(DETextInputKeyFirstFire), 0);
  FillChar(DETextInputKeyLastFire,  SizeOf(DETextInputKeyLastFire),  0);
  case Kind of
    tikValue:
    begin
      V := 0.0;
      // Достаём текущее значение в зависимости от поля + EditMode.
      if CardIdx >= 10000 then
      begin
        // Значение группы (CardIdx = GrpIdx + 10000)
        i := CardIdx - 10000;
        if (i >= 0) and (i < Length(CustomTextGroups)) then
          case Hotspot of
            DE_HOT_X_VAL:  V := CustomTextGroups[i].X;
            DE_HOT_Y_VAL:  V := CustomTextGroups[i].Y;
            DE_HOT_Z_VAL:  V := CustomTextGroups[i].Z;
            DE_HOT_RX_VAL: V := CustomTextGroups[i].RX;
            DE_HOT_RY_VAL: V := CustomTextGroups[i].RY;
            DE_HOT_RZ_VAL: V := CustomTextGroups[i].RZ;
            DE_HOT_S_VAL:  V := CustomTextGroups[i].Scale;
          end;
      end
      else if DEEditMode = demImages then
      begin
        if (CardIdx >= 0) and (CardIdx < Length(CustomImages)) then
          case Hotspot of
            DE_HOT_X_VAL:  V := CustomImages[CardIdx].X;
            DE_HOT_Y_VAL:  V := CustomImages[CardIdx].Y;
            DE_HOT_Z_VAL:  V := CustomImages[CardIdx].Z;
            DE_HOT_RX_VAL: V := CustomImages[CardIdx].RX;
            DE_HOT_RY_VAL: V := CustomImages[CardIdx].RY;
            DE_HOT_RZ_VAL: V := CustomImages[CardIdx].RZ;
            DE_HOT_S_VAL:  V := Sqrt(CustomImages[CardIdx].Width * CustomImages[CardIdx].Height);
          end;
      end
      else
      begin
        if (CardIdx >= 0) and (CardIdx < Length(CustomTexts)) then
          case Hotspot of
            DE_HOT_X_VAL:  V := CustomTexts[CardIdx].X;
            DE_HOT_Y_VAL:  V := CustomTexts[CardIdx].Y;
            DE_HOT_Z_VAL:  V := CustomTexts[CardIdx].Z;
            DE_HOT_RX_VAL: V := CustomTexts[CardIdx].RX;
            DE_HOT_RY_VAL: V := CustomTexts[CardIdx].RY;
            DE_HOT_RZ_VAL: V := CustomTexts[CardIdx].RZ;
            DE_HOT_S_VAL:  V := CustomTexts[CardIdx].Scale;
          end;
      end;
      DETextInputBuffer := FormatGizmoFloat(V, 6);
    end;
    tikName:
    begin
      if Hotspot = DE_HOT_GRP_NAME then
      begin
        // Переименование группы
        if (CardIdx >= 0) and (CardIdx < Length(CustomTextGroups)) then
          DETextInputBuffer := CustomTextGroups[CardIdx].Name
        else
          DETextInputBuffer := '';
      end
      else if DEEditMode = demImages then
      begin
        if (CardIdx >= 0) and (CardIdx < Length(CustomImages)) then
          DETextInputBuffer := CustomImages[CardIdx].Name
        else
          DETextInputBuffer := '';
      end
      else
      begin
        if (CardIdx >= 0) and (CardIdx < Length(CustomTexts)) then
          DETextInputBuffer := CustomTexts[CardIdx].Name
        else
          DETextInputBuffer := '';
      end;
    end;
  end;
end;

// Парсит DETextInputBuffer как Float (с точкой/запятой), возвращает True
// если успешно. Дефолт = 0.0.
function DEParseInputFloat(out V: Single): Boolean;
var
  S: string;
  Code: Integer;
begin
  S := StringReplace(Trim(DETextInputBuffer), ',', '.', [rfReplaceAll]);
  if S = '' then begin V := 0.0; Result := True; Exit; end;
  Val(S, V, Code);
  Result := (Code = 0);
  if not Result then V := 0.0;
end;

// Применяет содержимое buffer'а к выбранному полю и закрывает text-input.
procedure DETextInputCommit;
var
  V, K, OldSize: Single;
  GI: Integer;
begin
  if not DETextInputActive then Exit;
  case DETextInputKind of
    tikValue:
    if DEParseInputFloat(V) then
    begin
      if DETextInputCardIdx >= 10000 then
      begin
        // Значение группы (CardIdx = GrpIdx + 10000)
        GI := DETextInputCardIdx - 10000;
        if (GI >= 0) and (GI < Length(CustomTextGroups)) then
          case DETextInputHotspot of
            DE_HOT_X_VAL:  CustomTextGroups[GI].X     := V;
            DE_HOT_Y_VAL:  CustomTextGroups[GI].Y     := V;
            DE_HOT_Z_VAL:  CustomTextGroups[GI].Z     := V;
            DE_HOT_RX_VAL: CustomTextGroups[GI].RX    := V;
            DE_HOT_RY_VAL: CustomTextGroups[GI].RY    := V;
            DE_HOT_RZ_VAL: CustomTextGroups[GI].RZ    := V;
            DE_HOT_S_VAL:
            begin
              if V < 0.0005 then V := 0.0005;
              CustomTextGroups[GI].Scale := V;
            end;
          end;
      end
      else if DEEditMode = demImages then
      begin
        if (DETextInputCardIdx >= 0) and (DETextInputCardIdx < Length(CustomImages)) then
          case DETextInputHotspot of
            DE_HOT_X_VAL:  CustomImages[DETextInputCardIdx].X  := V;
            DE_HOT_Y_VAL:  CustomImages[DETextInputCardIdx].Y  := V;
            DE_HOT_Z_VAL:  CustomImages[DETextInputCardIdx].Z  := V;
            DE_HOT_RX_VAL: CustomImages[DETextInputCardIdx].RX := V;
            DE_HOT_RY_VAL: CustomImages[DETextInputCardIdx].RY := V;
            DE_HOT_RZ_VAL: CustomImages[DETextInputCardIdx].RZ := V;
            DE_HOT_S_VAL:
            begin
              // Size = sqrt(W*H); пропорционально мутируем W и H.
              OldSize := Sqrt(CustomImages[DETextInputCardIdx].Width *
                              CustomImages[DETextInputCardIdx].Height);
              if OldSize < 0.0001 then OldSize := 0.0001;
              if V < 0.001 then V := 0.001;
              K := V / OldSize;
              CustomImages[DETextInputCardIdx].Width  := CustomImages[DETextInputCardIdx].Width  * K;
              CustomImages[DETextInputCardIdx].Height := CustomImages[DETextInputCardIdx].Height * K;
            end;
          end;
      end
      else
      begin
        if (DETextInputCardIdx >= 0) and (DETextInputCardIdx < Length(CustomTexts)) then
          case DETextInputHotspot of
            DE_HOT_X_VAL:  CustomTexts[DETextInputCardIdx].X     := V;
            DE_HOT_Y_VAL:  CustomTexts[DETextInputCardIdx].Y     := V;
            DE_HOT_Z_VAL:  CustomTexts[DETextInputCardIdx].Z     := V;
            DE_HOT_RX_VAL: CustomTexts[DETextInputCardIdx].RX    := V;
            DE_HOT_RY_VAL: CustomTexts[DETextInputCardIdx].RY    := V;
            DE_HOT_RZ_VAL: CustomTexts[DETextInputCardIdx].RZ    := V;
            DE_HOT_S_VAL:
            begin
              if V < 0.0005 then V := 0.0005;
              CustomTexts[DETextInputCardIdx].Scale := V;
            end;
          end;
        // Слайдеры в Locomotive окне зеркалят выбранный текст —
        // обновим если пользователь редактировал именно его.
        if DETextInputCardIdx = CustomTextSelectedIdx then
          SyncSlidersFromSelected;
      end;
    end;
    tikName:
    begin
      if DETextInputHotspot = DE_HOT_GRP_NAME then
      begin
        // Переименование группы
        if (DETextInputCardIdx >= 0) and (DETextInputCardIdx < Length(CustomTextGroups)) then
          CustomTextGroups[DETextInputCardIdx].Name := DETextInputBuffer;
      end
      else if DEEditMode = demImages then
      begin
        if (DETextInputCardIdx >= 0) and (DETextInputCardIdx < Length(CustomImages)) then
          CustomImages[DETextInputCardIdx].Name := DETextInputBuffer;
      end
      else
      begin
        if (DETextInputCardIdx >= 0) and (DETextInputCardIdx < Length(CustomTexts)) then
          CustomTexts[DETextInputCardIdx].Name := StringReplace(StringReplace(DETextInputBuffer,#13,' ',[rfReplaceAll]),#10,' ',[rfReplaceAll]);
      end;
    end;
  end;
  DETextInputActive := False;
  DETextInputBuffer := '';
  SaveConfig;
end;

// Закрыть text-input без применения.
procedure DETextInputCancel;
begin
  DETextInputActive := False;
  DETextInputBuffer := '';
end;

// Per-frame обработка клавиатуры в textbox-режиме. Зовётся из UpdateDevEditorPerFrame.
procedure DEProcessTextInputKeys;
var
  c: AnsiChar;
  vk: Integer;
  CtrlHeld: Boolean;
  CharsAllowed: Boolean;
begin
  if not DETextInputActive then Exit;
  CtrlHeld := (GetAsyncKeyState(VK_CONTROL) and $8000) <> 0;

  // Enter — apply; Esc — cancel; Tab — apply (и закрыть, чтобы пользователь
  // мог быстро перейти в следующее поле кликом).
  if DEKeyShouldFire(VK_RETURN) then
  begin
    DETextInputCommit;
    Exit;
  end;
  if DEKeyShouldFire(VK_ESCAPE) then
  begin
    DETextInputCancel;
    Exit;
  end;
  if DEKeyShouldFire(VK_TAB) then
  begin
    DETextInputCommit;
    Exit;
  end;

  // BackSpace — удалить последний символ. Для упрощения курсор всегда
  // в конце строки (без LEFT/RIGHT/HOME/END).
  if DEKeyShouldFire(VK_BACK) then
  begin
    if DETextInputAllSelected then
    begin
      // «Выделено» — просто чистим всё.
      DETextInputBuffer := '';
      DETextInputAllSelected := False;
    end
    else if Length(DETextInputBuffer) > 0 then
      DETextInputBuffer := Copy(DETextInputBuffer, 1, Length(DETextInputBuffer) - 1);
    Exit;
  end;

  // Delete — то же что Backspace для нашего упрощённого редактора.
  if DEKeyShouldFire(VK_DELETE) then
  begin
    if DETextInputAllSelected then
    begin
      DETextInputBuffer := '';
      DETextInputAllSelected := False;
    end;
    Exit;
  end;

  // Ctrl+C — копировать всё (selection или весь buffer — у нас одно и то же).
  if CtrlHeld and DEKeyShouldFire(Ord('C')) then
  begin
    DEClipboardSet(DETextInputBuffer);
    // Selection остаётся, чтобы можно было сразу нажать Ctrl+V в другом поле.
    Exit;
  end;
  // Ctrl+V — вставить. Если выделено — заменяет; иначе append в конец.
  if CtrlHeld and DEKeyShouldFire(Ord('V')) then
  begin
    if DETextInputAllSelected then
    begin
      DETextInputBuffer := DEClipboardGet;
      DETextInputAllSelected := False;
    end
    else
      DETextInputBuffer := DETextInputBuffer + DEClipboardGet;
    Exit;
  end;
  // Ctrl+X — вырезать (copy + clear).
  if CtrlHeld and DEKeyShouldFire(Ord('X')) then
  begin
    DEClipboardSet(DETextInputBuffer);
    DETextInputBuffer := '';
    DETextInputAllSelected := False;
    Exit;
  end;
  // Ctrl+A — re-select все. Не очищает (clipboard потом возьмёт всё).
  if CtrlHeld and DEKeyShouldFire(Ord('A')) then
  begin
    DETextInputAllSelected := True;
    Exit;
  end;

  // Обычные printable-клавиши. Идём по диапазону 0..255 VK-кодов и берём
  // те, что дают printable char через ToAscii. Это honors раскладку и SHIFT.
  // Ctrl-комбинации уже обработаны выше — здесь их пропускаем.
  if CtrlHeld then Exit;

  for vk := 32 to 222 do
  begin
    if DEKeyShouldFire(vk) then
    begin
      c := DEVKToChar(vk);
      if c = #0 then Continue;
      // Для tikValue фильтруем — допускаем только цифры, точку/запятую, минус.
      CharsAllowed := False;
      case DETextInputKind of
        tikValue:
          CharsAllowed := (c in ['0'..'9', '.', ',', '-', '+']);
        tikName:
          // Имя — любой printable-символ, но не управляющие.
          CharsAllowed := (Ord(c) >= 32) and (Ord(c) <> 127);
      end;
      if CharsAllowed then
      begin
        // Если был выделен весь buffer — первый ввод заменяет (как в обычном textbox).
        if DETextInputAllSelected then
        begin
          DETextInputBuffer := '';
          DETextInputAllSelected := False;
        end;
        DETextInputBuffer := DETextInputBuffer + string(c);
      end;
    end;
  end;
end;

// =====================================================================
//  IMAGE-CARD helpers (DevEditor режим Images)
// =====================================================================

// Применить +/- шаг к полю image-карточки. CardIdx = индекс в CustomImages.
procedure DEApplyStepImage(CardIdx, Hotspot, Sign: Integer);
begin
  if (CardIdx < 0) or (CardIdx >= Length(CustomImages)) then Exit;
  case Hotspot of
    DE_HOT_X_MINUS, DE_HOT_X_PLUS:   CustomImages[CardIdx].X      := CustomImages[CardIdx].X      + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Y_MINUS, DE_HOT_Y_PLUS:   CustomImages[CardIdx].Y      := CustomImages[CardIdx].Y      + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_Z_MINUS, DE_HOT_Z_PLUS:   CustomImages[CardIdx].Z      := CustomImages[CardIdx].Z      + Sign * GizmoPosSteps[GizmoPosIndex];
    DE_HOT_RX_MINUS, DE_HOT_RX_PLUS: CustomImages[CardIdx].RX     := CustomImages[CardIdx].RX     + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RY_MINUS, DE_HOT_RY_PLUS: CustomImages[CardIdx].RY     := CustomImages[CardIdx].RY     + Sign * GizmoRotSteps[GizmoRotIndex];
    DE_HOT_RZ_MINUS, DE_HOT_RZ_PLUS: CustomImages[CardIdx].RZ     := CustomImages[CardIdx].RZ     + Sign * GizmoRotSteps[GizmoRotIndex];
    // S-кнопки в режиме images переинтерпретируются: одновременно меняют W и H
    // пропорционально (uniform scale). Если нужен раздельный edit — пользователь
    // использует gizmo + scale-mode либо правит custom_images.cfg вручную.
    DE_HOT_S_MINUS, DE_HOT_S_PLUS:
    begin
      CustomImages[CardIdx].Width  := CustomImages[CardIdx].Width  + Sign * GizmoScaleSteps[GizmoScaleIndex];
      CustomImages[CardIdx].Height := CustomImages[CardIdx].Height + Sign * GizmoScaleSteps[GizmoScaleIndex];
      if CustomImages[CardIdx].Width  < 0.005 then CustomImages[CardIdx].Width  := 0.005;
      if CustomImages[CardIdx].Height < 0.005 then CustomImages[CardIdx].Height := 0.005;
    end;
  end;
end;

// Открывает GetOpenFileName-диалог Windows, возвращает выбранный путь.
// Поддерживаемые расширения зеркалят LoadTextureFromFile (BMP/JPG/TGA + O3TC).
function BrowseForImageFile(out FilePath: string): Boolean;
var
  Ofn: TOpenFilename;
  Buf: array[0..MAX_PATH] of Char;
begin
  Result := False;
  FillChar(Ofn, SizeOf(Ofn), 0);
  FillChar(Buf, SizeOf(Buf), 0);
  Ofn.lStructSize := SizeOf(Ofn);
  // hWnd: 0 = topmost dialog. У DLL нет main-window'а, и так нормально.
  Ofn.hwndOwner   := 0;
  Ofn.lpstrFilter :=
    'Images (*.bmp;*.jpg;*.tga;*.o3tc)' + #0 + '*.bmp;*.jpg;*.tga;*.o3tc' + #0 +
    'All files (*.*)' + #0 + '*.*' + #0#0;
  Ofn.lpstrFile     := Buf;
  Ofn.nMaxFile      := MAX_PATH;
  Ofn.lpstrTitle    := 'ZDS-Booster: pick a 3D image texture';
  Ofn.Flags         := OFN_FILEMUSTEXIST or OFN_PATHMUSTEXIST or OFN_HIDEREADONLY;
  if GetOpenFileName(Ofn) then
  begin
    FilePath := string(Buf);
    Result := True;
  end;
end;

// Удобный helper: добавить новую картинку и сразу открыть Browse-диалог
// для выбора файла. Если диалог отменили — картинка всё равно добавлена,
// но без текстуры (можно потом нажать Browse в её карточке).
procedure AddCustomImageAndBrowse;
var
  P: string;
  N: Integer;
begin
  AddCustomImage; // CustomImages3D
  N := Length(CustomImages) - 1;
  if (N < 0) then Exit;
  if BrowseForImageFile(P) then
  begin
    // SetSelectedImageTexturePath работает с текущим CustomImageSelectedIdx,
    // но AddCustomImage уже выставил его в N — так что просто зовём.
    SetSelectedImageTexturePath(P);
  end;
  // Активируем гизмо для новой картинки.
  GT_SelectImage(N);
  SaveConfig;
end;

// Открыть диалог выбора файла и заменить текстуру у текущей выделенной картинки.
// Если выделена не картинка — ничего не делает.
procedure DoBrowseForSelectedImage;
var
  P: string;
begin
  if (CustomImageSelectedIdx < 0) or (CustomImageSelectedIdx >= Length(CustomImages)) then Exit;
  if BrowseForImageFile(P) then
  begin
    SetSelectedImageTexturePath(P);
    SaveConfig;
  end;
end;

// Построить display list для текстового режима DevEditor:
// порядок — группы (каждая > заголовок + раскрытые дети), потом корневые элементы.
// ListY — абсолютная Y-координата верха списка. Результат — суммарная высота контента.
procedure BuildDEDisplayList(ListY: Integer);
var
  g, i, CurY: Integer;
  Cnt: Integer;
  GH: Integer;
begin
  // Подсчитаем максимальный размер
  Cnt := Length(CustomTextGroups);
  for i := 0 to Length(CustomTexts) - 1 do Inc(Cnt);
  SetLength(DEDisplayList, Cnt);
  DEDisplayCount := 0;
  CurY := ListY + 6;
  // Сначала группы с их детьми
  for g := 0 to Length(CustomTextGroups) - 1 do
  begin
    // Выбранная группа — увеличенная высота (с контролами XYZ/RX/RY/RZ/S)
    if g = CustomGroupSelectedIdx then GH := DE_GROUP_H_SEL
    else GH := DE_GROUP_H;
    if DEDisplayCount >= Length(DEDisplayList) then
      SetLength(DEDisplayList, Length(DEDisplayList) + 64);
    DEDisplayList[DEDisplayCount].Kind := dekGroup;
    DEDisplayList[DEDisplayCount].DataIdx := g;
    DEDisplayList[DEDisplayCount].YPos := CurY;
    DEDisplayList[DEDisplayCount].ItemH := GH;
    DEDisplayList[DEDisplayCount].Indent := 0;
    Inc(DEDisplayCount);
    Inc(CurY, GH + DE_CARD_GAP);
    if CustomTextGroups[g].Expanded then
      for i := 0 to Length(CustomTexts) - 1 do
        if CustomTexts[i].GroupIdx = g then
        begin
          if DEDisplayCount >= Length(DEDisplayList) then
            SetLength(DEDisplayList, Length(DEDisplayList) + 64);
          DEDisplayList[DEDisplayCount].Kind := dekText;
          DEDisplayList[DEDisplayCount].DataIdx := i;
          DEDisplayList[DEDisplayCount].YPos := CurY;
          DEDisplayList[DEDisplayCount].ItemH := DE_CARD_H;
          DEDisplayList[DEDisplayCount].Indent := DE_GROUP_INDENT;
          Inc(DEDisplayCount);
          Inc(CurY, DE_CARD_H + DE_CARD_GAP);
        end;
  end;
  // Корневые элементы (GroupIdx < 0)
  for i := 0 to Length(CustomTexts) - 1 do
    if CustomTexts[i].GroupIdx < 0 then
    begin
      if DEDisplayCount >= Length(DEDisplayList) then
        SetLength(DEDisplayList, Length(DEDisplayList) + 64);
      DEDisplayList[DEDisplayCount].Kind := dekText;
      DEDisplayList[DEDisplayCount].DataIdx := i;
      DEDisplayList[DEDisplayCount].YPos := CurY;
      DEDisplayList[DEDisplayCount].ItemH := DE_CARD_H;
      DEDisplayList[DEDisplayCount].Indent := 0;
      Inc(DEDisplayCount);
      Inc(CurY, DE_CARD_H + DE_CARD_GAP);
    end;
  DEDisplayContentH := CurY - ListY - 6;
end;

// Найти визуальную Y-координату карточки текста (с учётом scroll).
// Если элемент скрыт (свёрнутая группа) — вернёт -10000 (off-screen).
function DEGetTextCardY(TextIdx, ScrollY: Integer): Integer;
var
  d: Integer;
begin
  Result := -10000;
  for d := 0 to DEDisplayCount - 1 do
    if (DEDisplayList[d].Kind = dekText) and (DEDisplayList[d].DataIdx = TextIdx) then
    begin
      Result := DEDisplayList[d].YPos - ScrollY;
      Exit;
    end;
end;

// Подсчитать количество элементов в группе.
function DEGroupItemCount(GrpIdx: Integer): Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Length(CustomTexts) - 1 do
    if CustomTexts[i].GroupIdx = GrpIdx then Inc(Result);
end;

// Добавить новую группу.
procedure AddCustomTextGroup;
var
  N: Integer;
begin
  N := Length(CustomTextGroups);
  SetLength(CustomTextGroups, N + 1);
  CustomTextGroups[N].Name := 'Group ' + IntToStr(N);
  CustomTextGroups[N].X := 0.0;
  CustomTextGroups[N].Y := 0.0;
  CustomTextGroups[N].Z := 0.0;
  CustomTextGroups[N].RX := 0.0;
  CustomTextGroups[N].RY := 0.0;
  CustomTextGroups[N].RZ := 0.0;
  CustomTextGroups[N].Scale := 1.0;
  CustomTextGroups[N].Expanded := True;
  CustomTextGroups[N].AnimProgress := 1.0;
  GT_SelectGroup(N);
end;

// Удалить группу — все элементы внутри перемещаются на корневой уровень.
procedure DeleteCustomTextGroup(GrpIdx: Integer);
var
  i, j: Integer;
begin
  if (GrpIdx < 0) or (GrpIdx >= Length(CustomTextGroups)) then Exit;
  // Все дети > корень
  for i := 0 to Length(CustomTexts) - 1 do
    if CustomTexts[i].GroupIdx = GrpIdx then
      CustomTexts[i].GroupIdx := -1;
  // Сдвигаем ссылки: индексы > GrpIdx уменьшаются на 1
  for i := 0 to Length(CustomTexts) - 1 do
    if CustomTexts[i].GroupIdx > GrpIdx then
      Dec(CustomTexts[i].GroupIdx);
  // Удаляем из массива
  for j := GrpIdx to Length(CustomTextGroups) - 2 do
    CustomTextGroups[j] := CustomTextGroups[j + 1];
  SetLength(CustomTextGroups, Length(CustomTextGroups) - 1);
  if CustomGroupSelectedIdx = GrpIdx then
  begin
    CustomGroupSelectedIdx := -1;
    if GizmoTargetKind = gtkGroup then
      GizmoTargetKind := gtkNone;
  end
  else if CustomGroupSelectedIdx > GrpIdx then
    Dec(CustomGroupSelectedIdx);
end;

procedure DrawDevEditor;
var
  ScrW, ScrH: Integer;
  HeaderY, ToolbarY, ListY, ListBottom: Integer;
  CardX, CardY, CardW, CardInnerW: Integer;
  i, k: Integer;
  T: TCustomText3D;
  Idx: Integer;
  CellX: Integer;
  IsSel, IsHover: Boolean;
  CardBg, CardBorder: Integer;
  ValStr: string;
  HotMinus, HotPlus: Boolean;
  ScrollbarY, ScrollbarH: Integer;
  ContentH: Integer;
  // Combobox dropdown
  CmbX, CmbY, CmbW, CmbH: Integer;
  // Color picker
  PkrX, PkrY, PkrW, PkrH: Integer;
  Col, Row: Integer;
  PaletteX, PaletteY: Integer;
  // Display list iteration
  d: Integer;
  DI: TDEDisplayItem;
  GrpIdx, GrpItemCnt: Integer;
  IsGrpSel, IsGrpHover: Boolean;
  ExpandArrow: string;
  // Drag overlay
  MX, MY: Integer;
begin
  if not DevEditorVisible then Exit;
  ScrW := InitResX;
  ScrH := InitResY;
  // The draw, hover and click paths use the same column pitch.
  DE_CELL_W:=EnsureRange((ScrW-462) div 7,100,310);
  DE_VAL_W:=DE_CELL_W-2*DE_BTN_SMALL-4-DE_CELL_GAP;

  Begin2D;
  try
    // Полупрозрачный фон, чтобы кабину было хорошо видно сквозь редактор.
    // Alpha 130 — UI ещё контрастно читается, но 3D-сцена просвечивает на ~50%.
    DrawRectangle2D(0, 0, ScrW, ScrH, COLOR_BACKGROUND, 130, True);

    // === HEADER ===
    HeaderY := DE_PAD_Y;
    DrawSoftShadow2D(DE_PAD_X, HeaderY, ScrW - 2 * DE_PAD_X, DE_HEADER_H,
      PANEL_RADIUS, 12, 4, COLOR_SHADOW, 110);
    DrawRoundRectGradient2D(DE_PAD_X, HeaderY, ScrW - 2 * DE_PAD_X, DE_HEADER_H,
      PANEL_RADIUS, COLOR_PRIMARY_HOVER, COLOR_PRIMARY_VARIANT, 255, 255);

    // Кнопка Back СЛЕВА — рядом с краем, чтобы не уходить в правый угол.
    if DevEditorHoveredHotspot = DE_HOT_BACK then
      DrawStyledRect(DE_PAD_X + 12, HeaderY + 12, 110, DE_HEADER_H - 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 12, HeaderY + 12, 110, DE_HEADER_H - 24,
        COLOR_PRIMARY_VARIANT, 255, True, COLOR_BORDER_LIGHT);
    DrawText2D(0, DE_PAD_X + 31, HeaderY + 15,'< Меню',COLOR_ON_PRIMARY,255,0.65);
    DrawText2D(0, DE_PAD_X + 148, HeaderY + 11,'Gizmo режим',COLOR_ON_PRIMARY,255,1.0);
    if ScrW>=1300 then
      DrawText2D(0,DE_PAD_X+358,HeaderY+17,'F12  /  Закрыть',COLOR_ON_PRIMARY,235,0.60);
    DrawStyledRect(ScrW-DE_PAD_X-540,HeaderY+12,168,32,COLOR_SURFACE,245,True,COLOR_PRIMARY_VARIANT);
    DrawStyledRect(ScrW-DE_PAD_X-364,HeaderY+12,168,32,COLOR_SURFACE,245,True,COLOR_PRIMARY_VARIANT);
    DrawStyledRect(ScrW-DE_PAD_X-188,HeaderY+12,168,32,COLOR_SURFACE,245,True,COLOR_PRIMARY_VARIANT);
    DrawText2D(0,ScrW-DE_PAD_X-526,HeaderY+17,'Шаг   '+IntToStr(Round(GizmoPosSteps[GizmoPosIndex]*1000))+' мм   >',COLOR_ON_PRIMARY,255,0.60);
    DrawText2D(0,ScrW-DE_PAD_X-350,HeaderY+17,'Угол   '+FormatGizmoFloat(GizmoRotSteps[GizmoRotIndex],1)+'°   >',COLOR_ON_PRIMARY,255,0.60);
    DrawText2D(0,ScrW-DE_PAD_X-174,HeaderY+17,'Размер   '+FormatGizmoFloat(GizmoScaleSteps[GizmoScaleIndex],3)+'  >',COLOR_ON_PRIMARY,255,0.56);

    // === TOOLBAR ===
    ToolbarY := HeaderY + DE_HEADER_H + 6;
    DrawPanel(DE_PAD_X, ToolbarY, ScrW - 2 * DE_PAD_X, DE_TOOLBAR_H,
      COLOR_SURFACE, 240, COLOR_BORDER, 240);

    // [+ Add Text] / [+ Add Image] — зависит от EditMode. Visual position та же.
    if DevEditorHoveredHotspot = DE_HOT_ADD then
      DrawStyledRect(DE_PAD_X + 12, ToolbarY + 10, 110, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 12, ToolbarY + 10, 110, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT);
    if DEEditMode = demImages then
      DrawText2D(0, DE_PAD_X + 28, ToolbarY + 10, '+ Рисунок',
        COLOR_ON_PRIMARY, 255, 0.65)
    else
      DrawText2D(0, DE_PAD_X + 28, ToolbarY + 10, '+ Текст',
        COLOR_ON_PRIMARY, 255, 0.65);

    // === Mode selector: [Move XYZ] [Rotate XYZ] [Scale] ===
    // Сразу после Add Text. Меняет глобальный GizmoMode — при выбранной
    // карточке гизмо в кабине переключается на нужный режим.
    DrawText2D(0, DE_PAD_X + 134, ToolbarY + 10,
      'Оси', COLOR_ON_SURFACE, 225, 0.55);

    // Кнопка Move (gmTranslate)
    if (GizmoMode = gmTranslate) then
      DrawStyledRect(DE_PAD_X + 184, ToolbarY + 10, 90, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
    else if DevEditorHoveredHotspot = DE_HOT_MODE_T then
      DrawStyledRect(DE_PAD_X + 184, ToolbarY + 10, 90, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 184, ToolbarY + 10, 90, 24,
        COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
    DrawText2D(0, DE_PAD_X + 200, ToolbarY + 10,
      'Сдвиг', COLOR_ON_PRIMARY, 255, 0.6);

    // Кнопка Rotate (gmRotate)
    if (GizmoMode = gmRotate) then
      DrawStyledRect(DE_PAD_X + 278, ToolbarY + 10, 100, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
    else if DevEditorHoveredHotspot = DE_HOT_MODE_R then
      DrawStyledRect(DE_PAD_X + 278, ToolbarY + 10, 100, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 278, ToolbarY + 10, 100, 24,
        COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
    DrawText2D(0, DE_PAD_X + 290, ToolbarY + 10,
      'Поворот', COLOR_ON_PRIMARY, 255, 0.6);

    // Кнопка Scale (gmScale)
    if (GizmoMode = gmScale) then
      DrawStyledRect(DE_PAD_X + 382, ToolbarY + 10, 70, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
    else if DevEditorHoveredHotspot = DE_HOT_MODE_S then
      DrawStyledRect(DE_PAD_X + 382, ToolbarY + 10, 70, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 382, ToolbarY + 10, 70, 24,
        COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
    DrawText2D(0, DE_PAD_X + 389, ToolbarY + 10,
      'Размер', COLOR_ON_PRIMARY, 255, 0.6);

    // === Edit Mode tabs: [TEXTS] [IMAGES] ===
    // Положение справа от mode-кнопок. Позиция зеркалит Mode-кнопки выше.
    DrawText2D(0, DE_PAD_X + 460, ToolbarY + 10,
      'Тип', COLOR_ON_SURFACE, 225, 0.55);

    // Таб TEXTS
    if DEEditMode = demTexts then
      DrawStyledRect(DE_PAD_X + 500, ToolbarY + 10, 70, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
    else if DevEditorHoveredHotspot = DE_HOT_TAB_TEXTS then
      DrawStyledRect(DE_PAD_X + 500, ToolbarY + 10, 70, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 500, ToolbarY + 10, 70, 24,
        COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
    DrawText2D(0, DE_PAD_X + 514, ToolbarY + 10,
      'Текст', COLOR_ON_PRIMARY, 255, 0.6);

    // Таб IMAGES
    if DEEditMode = demImages then
      DrawStyledRect(DE_PAD_X + 574, ToolbarY + 10, 80, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
    else if DevEditorHoveredHotspot = DE_HOT_TAB_IMAGES then
      DrawStyledRect(DE_PAD_X + 574, ToolbarY + 10, 80, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(DE_PAD_X + 574, ToolbarY + 10, 80, 24,
        COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
    DrawText2D(0, DE_PAD_X + 586, ToolbarY + 10,
      'Фото', COLOR_ON_PRIMARY, 255, 0.6);

    // Counter (Total / Sel) — переключается по EditMode.
    if ScrW>=1200 then if DEEditMode = demImages then
    begin
      if (CustomImageSelectedIdx >= 0) and (CustomImageSelectedIdx < Length(CustomImages)) then
        ValStr := '#' + IntToStr(CustomImageSelectedIdx)
      else
        ValStr := '—';
      DrawText2D(0, DE_PAD_X + 670, ToolbarY + 10,
        'Всего ' + IntToStr(Length(CustomImages)) +
        '   |   Выбрано ' + ValStr,
        COLOR_ON_SURFACE, 220, 0.6);
    end
    else
    begin
      if (CustomTextSelectedIdx >= 0) and (CustomTextSelectedIdx < Length(CustomTexts)) then
        ValStr := '#' + IntToStr(CustomTextSelectedIdx)
      else
        ValStr := '—';
      DrawText2D(0, DE_PAD_X + 670, ToolbarY + 10,
        'Всего ' + IntToStr(Length(CustomTexts)) +
        '   |   Выбрано ' + ValStr,
        COLOR_ON_SURFACE, 220, 0.6);
    end;

    // [+ Add Group] — слева от Apply, только для текстового режима.
    if DEEditMode = demTexts then
    begin
      if DevEditorHoveredHotspot = DE_HOT_ADD_GROUP then
        DrawStyledRect(ScrW - DE_PAD_X - 220, ToolbarY + 10, 110, 24,
          COLOR_ACCENT, 255, True, COLOR_ACCENT)
      else
        DrawStyledRect(ScrW - DE_PAD_X - 220, ToolbarY + 10, 110, 24,
          COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
      DrawText2D(0, ScrW - DE_PAD_X - 208, ToolbarY + 10, '+ Группа',
        COLOR_ON_SURFACE, 255, 0.65);
    end;

    // Кнопка APPLY (Save) — справа на тулбаре.
    if DevEditorHoveredHotspot = DE_HOT_APPLY then
      DrawStyledRect(ScrW - DE_PAD_X - 100, ToolbarY + 10, 80, 24,
        COLOR_ACCENT, 255, True, COLOR_ACCENT)
    else
      DrawStyledRect(ScrW - DE_PAD_X - 100, ToolbarY + 10, 80, 24,
        COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT);
    DrawText2D(0, ScrW - DE_PAD_X - 86, ToolbarY + 10,
      'Готово', COLOR_ON_PRIMARY, 255, 0.65);

    // Подсказка — слева от Apply.

    // === LIST AREA ===
    ListY := ToolbarY + DE_TOOLBAR_H + 6;
    ListBottom := ScrH - DE_PAD_Y;
    DevEditorViewportTop := ListY;
    DevEditorViewportBottom := ListBottom;

    // Фон списка
    DrawPanel(DE_PAD_X, ListY, ScrW - 2 * DE_PAD_X, ListBottom - ListY,
      COLOR_BACKGROUND, 200, COLOR_BORDER, 200);

    CardX := DE_PAD_X + 8;
    CardW := ScrW - 2 * DE_PAD_X - 16 - DE_SCROLLBAR_W - 4;
    CardInnerW := CardW;

    // Высота всего контента и ограничение скролла — зависит от EditMode.
    if DEEditMode = demImages then
      ContentH := Length(CustomImages) * (DE_CARD_H + DE_CARD_GAP)
    else
    begin
      BuildDEDisplayList(ListY);
      ContentH := DEDisplayContentH;
    end;
    if ContentH > (ListBottom - ListY - 8) then
      DevEditorMaxScroll := ContentH - (ListBottom - ListY - 8)
    else
      DevEditorMaxScroll := 0;
    if DevEditorScrollY > DevEditorMaxScroll then DevEditorScrollY := DevEditorMaxScroll;
    if DevEditorScrollY < 0 then DevEditorScrollY := 0;

    // ===== IMAGES BRANCH ============================================
    // Упрощённый список картинок: index + truncated path + 7 пар +/- (X,Y,Z,
    // RX,RY,RZ,Size) + Browse + Visible + Delete. Все hot-spot'ы и handlers
    // используются те же DE_HOT_*; в HandleDevEditorClick делается switch
    // по EditMode для выбора целевого массива.
    if DEEditMode = demImages then
    begin
      for i := 0 to Length(CustomImages) - 1 do
      begin
        CardY := ListY + 6 + i * (DE_CARD_H + DE_CARD_GAP) - DevEditorScrollY;
        if (CardY + DE_CARD_H < ListY) or (CardY > ListBottom) then Continue;

        IsSel := (i = CustomImageSelectedIdx);
        IsHover := (i = DevEditorHoveredCard);

        if IsSel then
        begin
          CardBg := COLOR_PRIMARY_VARIANT;
          CardBorder := COLOR_PRIMARY;
        end
        else if IsHover then
        begin
          CardBg := COLOR_SURFACE_VARIANT;
          CardBorder := COLOR_BORDER_LIGHT;
        end
        else
        begin
          CardBg := COLOR_SURFACE;
          CardBorder := COLOR_BORDER;
        end;
        DrawPanel(CardX, CardY, CardInnerW, DE_CARD_H,
          CardBg, 240, CardBorder, 240);
        // Яркая полоса-индикатор слева для выделенной карточки.
        if IsSel then
          DrawRoundRect2D(CardX + 2, CardY + 6, 3, DE_CARD_H - 12, 1, COLOR_PRIMARY, 255);

        // Index label + name
        DrawText2D(0, CardX + 10, CardY + 30, '#' + IntToStr(i),
          COLOR_ACCENT, 255, 0.7);
        if CustomImages[i].Name <> '' then
          DrawText2D(0, CardX + 10, CardY + 6,
            Copy(CustomImages[i].Name,1,20), COLOR_ON_SURFACE, 255, 0.55)
        else
          DrawText2D(0, CardX + 10, CardY + 6,
            'Имя / текст', COLOR_ON_SURFACE, 200, 0.5);

        // Path (place of "Source"). truncated до DE_SOURCE_W в пикселях.

        DrawStyledRect(CardX + DE_IDX_W, CardY + 30, DE_SOURCE_W, DE_BTN_SMALL,
          COLOR_SURFACE_VARIANT, 240, True, COLOR_BORDER);
        ValStr := ExtractFileName(CustomImages[i].TexturePath);
        if ValStr = '' then ValStr := '(no texture — click Browse)';
        // 26 символов ? влезает в DE_SOURCE_W при scale 0.55.
      while (Length(ValStr)>1) and (GetTextWidth(0,ValStr,0.55)>DE_SOURCE_W-18) do Delete(ValStr,1,1);
        DrawText2D(0, CardX + DE_IDX_W + 8, CardY + 30,
          ValStr, COLOR_ON_SURFACE, 240, 0.55);

      // Семь -/value/+ ячеек — те же hotspot ID, но DEApplyStepImage интерпретирует
        // S как W/H (uniform).
        CellX := CardX + DE_IDX_W + DE_SOURCE_W + 8;
        // X
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_X_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_X_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].X, 3);
        DEDrawValueCell(CellX, CardY + 30, 'X', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // Y
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_Y_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_Y_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].Y, 3);
        DEDrawValueCell(CellX, CardY + 30, 'Y', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // Z
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_Z_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_Z_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].Z, 3);
        DEDrawValueCell(CellX, CardY + 30, 'Z', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // RX
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RX_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RX_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].RX, 1);
        DEDrawValueCell(CellX, CardY + 30, 'RX', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // RY
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RY_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RY_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].RY, 1);
        DEDrawValueCell(CellX, CardY + 30, 'RY', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // RZ
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RZ_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RZ_PLUS);
        ValStr := FormatGizmoFloat(CustomImages[i].RZ, 1);
        DEDrawValueCell(CellX, CardY + 30, 'RZ', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);
        // Size = sqrt(W*H) — uniform handle. +/- меняет W и H пропорционально.
        HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_S_MINUS);
        HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_S_PLUS);
        ValStr := FormatGizmoFloat(Sqrt(CustomImages[i].Width * CustomImages[i].Height), 3);
        DEDrawValueCell(CellX, CardY + 30, 'Size', ValStr, 240, HotMinus, HotPlus);
        Inc(CellX, DE_CELL_W);

        // Browse-кнопка (на месте Color swatch у текстов).
        DEDrawHdrLabel(CellX + (DE_SWATCH_W - 8) div 2, CardY + 9, 'Файл', 240);
        if IsHover and (DevEditorHoveredHotspot = DE_HOT_IMG_BROWSE) then
          DrawStyledRect(CellX, CardY + 30, DE_SWATCH_W - 8, DE_BTN_SMALL,
            COLOR_ACCENT, 255, True, COLOR_ACCENT)
        else
          DrawStyledRect(CellX, CardY + 30, DE_SWATCH_W - 8, DE_BTN_SMALL,
            COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT);
        DrawText2D(0, CellX + 6, CardY + 30 + 1, '...',
          COLOR_ON_PRIMARY, 255, 0.55);
        Inc(CellX, DE_SWATCH_W);

        // Visible checkbox
        DEDrawHdrLabel(CellX + DE_BTN_SMALL div 2, CardY + 9, 'Вид', 240);
        if CustomImages[i].Visible then
          DrawStyledRect(CellX, CardY + 30, DE_BTN_SMALL, DE_BTN_SMALL,
            COLOR_ACCENT, 255, True, COLOR_ACCENT)
        else
          DrawStyledRect(CellX, CardY + 30, DE_BTN_SMALL, DE_BTN_SMALL,
            COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
        if CustomImages[i].Visible then
          DrawText2D(0, CellX + 6, CardY + 30 + 1, 'V',
            COLOR_ON_PRIMARY, 255, 0.65);
        Inc(CellX, DE_VISIBLE_W);

        // Delete button
        DEDrawHdrLabel(CellX + (DE_DELETE_W - 4) div 2, CardY + 9, 'Уд.', 240);
        if IsHover and (DevEditorHoveredHotspot = DE_HOT_DELETE) then
          DrawStyledRect(CellX, CardY + 30, DE_DELETE_W - 4, DE_BTN_SMALL,
            COLOR_ACCENT, 255, True, COLOR_ACCENT)
        else
          DrawStyledRect(CellX, CardY + 30, DE_DELETE_W - 4, DE_BTN_SMALL,
            COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
        DrawText2D(0, CellX + 8, CardY + 30 + 1, 'X',
          COLOR_ON_SURFACE, 255, 0.65);
      end;
    end
    else
    // Карточки (TEXTS) — итерируем по display list (группы + элементы)
    for d := 0 to DEDisplayCount - 1 do
    begin
      DI := DEDisplayList[d];
      CardY := DI.YPos - DevEditorScrollY;
      // Off-screen — скип.
      if (CardY + DI.ItemH < ListY) or (CardY > ListBottom) then Continue;

      // ========= GROUP HEADER =========
      if DI.Kind = dekGroup then
      begin
        GrpIdx := DI.DataIdx;
        IsGrpSel := (GrpIdx = CustomGroupSelectedIdx);
        IsGrpHover := (GrpIdx = DevEditorHoveredGroupIdx);

        if IsGrpSel then
        begin CardBg := COLOR_PRIMARY_VARIANT; CardBorder := COLOR_PRIMARY; end
        else if IsGrpHover then
        begin CardBg := COLOR_SURFACE_VARIANT; CardBorder := COLOR_BORDER_LIGHT; end
        else
        begin CardBg := COLOR_SURFACE; CardBorder := COLOR_BORDER; end;

        DrawPanel(CardX, CardY, CardInnerW, DI.ItemH,
          CardBg, 240, CardBorder, 240);
        if IsGrpSel then
          DrawRoundRect2D(CardX + 2, CardY + 6, 3, DI.ItemH - 12, 1, COLOR_PRIMARY, 255);

        // Expand/collapse triangle
        if CustomTextGroups[GrpIdx].Expanded then
          ExpandArrow := 'v'
        else
          ExpandArrow := '>';
        if IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_GRP_EXPAND) then
          DrawStyledRect(CardX + 6, CardY + 6, 24, 24,
            COLOR_ACCENT, 255, True, COLOR_ACCENT)
        else
          DrawStyledRect(CardX + 6, CardY + 6, 24, 24,
            COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
        DrawText2D(0, CardX + 14, CardY + 9, ExpandArrow, COLOR_ON_SURFACE, 255, 0.7);

        // Group name
        if CustomTextGroups[GrpIdx].Name <> '' then
          DrawText2D(0, CardX + 36, CardY + 9,
            CustomTextGroups[GrpIdx].Name, COLOR_ON_SURFACE, 255, 0.7)
        else
          DrawText2D(0, CardX + 36, CardY + 9,
            'Group', COLOR_BORDER_LIGHT, 180, 0.7);

        // Item count
        GrpItemCnt := DEGroupItemCount(GrpIdx);
        DrawText2D(0, CardX + 260, CardY + 9,
          '(' + IntToStr(GrpItemCnt) + ' items)',
          COLOR_BORDER_LIGHT, 200, 0.55);

        // Delete group button [x]
        if IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_GRP_DELETE) then
          DrawStyledRect(CardInnerW + CardX - 32, CardY + 6, 24, 24,
            COLOR_WARNING, 255, True, COLOR_WARNING)
        else
          DrawStyledRect(CardInnerW + CardX - 32, CardY + 6, 24, 24,
            COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
        DrawText2D(0, CardInnerW + CardX - 24, CardY + 9,
          'X', COLOR_ON_SURFACE, 255, 0.6);

        // === Контролы XYZ / RX RY RZ / Scale (только для выбранной группы) ===
        if IsGrpSel then
        begin
          CellX := CardX + 8;
          // X
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_X_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_X_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].X, 3);
          DEDrawValueCell(CellX, CardY + 30, 'X', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // Y
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_Y_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_Y_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].Y, 3);
          DEDrawValueCell(CellX, CardY + 30, 'Y', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // Z
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_Z_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_Z_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].Z, 3);
          DEDrawValueCell(CellX, CardY + 30, 'Z', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // RX
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RX_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RX_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].RX, 1);
          DEDrawValueCell(CellX, CardY + 30, 'RX', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // RY
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RY_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RY_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].RY, 1);
          DEDrawValueCell(CellX, CardY + 30, 'RY', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // RZ
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RZ_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_RZ_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].RZ, 1);
          DEDrawValueCell(CellX, CardY + 30, 'RZ', ValStr, 240, HotMinus, HotPlus);
          Inc(CellX, DE_CELL_W);
          // Scale
          HotMinus := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_S_MINUS);
          HotPlus  := IsGrpHover and (DevEditorHoveredGroupHotspot = DE_HOT_S_PLUS);
          ValStr := FormatGizmoFloat(CustomTextGroups[GrpIdx].Scale, 3);
          DEDrawValueCell(CellX, CardY + 30, 'Размер', ValStr, 240, HotMinus, HotPlus);
        end;

        Continue; // группа отрисована, идём дальше
      end;

      // ========= TEXT CARD =========
      i := DI.DataIdx;
      T := CustomTexts[i];
      IsSel := (i = CustomTextSelectedIdx);
      IsHover := (i = DevEditorHoveredCard);

      if IsSel then
      begin
        CardBg := COLOR_PRIMARY_VARIANT;
        CardBorder := COLOR_PRIMARY;
      end
      else if IsHover then
      begin
        CardBg := COLOR_SURFACE_VARIANT;
        CardBorder := COLOR_BORDER_LIGHT;
      end
      else
      begin
        CardBg := COLOR_SURFACE;
        CardBorder := COLOR_BORDER;
      end;
      DrawPanel(CardX + DI.Indent, CardY, CardInnerW - DI.Indent, DE_CARD_H,
        CardBg, 240, CardBorder, 240);
      // Яркая полоса-индикатор слева для выделенной карточки.
      if IsSel then
        DrawRoundRect2D(CardX + DI.Indent + 2, CardY + 6, 3, DE_CARD_H - 12, 1, COLOR_PRIMARY, 255);

      // Все интерактивные элементы — на горизонтальной полосе CardY+30, h=22.
      // Над ними — column-labels (X/Y/Z/...) на высоте CardY+13 (на 3 px выше).

      // Index label (#N) и имя элемента над ним. Имя редактируется через
      // text-input (клик по «Name»-строке внутри карточки активирует ввод).
      DrawText2D(0, CardX + DI.Indent + 10, CardY + 30,
        '#' + IntToStr(i), COLOR_ACCENT, 255, 0.7);
      // «Имя» — над Index label'ом (выше column-labels). Пустое поле
      // подсказывает «Name» серым; задание имени — белым.
      if CustomTexts[i].Name <> '' then
        DrawText2D(0, CardX + DI.Indent + 10, CardY + 6,
          Copy(CustomTexts[i].Name,1,20), COLOR_ON_SURFACE, 255, 0.55)
      else
        DrawText2D(0, CardX + DI.Indent + 10, CardY + 6,
          'Имя / текст', COLOR_ON_SURFACE, 200, 0.5);

      // "Source" заголовок над combobox'ом — поднят на 3 px.

      // Source combobox — высота совпадает с кнопками, центр совпадает с кнопками.
      DrawStyledRect(CardX + DI.Indent + DE_IDX_W, CardY + 30, DE_SOURCE_W, DE_BTN_SMALL,
        COLOR_SURFACE_VARIANT, 240, True, COLOR_BORDER);
      DrawText2D(0, CardX + DI.Indent + DE_IDX_W + 8, CardY + 30,
        KlubSourceName(T.Source), COLOR_ON_SURFACE, 240, 0.6);
      DrawText2D(0, CardX + DI.Indent + DE_IDX_W + DE_SOURCE_W - 14, CardY + 30,
        'v', COLOR_BORDER_LIGHT, 240, 0.6);
      // Под combobox'ом — текущее живое значение источника (-3 px).
      DrawText2D(0, CardX + DI.Indent + DE_IDX_W + 8, CardY + 53,
        '= ' + Copy(WidgetValue(T),1,21), COLOR_ACCENT, 220, 0.55);

        if T.Source=ksUserText then
        DrawText2D(0,CardX+DI.Indent+DE_IDX_W+DE_SOURCE_W+18,CardY+53,
          'Текст    {UR}   {TM}   {TC}   {V}   {LIMIT}   {TIME}   {DIST}   {DATE}   {HHMM}   {TARGET}   {TRACK}   {STOP}   {TOSTOP}',COLOR_ON_SURFACE,205,0.55);
      // Семь -/value/+ ячеек
      CellX := CardX + DI.Indent + DE_IDX_W + DE_SOURCE_W + 8;
      // X
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_X_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_X_PLUS);
      ValStr := FormatGizmoFloat(T.X, 3);
      DEDrawValueCell(CellX, CardY + 30, 'X', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // Y
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_Y_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_Y_PLUS);
      ValStr := FormatGizmoFloat(T.Y, 3);
      DEDrawValueCell(CellX, CardY + 30, 'Y', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // Z
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_Z_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_Z_PLUS);
      ValStr := FormatGizmoFloat(T.Z, 3);
      DEDrawValueCell(CellX, CardY + 30, 'Z', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // RX
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RX_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RX_PLUS);
      ValStr := FormatGizmoFloat(T.RX, 1);
      DEDrawValueCell(CellX, CardY + 30, 'RX', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // RY
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RY_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RY_PLUS);
      ValStr := FormatGizmoFloat(T.RY, 1);
      DEDrawValueCell(CellX, CardY + 30, 'RY', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // RZ
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_RZ_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_RZ_PLUS);
      ValStr := FormatGizmoFloat(T.RZ, 1);
      DEDrawValueCell(CellX, CardY + 30, 'RZ', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);
      // Scale
      HotMinus := IsHover and (DevEditorHoveredHotspot = DE_HOT_S_MINUS);
      HotPlus  := IsHover and (DevEditorHoveredHotspot = DE_HOT_S_PLUS);
      ValStr := FormatGizmoFloat(T.Scale, 3);
      DEDrawValueCell(CellX, CardY + 30, 'Размер', ValStr, 240, HotMinus, HotPlus);
      Inc(CellX, DE_CELL_W);

      // Color swatch — на той же горизонтальной полосе.
      DEDrawHdrLabel(CellX + (DE_SWATCH_W - 8) div 2, CardY + 9, 'Цвет', 240);
      DrawStyledRect(CellX, CardY + 30, DE_SWATCH_W - 8, DE_BTN_SMALL,
        Integer(T.Color), 255, True, COLOR_BORDER_LIGHT);
      if IsHover and (DevEditorHoveredHotspot = DE_HOT_COLOR) then
        DrawRectangle2D(CellX, CardY + 30, DE_SWATCH_W - 8, DE_BTN_SMALL,
          COLOR_ACCENT, 255, False);
      Inc(CellX, DE_SWATCH_W);

      // Visible checkbox
      DEDrawHdrLabel(CellX + DE_BTN_SMALL div 2, CardY + 9, 'Вид', 240);
      if T.Visible then
        DrawStyledRect(CellX, CardY + 30, DE_BTN_SMALL, DE_BTN_SMALL,
          COLOR_PRIMARY, 255, True, COLOR_PRIMARY_VARIANT)
      else
        DrawStyledRect(CellX, CardY + 30, DE_BTN_SMALL, DE_BTN_SMALL,
          COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
      if T.Visible then
        DrawText2D(0, CellX + (DE_BTN_SMALL - 6) div 2, CardY + 30,
          'V', COLOR_ON_PRIMARY, 255, 0.6);
      if IsHover and (DevEditorHoveredHotspot = DE_HOT_VISIBLE) then
        DrawRectangle2D(CellX, CardY + 30, DE_BTN_SMALL, DE_BTN_SMALL,
          COLOR_ACCENT, 255, False);
      Inc(CellX, DE_VISIBLE_W);

      // Delete button [?]
      DEDrawHdrLabel(CellX + (DE_DELETE_W - 4) div 2, CardY + 9, 'Уд.', 240);
      if IsHover and (DevEditorHoveredHotspot = DE_HOT_DELETE) then
        DrawStyledRect(CellX, CardY + 30, DE_DELETE_W - 4, DE_BTN_SMALL,
          COLOR_WARNING, 255, True, COLOR_WARNING)
      else
        DrawStyledRect(CellX, CardY + 30, DE_DELETE_W - 4, DE_BTN_SMALL,
          COLOR_SURFACE_VARIANT, 255, True, COLOR_BORDER);
      DrawText2D(0, CellX + (DE_DELETE_W - 4 - 7) div 2, CardY + 30,
        'X', COLOR_ON_SURFACE, 255, 0.65);
    end;

    // === SCROLLBAR ===
    if DevEditorMaxScroll > 0 then
    begin
      ScrollbarY := ListY + 4;
      ScrollbarH := ListBottom - ListY - 8;
      DrawRectangle2D(ScrW - DE_PAD_X - 4 - DE_SCROLLBAR_W, ScrollbarY,
        DE_SCROLLBAR_W, ScrollbarH, COLOR_SURFACE, 220, True);
      // Ползунок
      k := Round(ScrollbarH * (DevEditorScrollY / (DevEditorScrollY + ScrollbarH * 0.5)));
      // Высота ползунка пропорциональна видимой части.
      ScrollbarH := Round((ListBottom - ListY - 8) *
        (ListBottom - ListY - 8) / (ContentH));
      if ScrollbarH < 24 then ScrollbarH := 24;
      k := Round(DevEditorScrollY *
        ((ListBottom - ListY - 8) - ScrollbarH) / DevEditorMaxScroll);
      DrawRectangle2D(ScrW - DE_PAD_X - 4 - DE_SCROLLBAR_W,
        ListY + 4 + k, DE_SCROLLBAR_W, ScrollbarH,
        COLOR_PRIMARY, 240, True);
    end;

    // === DRAG & DROP OVERLAY ===
    if DEDragging and (DEDragStartIdx >= 0) and (DEDragStartIdx < Length(CustomTexts)) then
    begin
      // Подсветка целевой группы (или индикатор «в корень»).
      if DEDragDropTarget >= 0 then
      begin
        // Подсвечиваем заголовок целевой группы
        for d := 0 to DEDisplayCount - 1 do
          if (DEDisplayList[d].Kind = dekGroup) and (DEDisplayList[d].DataIdx = DEDragDropTarget) then
          begin
            CardY := DEDisplayList[d].YPos - DevEditorScrollY;
            DrawPanel(CardX, CardY, CardInnerW, DE_GROUP_H,
              COLOR_ACCENT, 80, COLOR_ACCENT, 200);
            Break;
          end;
      end
      else if DEDragDropTarget = -1 then
      begin
        // Индикатор «drop to root»: горизонтальная линия под всеми элементами
        DrawRectangle2D(CardX, ListBottom - 4, CardInnerW, 3,
          COLOR_ACCENT, 200, True);
      end;
      // Метка у курсора
      MX := Round(MoveXcoord);
      MY := Round(MoveYcoord);
      DrawPanel(MX + 12, MY - 10, 140, 20,
        COLOR_SURFACE, 220, COLOR_ACCENT, 220);
      if (DEDragDropTarget >= 0) and (DEDragDropTarget < Length(CustomTextGroups)) then
        DrawText2D(0, MX + 16, MY - 7, '-> ' + CustomTextGroups[DEDragDropTarget].Name,
          COLOR_ACCENT, 255, 0.55)
      else
        DrawText2D(0, MX + 16, MY - 7, '-> Root',
          COLOR_ACCENT, 255, 0.55);
    end;

    // === COMBOBOX DROPDOWN OVERLAY ===
    if DevEditorComboboxOpen and
       (DevEditorComboboxCardIdx >= 0) and
       (DevEditorComboboxCardIdx < Length(CustomTexts)) then
    begin
      Idx := DevEditorComboboxCardIdx;
      CardY := DEGetTextCardY(Idx, DevEditorScrollY);
      CmbX := CardX + DE_IDX_W;
      // Дропдаун выпадает СРАЗУ под combobox'ом (combobox: CardY+30, h=DE_BTN_SMALL).
      CmbY := CardY + 30 + DE_BTN_SMALL + 2;
      CmbW := DE_SOURCE_W;
      CmbH := KLUB_SOURCE_COUNT * DE_COMBO_DROP_H + 12;
      // Если выпадает за низ — рисуем над карточкой.
      if CmbY + CmbH > ScrH - DE_PAD_Y then
        CmbY := CardY - CmbH - 2;

      DrawPanel(CmbX, CmbY, CmbW, CmbH,
        COLOR_SURFACE, 245, COLOR_ACCENT, 255);
      for k := 0 to KLUB_SOURCE_COUNT - 1 do
      begin
        DrawText2D(0, CmbX + 8, CmbY + 4 + k * DE_COMBO_DROP_H + 4,
          KlubSourceName(TKlubSource(k)),
          COLOR_ON_SURFACE, 240, 0.55);
        if Integer(CustomTexts[Idx].Source) = k then
          DrawText2D(0, CmbX + CmbW - 18, CmbY + 4 + k * DE_COMBO_DROP_H + 4,
            'V', COLOR_ACCENT, 240, 0.55);
      end;
    end;

    // === COLOR PICKER OVERLAY ===
    if DevEditorColorPickerOpen and
       (DevEditorColorPickerCardIdx >= 0) and
       (DevEditorColorPickerCardIdx < Length(CustomTexts)) then
    begin
      Idx := DevEditorColorPickerCardIdx;
      CardY := DEGetTextCardY(Idx, DevEditorScrollY);
      // Расположение palette: справа от swatch'а. Считаем X swatch'а.
      CellX := CardX + DE_IDX_W + DE_SOURCE_W + 8 + 7 * DE_CELL_W;
      PkrW := DE_PICKER_COLS * (DE_PICKER_SIZE + 2) + 8;
      PkrH := DE_PICKER_ROWS * (DE_PICKER_SIZE + 2) + 8;
      PkrX := CellX + DE_SWATCH_W - PkrW;
      if PkrX < DE_PAD_X then PkrX := DE_PAD_X;
      PkrY := CardY + DE_CARD_H + 4;
      if PkrY + PkrH > ScrH - DE_PAD_Y then PkrY := CardY - PkrH - 4;

      DrawPanel(PkrX, PkrY, PkrW, PkrH,
        COLOR_SURFACE, 245, COLOR_ACCENT, 255);
      for Row := 0 to DE_PICKER_ROWS - 1 do
        for Col := 0 to DE_PICKER_COLS - 1 do
        begin
          k := Row * DE_PICKER_COLS + Col;
          if k >= 18 then Break;
          PaletteX := PkrX + 4 + Col * (DE_PICKER_SIZE + 2);
          PaletteY := PkrY + 4 + Row * (DE_PICKER_SIZE + 2);
          DrawRectangle2D(PaletteX, PaletteY, DE_PICKER_SIZE, DE_PICKER_SIZE,
            Integer(DevEditorPalette[k]), 255, True);
          if DevEditorPalette[k] = CustomTexts[Idx].Color then
            DrawRectangle2D(PaletteX, PaletteY, DE_PICKER_SIZE, DE_PICKER_SIZE,
              COLOR_ACCENT, 255, False);
        end;
    end;

    // === TEXT INPUT OVERLAY ===
    // Если активен text-input — рисуем поверх редактируемого поля
    // (value-cell или Name-rect) рамку, содержимое buffer'а и мигающий курсор.
    if DETextInputActive and (DETextInputCardIdx >= 0) then
    begin
      // Определяем CardY с учётом scroll и того, какой массив редактируется.
      Idx := DETextInputCardIdx;
      if DETextInputHotspot = DE_HOT_GRP_NAME then
      begin
        // Редактирование имени группы
        if Idx >= Length(CustomTextGroups) then DETextInputActive := False;
      end
      else if Idx >= 10000 then
      begin
        // Редактирование значения группы (CardIdx = GrpIdx + 10000)
        if (Idx - 10000) >= Length(CustomTextGroups) then DETextInputActive := False;
      end
      else if DEEditMode = demImages then
      begin
        if Idx >= Length(CustomImages) then DETextInputActive := False;
      end
      else
      begin
        if Idx >= Length(CustomTexts) then DETextInputActive := False;
      end;
      if DETextInputActive then
      begin
        if (DETextInputHotspot = DE_HOT_GRP_NAME) or (Idx >= 10000) then
        begin
          // Ищем Y-позицию группы в display list
          CardY := -10000;
          k := Idx;
          if k >= 10000 then k := k - 10000;
          for d := 0 to DEDisplayCount - 1 do
            if (DEDisplayList[d].Kind = dekGroup) and (DEDisplayList[d].DataIdx = k) then
            begin CardY := DEDisplayList[d].YPos - DevEditorScrollY; Break; end;
        end
        else if DEEditMode = demImages then
          CardY := ListY + 6 + Idx * (DE_CARD_H + DE_CARD_GAP) - DevEditorScrollY
        else
          CardY := DEGetTextCardY(Idx, DevEditorScrollY);
        // Координаты редактируемого rect зависят от Hotspot.
        case DETextInputKind of
          tikValue:
          begin
            // Поле value: ячейка номер k (0..6) для X/Y/Z/RX/RY/RZ/S.
            k := DETextInputHotspot - DE_HOT_X_VAL; // 0..6
            if (k < 0) or (k > 6) then k := 0;
            if Idx >= 10000 then
              // Группа: cells начинаются с CardX + 8
              CellX := CardX + 8 + k * DE_CELL_W + DE_BTN_SMALL + 2
            else
              CellX := CardX + DE_IDX_W + DE_SOURCE_W + 8 + k * DE_CELL_W
                       + DE_BTN_SMALL + 2;
            // Если выделен весь buffer — фон голубой (как Windows-style highlight),
            // иначе тёмный (обычное editing).
            if DETextInputAllSelected then
              DrawRectangle2D(CellX, CardY + 30, DE_VAL_W, DE_BTN_SMALL,
                COLOR_PRIMARY, 255, True)
            else
              DrawRectangle2D(CellX, CardY + 30, DE_VAL_W, DE_BTN_SMALL,
                COLOR_BACKGROUND, 255, True);
            // Толстая accent-рамка — индикатор активного редактирования.
            DrawRectangle2D(CellX - 1, CardY + 30 - 1, DE_VAL_W + 2, DE_BTN_SMALL + 2,
              COLOR_ACCENT, 255, False);
            DrawRectangle2D(CellX, CardY + 30, DE_VAL_W, DE_BTN_SMALL,
              COLOR_ACCENT, 255, False);
            // Текст buffer'а. При выделении он на синем — белый текст хорошо виден.
            DrawText2D(0, CellX + 4, CardY + 30 + 2,
              DETextInputBuffer, COLOR_ON_SURFACE, 255, 0.6);
            // Мигающий курсор виден только когда selection снят.
            if (not DETextInputAllSelected) and
               (((GetTickCount - DETextInputCursorBlinkStart) mod 1000) < 530) then
              DrawText2D(0, CellX + 4 + Length(DETextInputBuffer) * 7, CardY + 30 + 2,
                '|', COLOR_ACCENT, 255, 0.6);
          end;
          tikName:
          begin
            if DETextInputHotspot = DE_HOT_GRP_NAME then
            begin
              // Группа: name-rect внутри group header.
              if DETextInputAllSelected then
                DrawRectangle2D(CardX + 34, CardY + 4, 200, 28,
                  COLOR_PRIMARY, 255, True)
              else
                DrawRectangle2D(CardX + 34, CardY + 4, 200, 28,
                  COLOR_BACKGROUND, 255, True);
              DrawRectangle2D(CardX + 33, CardY + 3, 202, 30,
                COLOR_ACCENT, 255, False);
              DrawText2D(0, CardX + 38, CardY + 9,
                DETextInputBuffer, COLOR_ON_SURFACE, 255, 0.7);
              if (not DETextInputAllSelected) and
                 (((GetTickCount - DETextInputCursorBlinkStart) mod 1000) < 530) then
                DrawText2D(0, CardX + 38 + Length(DETextInputBuffer) * 8, CardY + 9,
                  '|', COLOR_ACCENT, 255, 0.7);
            end
            else
            begin
              // Text card: Name-rect: верхняя полоса карточки.
              if DETextInputAllSelected then
                DrawRectangle2D(CardX + 4, CardY + 4, DE_IDX_W + DE_SOURCE_W - 4, 20,
                  COLOR_PRIMARY, 255, True)
              else
                DrawRectangle2D(CardX + 4, CardY + 4, DE_IDX_W + DE_SOURCE_W - 4, 20,
                  COLOR_BACKGROUND, 255, True);
              DrawRectangle2D(CardX + 3, CardY + 3, DE_IDX_W + DE_SOURCE_W - 2, 22,
                COLOR_ACCENT, 255, False);
              DrawRectangle2D(CardX + 4, CardY + 4, DE_IDX_W + DE_SOURCE_W - 4, 20,
                COLOR_ACCENT, 255, False);
              DrawText2D(0, CardX + 8, CardY + 6,
                DETextInputBuffer, COLOR_ON_SURFACE, 255, 0.55);
              if (not DETextInputAllSelected) and
                 (((GetTickCount - DETextInputCursorBlinkStart) mod 1000) < 530) then
                DrawText2D(0, CardX + 8 + Length(DETextInputBuffer) * 6, CardY + 6,
                  '|', COLOR_ACCENT, 255, 0.55);
            end;
          end;
        end;
      end;
    end;
  finally
    End2D;
  end;
end;

// True если точка попадает в любой UI-элемент Dev Editor'а (для гейтинга гизмо).
function DevEditorPointInUI(MX, MY: Integer): Boolean;
begin
  Result := DevEditorVisible and
    (MX >= 0) and (MX <= InitResX) and (MY >= 0) and (MY <= InitResY);
end;

procedure HandleDevEditorClick(MX, MY: Integer);
var
  ScrW, ScrH: Integer;
  HeaderY, ToolbarY, ListY, ListBottom: Integer;
  CardX, CardY, CardW: Integer;
  i, k: Integer;
  HitCard, HitHotspot: Integer;
  HitGroup, HitGroupHotspot: Integer;
  CmbX, CmbY, CmbW, CmbH: Integer;
  PkrX, PkrY, PkrW, PkrH: Integer;
  CellX: Integer;
  Col, Row: Integer;
  Idx: Integer;
  PaletteX, PaletteY: Integer;
  ScrollbarX, ScrollbarTop, ScrollbarHandleH, ScrollbarHandleY: Integer;
  ContentH, VisibleH: Integer;
  d: Integer;
  DI: TDEDisplayItem;
begin
  // Если гизмо-drag активен — клик принадлежит гизмо, не DevEditor'у.
  if GizmoDragging then Exit;

  // Любой клик мыши при активном text-input — сначала применяет текущее
  // значение buffer'а (commit) и закрывает input. Дальше обычная обработка
  // клика — пользователь может, например, кликнуть в другое поле.
  if DETextInputActive then
    DETextInputCommit;
  // Любой новый клик отменяет незавершённый drag.
  DEDragging := False;
  DEDragStartIdx := -1;
  DEDragDropTarget := -2;
  if not DevEditorVisible then Exit;
  ScrW := InitResX;
  ScrH := InitResY;
  HeaderY := DE_PAD_Y;
  ToolbarY := HeaderY + DE_HEADER_H + 6;
  ListY := ToolbarY + DE_TOOLBAR_H + 6;
  ListBottom := ScrH - DE_PAD_Y;
  CardX := DE_PAD_X + 8;
  CardW := ScrW - 2 * DE_PAD_X - 16 - DE_SCROLLBAR_W - 4;

  // 1) Открытый combobox — клик на пункт или вне > закрыть.
  if DevEditorComboboxOpen and
     (DevEditorComboboxCardIdx >= 0) and
     (DevEditorComboboxCardIdx < Length(CustomTexts)) then
  begin
    Idx := DevEditorComboboxCardIdx;
    CardY := DEGetTextCardY(Idx, DevEditorScrollY);
    CmbX := CardX + DE_IDX_W;
    CmbY := CardY + 30 + DE_BTN_SMALL + 2;
    CmbW := DE_SOURCE_W;
    CmbH := KLUB_SOURCE_COUNT * DE_COMBO_DROP_H + 12;
    if CmbY + CmbH > ScrH - DE_PAD_Y then CmbY := CardY - CmbH - 2;
    if DEInRect(MX, MY, CmbX, CmbY, CmbW, CmbH) then
    begin
      k := (MY - CmbY - 4) div DE_COMBO_DROP_H;
      if (k >= 0) and (k < KLUB_SOURCE_COUNT) then
      begin
        CustomTexts[Idx].Source := TKlubSource(k);
        if TKlubSource(k)=ksUserText then DETextInputBegin(tikName, Idx, DE_HOT_NAME);
        SaveConfig;
      end;
    end;
    DevEditorComboboxOpen := False;
    DevEditorComboboxCardIdx := -1;
    Exit;
  end;

  // 2) Открытый color picker — клик на пункт или вне > закрыть.
  if DevEditorColorPickerOpen and
     (DevEditorColorPickerCardIdx >= 0) and
     (DevEditorColorPickerCardIdx < Length(CustomTexts)) then
  begin
    Idx := DevEditorColorPickerCardIdx;
    CardY := DEGetTextCardY(Idx, DevEditorScrollY);
    CellX := CardX + DE_IDX_W + DE_SOURCE_W + 8 + 7 * DE_CELL_W;
    PkrW := DE_PICKER_COLS * (DE_PICKER_SIZE + 2) + 8;
    PkrH := DE_PICKER_ROWS * (DE_PICKER_SIZE + 2) + 8;
    PkrX := CellX + DE_SWATCH_W - PkrW;
    if PkrX < DE_PAD_X then PkrX := DE_PAD_X;
    PkrY := CardY + DE_CARD_H + 4;
    if PkrY + PkrH > ScrH - DE_PAD_Y then PkrY := CardY - PkrH - 4;
    if DEInRect(MX, MY, PkrX, PkrY, PkrW, PkrH) then
    begin
      for Row := 0 to DE_PICKER_ROWS - 1 do
        for Col := 0 to DE_PICKER_COLS - 1 do
        begin
          k := Row * DE_PICKER_COLS + Col;
          if k >= 18 then Break;
          PaletteX := PkrX + 4 + Col * (DE_PICKER_SIZE + 2);
          PaletteY := PkrY + 4 + Row * (DE_PICKER_SIZE + 2);
          if DEInRect(MX, MY, PaletteX, PaletteY, DE_PICKER_SIZE, DE_PICKER_SIZE) then
          begin
            CustomTexts[Idx].Color := DevEditorPalette[k];
            SaveConfig;
            Break;
          end;
        end;
    end;
    DevEditorColorPickerOpen := False;
    DevEditorColorPickerCardIdx := -1;
    Exit;
  end;

  // 3) Header — кнопка "< BACK TO MENU"
  // Возвращаемся в обычное меню (4 окна). Сбрасываем выделение — гизмо
  if DEInRect(MX,MY,ScrW-DE_PAD_X-540,HeaderY+12,168,32) then begin
    GizmoPosIndex:=(GizmoPosIndex+1) mod 4;SaveConfig;Exit end;
  if DEInRect(MX,MY,ScrW-DE_PAD_X-364,HeaderY+12,168,32) then begin
    GizmoRotIndex:=(GizmoRotIndex+1) mod 4;SaveConfig;Exit end;
  if DEInRect(MX,MY,ScrW-DE_PAD_X-188,HeaderY+12,168,32) then begin
    GizmoScaleIndex:=(GizmoScaleIndex+1) mod 4;SaveConfig;Exit end;
  if DEInRect(MX, MY, DE_PAD_X + 12, HeaderY + 12, 110, DE_HEADER_H - 24) then
  begin
    GT_DeselectAll;
    SaveConfig;
    DevEditorVisible := False;
    DevEditorScrollY := 0;
    DevEditorIsLastMode := False;
    MenuVisible := True;
    Exit;
  end;

  // 4) Toolbar — Add Text / Add Image (зависит от DEEditMode)
  if DEInRect(MX, MY, DE_PAD_X + 12, ToolbarY + 10, 110, 24) then
  begin
    if DEEditMode = demImages then
      AddCustomImageAndBrowse  // открывает GetOpenFileName и активирует gizmo
    else
    begin
      AddCustomText;
      SaveConfig;
    end;
    Exit;
  end;

  // 4b) Toolbar — Mode selector (Move / Rotate / Scale)
  if DEInRect(MX, MY, DE_PAD_X + 184, ToolbarY + 10, 90, 24) then
  begin
    GizmoMode := gmTranslate;
    SaveConfig;
    Exit;
  end;
  if DEInRect(MX, MY, DE_PAD_X + 278, ToolbarY + 10, 100, 24) then
  begin
    GizmoMode := gmRotate;
    SaveConfig;
    Exit;
  end;
  if DEInRect(MX, MY, DE_PAD_X + 382, ToolbarY + 10, 70, 24) then
  begin
    GizmoMode := gmScale;
    SaveConfig;
    Exit;
  end;

  // 4c) Toolbar — Edit Mode tabs (TEXTS / IMAGES)
  if DEInRect(MX, MY, DE_PAD_X + 500, ToolbarY + 10, 70, 24) then
  begin
    DEEditMode := demTexts;
    GT_DeselectAll; // сбрасываем выбор, чтобы гизмо не "висел" в воздухе
    DevEditorScrollY := 0;
    Exit;
  end;
  if DEInRect(MX, MY, DE_PAD_X + 574, ToolbarY + 10, 80, 24) then
  begin
    DEEditMode := demImages;
    GT_DeselectAll;
    DevEditorScrollY := 0;
    Exit;
  end;

  // 4d) Toolbar — Add Group button (только текстовый режим)
  if (DEEditMode = demTexts) and
     DEInRect(MX, MY, ScrW - DE_PAD_X - 220, ToolbarY + 10, 110, 24) then
  begin
    AddCustomTextGroup;
    SaveConfig;
    Exit;
  end;

  // 4e) Toolbar — APPLY button (Save)
  if DEInRect(MX, MY, ScrW - DE_PAD_X - 100, ToolbarY + 10, 80, 24) then
  begin
    SaveConfig;
    Exit;
  end;

  // 5) Scrollbar drag
  if DevEditorMaxScroll > 0 then
  begin
    ScrollbarX := ScrW - DE_PAD_X - 4 - DE_SCROLLBAR_W;
    VisibleH := ListBottom - ListY - 8;
    if DEEditMode = demImages then
      ContentH := Length(CustomImages) * (DE_CARD_H + DE_CARD_GAP)
    else
      ContentH := DEDisplayContentH;
    if ContentH < VisibleH then ContentH := VisibleH;
    ScrollbarHandleH := Round(VisibleH * VisibleH / ContentH);
    if ScrollbarHandleH < 24 then ScrollbarHandleH := 24;
    ScrollbarHandleY := ListY + 4 + Round(DevEditorScrollY *
      (VisibleH - ScrollbarHandleH) / DevEditorMaxScroll);
    ScrollbarTop := ListY + 4;
    if DEInRect(MX, MY, ScrollbarX, ScrollbarHandleY, DE_SCROLLBAR_W, ScrollbarHandleH) then
    begin
      DevEditorScrollbarDragging := True;
      DevEditorScrollbarDragOffsetY := MY - ScrollbarHandleY;
      Exit;
    end;
    // Клик в пустую часть полосы — page-scroll.
    if DEInRect(MX, MY, ScrollbarX, ScrollbarTop, DE_SCROLLBAR_W, VisibleH) then
    begin
      if MY < ScrollbarHandleY then DevEditorScrollY := DevEditorScrollY - VisibleH div 2
      else DevEditorScrollY := DevEditorScrollY + VisibleH div 2;
      if DevEditorScrollY < 0 then DevEditorScrollY := 0;
      if DevEditorScrollY > DevEditorMaxScroll then DevEditorScrollY := DevEditorMaxScroll;
      Exit;
    end;
  end;

  // 6) Карточки — селект + хотспоты. Цикл / выбор зависят от DEEditMode.
  if (MY < ListY) or (MY > ListBottom) then Exit;
  HitCard := -1;
  HitHotspot := DE_HOT_NONE;
  HitGroup := -1;
  HitGroupHotspot := DE_HOT_NONE;
  if DEEditMode = demImages then
  begin
    for i := 0 to Length(CustomImages) - 1 do
    begin
      CardY := ListY + 6 + i * (DE_CARD_H + DE_CARD_GAP) - DevEditorScrollY;
      if (CardY + DE_CARD_H < ListY) or (CardY > ListBottom) then Continue;
      if DEInRect(MX, MY, CardX, CardY, CardW, DE_CARD_H) then
      begin
        HitCard := i;
        HitHotspot := DEHotspotAtPoint(MX, MY, CardX, CardY, CardW);
        Break;
      end;
    end;
  end
  else
  begin
    // Итерируем по display list (группы + элементы)
    for d := 0 to DEDisplayCount - 1 do
    begin
      DI := DEDisplayList[d];
      CardY := DI.YPos - DevEditorScrollY;
      if (CardY + DI.ItemH < ListY) or (CardY > ListBottom) then Continue;
      if DI.Kind = dekGroup then
      begin
        if DEInRect(MX, MY, CardX, CardY, CardW, DI.ItemH) then
        begin
          HitGroup := DI.DataIdx;
          if DEInRect(MX, MY, CardX + 6, CardY + 6, 24, 24) then
            HitGroupHotspot := DE_HOT_GRP_EXPAND
          else if DEInRect(MX, MY, CardW + CardX - 32, CardY + 6, 24, 24) then
            HitGroupHotspot := DE_HOT_GRP_DELETE
          else if DEInRect(MX, MY, CardX + 36, CardY + 6, 200, 24) then
            HitGroupHotspot := DE_HOT_GRP_NAME
          else if (DI.ItemH > DE_GROUP_H) and (MY >= CardY + 30) then
            // Клик в область value cells (XYZ/RXRYRZ/Scale)
            HitGroupHotspot := DEGrpHotspotAtPoint(MX, MY, CardX, CardY)
          else
            HitGroupHotspot := DE_HOT_NONE;
          Break;
        end;
      end
      else
      begin
        if DEInRect(MX, MY, CardX + DI.Indent, CardY, CardW - DI.Indent, DE_CARD_H) then
        begin
          HitCard := DI.DataIdx;
          HitHotspot := DEHotspotAtPoint(MX, MY, CardX + DI.Indent, CardY, CardW - DI.Indent);
          Break;
        end;
      end;
    end;
  end;

  // Обработка клика по группе
  if HitGroup >= 0 then
  begin
    GT_SelectGroup(HitGroup);
    case HitGroupHotspot of
      DE_HOT_GRP_EXPAND:
      begin
        CustomTextGroups[HitGroup].Expanded := not CustomTextGroups[HitGroup].Expanded;
        if CustomTextGroups[HitGroup].Expanded then
          CustomTextGroups[HitGroup].AnimProgress := 1.0
        else
          CustomTextGroups[HitGroup].AnimProgress := 0.0;
        SaveConfig;
      end;
      DE_HOT_GRP_NAME:
        DETextInputBegin(tikName, HitGroup, DE_HOT_GRP_NAME);
      DE_HOT_GRP_DELETE:
      begin
        DeleteCustomTextGroup(HitGroup);
        SaveConfig;
      end;
      // +/- кнопки для XYZ/RXRYRZ/Scale группы
      DE_HOT_X_MINUS, DE_HOT_X_PLUS,
      DE_HOT_Y_MINUS, DE_HOT_Y_PLUS,
      DE_HOT_Z_MINUS, DE_HOT_Z_PLUS,
      DE_HOT_RX_MINUS, DE_HOT_RX_PLUS,
      DE_HOT_RY_MINUS, DE_HOT_RY_PLUS,
      DE_HOT_RZ_MINUS, DE_HOT_RZ_PLUS,
      DE_HOT_S_MINUS, DE_HOT_S_PLUS:
      begin
        DEApplyStepGroup(HitGroup, HitGroupHotspot, DEHotspotSign(HitGroupHotspot));
        DevEditorBtnHeldHotspot := HitGroupHotspot;
        DevEditorBtnHeldCardIdx := HitGroup + 10000; // +10000 = маркер «группа, не текст»
        DevEditorBtnHeldStartTime := GetTickCount;
        DevEditorBtnLastFireTime := DevEditorBtnHeldStartTime;
        SaveConfig;
      end;
      // Textbox-редактирование значения группы (+10000 = маркер «группа»)
      DE_HOT_X_VAL, DE_HOT_Y_VAL, DE_HOT_Z_VAL,
      DE_HOT_RX_VAL, DE_HOT_RY_VAL, DE_HOT_RZ_VAL,
      DE_HOT_S_VAL:
        DETextInputBegin(tikValue, HitGroup + 10000, HitGroupHotspot);
    end;
    Exit;
  end;

  if HitCard < 0 then
  begin
    // Клик в пустое пространство списка — снимаем выделение и гизмо.
    GT_DeselectAll;
    Exit;
  end;

  // Выделяем — это активирует гизмо в кабине (через GT_*).
  if DEEditMode = demImages then
    GT_SelectImage(HitCard)
  else
  begin
    GT_SelectText(HitCard);
    SyncSlidersFromSelected;
    // Начинаем отслеживать потенциальный drag (если мышь сдвинется >5px — drag mode)
    DEDragStartIdx := HitCard;
    DEDragStartMY := MY;
  end;

  // Hotspot-действия. Большинство хотспотов общие, но Source/Color работают
  // только для текстов; Browse — только для картинок; Visible/Delete/+?
  // делегируются в правильную ветку по EditMode.
  case HitHotspot of
    DE_HOT_SOURCE:
    begin
      // только для текстов (DEHotspotAtPoint в режиме images возвращает NONE)
      DevEditorComboboxOpen := True;
      DevEditorComboboxCardIdx := HitCard;
    end;
    DE_HOT_X_MINUS, DE_HOT_X_PLUS,
    DE_HOT_Y_MINUS, DE_HOT_Y_PLUS,
    DE_HOT_Z_MINUS, DE_HOT_Z_PLUS,
    DE_HOT_RX_MINUS, DE_HOT_RX_PLUS,
    DE_HOT_RY_MINUS, DE_HOT_RY_PLUS,
    DE_HOT_RZ_MINUS, DE_HOT_RZ_PLUS,
    DE_HOT_S_MINUS, DE_HOT_S_PLUS:
    begin
      if DEEditMode = demImages then
        DEApplyStepImage(HitCard, HitHotspot, DEHotspotSign(HitHotspot))
      else
        DEApplyStep(HitCard, HitHotspot, DEHotspotSign(HitHotspot));
      // Запускаем auto-repeat — продолжается, пока ЛКМ зажата.
      DevEditorBtnHeldHotspot := HitHotspot;
      DevEditorBtnHeldCardIdx := HitCard;
      DevEditorBtnHeldStartTime := GetTickCount;
      DevEditorBtnLastFireTime := DevEditorBtnHeldStartTime;
      SaveConfig;
    end;
    DE_HOT_COLOR:
    begin
      DevEditorColorPickerOpen := True;
      DevEditorColorPickerCardIdx := HitCard;
    end;
    DE_HOT_IMG_BROWSE:
    begin
      // Browse-кнопка в image-карточке — открыть диалог и заменить путь.
      // SetSelectedImageTexturePath работает с CustomImageSelectedIdx,
      // который мы только что выставили в GT_SelectImage(HitCard) выше.
      DoBrowseForSelectedImage;
    end;
    // === Text-input mode (textbox-редактирование значения / имени) ===
    DE_HOT_X_VAL, DE_HOT_Y_VAL, DE_HOT_Z_VAL,
    DE_HOT_RX_VAL, DE_HOT_RY_VAL, DE_HOT_RZ_VAL,
    DE_HOT_S_VAL:
      DETextInputBegin(tikValue, HitCard, HitHotspot);
    DE_HOT_NAME:
      DETextInputBegin(tikName, HitCard, HitHotspot);
    DE_HOT_VISIBLE:
    begin
      if DEEditMode = demImages then
        CustomImages[HitCard].Visible := not CustomImages[HitCard].Visible
      else
        CustomTexts[HitCard].Visible := not CustomTexts[HitCard].Visible;
      SaveConfig;
    end;
    DE_HOT_DELETE:
    begin
      if DEEditMode = demImages then
      begin
        GT_SelectImage(HitCard);
        DeleteSelectedCustomImage;
      end
      else
      begin
        GT_SelectText(HitCard);
        DeleteSelectedCustomText;
      end;
      SaveConfig;
    end;
  end;
  // Если клик попал на конкретный хотспот (не просто тело карточки) — отменяем drag.
  // Drag инициируется только при клике в «пустое тело» карточки (HitHotspot = NONE).
  if HitHotspot <> DE_HOT_NONE then
    DEDragStartIdx := -1;
end;

procedure HandleDevEditorMouseUp;
begin
  DevEditorScrollbarDragging := False;
  DevEditorBtnHeldHotspot := DE_HOT_NONE;
  DevEditorBtnHeldCardIdx := -1;
  // Drag & drop: drop применяется в UpdateDevEditorPerFrame (по GetAsyncKeyState).
  // Здесь только сброс на случай, если per-frame ещё не успел.
  DEDragging := False;
  DEDragStartIdx := -1;
  DEDragDropTarget := -2;
end;

// Per-frame обновление: hover state, scrollbar drag, auto-repeat, mouse wheel.
procedure UpdateDevEditorPerFrame;
var
  MX, MY: Integer;
  i, ScrW, ScrH: Integer;
  ListY, ListBottom: Integer;
  CardX, CardY, CardW, ToolbarY, HeaderY: Integer;
  WheelDelta: Integer;
  TickNow: Cardinal;
  VisibleH, ScrollbarHandleH, NewHandleY: Integer;
  ContentH: Integer;
  d: Integer;
  DI: TDEDisplayItem;
begin
  if not DevEditorVisible then
  begin
    DevEditorHoveredCard := -1;
    DevEditorHoveredHotspot := DE_HOT_NONE;
    // Если редактор закрыли через F12 — text-input тоже погасить, чтобы не
    // зависал в фоне.
    if DETextInputActive then
      DETextInputCancel;
    // Сброс drag & drop при закрытии редактора
    DEDragging := False;
    DEDragStartIdx := -1;
    DEDragDropTarget := -2;
    Exit;
  end;

  // === Text-input режим: клавиатура направляется в DETextInputBuffer. ===
  // Hover/scroll/auto-repeat внутри редактора всё ещё работают, но keyboard-input
  // имеет приоритет и обрабатывается первым.
  if DETextInputActive then
    DEProcessTextInputKeys;
  MX := Round(MoveXcoord);
  MY := Round(MoveYcoord);
  ScrW := InitResX;
  ScrH := InitResY;
  HeaderY := DE_PAD_Y;
  ToolbarY := HeaderY + DE_HEADER_H + 6;
  ListY := ToolbarY + DE_TOOLBAR_H + 6;
  ListBottom := ScrH - DE_PAD_Y;
  CardX := DE_PAD_X + 8;
  CardW := ScrW - 2 * DE_PAD_X - 16 - DE_SCROLLBAR_W - 4;

  // Hover на header кнопке Back
  if DEInRect(MX, MY, DE_PAD_X + 12, HeaderY + 12, 110, DE_HEADER_H - 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_BACK;
    DevEditorHoveredCard := -1;
  end
  // Hover на Add Text
  else if DEInRect(MX, MY, DE_PAD_X + 12, ToolbarY + 10, 110, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_ADD;
    DevEditorHoveredCard := -1;
  end
  // Hover на Mode-кнопки
  else if DEInRect(MX, MY, DE_PAD_X + 184, ToolbarY + 10, 90, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_MODE_T;
    DevEditorHoveredCard := -1;
  end
  else if DEInRect(MX, MY, DE_PAD_X + 278, ToolbarY + 10, 100, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_MODE_R;
    DevEditorHoveredCard := -1;
  end
  else if DEInRect(MX, MY, DE_PAD_X + 382, ToolbarY + 10, 70, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_MODE_S;
    DevEditorHoveredCard := -1;
  end
  // Hover на Edit-mode tabs (TEXTS / IMAGES)
  else if DEInRect(MX, MY, DE_PAD_X + 500, ToolbarY + 10, 70, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_TAB_TEXTS;
    DevEditorHoveredCard := -1;
  end
  else if DEInRect(MX, MY, DE_PAD_X + 574, ToolbarY + 10, 80, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_TAB_IMAGES;
    DevEditorHoveredCard := -1;
  end
  // Hover на Add Group-кнопке (слева от Apply, только в текстовом режиме)
  else if (DEEditMode = demTexts) and
          DEInRect(MX, MY, ScrW - DE_PAD_X - 220, ToolbarY + 10, 110, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_ADD_GROUP;
    DevEditorHoveredCard := -1;
  end
  // Hover на Apply-кнопке (справа на тулбаре)
  else if DEInRect(MX, MY, ScrW - DE_PAD_X - 100, ToolbarY + 10, 80, 24) then
  begin
    DevEditorHoveredHotspot := DE_HOT_APPLY;
    DevEditorHoveredCard := -1;
  end
  else
  begin
    // Hover на карточках — итерируем по соответствующему массиву.
    DevEditorHoveredCard := -1;
    DevEditorHoveredHotspot := DE_HOT_NONE;
    DevEditorHoveredGroupIdx := -1;
    DevEditorHoveredGroupHotspot := DE_HOT_NONE;
    if (MY >= ListY) and (MY <= ListBottom) then
    begin
      if DEEditMode = demImages then
      begin
        for i := 0 to Length(CustomImages) - 1 do
        begin
          CardY := ListY + 6 + i * (DE_CARD_H + DE_CARD_GAP) - DevEditorScrollY;
          if (CardY + DE_CARD_H < ListY) or (CardY > ListBottom) then Continue;
          if DEInRect(MX, MY, CardX, CardY, CardW, DE_CARD_H) then
          begin
            DevEditorHoveredCard := i;
            DevEditorHoveredHotspot := DEHotspotAtPoint(MX, MY, CardX, CardY, CardW);
            Break;
          end;
        end;
      end
      else
      begin
        // Итерируем по display list (группы + элементы)
        for d := 0 to DEDisplayCount - 1 do
        begin
          DI := DEDisplayList[d];
          CardY := DI.YPos - DevEditorScrollY;
          if (CardY + DI.ItemH < ListY) or (CardY > ListBottom) then Continue;
          if DI.Kind = dekGroup then
          begin
            // Group header hover (полная высота с учётом value cells)
            if DEInRect(MX, MY, CardX, CardY, CardW, DI.ItemH) then
            begin
              DevEditorHoveredGroupIdx := DI.DataIdx;
              // Определяем хотспот внутри группы
              if DEInRect(MX, MY, CardX + 6, CardY + 6, 24, 24) then
                DevEditorHoveredGroupHotspot := DE_HOT_GRP_EXPAND
              else if DEInRect(MX, MY, CardW + CardX - 32, CardY + 6, 24, 24) then
                DevEditorHoveredGroupHotspot := DE_HOT_GRP_DELETE
              else if DEInRect(MX, MY, CardX + 36, CardY + 6, 200, 24) then
                DevEditorHoveredGroupHotspot := DE_HOT_GRP_NAME
              else if (DI.ItemH > DE_GROUP_H) and (MY >= CardY + 30) then
                // Область value cells — используем DEGrpHotspotAtPoint
                DevEditorHoveredGroupHotspot := DEGrpHotspotAtPoint(MX, MY, CardX, CardY)
              else
                DevEditorHoveredGroupHotspot := DE_HOT_NONE;
              Break;
            end;
          end
          else
          begin
            // Text card hover (с учётом indent)
            if DEInRect(MX, MY, CardX + DI.Indent, CardY, CardW - DI.Indent, DE_CARD_H) then
            begin
              DevEditorHoveredCard := DI.DataIdx;
              DevEditorHoveredHotspot := DEHotspotAtPoint(MX, MY, CardX + DI.Indent, CardY, CardW - DI.Indent);
              Break;
            end;
          end;
        end;
      end;
    end;
  end;

  // Drag & drop: отслеживание перетаскивания текстовых элементов между группами.
  if (DEDragStartIdx >= 0) and (DEEditMode = demTexts) then
  begin
    if (GetAsyncKeyState(VK_LBUTTON) and $8000) <> 0 then
    begin
      // Мышь зажата — проверяем порог для начала drag'а
      if not DEDragging then
      begin
        if Abs(MY - DEDragStartMY) > 5 then
          DEDragging := True;
      end;
      if DEDragging then
      begin
        // Определяем drop target по позиции мыши в display list.
        // Если мышь над группой-заголовком или её дочерним элементом — target = группа.
        // Если мышь вне групп — target = -1 (корень).
        DEDragDropTarget := -1; // по умолчанию — в корень
        for d := 0 to DEDisplayCount - 1 do
        begin
          DI := DEDisplayList[d];
          CardY := DI.YPos - DevEditorScrollY;
          if (MY >= CardY) and (MY < CardY + DI.ItemH) then
          begin
            if DI.Kind = dekGroup then
              DEDragDropTarget := DI.DataIdx
            else if (DI.Indent > 0) and (DI.DataIdx >= 0) and
                    (DI.DataIdx < Length(CustomTexts)) then
              // Мышь над дочерним элементом группы — target = его группа
              DEDragDropTarget := CustomTexts[DI.DataIdx].GroupIdx;
            Break;
          end;
        end;
      end;
    end
    else
    begin
      // Мышь отпущена — применяем drop здесь (а не в HandleDevEditorMouseUp),
      // т.к. per-frame update может выполниться раньше MouseUp-события.
      if DEDragging then
      begin
        if (DEDragStartIdx >= 0) and (DEDragStartIdx < Length(CustomTexts)) and
           (DEDragDropTarget >= -1) and (DEDragDropTarget < Length(CustomTextGroups)) then
        begin
          CustomTexts[DEDragStartIdx].GroupIdx := DEDragDropTarget;
          SaveConfig;
        end;
      end;
      DEDragStartIdx := -1;
      DEDragging := False;
      DEDragDropTarget := -2;
    end;
  end;

  // Mouse wheel — прокрутка списка.
  WheelDelta := MouseWheelDelta;
  if (WheelDelta <> 0) and (DevEditorMaxScroll > 0) then
  begin
    DevEditorScrollY := DevEditorScrollY - WheelDelta * (DE_CARD_H + DE_CARD_GAP);
    if DevEditorScrollY < 0 then DevEditorScrollY := 0;
    if DevEditorScrollY > DevEditorMaxScroll then DevEditorScrollY := DevEditorMaxScroll;
  end;

  // Drag-скроллбара
  if DevEditorScrollbarDragging and ((GetAsyncKeyState(VK_LBUTTON) and $8000) <> 0) then
  begin
    if DevEditorMaxScroll > 0 then
    begin
      VisibleH := ListBottom - ListY - 8;
      if DEEditMode = demImages then
        ContentH := Length(CustomImages) * (DE_CARD_H + DE_CARD_GAP)
      else
        ContentH := DEDisplayContentH;
      if ContentH < VisibleH then ContentH := VisibleH;
      ScrollbarHandleH := Round(VisibleH * VisibleH / ContentH);
      if ScrollbarHandleH < 24 then ScrollbarHandleH := 24;
      NewHandleY := MY - DevEditorScrollbarDragOffsetY - (ListY + 4);
      if NewHandleY < 0 then NewHandleY := 0;
      if NewHandleY > VisibleH - ScrollbarHandleH then NewHandleY := VisibleH - ScrollbarHandleH;
      DevEditorScrollY := Round(NewHandleY * DevEditorMaxScroll /
        (VisibleH - ScrollbarHandleH));
    end;
  end
  else
    DevEditorScrollbarDragging := False;

  // Auto-repeat для +/- кнопок
  if DevEditorBtnHeldHotspot <> DE_HOT_NONE then
  begin
    if (GetAsyncKeyState(VK_LBUTTON) and $8000) = 0 then
    begin
      // Кнопка отпущена — сохраняем итоговый результат на диск.
      DevEditorBtnHeldHotspot := DE_HOT_NONE;
      DevEditorBtnHeldCardIdx := -1;
      SaveConfig;
    end
    else
    begin
      TickNow := GetTickCount;
      if TickNow - DevEditorBtnHeldStartTime > DE_AUTO_REPEAT_DELAY then
      begin
        if TickNow - DevEditorBtnLastFireTime > DE_AUTO_REPEAT_RATE then
        begin
          if DevEditorBtnHeldCardIdx >= 10000 then
            // Auto-repeat для +/- группы (CardIdx = GrpIdx + 10000)
            DEApplyStepGroup(DevEditorBtnHeldCardIdx - 10000,
              DevEditorBtnHeldHotspot, DEHotspotSign(DevEditorBtnHeldHotspot))
          else if DEEditMode = demImages then
            DEApplyStepImage(DevEditorBtnHeldCardIdx, DevEditorBtnHeldHotspot,
              DEHotspotSign(DevEditorBtnHeldHotspot))
          else
            DEApplyStep(DevEditorBtnHeldCardIdx, DevEditorBtnHeldHotspot,
              DEHotspotSign(DevEditorBtnHeldHotspot));
          DevEditorBtnLastFireTime := TickNow;
        end;
      end;
    end;
  end;
end;

initialization
  MicNames:=nil;
finalization
  MicNames.Free
end.
