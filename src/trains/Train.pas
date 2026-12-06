unit Train;

{ This file defines "TTrain" class which represents a single train. }

interface

uses IniFiles, SysUtils, Classes, Forms, TRailVehicle, JsonDataObjects,
     Generics.Collections, predvidanyOdjezd, Block, TrakceIFace, Math, IdContext,
     Logging, Area, ConfSeq, UPO;

const
  _MAX_TRAIN_VEHICLES = 4;
  _TRAVELED_REFRESH_PERIOD_MS = 980;

type
  ENotInRailway = class(Exception);
  EAlreadyOverriden = class(Exception);
  ENotOverriden = class(Exception);
  ENotStoppped = class(Exception);

  TTrainRVs = TList<Integer>; // seznam adres vozidel na vlaku

  TTrainAcquire = record
    ok, err: TCb;
    toAcquire: TList<Integer>;
    nextAcquire: Integer;
  end;

  TVezmi = record
    ok, err: TCb;
    nextVezmi: Integer;
  end;

  TTrainData = record
    name: string;
    carsCount: Cardinal;
    note: string;
    length: Integer; // length of a train in centimeters
    typ: string; // MOs, Os, Mn, Pn, ...
    dir_L, dir_S: Boolean; // allowed directions
    vehicles: TTrainRVs; // locomotives (engines)
    area: TObject; // Instance of TArea
    speed: Integer; // real speed passed to locomotives after all limitations
    wantedSpeed: Integer; // speed wanted by caller, before limitations
    maxSpeed: Cardinal; // max speed in km/h entered by user; maxSpeed = 0 <=> no limitation
    direction: TRVSite;
    sideTrack: Boolean;
    front: TObject; // most forward block train is/was on (always instance of TBlkUsek)
    areaFrom: TObject; // instance of TArea or Nil
    areaTo: TObject; // instance of TArea or Nil

    announcement: Boolean;
    announcementPlayed: Boolean;

    podj: TDictionary<Integer, TPOdj>;  // map track id: podj
  end;

  // Allow to override train speed
  // When override is enabled, setting of speed does NOT cause the actual train speed to be changed
  // just internal override.speed is changed.
  // This mechanism is suitable for train emergency stopping, stopping in stops etc.
  TTrainSpeedOverride = record
    isOverride: Boolean;
    allowRestore: Boolean;
    speed: Integer;
  end;

  TTrain = class
  private
    data: TTrainData;
    findex: Integer;
    filefront: Integer;
    fAcquiring: Boolean;
    _speedOverride: TTrainSpeedOverride;
    _emergencyStopped: Boolean;
    _continuousSpeed: Real; // continuous modeled speed [km/h]
    _traveled: Real; // never decreasing (for distance rrEvents); in meters
    _nextTraveledChange: TDateTime;

     procedure Init(index: Integer);
     procedure LoadFromFile(ini: TMemIniFile; const section: string);
     procedure LocoAcquiredOk(Sender: TObject; Data: Pointer);
     procedure LocoAcquiredErr(Sender: TObject; Data: Pointer);
     procedure AllLocoAcquiredOk(newLoks: TList<Integer>);

     procedure AcquireOk(Sender: TObject; Data: Pointer);
     procedure AcquireErr(Sender: TObject; Data: Pointer);

     procedure ReleaseAllVehicles();

     procedure SetArea(area: TObject);

     procedure RVComErr(Sender: TObject; Data: Pointer);
     procedure SetSpeed(speed: Integer);
     procedure SetDirection(direction: TRVSite);
     procedure SetFront(front: TObject);

     function IsStolen(): Boolean;
     function GetMaxSpeed(): Cardinal;
     function GetMaxSpeedStep(): Cardinal;
     function IsOnlyInRailway(): Boolean;
     function IsAcquired(): Boolean;

     procedure UpdateTrainFromJson(train: TJsonObject; ok: TCb; err: TCb);
     class procedure PtRVsListToDict(train: TJsonObject);

     procedure Log(msg: string; level: TLogLevel; source: TLogSource = lsAny);

     procedure UpdateContinuousSpeed(msSinceLastUpdate: Cardinal);
     procedure UpdateTraveled(msSinceLastUpdate: Cardinal);

  public

    changed: Boolean;

     constructor Create(ini: TMemIniFile; const section: string; index: Integer); overload;
     constructor Create(panelStr: TStrings; index: Integer; usek: TObject; area: TObject; ok: TCb; err: TCb); overload;
     constructor Create(train: TJsonObject; index: Integer; ok: TCb; err: TCb); overload;
     destructor Destroy(); override;

     procedure SaveToFile(ini: TMemIniFile; const section: string);

     procedure Update(msSinceLastUpdate: Cardinal);

     function GetPanelString(): string;   // vraci string, kterym je definovany vlak, do panelu
     procedure UpdateTrainFromPanel(train: TStrings; usek: TObject; area: TObject; ok: TCb; err: TCb);
     procedure SetSpeedDirection(speed: Cardinal; dir: TRVSite);
     procedure Acquire(ok: TCb; err: TCb);
     procedure UpdateFront();
     procedure ChangeDirection();
     procedure InterChangeArea(change_ev: Boolean = true);
     procedure LokDirChanged();
     procedure CheckAnnouncement(signal: TObject);

     procedure EnableSpeedOverride(newSpeed: Integer; allowRestore: Boolean);
     procedure DisableSpeedOverride();
     function IsSpeedOverride(): Boolean;

     procedure ToggleFunc(desc: string; soundOnOnly: Boolean);
     procedure SetFuncState(desc: string; state: Boolean; soundOnOnly: Boolean);

     procedure AddOrUpdatePOdj(usekid: Integer; var podj: TPOdj); overload;
     procedure AddOrUpdatePOdj(usek: TBlk; var podj: TPOdj); overload;
     function IsPOdj(usekid: Integer): Boolean; overload;
     function IsPOdj(usek: TBlk): Boolean; overload;
     function GetPOdj(usekid: Integer): TPOdj; overload;
     function GetPOdj(usek: TBlk): TPOdj; overload;
     procedure RemovePOdj(usekid: Integer); overload;
     procedure RemovePOdj(usek: TBlk); overload;
     procedure ClearPOdj();
     function IsAnyVehicleInRegulator(): Boolean;
     procedure ForceRemoveAllRegulators();
     procedure EmergencyStop();
     procedure EmergencyStopRelease();
     function HasAnyRVNote(): Boolean;

     procedure UpdateTrainSpeed();
     function GetTrackSpeed(): Integer;
     function GetBlocks(): TList<TBlk>;

     function PredictedSignal(): TBlk;
     procedure OnPredictedSignalChange();
     procedure OnExpectedSpeedChange();

     procedure GetPtData(json: TJsonObject);
     procedure PutPtData(reqJson: TJsonObject; respJson: TJsonObject);

     function Menu(SenderPnl: TIdContext; SenderOR: TObject; SenderTrack: TBlk; SenderTrackI: Integer; rights: TAreaRights): string;
     function MenuRailwayPredicted(): string;
     function InfoWindowItems(): TList<TConfSeqItem>;
     function StrArrowDirection(): string;

     procedure CallChangeToTracks();
     function RucBarriers(): TList<TUPOItem>;
     procedure RucUPO(AContext: TIdContext; ref: TObject = nil; callbackOk: TNotifyEvent = nil; callbackEsc: TNotifyEvent = nil);
     function IsAnyRVManual(): Boolean;

     property index: Integer read findex;
     property sdata: TTrainData read data;

     property name: string read data.name;
     property area: TObject read data.area write SetArea;
     property speed: Integer read data.speed write SetSpeed;
     property wantedSpeed: Integer read data.wantedSpeed;
     property direction: TRVSite read data.direction write SetDirection;
     property stolen: Boolean read IsStolen;
     property front: TObject read data.front write SetFront;
     property length: Integer read data.length;
     property typ: string read data.typ;
     property sideTrack: Boolean read data.sideTrack;

     property areaFrom: TObject read data.areaFrom;
     property areaTo: TObject read data.areaTo;

     property announcement: Boolean read data.announcement;
     property announcementPlayed: Boolean read data.announcementPlayed;

     property vehicles: TTrainRVs read data.vehicles;
     property maxSpeed: Cardinal read GetMaxSpeed; // warning: this could be speed with no speed step
     property maxSpeedStep: Cardinal read GetMaxSpeedStep;
     property acquiring: Boolean read fAcquiring;
     property emergencyStopped: Boolean read _emergencyStopped;
     property traveled: Real read _traveled;
     property continuousSpeed: Real read _continuousSpeed;
     property acquired: Boolean read IsAcquired;

     // uvolni stara vozidla z vlaku (pri zmene RV na vlaku)
     class procedure UvolV(old: TTrainRVs; new: TTrainRVs);

  end;

implementation

uses TRVDatabase, ownStrUtils, TrainDb, BlockTrack, appEv,
      DataRV, AreaDb, TCPServerPanel, BlockDb, BlockSignal, blockRailway,
      fRegulator, fMain, BlockRailwayTrack, announcementHelper, announcement,
      TrakceC, ownConvert, TJCDatabase, TechnologieJC,
      PanelConnData, JCBarriers, Config;

////////////////////////////////////////////////////////////////////////////////

constructor TTrain.Create(ini: TMemIniFile; const section: string; index: Integer);
begin
  inherited Create();
  Self.Init(index);
  Self.LoadFromFile(ini, section);
end;

constructor TTrain.Create(panelStr: TStrings; index: Integer; usek: TObject; area: TObject; ok: TCb; err: TCb);
begin
  inherited Create();
  Self.Init(index);
  Self.UpdateTrainFromPanel(panelStr, usek, area, ok, err);
end;

constructor TTrain.Create(train: TJsonObject; index: Integer; ok: TCb; err: TCb);
begin
  inherited Create();
  Self.Init(index);

  if (not train.Contains('station')) then
    raise Exception.Create('Vlak musí obsahovat pole "station"!');
  if (not train.Contains('front')) then
    raise Exception.Create('Vlak musí obsahovat pole "front"!');

  TTrain.PtRVsListToDict(train);
  Self.UpdateTrainFromJson(train, ok, err);
end;

procedure TTrain.Init(index: Integer);
begin
  Self._speedOverride.isOverride := false;
  Self.changed := false;
  Self.findex := index;
  Self.data.podj := TDictionary<Integer, TPOdj>.Create();
  Self.data.vehicles := TList<Integer>.Create();
  Self.data.announcementPlayed := False;
  Self.fAcquiring := False;
  Self._emergencyStopped := False;
  Self._traveled := 0;
  Self._nextTraveledChange := 0;
  Self._continuousSpeed := 0;
end;

destructor TTrain.Destroy();
begin
  Self.ReleaseAllVehicles();
  Self.ClearPOdj();
  Self.data.podj.Free();
  Self.data.vehicles.Free();

  inherited;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.LoadFromFile(ini: TMemIniFile; const section: string);
begin
  Self.data.name := ini.ReadString(section, 'nazev', section);
  Self.data.carsCount := ini.ReadInteger(section, 'vozu', 0);
  Self.data.note := ini.ReadString(section, 'note', '');
  Self.data.dir_L := ini.ReadBool(section, 'L', false);
  Self.data.dir_S := ini.ReadBool(section, 'S', false);
  Self.data.length := ini.ReadInteger(section, 'delka', 0);
  Self.data.typ := ini.ReadString(section, 'typ', '');
  Self.filefront := ini.ReadInteger(section, 'front', -1);
  Self.data.direction := TRVSite(ini.ReadInteger(section, 'smer', Integer(TRVSite.odd)));
  Self.data.maxSpeed := ini.ReadInteger(section, 'maxRychlost', 0);
  Self.data.sideTrack := ini.ReadBool(section, 'odstaven', False);

  Self.data.areaFrom := Areas.Get(ini.ReadString(section, 'z', ''));
  Self.data.areaTo := Areas.Get(ini.ReadString(section, 'do', ''));
  Self.data.area := Areas.Get(ini.ReadString(section, 'OR', ''));
  Self.data.announcement := ini.ReadBool(section, 'hlaseni', false);

  var strings: TStrings := TStringList.Create();
  ExtractStrings([';', ','], [], PChar(ini.ReadString(section, 'HV', '')), strings);

  while (strings.Count > _MAX_TRAIN_VEHICLES) do
    strings.Delete(_MAX_TRAIN_VEHICLES);

  // RV se nacitaji takto prapodivne pro osetreni pripadu, kdy u vlaku je uvedene RV, ktere neexistuje
  Self.data.vehicles.Clear();
  try
    for var s in strings do
    begin
     var addr := StrToInt(s);
     if (Assigned(RVDb[addr])) then
      begin
       RVDb[addr].train := Self.index;
       Self.data.vehicles.Add(addr);
      end;
    end;
  except

  end;

  strings.Free();
  Self.changed := true;
end;

procedure TTrain.SaveToFile(ini: TMemIniFile; const section: string);
begin
  ini.WriteString(section, 'nazev', Self.data.name);
  ini.WriteInteger(section, 'vozu', Self.data.carsCount);

  if (Self.data.note <> '') then
    ini.WriteString(section, 'poznamka', Self.data.note)
  else
    ini.DeleteKey(section, 'poznamka');

  ini.WriteInteger(section, 'delka', Self.data.length);
  ini.WriteString(section, 'typ', Self.data.typ);
  ini.WriteBool(section, 'L', Self.data.dir_L);
  ini.WriteBool(section, 'S', Self.data.dir_S);
  ini.WriteInteger(section, 'smer', Integer(Self.data.direction));
  if (Self.data.maxSpeed > 0) then
    ini.WriteInteger(section, 'maxRychlost', Self.data.maxSpeed);
  ini.WriteBool(section, 'odstaven', Self.data.sideTrack);

  if (Self.data.areaFrom <> nil) then
    ini.WriteString(section, 'z', TArea(Self.data.areaFrom).id)
  else
    ini.DeleteKey(section, 'z');

  if (Self.data.areaTo <> nil) then
    ini.WriteString(section, 'do', TArea(Self.data.areaTo).id)
  else
    ini.DeleteKey(section, 'do');

  if (Self.data.front <> nil) then
    ini.WriteInteger(section, 'front', (Self.data.front as TBlk).id)
  else
    ini.WriteInteger(section, 'front', -1);

  if (Self.data.area <> nil) then
    ini.WriteString(section, 'OR', (Self.data.area as TArea).id)
  else
    ini.DeleteKey(section, 'OR');

  ini.WriteBool(section, 'hlaseni', Self.data.announcement);

  begin
    var str := ownConvert.SerializeIntList(Self.vehicles);
    ini.WriteString(section, 'HV', str);
  end;
end;

////////////////////////////////////////////////////////////////////////////////

// vraci string, kterym je definovany vlak, do panelu
function TTrain.GetPanelString(): string;
begin
  Result := Self.data.name + ';' + IntToStr(Self.data.carsCount) + ';{' + Self.data.note + '};';

  Result := Result + ownConvert.BoolToStr10(Self.data.dir_L);
  Result := Result + ownConvert.BoolToStr10(Self.data.dir_S);
  Result := Result + ';' + IntToStr(Self.data.length) + ';' + Self.data.typ + ';{';

  for var addr in Self.vehicles do
    Result := Result + '[{' + RVDb[addr].GetPanelVehicleString() + '}]';
  Result := Result + '};';

  Result := Result + (if (Self.areaFrom <> nil) then TArea(Self.areaFrom).id else '') + ';';
  Result := Result + (if (Self.areaTo <> nil) then TArea(Self.areaTo).id else '') + ';';
  Result := Result + ownConvert.BoolToStr10(Self.data.announcement) + ';';
  Result := Result + (if (Self.data.maxSpeed <> 0) then IntToStr(Self.data.maxSpeed) else '') + ';';
  Result := Result + (if (Self.front <> nil) then TBlk(Self.front).name else '') + ';';
  Result := Result + ownConvert.BoolToStr10(Self.data.sideTrack) + ';';
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.UpdateTrainFromPanel(train: TStrings; Usek: TObject; area: TObject; ok: TCb; err: TCb);
var json: TJsonObject;
begin
  json := TJsonObject.Create();
  try
    json['name'] := train[0];
    json['carsCount'] := train[1];
    json['note'] := train[2];
    json['dirL'] := train[3][1] = '1';
    json['dirS'] := train[3][2] = '1';
    json['length'] := train[4];
    json['type'] := train[5];
    json['station'] := TArea(area).id;
    json['front'] := TBlk(usek).id;

    if (train.Count > 7) then
      json['areaFrom'] := train[7];
    if (train.Count > 8) then
      json['areaTo'] := train[8];

    json['announcement'] := (if (train.Count > 9) then (train[9] = '1') else TStationAnnouncement.AnnounceTrainType(json.S['type']));
    json['maxSpeed'] := (if ((train.Count > 10) and (train[10] <> '')) then StrToInt(train[10]) else 0);
    json['sideTrack'] := (if (train.Count > 12) then (train[12] = '1') else False);

    var vehicles: TStrings := TStringList.Create();
    var vehicle: TStrings := TStringList.Create();
    try
      ExtractStringsEx([']'], ['['], train[6], vehicles);

      for var s in vehicles do
      begin
        vehicle.Clear();
        ExtractStringsEx(['|'], [], s, vehicle);
        var straddr := vehicle[4];
        var rvobj := json['vehicles'].O[straddr];
        rvobj['note'] := vehicle[3];
        rvobj['sta'] := StrToInt(vehicle[7]);
        rvobj['func'] := vehicle[8];
      end;
    finally
      vehicles.Free();
      vehicle.Free();
    end;

    Self.UpdateTrainFromJson(json, ok, err);
  finally
    json.Free();
  end;
end;

procedure TTrain.UpdateTrainFromJson(train: TJsonObject; ok: TCb; err: TCb);
var acq: ^TTrainAcquire;
begin
  if (Self.acquiring) then
    raise Exception.Create('Přebírání vozidel vlaku již probíhá!');

  // zkontrolujeme, jestli nejaky vlak s timto cislem uz nahodou neexistuje
  for var i := 0 to _MAX_TRAIN-1 do
  begin
    if (Trains[i] = nil) then continue;

    if ((Trains[i].name = train['name']) and (Trains[i] <> Self)) then
    begin
      if (Trains[i].area <> nil) then
        raise Exception.Create('Vlak '+Trains[i].name+' již existuje v dopravně '+(Trains[i].area as TArea).name);
      raise Exception.Create('Vlak '+Trains[i].name+' již existuje');
    end;
  end;

  try
   StrToInt(train['name']);
  except
    on E: EConvertError do
      raise Exception.Create('Číslo vlaku není validní číslo!');
  end;

  if (train.O['vehicles'].Count > _MAX_TRAIN_VEHICLES) then
    raise Exception.Create('Překročen maximální počet vozidel na vlaku');

  if ((train.B['sideTrack']) and (Self.speed > 0)) then
    raise Exception.Create('Nelze odstavit jedoucí vlak');

  Self.changed := true;
  Self.data.name := train['name'];

  if (train.Contains('carsCount')) then
    Self.data.carsCount := StrToInt(train['carsCount']);
  if (train.Contains('note')) then
    Self.data.note := train['note'];
  if (train.Contains('dirL')) then
    Self.data.dir_L := train.B['dirL'];
  if (train.Contains('dirS')) then
    Self.data.dir_S := train.B['dirS'];
  if (train.Contains('length')) then
    Self.data.length := train['length'];
  if (train.Contains('type')) then
    Self.data.typ := train['type'];
  if (train.Contains('station')) then
    Self.data.area := Areas.Get(train.S['station']);
  if (train.Contains('front')) then
    TBlk(Self.data.front) := Blocks.GetBlkByID(train['front']);

  if (train.Contains('areaFrom')) then
    Self.data.areaFrom := Areas.Get(train.S['areaFrom']);
  if (train.Contains('areaTo')) then
    Self.data.areaTo := Areas.Get(train.S['areaTo']);

  if (train.Contains('announcement')) then
    Self.data.announcement := train['announcement'];

  if (train.Contains('maxSpeed')) then
    Self.data.maxSpeed := StrToInt(train['maxSpeed']);
  if (train.Contains('sideTrack')) then
    Self.data.sideTrack := train.B['sideTrack'];

  if ((Self.wantedSpeed = 0) and (Self.data.dir_L xor Self.data.dir_S)) then
  begin
    // vypocet smeru ze sipky
    if (Self.data.dir_L) then
      Self.data.direction := TRVSite.odd
    else
      Self.data.direction := TRVSite.even;

    for var addr in Self.vehicles do
      RVDb[addr].OnPredictedSignalChange();
  end;

  var new := TList<Integer>.Create();
  try
    for var addrrv in train.O['vehicles'] do
    begin
      var vehicle : TJsonObject := addrrv.Value;
      var addr := StrToInt(addrrv.Name);

      if (not Assigned(RVDb[addr])) then
        raise Exception.Create('Vozidlo '+IntToStr(addr)+' neexistuje na serveru!');

      if ((RVDb[addr].train > -1) and (RVDb[addr].train <> Self.index)) then
        raise Exception.Create('Vozidlo '+IntToStr(addr)+' již přiřazeno vlaku '+Trains.GetTrainNameByIndex(RVDb[addr].train));

      if (new.Contains(addr)) then
        raise Exception.Create('Duplicitní vozidlo!');

      if ((vehicle.Contains('note')) and (RVDb[addr].data.note <> vehicle['note'])) then
      begin
        RVDb[addr].data.note := vehicle['note'];
        RVDb[addr].SaveData();
      end;
      if (vehicle.Contains('sta')) then
        RVDb[addr].state.siteA := TRVSite(vehicle.I['sta']);

      RVDb[addr].train := Self.index;

      if (vehicle.Contains('func')) then
      begin
        var max_func := Min(System.Length(vehicle.S['func']), _RV_FUNC_MAX);
        for var i := 0 to max_func do
          RVDb[addr].state.functions[i] := (vehicle.S['func'][i+1] = '1');
      end;

      new.Add(addr);
      RVDb[addr].changed := True;
    end;

    if (Self.sideTrack) then
    begin
      Self.AllLocoAcquiredOk(new);
      for var addrrv in new do
        RVDb[addrrv].CheckRelease();
      if (Assigned(ok.callback)) then
        ok.callback(Self, ok.data);
    end else begin
      GetMem(acq, sizeof(TTrainAcquire));
      acq^.ok := ok;
      acq^.err := err;
      acq^.toAcquire := new;
      acq^.nextAcquire := 0;

      Self.fAcquiring := true;
      Self.LocoAcquiredOk(Self, acq);
    end;
  except
    new.Free();
  end;
end;

procedure TTrain.LocoAcquiredOk(Sender: TObject; Data: Pointer);
var acq: ^TTrainAcquire;
    addr: Integer;
begin
  acq := Data;

  if (not Self.acquiring) then
  begin
    Self.AllLocoAcquiredOk(acq^.toAcquire);
    if (Assigned(acq^.err.callback)) then
      acq^.err.callback(Self, acq^.err.data);
    FreeMem(acq);
    Exit();
  end;

  if (acq^.nextAcquire >= acq^.toAcquire.Count) then
  begin
    Self.AllLocoAcquiredOk(acq^.toAcquire);
    if (Assigned(acq^.ok.callback)) then
      acq^.ok.callback(Self, acq^.ok.data);
    FreeMem(acq);
    Exit();
  end;

  addr := acq^.toAcquire[acq^.nextAcquire];
  acq^.nextAcquire := acq^.nextAcquire + 1;

  if (not RVDb[addr].acquired) then
  begin
    RVDb[addr].TrakceAcquire(TTrakce.Callback(Self.LocoAcquiredOk, acq),
                             TTrakce.Callback(Self.LocoAcquiredErr, acq));
  end else begin
    RVDb[addr].StateFunctionsToSlotFunctions(TTrakce.Callback(Self.LocoAcquiredOk, acq),
                                             TTrakce.Callback(Self.LocoAcquiredErr, acq));
  end;
end;

procedure TTrain.LocoAcquiredErr(Sender: TObject; Data: Pointer);
var acq: ^TTrainAcquire;
begin
  acq := Data;
  Self.fAcquiring := false;
  if (Assigned(acq^.err.callback)) then
    acq^.err.callback(Self, acq^.err.data);
  acq^.toAcquire.Free();
  FreeMem(acq);
  Self.changed := true;
end;

procedure TTrain.AllLocoAcquiredOk(newLoks: TList<Integer>);
begin
  Self.fAcquiring := false;
  Self.UvolV(Self.vehicles, newLoks);
  Self.data.vehicles.Free();
  Self.data.vehicles := newLoks;

  Self.SetSpeedDirection(Self.speed, Self.direction);
  Blocks.ChangeTrainToAllRailways(Self);

  if (Self.front <> nil) then
    TBlkTrack(Self.front).Change();

  for var blk in Blocks do
    if (((blk.typ = TBlkType.btTrack) or (blk.typ = TBlkType.btRT)) and
        ((TBlkTrack(blk).trains.Contains(Self.index)) or (TBlkTrack(blk).trainPredict = Self))) then
      blk.Change();

  for var signal in TBlkTrack(Self.front).signalJCRef do
    TBlkSignal(signal).UpdateTrainSpeed(true);

  for var addr in Self.vehicles do
    RVDb[addr].OnPredictedSignalChange();

  Self.changed := true;
end;

////////////////////////////////////////////////////////////////////////////////

class procedure TTrain.UvolV(old: TTrainRVs; new: TTrainRVs);
var keep: TList<Integer>;
begin
  keep := TList<Integer>.Create();

  try
    for var new_addr in new do
      for var old_addr in old do
        if (new_addr = old_addr) then
          keep.Add(new_addr);

    for var old_addr in old do
    begin
      if (not keep.Contains(old_addr)) then
      begin
        // vozidlo, ktere neni v novem seznamu -> uvolnit
        RVDb[old_addr].train := -1;
      end;
    end;
  finally
    keep.Free();
  end;
end;

////////////////////////////////////////////////////////////////////////////////

// uvolnit vsechna vozidla
// pred uvolnenim vozidla take zastavime
procedure TTrain.ReleaseAllVehicles();
begin
  if ((not Assigned(RVDb)) or (not Assigned(trakce))) then Exit();

  for var addr in Self.vehicles do
  begin
    if (not Assigned(RVDb[addr])) then
      continue;

    RVDb[addr].train := -1;
  end;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.SetArea(area: TObject);
begin
  if (Self.data.area = area) then
    Exit();

  begin
    var fromStr: string := 'žádná';
    if (Self.data.area <> nil) then
      fromStr := TArea(Self.data.area).name;
    var toStr: string := 'žádná';
    if (area <> nil) then
      toStr := TArea(area).name;

    Self.Log('Změna dopravny: '+fromStr+' -> '+toStr, llInfo);
  end;

  Self.data.area := area;
  for var addr in Self.vehicles do
    RVDb[addr].MoveToArea(area as TArea);
  Self.Data.announcementPlayed := false;
  Self.changed := true;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.SetSpeedDirection(speed: Cardinal; dir: TRVSite);
var dir_changed: Boolean;
begin
  if ((Self.front <> nil) and (TBlk(Self.front).typ = btRT) and (TBlkRT(Self.front).speedUpdate)) then
    TBlkRT(Self.front).speedUpdate := false;

  dir_changed := (Self.direction <> dir);
  Self.data.direction := dir;
  Self.data.wantedSpeed := speed;

  if (not Self.sideTrack) then
  begin
    if (Self.emergencyStopped) then
      Self.data.speed := 0
    else if (Self.IsSpeedOverride()) then
      Self.data.speed := Self._speedOverride.speed
    else if (speed > Self.maxSpeed) then
      Self.data.speed := Self.maxSpeed
    else
      Self.data.speed := speed;

    if ((Self.front <> nil) and (TBlk(Self.front).typ = btRT) and (TBlkRT(Self.front).railway <> nil)) then
      TBlkRT(Self.front).railway.Change();

    for var addr in Self.vehicles do
    begin
      RVDb[addr].OnExpectedSpeedChange();
      if (dir_changed) then
        RVDb[addr].OnPredictedSignalChange();

      if (RVDb[addr].manual) then
      begin
        Self.Log('Vozidlo ' + IntToStr(addr) + ' v ručním regulátoru, nenastavuji rychlost', llInfo);
        continue;
      end;
      if (RVDb[addr].stolen) then
      begin
        Self.Log('Vozidlo ' + IntToStr(addr) + ' ukradeno, nenastavuji rychlost', llInfo);
        continue;
      end;

      var direction := ownConvert.IntToBool(Integer(dir) xor Integer(RVDb[addr].state.siteA));

      try
        RVDb[addr].SetSpeedDir(Self.data.speed, direction,
                               TTrakce.Callback(), TTrakce.Callback(Self.RVComErr), Self);
      except
        on E: Exception do
          AppEvents.LogException(E, 'TTrain.SetSpeedDirection');
      end;
    end;
  end;

  if ((speed > 0) and (Assigned(Self.front)) and
      ((Self.front as TBlkTrack).IsTrainMoving()) and
       ((Self.front as TBlkTrack).trains[(Self.front as TBlkTrack).trainMoving] = Self.index)) then
   (Self.front as TBlkTrack).trainMoving := -1;

  Self.Log('rychlost want='+IntToStr(speed)+', real='+IntToStr(Self.speed)+', směr='+IntToStr(Integer(dir)), llInfo);
  Self.changed := true;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.SetSpeed(speed: Integer);
begin
  Self.SetSpeedDirection(speed, Self.data.direction);
end;

procedure TTrain.SetDirection(direction: TRVSite);
begin
  Self.SetSpeedDirection(Self.data.speed, direction);
end;

procedure TTrain.EmergencyStop();
begin
  Self._emergencyStopped := true;

  for var addr in Self.vehicles do
    RVDb[addr].EmergencyStop(TTrakce.Callback(), TTrakce.Callback(Self.RVComErr), Self);

  Self.Log('Nouzové zastavení', llInfo);
  Self.SetSpeedDirection(Self.wantedSpeed, Self.direction);
  Self.CallChangeToTracks();
end;

procedure TTrain.EmergencyStopRelease();
begin
  if (not Self.emergencyStopped) then
    raise ENotOverriden.Create('Loco not emergency stopeed');

  Self._emergencyStopped := false;
  Self.SetSpeedDirection(Self.wantedSpeed, Self.direction);
  Self.CallChangeToTracks();
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.RVComErr(Sender: TObject; Data: Pointer);
begin
  trakce.emergency := True;
  if (Self.data.area <> nil) then
   (Self.data.area as TArea).BlkWriteError(nil, 'Vlak '+Self.name+' nekomunikuje s centrálou', 'CENTRÁLA');
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.IsStolen(): Boolean;
begin
  for var addr in Self.vehicles do
    if (RVDb[addr].stolen) then
      Exit(true);
  Result := false;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.Acquire(ok: TCb; err: TCb);
var vezmi: ^TVezmi;
begin
  GetMem(vezmi, sizeof(TVezmi));
  vezmi^.ok := ok;
  vezmi^.err := err;

  vezmi^.nextVezmi := 0;
  while ((vezmi^.nextVezmi < Self.vehicles.Count) and (not RVDb[Self.vehicles[vezmi^.nextVezmi]].stolen)) do
    Inc(vezmi^.nextVezmi);

  Self.AcquireOk(Self, vezmi);
end;

procedure TTrain.AcquireOk(Sender: TObject; Data: Pointer);
var vezmi: ^TVezmi;
begin
  vezmi := Data;

  if (vezmi^.nextVezmi >= Self.vehicles.Count) then
  begin
    Self.changed := true;
    Self.SetSpeedDirection(Self.speed, Self.direction);
    if (Assigned(vezmi^.ok.callback)) then
      vezmi^.ok.callback(Self, vezmi^.ok.data);
    FreeMem(vezmi);
    Exit();
   end;

  var addr: Integer := Self.vehicles[vezmi^.nextVezmi];

  vezmi^.nextVezmi := vezmi^.nextVezmi + 1;
  while ((vezmi^.nextVezmi < Self.vehicles.Count) and (not RVDb[Self.vehicles[vezmi^.nextVezmi]].stolen)) do
    Inc(vezmi^.nextVezmi);

  try
    RVDb[addr].TrakceAcquire(TTrakce.Callback(Self.AcquireOk, vezmi),
                             TTrakce.Callback(Self.AcquireErr, vezmi));
  except
    Self.AcquireErr(Sender, vezmi);
  end;
end;

procedure TTrain.AcquireErr(Sender: TObject; Data: Pointer);
var vezmi: ^TVezmi;
begin
  vezmi := Data;
  if (Assigned(vezmi^.err.callback)) then
    vezmi^.err.callback(Self, vezmi^.err.data);
  FreeMem(vezmi);
  Self.changed := true;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.SetFront(front: TObject);
begin
  if (Self.data.front = front) then
    Exit();

  if (Assigned(Self.data.front)) then
    (Self.data.front as TBlkTrack).slowingReady := false;
  Self.data.front := front;

  for var addr in Self.vehicles do
    RVDb[addr].OnPredictedSignalChange();

  Self.changed := true;
end;

procedure TTrain.UpdateFront();
begin
  Self.front := Blocks.GetBlkTrackOrRTByID(Self.filefront);
end;

////////////////////////////////////////////////////////////////////////////////

// zmena smeru pri naslapu na smyckovy blok
procedure TTrain.ChangeDirection();
begin
  Self.Log('Změna směru', llInfo);

  // zmenit orintaci stanoviste A vozidel
  for var addr in Self.vehicles do
  begin
    case (RVDb[addr].state.siteA) of
     TRVSite.odd : RVDb[addr].state.siteA := TRVSite.even;
     TRVSite.even : RVDb[addr].state.siteA := TRVSite.odd;
    end;
  end;

  // zmenit orientaci sipky vlaku
  var tmp := Self.data.dir_L;
  Self.data.dir_L := Self.data.dir_S;
  Self.data.dir_S := tmp;

  // zmenit smer suupravy - dulezite pro zastaveni pred navestidlem
  case (Self.data.direction) of
   TRVSite.odd : Self.direction := TRVSite.even;
   TRVSite.even : Self.direction := TRVSite.odd;
  end;

  if (Self.front <> nil) then
    (Self.front as TBlkTrack).Change();  // kvuli sipce
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.InterChangeArea(change_ev: Boolean = true);
var tmp: TObject;
begin
  tmp := Self.data.areaFrom;
  Self.data.areaFrom := Self.data.areaTo;
  Self.data.areaTo := tmp;

  Self.changed := true;
  if ((Self.front <> nil) and (change_ev)) then
    (Self.front as TBlkTrack).Change();
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.EnableSpeedOverride(newSpeed: Integer; allowRestore: Boolean);
begin
  if (Self._speedOverride.isOverride) then
    raise EAlreadyOverriden.Create('Speed already overriden');

  Self._speedOverride.isOverride := true;
  Self._speedOverride.allowRestore := allowRestore;
  Self._speedOverride.speed := newSpeed;
  Self.SetSpeedDirection(Self.wantedSpeed, Self.direction);
end;

procedure TTrain.DisableSpeedOverride();
begin
  if (not Self._speedOverride.isOverride) then
    raise ENotOverriden.Create('Speed not overriden');

  Self._speedOverride.isOverride := false;
  Self.SetSpeedDirection(Self.wantedSpeed, Self.direction);
end;

function TTrain.IsSpeedOverride(): Boolean;
begin
  Result := Self._speedOverride.isOverride;
end;

////////////////////////////////////////////////////////////////////////////////
// V pripade, ze vsechna vozidla vlaku otocim do opacneho smeru,
// nez je smer vlaku, otoci se i smer vlaku. To umoznuje otoceni smeru
// vlaku z Rocomaus.
// Tato zmena je umoznena jen tehdy pokud nema sipka jednoznacne urceny smer
// a pokud vlak stoji.

procedure TTrain.LokDirChanged();
begin
  if ((Self.wantedSpeed <> 0) or (Self.data.dir_L xor Self.data.dir_S) or
      (Self.vehicles.Count = 0) or ((Self.front <> nil) and (not TBlkTrack(Self.front).spnl.stationTrack))) then
    Exit();

  var dir: Boolean := RVDb[Self.vehicles[0]].stACurrentDirection;

  if (dir = ownConvert.IntToBool(Integer(Self.direction))) then Exit();
  for var i := 1 to Self.vehicles.Count-1 do
    if (dir <> RVDb[Self.vehicles[i]].stACurrentDirection) then
      Exit();

  // vsechna vozidla nastavena do opacneho smeru -> zmenit smer vlaku
  Self.direction := TRVSite(dir);
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.ToggleFunc(desc: string; soundOnOnly: Boolean);
begin
  Self.Log('Požadavek na krátkodobou aktivaci funkce ' + desc, llInfo);

  for var addr: Integer in Self.vehicles do
  begin
    var vehicle := RVDb[addr];
    if (vehicle.CanChangeFunc(desc, soundOnOnly)) then
      trakce.LokFuncToggle(Self, vehicle, vehicle.funcDict[desc]);
  end;
end;

procedure TTrain.SetFuncState(desc: string; state: Boolean; soundOnOnly: Boolean);
begin
  if (state) then
    Self.Log('Požadavek na aktivaci funkce ' + desc, llInfo)
  else
    Self.Log('Požadavek na deaktivaci funkce ' + desc, llInfo);

  for var addr: Integer in Self.vehicles do
  begin
    var vehicle := RVDb[addr];
    if (vehicle.CanChangeFunc(desc, soundOnOnly)) then
      vehicle.SetSingleFunc(vehicle.funcDict[desc], state, TTrakce.Callback(), TTrakce.Callback(), Self);
  end;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.CheckAnnouncement(signal: TObject);
begin
  if ((not Self.announcement) or (Self.announcementPlayed) or (self.areaFrom = nil) or
      (self.areaTo = nil) or (Self.typ = '')) then Exit();

  var msignal: TBlkSignal := TBlkSignal(signal);
  if (msignal.areas.Count < 1) then
    Exit();
  var area: TArea := msignal.areas[0];

  if ((not Assigned(area.announcement)) or (not area.announcement.available)) then
    Exit();

  var annPlay: TAnnToPlay;
  try
    annPlay := announcementHelper.CanPlayArrival(self, area);
  except
    on E: Exception do
      AppEvents.LogException(E, 'CanPlayPrijezdSH');
  end;

  var annTrain: TAnnTrain;
  annTrain.name := Self.name;
  annTrain.typ := Self.typ;
  annTrain.fromAreaId := TArea(Self.areaFrom).id;
  annTrain.toAreaId := TArea(Self.areaTo).id;
  annTrain.timeArrive := 0;
  annTrain.timeDepart := 0;

  if (annPlay.stationTrack <> nil) then
  begin
    annTrain.track := annPlay.stationTrack.spnl.trackName;

    if ((Self.IsPOdj(annPlay.stationTrack)) and (Self.GetPOdj(annPlay.stationTrack).abs_enabled)) then
      annTrain.timeDepart := Self.GetPOdj(annPlay.stationTrack).abs;
  end;

  try
    if ((annPlay.stationTrack <> nil) and ((annPlay.railway = nil) or (Self.IsPOdj(annPlay.stationTrack)))) then begin
      area.announcement.Arrival(annTrain);
      Self.data.announcementPlayed := true;
    end else if (annPlay.railway <> nil) then begin
      area.announcement.Transit(annTrain);
      Self.data.announcementPlayed := true;
    end;
  except
    on E: Exception do
      AppEvents.LogException(E, 'Prehravani hlaseni');
  end;
end;

////////////////////////////////////////////////////////////////////////////////
// Predvidane odjezdy:

procedure TTrain.AddOrUpdatePOdj(usekid: Integer; var podj: TPOdj);
begin
  if ((not podj.rel_enabled) and (not podj.abs_enabled)) then
  begin
    if (Self.data.podj.ContainsKey(usekid)) then
    begin
      Self.data.podj[usekid].Free();
      Self.data.podj.Remove(usekid);
    end;
    FreeAndNil(podj);
  end else begin
    if (Self.data.podj.ContainsKey(usekid)) then
      Self.data.podj[usekid].Free();
    Self.data.podj.AddOrSetValue(usekid, podj);
    podj := nil;
  end;
end;

function TTrain.IsPOdj(usekid: Integer): Boolean;
begin
  Result := Self.data.podj.ContainsKey(usekid);
end;

function TTrain.GetPOdj(usekid: Integer): TPOdj;
begin
  Result := Self.data.podj[usekid];
end;

procedure TTrain.RemovePOdj(usekid: Integer);
begin
  Self.data.podj[usekid].Free();
  Self.data.podj.Remove(usekid);
end;

procedure TTrain.AddOrUpdatePOdj(usek: TBlk; var podj: TPOdj);
begin
  Self.AddOrUpdatePOdj(usek.id, podj);
end;

function TTrain.IsPOdj(usek: TBlk): Boolean;
begin
  if (usek = nil) then
    Exit(false);
  Result := Self.IsPOdj(usek.id);
end;

function TTrain.GetPOdj(usek: TBlk): TPOdj;
begin
  Result := Self.GetPOdj(usek.id);
end;

procedure TTrain.RemovePOdj(usek: TBlk);
begin
  Self.RemovePOdj(usek.id);
end;

procedure TTrain.ClearPOdj();
begin
  for var podj: TPOdj in Self.data.podj.Values do
    podj.Free();

  Self.data.podj.Clear();
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.IsAnyVehicleInRegulator(): Boolean;
begin
  for var vehicleAddr in Self.vehicles do
    if (RVDb[vehicleAddr].state.regulators.Count > 0) then
      Exit(true);
  Result := false;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.ForceRemoveAllRegulators();
begin
  for var vehicleAddr: Integer in Self.vehicles do
    if (RVDb[vehicleAddr].state.regulators.Count > 0) then
      RVDb[vehicleAddr].ForceRemoveAllRegulators();
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.GetMaxSpeed(): Cardinal;
begin
  if (Self.vehicles.Count = 0) then
  begin
    if (Self.data.maxSpeed > 0) then
      Result := Min(Self.data.maxSpeed, TRailVehicle._DEFAUT_MAX_SPEED)
    else
      Result := TRailVehicle._DEFAUT_MAX_SPEED;
  end else begin
    var minimum: Cardinal;
    if (Self.data.maxSpeed > 0) then
      minimum := Min(Self.data.maxSpeed, RVDb[Self.vehicles[0]].Data.maxSpeed)
    else
      minimum := RVDb[Self.vehicles[0]].Data.maxSpeed;

    for var addr in Self.vehicles do
      if (RVDb[addr].Data.maxSpeed < minimum) then
        minimum := RVDb[addr].Data.maxSpeed;

    Result := minimum;
  end;
end;

function TTrain.GetMaxSpeedStep(): Cardinal;
begin
  // vraci rychlost <= max rychlosti takovou, ze pro ni mame prirazeni stupne
  // tj. tuto rychlost lze skutene nastavit
  Result := trakce.NearestLowerSpeed(Self.maxSpeed);
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.PredictedSignal(): TBlk;
var frontblk: TBlkTrack;
begin
  frontblk := Self.front as TBlkTrack;
  if (frontblk = nil) then
    Exit(nil);

  if (frontblk.typ = btRT) then
    Exit(TBlkRT(frontblk).nextSignal);

  var signal: TBlkSignal := nil;
  case (Self.direction) of
    TRVSite.odd: signal := frontblk.signalL as TBlkSignal;
    TRVSite.even: signal := frontblk.signalS as TBlkSignal;
  end;

  if ((signal <> nil) and (signal.SymbolType = TBlkSignalSymbol.main)) then
    Exit(signal);

  var jc: TJC := JCDb.FindActiveJCWithTrack(frontblk.id);
  if (jc = nil) then
    Exit(nil);

  case (jc.data.nextSignalType) of
   TJCNextSignalType.no: Exit(nil);
   TJCNextSignalType.railway: begin
     var rt: TBlkRT := Blocks.GetBlkRTByID(jc.data.tracks[jc.data.tracks.Count-1]);
     if (rt <> nil) then
       Exit(rt.nextSignal)
     else
       Exit(nil);
   end;
   TJCNextSignalType.signal: begin
     Exit(Blocks.GetBlkSignalByID(jc.data.nextSignalId));
   end;
  end;

  Result := nil;
end;

procedure TTrain.OnPredictedSignalChange();
begin
  for var addr in Self.vehicles do
    RVDb[addr].OnPredictedSignalChange();
end;

procedure TTrain.OnExpectedSpeedChange();
begin
  for var addr in Self.vehicles do
    RVDb[addr].OnExpectedSpeedChange();
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.GetPtData(json: TJsonObject);
begin
  json['name'] := Self.data.name;
  json['carsCount'] := Self.data.carsCount;
  if (Self.data.note <> '') then
    json['note'] := Self.data.note;
  json['length'] := Self.data.length;
  json['type'] := Self.data.typ;
  json['dirS'] := Self.data.dir_S;
  json['dirL'] := Self.data.dir_L;

  json.A['vehicles'];
  for var addr: Integer  in Self.data.vehicles do
    json.A['vehicles'].Add(addr);

  if (Self.data.area <> nil) then
    json['station'] := TArea(Self.data.area).id;
  json['speed'] := Self.data.speed;
  json['wantedSpeed'] := Self.data.wantedSpeed;
  if (Self.data.maxSpeed > 0) then
    json['maxSpeed'] := Self.data.maxSpeed;
  json['direction'] := Integer(Self.data.direction);
  if (Self.data.front <> nil) then
    json['front'] := TBlk(Self.data.front).id;
  if (Self.data.areaFrom <> nil) then
    json['areaFrom'] := TArea(Self.data.areaFrom).id;
  if (Self.data.areaTo <> nil) then
    json['areaTo'] := TArea(Self.data.areaTo).id;
  json['announcement'] := Self.data.announcement;
  json.F['traveled'] := Self.traveled;
  json['emergencyStop'] := Self.emergencyStopped;

  for var blkId: Integer in Self.data.podj.Keys do
    Self.data.podj[blkId].GetPtData(json.O['podj'].O[IntToStr(blkId)]);
end;

procedure TTrain.PutPtData(reqJson: TJsonObject; respJson: TJsonObject);
begin
  if (not reqJson.Contains('name')) then
    reqJson['name'] := Self.name;
  if (not reqJson.Contains('vehicles')) then
    for var vehicleAddr in Self.vehicles do
      reqJson.A['vehicles'].Add(vehicleAddr);

  TTrain.PtRVsListToDict(reqJson);
  Self.UpdateTrainFromJson(reqJson, TTrakce.Callback(), TTrakce.Callback());
  Self.GetPtData(respJson['train']);
end;

class procedure TTrain.PtRVsListToDict(train: TJsonObject);
var rvs: TList<Integer>;
begin
  rvs := TList<Integer>.Create();
  try
    for var vehicleAddr: Integer in train.A['vehicles'] do
      rvs.Add(vehicleAddr);
    train.Remove('vehicles');
    for var vehicleAddr: Integer in rvs do
      train.O['vehicles'].O[IntToStr(vehicleAddr)];
  finally
    rvs.Free();
  end;
end;

////////////////////////////////////////////////////////////////////////////////

// Returns speed train should have based on its presence in railways and paths.
function TTrain.GetTrackSpeed(): Integer;
begin
  var speedLimits := TList<Cardinal>.Create();
  try
    // Get speeds from railways
    begin
      var tracks: TList<TBlkTrack> := Blocks.GetBlkWithTrain(Self);
      try
        for var track: TBlkTrack in tracks do
          if (track.typ = TBlkType.btRT) then
            speedLimits.Add(TBlkRT(track).Speed(Self));
      finally
        tracks.Free();
      end;
    end;

    // get speed from paths
    var paths: TList<TJC> := JCDb.FindActiveJCsWithTrain(Self);
    try
      for var path: TJC in paths do
      begin
        if (path.typ = TJCType.train) then
        begin
          var speed: Integer := path.TrainSpeedCurrent(Self);
          if (speed <> -1) then
            speedLimits.Add(Cardinal(speed));
        end;
      end;
    finally
      paths.Free();
    end;

    // Calculate minimum
    if (speedLimits.Count > 0) then
    begin
      Result := speedLimits[0];
      for var speed: Cardinal in speedLimits do
        if (Integer(speed) < Result) then
          Result := speed;
    end else begin
      Result := -1; // train not in path nor in railway
    end;
  finally
    speedLimits.Free();
  end;
end;

procedure TTrain.UpdateTrainSpeed();
begin
  if ((Self.wantedSpeed = 0) or (Self.front = nil) or (Self.sideTrack)) then
    Exit();

  var speed: Integer := Self.GetTrackSpeed();
  if (speed < 0) then
    Exit();

  if ((TBlkTrack(Self.front).slowingReady) and
      ((TBlk(Self.front).typ <> btRT) or (not TBlkRT(Self.front).stopSlowedDown))) then
  begin
    // Not yet slowed -> increase & decrease speed
    if (Self.wantedSpeed <> speed) then
    begin
      Self.Log('Nastavuji rychlost podle přítomných úseků: v='+IntToStr(speed)+' km/h', TLogLevel.llInfo);
      Self.speed := speed;
    end;
  end else begin
    // Already slowed down -> do not increase speed, just decrease
    if (Self.wantedSpeed > speed) then
    begin
      Self.Log('Snižuji rychlost podle přítomných úseků: v='+IntToStr(speed)+' km/h', TLogLevel.llInfo);
      Self.speed := speed;
    end;
  end;
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.GetBlocks(): TList<TBlk>;
begin
  Result := TList<TBlk>(Blocks.GetBlkWithTrain(Self));
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.IsOnlyInRailway(): Boolean;
begin
  var blks: TList<TBlk> := Self.GetBlocks();
  try
    for var blk: TBlk in blks do
      if (blk.typ <> TBlkType.btRT) then
        Exit(false);
  finally
    blks.Free();
  end;

  Result := true;
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.HasAnyRVNote(): Boolean;
begin
  Result := false;
  for var addr in Self.vehicles do
    if (RVDb[addr].data.note <> '') then
      Exit(true);
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.Menu(SenderPnl: TIdContext; SenderOR: TObject; SenderTrack: TBlk; SenderTrackI: Integer; rights: TAreaRights): string;
var shPlay: announcementHelper.TAnnToPlay;
    train_count: Integer;
    track: TBlkTrack;
begin
  track := TBlkTrack(SenderTrack);
  train_count := Blocks.GetBlkWithTrain(Self).Count;

  if (Self.speed > 0) then
    Result := Result + 'STOP vlak>,';

  if (IsWritable(rights)) then
  begin
    if (Self.emergencyStopped) then
      Result := Result + 'STOP vlak<,';

    if (track.CanStandTrain()) then
      Result := Result + 'EDIT vlak,';
  end;

  Result := Result + 'INFO vlak,';

  if (IsWritable(rights)) then
  begin
    if ((track.CanStandTrain()) or (train_count <= 1)) then
      Result := Result + '!ZRUŠ vlak,';
    if (train_count > 1) then
      Result := Result + '!UVOL vlak,';

    if (Self.vehicles.Count > 0) then
    begin
      Result := Result + 'RUČ vlak,';
      if (TPanelConnData(SenderPnl.Data).maus) then
        Result := Result + 'MAUS vlak,';
    end;

    if (track.trainMoving = SenderTrackI) then
      Result := Result + 'PŘESUŇ vlak<,'
    else if ((not track.IsTrainMoving()) and ((Self.wantedSpeed = 0) or (Self.emergencyStopped))) then
      Result := Result + 'PŘESUŇ vlak>,';

    if (Self.stolen) then
      Result := Result + 'VEZMI vlak,'
    else
    begin
      if (Self.IsAnyVehicleInRegulator()) then
        Result := Result + '!VEZMI vlak,';
    end;

    if ((Self._speedOverride.isOverride) and (Self._speedOverride.allowRestore) and (not Self.emergencyStopped)) then
      Result := Result + 'JEĎ vlak,';

    if (track.CanStandTrain()) then
      Result := Result + 'PODJ,';

    if ((Assigned(TArea(SenderOR).announcement)) and (TArea(SenderOR).announcement.available) and (Self.areaFrom <> nil)
      and (Self.areaTo <> nil) and (Self.typ <> '')) then
    begin
      if ((track.spnl.stationTrack) and (Self.announcement)) then
        Result := Result + 'HLÁŠENÍ odjezd,';

      try
        shPlay := announcementHelper.CanPlayArrival(Self, TArea(SenderOR));
      except
        on E: Exception do
          AppEvents.LogException(E, 'CanPlayPrijezdSH');
      end;

      if ((shPlay.stationTrack <> nil) and ((shPlay.railway = nil) or (Self.IsPOdj(shPlay.stationTrack)))) then
        Result := Result + 'HLÁŠENÍ příjezd,'
      else if (shPlay.railway <> nil) then
        Result := Result + 'HLÁŠENÍ průjezd,';
    end;
  end;
end;

function TTrain.MenuRailwayPredicted(): string;
begin
  Result := 'INFO vlak,';
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.Log(msg: string; level: TLogLevel; source: TLogSource);
begin
  Logging.log('Vlak ' + Self.name + ': ' + msg, level, source);
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.StrArrowDirection(): string;
begin
  Result := '';
  if (Self.data.dir_L) then
    Result := 'L';
  if (Self.data.dir_S) then
    Result := Result + 'S';
  if (Result = '') then
    Result := '-';
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.InfoWindowItems(): TList<TConfSeqItem>;
begin
  Result := TList<TConfSeqItem>.Create();
  try
    Result.Add(CSItem('Vlak '+Self.name));
    Result.Add(CSItem('Typ: '+Self.data.typ));
    Result.Add(CSItem('Délka: '+IntToStr(Self.data.length)+' cm'));
    Result.Add(CSItem('Počet vozů: '+IntToStr(Self.data.carsCount)));
    Result.Add(CSItem('Směr: '+Self.StrArrowDirection()));

    if (Self.data.areaFrom <> nil) then
      Result.Add(CSItem('Výchozí dopravna: '+TArea(Self.data.areaFrom).name))
    else
      Result.Add(CSItem('Výchozí dopravna: nevyplněno'));

    if (Self.data.areaTo <> nil) then
      Result.Add(CSItem('Cílová dopravna: '+TArea(Self.data.areaTo).name))
    else
      Result.Add(CSItem('Cílová dopravna: nevyplněno'));

    if (Self.data.note <> '') then
      Result.Add(CSItem('Poznámka: '+ Self.data.note));

    for var i: Integer := 0 to Self.vehicles.Count-1 do
    begin
      if (RVDb[Self.vehicles[i]] <> nil) then
      begin
        var vehicle := RVDb[Self.vehicles[i]];

        var comment: string := '';
        if (vehicle.manual) then
          comment := 'Ruční řízení jízdy i funkcí'
        else if (vehicle.state.regulators.Count > 0) then
          comment := 'Ruční ovládání funkcí, jízdu řídí hJOP'
        else
          comment := 'Jízdu i funkce řídí hJOP';

        Result.Add(CSItem('Vozidlo '+IntToStr(i+1)+': '+ vehicle.NiceName() + '  # ' + comment));

        for var regulator in vehicle.state.regulators do
        begin
          var user := TPanelConnData(regulator.conn.Data).regulator_user;
          if (vehicle.manual) then
            Result.Add(CSItem('  Ruční řízení jízdy - '+user.fullName))
          else
            Result.Add(CSItem('  Ovládání funkcí - '+user.fullName));
        end;
      end;
    end;

  except
    Result.Free();
    raise;
  end;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.CallChangeToTracks();
begin
  var tracks := Blocks.GetBlkWithTrain(Self);
  try
    for var track in tracks do
      track.Change();
  finally
    tracks.Free();
  end;
end;

function TTrain.RucBarriers(): TList<TUPOItem>;
begin
  Result := TList<TUPOItem>.Create();
  for var addr: Integer in Self.vehicles do
    if ((Assigned(RVDb[addr])) and (RVDb[addr].manual)) then
      Result.Add(TJCBarRVManual.ToUPO(addr));
end;

procedure TTrain.RucUPO(AContext: TIdContext; ref: TObject = nil; callbackOk: TNotifyEvent = nil; callbackEsc: TNotifyEvent = nil);
begin
  var UPO := Self.RucBarriers();
  try
    PanelServer.UPO(AContext, UPO, false, callbackOk, callbackEsc, ref);
  finally
    UPO.Free();
  end;
end;

function TTrain.IsAnyRVManual(): Boolean;
begin
  for var addr: Integer in Self.vehicles do
    if ((Assigned(RVDb[addr])) and (RVDb[addr].manual)) then
      Exit(true);
  Result := false;
end;

////////////////////////////////////////////////////////////////////////////////

procedure TTrain.Update(msSinceLastUpdate: Cardinal);
begin
  Self.UpdateContinuousSpeed(msSinceLastUpdate);
  Self.UpdateTraveled(msSinceLastUpdate);
end;

procedure TTrain.UpdateContinuousSpeed(msSinceLastUpdate: Cardinal);
const _EPSILON = 0.1;
begin
  // This algorithm is very simillar to the algorithm in TRV
  // Train does not incorporate direction, because it does not know true train direction
  // E.g. change of direction of train in railway does NOT mean train must decrese speed, stop and then increase speed again.

  if ((CompareValue(Self.continuousSpeed, Self.speed, _EPSILON) = 0)) then
  begin
    Self._continuousSpeed := Self.speed;
    Exit();
  end;

  var lastContinuousSpeed := Self.continuousSpeed;

  var accel: Real;
  if (Self.speed > Self.continuousSpeed) then // speed = target speed
    accel := TRV.Acceleration()
  else
    accel := -TRV.Deceleration();

  var changeOfSpeedSinceLastCall: Real := accel*(msSinceLastUpdate/1000);

  if ((accel > 0) and ((Self.continuousSpeed+changeOfSpeedSinceLastCall) >= Self.speed)) then
    Self._continuousSpeed := Self.speed // target speed reached
  else if ((accel < 0) and ((Self.continuousSpeed+changeOfSpeedSinceLastCall) <= Self.speed)) then
    Self._continuousSpeed := Self.speed // target speed reached
  else
    Self._continuousSpeed := Self._continuousSpeed + changeOfSpeedSinceLastCall;

  if (Round(Self.continuousSpeed) <> Round(lastContinuousSpeed)) then
    Self.changed := True;end;

procedure TTrain.UpdateTraveled(msSinceLastUpdate: Cardinal);
begin
  if (Self.continuousSpeed = 0) then
    Exit();

  Self._traveled := Self._traveled + (Self.continuousSpeed * Integer(msSinceLastUpdate) / (3.6 * GlobalConfig.scale * 1000));

  if (Now > Self._nextTraveledChange) then
  begin
    Self.changed := true;
    Self._nextTraveledChange := Now + EncodeTime(0, 0, _TRAVELED_REFRESH_PERIOD_MS div 1000, _TRAVELED_REFRESH_PERIOD_MS mod 1000);
  end;
end;

////////////////////////////////////////////////////////////////////////////////

function TTrain.IsAcquired(): Boolean;
begin
  for var addr in Self.vehicles do
    if (not RVDb[addr].acquired) then
      Exit(False);
  Result := True;
end;

////////////////////////////////////////////////////////////////////////////////

end.//unit
