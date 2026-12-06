unit funcEvent;

{
  Trida TFuncEvent reprezentuje jednu funkcni udalost.

  Definicni string:
  "udalost;typ_funkce;zvuk;"
}

interface

uses rrEvent, Classes, SysUtils, ExtCtrls;

type
  TFuncType = (
    hftNothihg = 0, // udalost nema zadny efekt, je jen prerekvizitou pro dalsi udalost
    hftToggle = 1, // udalost vypne a zapne urcity zvuk
    hftOn = 2, // udalost zapne zvuk a necha jej zaply
    hftOff = 3 // udelat vypne zvuk a necha jej vyply
  );

  TFuncEvent = class
  private
    m_event: TRREv;
    m_funcName: string;
    m_funcType: TFuncType;

    procedure LoadFromDefString(data: string);
    function IsEnabled(): Boolean;

    procedure FireEvent(train: TObject);

  public

    constructor Create(data: string); overload;
    constructor Create(event: TRREv; funaName: string; funcType: TFuncType); overload;
    destructor Destroy(); override;

    function GetDefString(): string;

    procedure Register(traini: Cardinal);
    procedure Unregister();
    function CheckTriggerred(Sender: TObject): Boolean; // returns true when event triggerred

    property enabled: Boolean read IsEnabled;
    property funcName: string read m_funcName;
    property funcType: TFuncType read m_funcType;
    property event: TRREv read m_event;

  end;

implementation

uses ownStrUtils, TrakceC, train, BlockTrack, TrainDb, fMain,
  TRVDatabase;

/// /////////////////////////////////////////////////////////////////////////////

constructor TFuncEvent.Create(data: string);
begin
  inherited Create();

  try
    Self.LoadFromDefString(data);
  except
    if (Assigned(m_event)) then
      m_event.Free();
    raise;
  end;
end;

constructor TFuncEvent.Create(event: TRREv; funaName: string; funcType: TFuncType);
begin
  inherited Create();

  Self.m_event := event;
  Self.m_funcName := funaName;
  Self.m_funcType := funcType;
end;

destructor TFuncEvent.Destroy();
begin
  Self.m_event.Free();
  inherited;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TFuncEvent.LoadFromDefString(data: string);
var str: TStrings;
begin
  str := TStringList.Create();

  try
    ExtractStringsEx([';', ','], [], data, str);

    m_event := TRREv.Create(false, str[0]);
    m_funcName := if (str.Count > 2) then str[2] else '';

    try
      m_funcType := TFuncType(StrToInt(str[1]));
    except
      m_funcType := hftToggle;
    end;

  finally
    str.Free();
  end;
end;

function TFuncEvent.GetDefString(): string;
begin
  Result := '{' + Self.m_event.GetDefStr() + '},' + IntToStr(Integer(Self.m_funcType)) + ',' + Self.m_funcName;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TFuncEvent.Register(traini: Cardinal);
begin
  m_event.Register(traini);
end;

procedure TFuncEvent.Unregister();
begin
  m_event.Unregister();
end;

/// /////////////////////////////////////////////////////////////////////////////

function TFuncEvent.CheckTriggerred(Sender: TObject): Boolean;
begin
  if (Self.m_event.IsTriggerred(Sender, false)) then
  begin
    Self.m_event.Unregister();
    if (TBlkTrack(Sender).IsTrain()) then
      Self.FireEvent(TBlkTrack(Sender).trainL);
    Result := true;
  end
  else
    Result := false
end;

/// /////////////////////////////////////////////////////////////////////////////

function TFuncEvent.IsEnabled(): Boolean;
begin
  Result := Self.m_event.enabled;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TFuncEvent.FireEvent(train: TObject);
begin
  case (Self.m_funcType) of
    hftToggle:
      TTrain(train).ToggleFunc(Self.m_funcName);
    hftOn:
      TTrain(train).SetFuncState(Self.m_funcName, true);
    hftOff:
      TTrain(train).SetFuncState(Self.m_funcName, false);
  end;
end;

/// /////////////////////////////////////////////////////////////////////////////

end.
