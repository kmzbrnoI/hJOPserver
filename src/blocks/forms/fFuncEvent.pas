unit fFuncEvent;

{
  TF_FuncEvent je okno, ktere umoznuje definovat jednu funkcni udalost ve smyslu
  tridy TFuncEvent.
}

interface

uses
  Windows, SysUtils, Variants, Classes, Graphics, Controls, Forms, BlockTrack,
  Dialogs, StdCtrls, funcEvent, frrEv, ExtCtrls, Generics.Collections;

type
  TF_FuncEvent = class(TForm)
    Label1: TLabel;
    CB_Action: TComboBox;
    Label2: TLabel;
    P_Ev: TPanel;
    CB_Func: TComboBox;
    CHB_ActiveSoundOnly: TCheckBox;
  private
    frrEv: TF_RREv;

    procedure FillFuncs();

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;

    procedure FillFromFuncEvent(ev: TFuncEvent; parentTrack: TBlkTrack);
    procedure ShowEmpty();
    function GetFuncEvent(): TFuncEvent;
    function InputValid(): Boolean;

  end;

implementation

uses FunkceVyznam, TRailVehicle;

{$R *.dfm}
/// /////////////////////////////////////////////////////////////////////////////

constructor TF_FuncEvent.Create(AOwner: TComponent);
begin
  inherited;
  Self.frrEv := TF_RREv.Create(nil);
  Self.frrEv.Parent := Self.P_Ev;
  Self.frrEv.Show();
end;

destructor TF_FuncEvent.Destroy();
begin
  Self.frrEv.Free();
  inherited;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvent.FillFromFuncEvent(ev: TFuncEvent; parentTrack: TBlkTrack);
begin
  Self.FillFuncs();
  Self.CB_Func.Text := ev.funcName;
  Self.CB_Action.ItemIndex := Integer(ev.funcType);
  Self.CHB_ActiveSoundOnly.Checked := ev.soundOnly;
  Self.frrEv.FillFromRR(ev.event, parentTrack);
end;

procedure TF_FuncEvent.ShowEmpty();
begin
  Self.FillFuncs();
  Self.CB_Func.Text := '';
  Self.CB_Action.ItemIndex := 0;
  Self.CHB_ActiveSoundOnly.Checked := True;
  Self.frrEv.ShowEmpty();
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvent.FillFuncs();
begin
  Self.CB_Func.Clear();
  var all: TList<TPair<string, TRVFuncType>> := FuncNames.All();
  try
    for var entry in all do
      Self.CB_Func.Items.Add(entry.Key);
  finally
    all.Free();
  end;
end;

/// /////////////////////////////////////////////////////////////////////////////

function TF_FuncEvent.GetFuncEvent(): TFuncEvent;
begin
  Result := TFuncEvent.Create(Self.frrEv.GetRREv(), Self.CB_Func.Text, TFuncType(Self.CB_Action.ItemIndex), Self.CHB_ActiveSoundOnly.Checked);
end;

/// /////////////////////////////////////////////////////////////////////////////

function TF_FuncEvent.InputValid(): Boolean;
begin
  Result := Self.frrEv.InputValid() and (Self.CB_Action.ItemIndex > -1);
end;

/// /////////////////////////////////////////////////////////////////////////////

end.
