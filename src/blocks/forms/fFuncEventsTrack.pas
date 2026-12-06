unit fFuncEventsTrack;

{
  Okno TF_FuncEventsTrack umoznuje nastavit funkcni udalosti technologickeho
  bloku usek.

  Okno vyuziva 2 okna TF_FuncEvents, jedno na funkcni udalosti v lichem smeru
  jizdy vlaku a druhe na udalosti v sudem smeru jizdy vlaku.
}

interface

uses
  Windows, Variants, Classes, Graphics, Controls, Forms, Dialogs, BlockTrack,
  fFuncEvents, StdCtrls, ExtCtrls;

type
  TF_FuncEventsTrack = class(TForm)
    B_Apply: TButton;
    B_Storno: TButton;
    P_FuncEventsL: TPanel;
    Label1: TLabel;
    P_FuncEventsS: TPanel;
    Label2: TLabel;
    procedure B_StornoClick(Sender: TObject);
    procedure B_ApplyClick(Sender: TObject);
  private
    blk: TBlkTrack;
    formL: TF_FuncEvents;
    Forms: TF_FuncEvents;

  public

    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;

    procedure Open(blk: TBlkTrack);

  end;

var
  F_FuncEventsTrack: TF_FuncEventsTrack;

implementation

uses ownGuiUtils;

{$R *.dfm}
/// /////////////////////////////////////////////////////////////////////////////

constructor TF_FuncEventsTrack.Create(AOwner: TComponent);
begin
  inherited;

  Self.blk := nil;

  formL := TF_FuncEvents.Create(nil);
  formL.Parent := Self.P_FuncEventsL;
  formL.Left := 20;
  formL.Show();

  formS := TF_FuncEvents.Create(nil);
  formS.Parent := Self.P_FuncEventsS;
  formS.Left := 20;
  formS.Show();
end;

destructor TF_FuncEventsTrack.Destroy();
begin
  formL.Free();
  formS.Free();

  inherited;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEventsTrack.Open(blk: TBlkTrack);
begin
  Self.blk := blk;

  formL.FillFromFuncEvents(blk.GetSettings().funcEventsL, blk);
  formS.FillFromFuncEvents(blk.GetSettings().funcEventsS, blk);

  Self.Caption := 'Funkční události úseku ' + blk.name;
  Self.ActiveControl := B_Apply;
  Self.ShowModal();
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEventsTrack.B_StornoClick(Sender: TObject);
begin
  Self.Close();
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEventsTrack.B_ApplyClick(Sender: TObject);
begin
  if (not formL.InputValid()) then
  begin
    StrMessageBox('Nějaká událost v lichém směru je špatně zadaná!', 'Nelze uložit data',
      MB_OK OR MB_ICONWARNING);
    Exit();
  end;

  if (not formS.InputValid()) then
  begin
    StrMessageBox('Nějaká událost v sudém směru je špatně zadaná!', 'Nelze uložit data',
      MB_OK OR MB_ICONWARNING);
    Exit();
  end;

  if (Self.blk <> nil) then
  begin
    var s: TBlkTrackSettings := Self.blk.GetSettings();
    s.funcEventsL := formL.GetFuncEventsList();
    s.funcEventsL := formS.GetFuncEventsList();
    Self.blk.SetSettings(s); // destructors of the old data should be called manually
  end;

  Self.Close();
end;

/// /////////////////////////////////////////////////////////////////////////////

end.
