unit fFuncEvents;

{
  TF_FuncEvents je okno, ktere umoznuje definovat libovolne mnozstvi funkcnich
  udalosti ve smyslu tridy TFuncEvevent v libovolnem poradi.
}

interface

uses
  Windows, SysUtils, Variants, Classes, Graphics, Controls, Forms, Types,
  Dialogs, ComCtrls, CloseTabSheet, Themes, funcEvent, Generics.Collections,
  fFuncEvent, Buttons, StdCtrls, UITypes, BlockTrack;

type
  TF_FuncEvents = class(TForm)
    PC_Events: TPageControl;
    BB_Add: TBitBtn;
    procedure PC_EventsDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure PC_EventsDragOver(Sender, Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
    procedure PC_EventsDrawTab(Control: TCustomTabControl; TabIndex: Integer; const Rect: TRect; Active: Boolean);
    procedure PC_EventsMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure PC_EventsMouseLeave(Sender: TObject);
    procedure PC_EventsMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure PC_EventsMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure BB_AddClick(Sender: TObject);
  private
    FCloseButtonMouseDownTab: TCloseTabSheet;
    FCloseButtonShowPushed: Boolean;
    Forms: TList<TF_FuncEvent>;

    procedure CloseAllTabs();
    procedure OnTabClose(Sender: TObject);

  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy(); override;

    procedure FillFromFuncEvents(evs: TList<TFuncEvent>; parentTrack: TBlkTrack);
    function GetFuncEventsList(): TObjectList<TFuncEvent>;
    function InputValid(): Boolean;

  end;

implementation

{$R *.dfm}
/// /////////////////////////////////////////////////////////////////////////////

constructor TF_FuncEvents.Create(AOwner: TComponent);
begin
  inherited;

  Self.Forms := TList<TF_FuncEvent>.Create();
end;

destructor TF_FuncEvents.Destroy();
begin
  Self.CloseAllTabs();
  Self.Forms.Free();

  inherited;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvents.FillFromFuncEvents(evs: TList<TFuncEvent>; parentTrack: TBlkTrack);
begin
  Self.CloseAllTabs();

  for var i: Integer := 0 to evs.Count - 1 do
  begin
    var ts: TCloseTabSheet := TCloseTabSheet.Create(Self.PC_Events);
    ts.PageControl := Self.PC_Events;
    ts.Caption := IntToStr(i + 1);
    ts.OnClose := OnTabClose;

    var form: TF_FuncEvent := TF_FuncEvent.Create(nil);
    form.Parent := ts;
    form.FillFromFuncEvent(evs[i], parentTrack);
    form.Show();

    Self.Forms.Add(form);
  end;
end;

/// /////////////////////////////////////////////////////////////////////////////

function TF_FuncEvents.GetFuncEventsList(): TObjectList<TFuncEvent>;
begin
  Result := TObjectList<TFuncEvent>.Create();
  for var form: TF_FuncEvent in Self.Forms do
    Result.Add(form.GetFuncEvent());
end;

/// /////////////////////////////////////////////////////////////////////////////

function TF_FuncEvents.InputValid(): Boolean;
begin
  for var form: TF_FuncEvent in Self.Forms do
    if (not form.InputValid()) then
      Exit(false);
  Result := True;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvents.PC_EventsDragDrop(Sender, Source: TObject; X, Y: Integer);
const
  TCM_GETITEMRECT = $130A;
begin
  if (Sender is TPageControl) then
  begin
    for var j: Integer := 0 to TPageControl(Sender).PageCount - 1 do
    begin
      var tabRect: TRect;
      TPageControl(Sender).Perform(TCM_GETITEMRECT, j, LParam(@tabRect));
      if (PtInRect(tabRect, Point(X, Y))) then
      begin
        if TPageControl(Sender).ActivePage.PageIndex <> j then
        begin
          // vlozime okno na novou spravnou pozici
          var tmp: TF_FuncEvent := Self.Forms[TPageControl(Sender).ActivePageIndex];
          Self.Forms.Delete(TPageControl(Sender).ActivePageIndex);
          Self.Forms.Insert(j, tmp);

          TPageControl(Sender).ActivePage.PageIndex := j;
        end;
        Exit();
      end;
    end;
  end;
end;

procedure TF_FuncEvents.PC_EventsDragOver(Sender, Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
begin
  if (Sender is TPageControl) then
    Accept := true;
end;

procedure TF_FuncEvents.PC_EventsDrawTab(Control: TCustomTabControl; TabIndex: Integer; const Rect: TRect;
  Active: Boolean);
var
  CloseBtnSize: Integer;
  PageControl: TPageControl;
  TabSheet: TCloseTabSheet;
  TabCaption: TPoint;
  CloseBtnRect: TRect;
  CloseBtnDrawState: Cardinal;
  CloseBtnDrawDetails: TThemedElementDetails;
begin
  PageControl := Control as TPageControl;
  TabCaption.Y := Rect.Top + 3;

  // coloured caption
  if (PageControl.Pages[TabIndex].ShowHint) then
    Control.Canvas.Brush.Color := clYellow
  else
    Control.Canvas.Brush.Color := clBtnFace;
  PageControl.Pages[TabIndex].Brush.Color := Control.Canvas.Brush.Color;

  if Active then
  begin
    CloseBtnRect.Top := Rect.Top + 4;
    CloseBtnRect.Right := Rect.Right - 5;
    TabCaption.X := Rect.Left + 6;
  end else begin
    CloseBtnRect.Top := Rect.Top + 3;
    CloseBtnRect.Right := Rect.Right - 5;
    TabCaption.X := Rect.Left + 3;
  end;

  if (PageControl.Pages[TabIndex] is TCloseTabSheet) then
  begin
    TabSheet := PageControl.Pages[TabIndex] as TCloseTabSheet;
    CloseBtnSize := 14;

    CloseBtnRect.Bottom := CloseBtnRect.Top + CloseBtnSize;
    CloseBtnRect.Left := CloseBtnRect.Right - CloseBtnSize;
    TabSheet.FCloseButtonRect := CloseBtnRect;

    PageControl.Canvas.FillRect(Rect);
    PageControl.Canvas.TextOut(TabCaption.X, TabCaption.Y, PageControl.Pages[TabIndex].Caption);

    if not StyleServices.Enabled then
    begin
      if (FCloseButtonMouseDownTab = TabSheet) and FCloseButtonShowPushed then
        CloseBtnDrawState := DFCS_CAPTIONCLOSE + DFCS_PUSHED
      else
        CloseBtnDrawState := DFCS_CAPTIONCLOSE;

      Windows.DrawFrameControl(PageControl.Canvas.Handle, TabSheet.FCloseButtonRect, DFC_CAPTION, CloseBtnDrawState);
    end else begin
      Dec(TabSheet.FCloseButtonRect.Left);

      if (FCloseButtonMouseDownTab = TabSheet) and FCloseButtonShowPushed then
        CloseBtnDrawDetails := StyleServices.GetElementDetails(twCloseButtonPushed)
      else
        CloseBtnDrawDetails := StyleServices.GetElementDetails(twCloseButtonNormal);

      StyleServices.DrawElement(PageControl.Canvas.Handle, CloseBtnDrawDetails, TabSheet.FCloseButtonRect);
    end;
  end else begin
    PageControl.Canvas.FillRect(Rect);
    PageControl.Canvas.TextOut(TabCaption.X, TabCaption.Y, PageControl.Pages[TabIndex].Caption);
  end;
end;

procedure TF_FuncEvents.PC_EventsMouseDown(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  i: Integer;
  PageControl: TPageControl;
  TabSheet: TCloseTabSheet;
begin
  PageControl := Sender as TPageControl;

  if Button = mbLeft then
  begin
    for i := 0 to PageControl.PageCount - 1 do
    begin
      if not(PageControl.Pages[i] is TCloseTabSheet) then
        Continue;
      TabSheet := PageControl.Pages[i] as TCloseTabSheet;
      if PtInRect(TabSheet.FCloseButtonRect, Point(X, Y)) then
      begin
        FCloseButtonMouseDownTab := TabSheet;
        FCloseButtonShowPushed := true;
        PageControl.Repaint;
      end;
    end;
  end;

  PageControl.BeginDrag(false);
end;

procedure TF_FuncEvents.PC_EventsMouseLeave(Sender: TObject);
var
  PageControl: TPageControl;
begin
  PageControl := Sender as TPageControl;
  FCloseButtonShowPushed := false;
  PageControl.Repaint;
end;

procedure TF_FuncEvents.PC_EventsMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
var
  PageControl: TPageControl;
  Inside: Boolean;
begin
  PageControl := Sender as TPageControl;

  if (ssLeft in Shift) and Assigned(FCloseButtonMouseDownTab) then
  begin
    Inside := PtInRect(FCloseButtonMouseDownTab.FCloseButtonRect, Point(X, Y));

    if FCloseButtonShowPushed <> Inside then
    begin
      FCloseButtonShowPushed := Inside;
      PageControl.Repaint;
    end;
  end;
end;

procedure TF_FuncEvents.PC_EventsMouseUp(Sender: TObject; Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  PageControl: TPageControl;
begin
  PageControl := Sender as TPageControl;

  if (Button = mbLeft) and Assigned(FCloseButtonMouseDownTab) then
  begin
    if PtInRect(FCloseButtonMouseDownTab.FCloseButtonRect, Point(X, Y)) then
    begin
      FCloseButtonMouseDownTab.DoClose;
      FCloseButtonMouseDownTab := nil;
      PageControl.Repaint;
    end;
  end;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvents.OnTabClose(Sender: TObject);
var i: Integer;
begin
  for i := 0 to Self.PC_Events.PageCount - 1 do
    if (Self.PC_Events.Pages[i] = Sender) then
    begin
      Self.Forms[i].Free();
      Self.Forms.Delete(i);
      Sender.Free();
      Self.PC_Events.Repaint();
      Exit();
    end;
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvents.CloseAllTabs();
begin
  for var form: TF_FuncEvent in Self.Forms do
    form.Free();
  Self.Forms.Clear();

  for var i: Integer := Self.PC_Events.PageCount - 1 downto 0 do
    Self.PC_Events.Pages[i].Free();
end;

/// /////////////////////////////////////////////////////////////////////////////

procedure TF_FuncEvents.BB_AddClick(Sender: TObject);
begin
  var ts: TCloseTabSheet := TCloseTabSheet.Create(Self.PC_Events);
  ts.PageControl := Self.PC_Events;
  ts.Caption := IntToStr(Self.PC_Events.PageCount);
  ts.OnClose := OnTabClose;

  var form: TF_FuncEvent := TF_FuncEvent.Create(nil);
  form.Parent := ts;
  form.ShowEmpty();
  form.Show();

  Self.Forms.Add(form);
  Self.PC_Events.ActivePage := ts;
end;

/// /////////////////////////////////////////////////////////////////////////////

end.
