(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of GFX Creator                                           *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)

unit Unit2;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, ExtCtrls, StdCtrls, Spin, ugfxtypes;

type
  TGfxPaintPreview = procedure(const AColor: TGfxColor; const AStops: TGfxGradient;
    AKind: TGfxFillKind) of object;

  TForm2 = class(TForm)
    ModeLabel, StopLabel, PositionLabel, DirectionLabel: TLabel;
    ModeCombo: TComboBox;
    GradientPreview, StopHandles: TPaintBox;
    StopList: TListBox;
    PositionEdit: TSpinEdit;
    AddButton, RemoveButton, ColorButton, OKButton, CancelButton: TButton;
    CopyButton, PasteButton, ReverseButton: TButton;
    PreviewTimer: TTimer;
    procedure ModeChange(Sender: TObject);
    procedure SelectionChange(Sender: TObject; User: Boolean);
    procedure PositionChange(Sender: TObject);
    procedure AddClick(Sender: TObject);
    procedure RemoveClick(Sender: TObject);
    procedure ColorClick(Sender: TObject);
    procedure PreviewPaint(Sender: TObject);
    procedure HandlesPaint(Sender: TObject);
    procedure HandlesMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure HandlesMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    procedure HandlesMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    procedure CopyClick(Sender: TObject);
    procedure PasteClick(Sender: TObject);
    procedure ReverseClick(Sender: TObject);
    procedure PreviewTimerTick(Sender: TObject);
  private
    FSolid: TGfxColor;
    FStops: TGfxGradient;
    FCopiedStops: TGfxGradient;
    FAreaFill: Boolean;
    FUpdating: Boolean;
    FDraggingStop: Boolean;
    FDragOffset: Integer;
    FPreviewPaint: TGfxPaintPreview;
    procedure SchedulePreview;
    procedure UpdateControls(AIndex: Integer);
    procedure UpdateSelection;
    procedure MoveStop(APercent: Integer);
    function HandleX(APercent: Integer): Integer;
    function HitHandle(X: Integer): Integer;
    function WidestGap: Integer;
    function EditColors(var AColor: TGfxColor; var AStops: TGfxGradient;
      var AModeIndex: Integer; APreview: TGfxPaintPreview): Boolean;
  public
    function EditStroke(var AColor: TGfxColor; var AStops: TGfxGradient;
      AKind: TGfxSegmentKind; APreview: TGfxPaintPreview): Boolean;
    function EditFill(var AColor: TGfxColor; var AStops: TGfxGradient;
      var AKind: TGfxFillKind; APreview: TGfxPaintPreview): Boolean;
  end;

var
  Form2: TForm2;

implementation

uses
  Math, ucolordialog, ugraphics;

{$R *.lfm}

const
  HandleMargin = 8;
  HandleRadius = 6;

function StopText(const AStop: TGfxGradientStop): String;
begin
  Result := Format('%d%%    #%s%s%s%s', [AStop.Percent,
    IntToHex(AStop.Color.R, 2), IntToHex(AStop.Color.G, 2),
    IntToHex(AStop.Color.B, 2), IntToHex(AStop.Color.A, 2)]);
end;

function TForm2.EditStroke(var AColor: TGfxColor; var AStops: TGfxGradient;
  AKind: TGfxSegmentKind; APreview: TGfxPaintPreview): Boolean;
var
  ModeIndex: Integer;
begin
  FAreaFill := False;
  Caption := 'Stroke color and gradient';
  ModeLabel.Caption := 'Stroke mode';
  while ModeCombo.Items.Count > 2 do ModeCombo.Items.Delete(ModeCombo.Items.Count - 1);
  ModeCombo.Items[1] := 'Across stroke width';
  if AKind = gskCircle then DirectionLabel.Caption := '0%: outside    100%: inside'
  else DirectionLabel.Caption := 'Looking from start to end: 0% right, 100% left';
  ModeIndex := Ord(Length(AStops) > 0);
  Result := EditColors(AColor, AStops, ModeIndex, APreview);
end;

function TForm2.EditFill(var AColor: TGfxColor; var AStops: TGfxGradient;
  var AKind: TGfxFillKind; APreview: TGfxPaintPreview): Boolean;
var
  ModeIndex: Integer;
begin
  FAreaFill := True;
  Caption := 'Fill color and gradient';
  ModeLabel.Caption := 'Fill mode';
  ModeCombo.Items[1] := 'Linear gradient';
  if ModeCombo.Items.Count = 2 then begin
    ModeCombo.Items.Add('Radial gradient');
    ModeCombo.Items.Add('Edge-distance gradient');
  end;
  ModeIndex := Ord(AKind);
  Result := EditColors(AColor, AStops, ModeIndex, APreview);
  if Result then AKind := TGfxFillKind(ModeIndex);
end;

function TForm2.EditColors(var AColor: TGfxColor; var AStops: TGfxGradient;
  var AModeIndex: Integer; APreview: TGfxPaintPreview): Boolean;
begin
  FSolid := AColor;
  FStops := Copy(AStops);
  if Length(FStops) = 0 then begin
    SetLength(FStops, 2);
    FStops[0].Percent := 0;
    FStops[0].Color := FSolid;
    FStops[1].Percent := 100;
    FStops[1].Color := FSolid;
  end;
  ModeCombo.ItemIndex := AModeIndex;
  UpdateControls(0);
  FPreviewPaint := APreview;
  try
    Result := ShowModal = mrOK;
    if Result then begin
      AColor := FSolid;
      AModeIndex := ModeCombo.ItemIndex;
      if AModeIndex = 0 then AStops := nil
      else AStops := Copy(FStops);
    end;
  finally
    PreviewTimer.Enabled := False;
    FPreviewPaint := nil;
    FDraggingStop := False;
    if GetCaptureControl = StopHandles then SetCaptureControl(nil);
    FStops := nil;
  end;
end;

procedure TForm2.SchedulePreview;
begin
  if Assigned(FPreviewPaint) then PreviewTimer.Enabled := True;
end;

procedure TForm2.PreviewTimerTick(Sender: TObject);
begin
  PreviewTimer.Enabled := False;
  if not Assigned(FPreviewPaint) then Exit;
  if ModeCombo.ItemIndex = 0 then FPreviewPaint(FSolid, nil, gfkSolid)
  else FPreviewPaint(FSolid, FStops, TGfxFillKind(ModeCombo.ItemIndex));
end;

function TForm2.WidestGap: Integer;
var
  I, Gap, Best: Integer;
begin
  Result := -1;
  Best := 1;
  for I := 1 to High(FStops) do begin
    Gap := FStops[I].Percent - FStops[I - 1].Percent;
    if Gap > Best then begin
      Best := Gap;
      Result := I;
    end;
  end;
end;

procedure TForm2.UpdateControls(AIndex: Integer);
var
  Stop: TGfxGradientStop;
begin
  FUpdating := True;
  try
    StopList.Items.BeginUpdate;
    try
      StopList.Items.Clear;
      if ModeCombo.ItemIndex > 0 then begin
        for Stop in FStops do StopList.Items.Add(StopText(Stop));
        StopList.ItemIndex := AIndex;
      end;
    finally
      StopList.Items.EndUpdate;
    end;
  finally
    FUpdating := False;
  end;
  UpdateSelection;
  SchedulePreview;
end;

procedure TForm2.UpdateSelection;
var
  AIndex: Integer;
  IsGradient, IsInterior: Boolean;
begin
  FUpdating := True;
  try
    IsGradient := ModeCombo.ItemIndex > 0;
    if FAreaFill then begin
      case ModeCombo.ItemIndex of
        Ord(gfkLinear): DirectionLabel.Caption := '0%: start point    100%: end point';
        Ord(gfkRadial): DirectionLabel.Caption := '0%: center point    100%: radius point';
        Ord(gfkEdge): DirectionLabel.Caption := '0%: contour    100%: edge width';
      end;
    end;
    AIndex := StopList.ItemIndex;
    IsInterior := IsGradient and (AIndex > 0) and (AIndex < High(FStops));
    PositionEdit.MinValue := 0;
    PositionEdit.MaxValue := 100;
    if IsGradient and (AIndex >= 0) then PositionEdit.Value := FStops[AIndex].Percent
    else PositionEdit.Value := 0;
    if IsInterior then begin
      PositionEdit.MinValue := FStops[AIndex - 1].Percent + 1;
      PositionEdit.MaxValue := FStops[AIndex + 1].Percent - 1;
    end;
    StopList.Enabled := IsGradient;
    PositionEdit.Enabled := IsInterior;
    AddButton.Enabled := IsGradient and (WidestGap >= 0);
    RemoveButton.Enabled := IsInterior;
    ColorButton.Enabled := not IsGradient or (AIndex >= 0);
    CopyButton.Enabled := IsGradient;
    PasteButton.Enabled := Length(FCopiedStops) > 0;
    ReverseButton.Enabled := IsGradient;
    if IsGradient then ColorButton.Caption := 'Stop color...'
    else ColorButton.Caption := 'Solid color...';
    DirectionLabel.Visible := IsGradient;
    GradientPreview.Invalidate;
    StopHandles.Invalidate;
  finally
    FUpdating := False;
  end;
end;

procedure TForm2.ModeChange(Sender: TObject);
begin
  UpdateControls(0);
end;

procedure TForm2.SelectionChange(Sender: TObject; User: Boolean);
begin
  if not FUpdating then UpdateSelection;
end;

procedure TForm2.PositionChange(Sender: TObject);
begin
  if not FUpdating then MoveStop(PositionEdit.Value);
end;

procedure TForm2.MoveStop(APercent: Integer);
var
  I, Value: Integer;
begin
  I := StopList.ItemIndex;
  if (I <= 0) or (I >= High(FStops)) then Exit;
  Value := EnsureRange(APercent, FStops[I - 1].Percent + 1, FStops[I + 1].Percent - 1);
  if Value = FStops[I].Percent then Exit;
  FStops[I].Percent := Value;
  FUpdating := True;
  try
    StopList.Items[I] := StopText(FStops[I]);
    StopList.ItemIndex := I;
    if FDraggingStop then PositionEdit.Value := Value;
    AddButton.Enabled := WidestGap >= 0;
    GradientPreview.Invalidate;
    StopHandles.Invalidate;
  finally
    FUpdating := False;
  end;
  SchedulePreview;
end;

function TForm2.HandleX(APercent: Integer): Integer;
begin
  Result := HandleMargin + Round(APercent *
    Max(1, StopHandles.ClientWidth - 2 * HandleMargin - 1) / 100);
end;

function TForm2.HitHandle(X: Integer): Integer;
var
  I, Distance, Best: Integer;
begin
  Result := -1;
  Best := HandleRadius + 1;
  for I := 0 to High(FStops) do begin
    Distance := Abs(X - HandleX(FStops[I].Percent));
    if Distance < Best then begin
      Result := I;
      Best := Distance;
    end;
  end;
end;

procedure TForm2.HandlesPaint(Sender: TObject);
var
  I, Selected: Integer;

  procedure DrawHandle(AIndex: Integer);
  var
    X: Integer;
    C: TGfxColor;
  begin
    X := HandleX(FStops[AIndex].Percent);
    C := FStops[AIndex].Color;
    with StopHandles.Canvas do begin
      Pen.Color := clWindowText;
      if AIndex = Selected then Pen.Color := clHighlight;
      Brush.Color := clWindow;
      Polygon([Point(X, 1), Point(X + HandleRadius, 8),
        Point(X + HandleRadius, 21), Point(X - HandleRadius, 21),
        Point(X - HandleRadius, 8)]);
      Brush.Color := RGBToColor(RGB(C.R, C.G, C.B));
      FillRect(X - 3, 10, X + 4, 18);
      if AIndex = Selected then FrameRect(X - 3, 10, X + 4, 18);
    end;
  end;

begin
  StopHandles.Canvas.Brush.Color := Color;
  StopHandles.Canvas.FillRect(StopHandles.ClientRect);
  if ModeCombo.ItemIndex <= 0 then Exit;
  Selected := StopList.ItemIndex;
  for I := 0 to High(FStops) do
    if I <> Selected then DrawHandle(I);
  if Selected >= 0 then DrawHandle(Selected);
end;

procedure TForm2.HandlesMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
var
  I: Integer;
begin
  if (Button <> mbLeft) or (ModeCombo.ItemIndex <= 0) then Exit;
  I := HitHandle(X);
  if I < 0 then Exit;
  StopList.ItemIndex := I;
  UpdateSelection;
  if ssDouble in Shift then begin
    ColorClick(Sender);
    Exit;
  end;
  if (I = 0) or (I = High(FStops)) then Exit;
  FDragOffset := X - HandleX(FStops[I].Percent);
  FDraggingStop := True;
  SetCaptureControl(StopHandles);
end;

procedure TForm2.HandlesMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
begin
  if not FDraggingStop then Exit;
  if not (ssLeft in Shift) then begin
    HandlesMouseUp(Sender, mbLeft, Shift, X, Y);
    Exit;
  end;
  MoveStop(Round(100 * (X - FDragOffset - HandleMargin) /
    (HandleX(100) - HandleMargin)));
end;

procedure TForm2.HandlesMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if (Button <> mbLeft) or not FDraggingStop then Exit;
  FDraggingStop := False;
  if GetCaptureControl = StopHandles then SetCaptureControl(nil);
end;

procedure TForm2.CopyClick(Sender: TObject);
begin
  FCopiedStops := Copy(FStops);
  PasteButton.Enabled := True;
end;

procedure TForm2.PasteClick(Sender: TObject);
begin
  if Length(FCopiedStops) = 0 then Exit;
  FStops := Copy(FCopiedStops);
  if ModeCombo.ItemIndex = 0 then ModeCombo.ItemIndex := 1;
  UpdateControls(0);
end;

procedure TForm2.ReverseClick(Sender: TObject);
var
  ReversedStops: TGfxGradient;
  I, J: Integer;
begin
  ReversedStops := nil;
  SetLength(ReversedStops, Length(FStops));
  for I := 0 to High(FStops) do begin
    J := High(FStops) - I;
    ReversedStops[I].Percent := 100 - FStops[J].Percent;
    ReversedStops[I].Color := FStops[J].Color;
  end;
  I := Max(0, High(FStops) - StopList.ItemIndex);
  FStops := ReversedStops;
  UpdateControls(Min(I, High(FStops)));
end;

procedure TForm2.AddClick(Sender: TObject);
var
  I, J: Integer;
  Stop: TGfxGradientStop;
begin
  I := WidestGap;
  if I < 0 then Exit;
  Stop.Percent := (FStops[I - 1].Percent + FStops[I].Percent) div 2;
  Stop.Color := GfxGradientColor(FStops, Stop.Percent);
  SetLength(FStops, Length(FStops) + 1);
  for J := High(FStops) downto I + 1 do FStops[J] := FStops[J - 1];
  FStops[I] := Stop;
  UpdateControls(I);
end;

procedure TForm2.RemoveClick(Sender: TObject);
var
  I, J: Integer;
begin
  I := StopList.ItemIndex;
  if (I <= 0) or (I >= High(FStops)) then Exit;
  for J := I to High(FStops) - 1 do FStops[J] := FStops[J + 1];
  SetLength(FStops, Length(FStops) - 1);
  UpdateControls(I);
end;

procedure TForm2.ColorClick(Sender: TObject);
var
  Dialog: ucolordialog.TColorDialog;
  PickedColor: TGfxColor;
  RGBA: TRGBA;
  I: Integer;
begin
  I := StopList.ItemIndex;
  PickedColor := FSolid;
  if I >= 0 then PickedColor := FStops[I].Color;
  Dialog := ucolordialog.TColorDialog.Create(Self);
  try
    Dialog.Caption := ColorButton.Caption;
    Dialog.AlphaEnabled := True;
    Dialog.Color := RGBToColor(RGB(PickedColor.R, PickedColor.G, PickedColor.B));
    Dialog.Alpha := PickedColor.A;
    if not Dialog.Execute then Exit;
    RGBA := ColorToRGBA(Dialog.Color, Dialog.Alpha);
    PickedColor := GfxColor(RGBA.R, RGBA.G, RGBA.B, RGBA.A);
  finally
    Dialog.Free;
  end;
  if I >= 0 then FStops[I].Color := PickedColor else FSolid := PickedColor;
  UpdateControls(Max(0, I));
end;

procedure TForm2.PreviewPaint(Sender: TObject);
const
  TileSize = 8;
var
  X, Y, Shade, W, H: Integer;
  C: TGfxColor;

  function Blend(Channel: Byte): Byte;
  begin
    Result := (Channel * C.A + Shade * (255 - C.A) + 127) div 255;
  end;

begin
  W := GradientPreview.ClientWidth;
  H := GradientPreview.ClientHeight;
  for X := 0 to W - 1 do begin
    C := FSolid;
    if (ModeCombo.ItemIndex > 0) and (Length(FStops) > 0) then
      C := GfxGradientColor(FStops, 100 * X / Max(1, W - 1));
    Y := 0;
    while Y < H do begin
      if Odd(X div TileSize + Y div TileSize) then Shade := 192 else Shade := 232;
      GradientPreview.Canvas.Brush.Color := RGBToColor(RGB(Blend(C.R), Blend(C.G), Blend(C.B)));
      GradientPreview.Canvas.FillRect(X, Y, X + 1, Min(Y + TileSize, H));
      Inc(Y, TileSize);
    end;
  end;
end;

end.

