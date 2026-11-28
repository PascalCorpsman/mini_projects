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

unit ugfxareadialog;

{$mode objfpc}{$H+}

interface

uses
  Classes, Forms, ExtCtrls, StdCtrls, ugfxtypes, ugfxmodel;

type
  TGfxAreaDialog = class(TForm)
    CancelButton: TButton;
    CreateButton: TButton;
    EdgeHintLabel: TLabel;
    FirstEdgeCombo: TComboBox;
    FirstEdgeLabel: TLabel;
    MoveDownButton: TButton;
    MoveUpButton: TButton;
    OrderLabel: TLabel;
    OrderList: TListBox;
    OutlinePreview: TPaintBox;
    SecondEdgeCombo: TComboBox;
    SecondEdgeLabel: TLabel;
    procedure EdgeSelectionChange(Sender: TObject);
    procedure MoveDownClick(Sender: TObject);
    procedure MoveUpClick(Sender: TObject);
    procedure OrderListSelectionChange(Sender: TObject; User: Boolean);
    procedure OutlinePreviewPaint(Sender: TObject);
  private
    procedure MovePoint(AOffset: Integer);
    procedure UpdateOrderControls;
  public
    class function ChooseBoundary(AOwner: TComponent; ALayer: TGfxLayer;
      const APointIds: TGfxIdArray; out ABoundary: TGfxBoundary): Boolean;
    class function CanChooseTwoSegmentBoundary(ALayer: TGfxLayer;
      APointA, APointB: TGfxId): Boolean;
    class function ChooseTwoSegmentBoundary(AOwner: TComponent; ALayer: TGfxLayer;
      APointA, APointB: TGfxId; out ABoundary: TGfxBoundary): Boolean;
  end;

implementation

uses
  SysUtils, Controls, Graphics, Types, Math;

{$R *.lfm}

class function TGfxAreaDialog.ChooseBoundary(AOwner: TComponent; ALayer: TGfxLayer;
  const APointIds: TGfxIdArray; out ABoundary: TGfxBoundary): Boolean;
var
  Dialog: TGfxAreaDialog;
  Point: TGfxPoint;
  Id: TGfxId;
  OrderedIds: TGfxIdArray;
  I: Integer;
begin
  ABoundary := nil;
  Dialog := TGfxAreaDialog.Create(AOwner);
  try
    for Id in APointIds do begin
      Point := ALayer.RequirePoint(Id);
      Dialog.OrderList.Items.AddObject(Point.Name, Point);
    end;
    Dialog.OrderList.ItemIndex := 0;
    Dialog.UpdateOrderControls;
    Result := Dialog.ShowModal = mrOk;
    if not Result then Exit;
    OrderedIds := nil;
    SetLength(OrderedIds, Dialog.OrderList.Count);
    for I := 0 to High(OrderedIds) do
      OrderedIds[I] := TGfxPoint(Dialog.OrderList.Items.Objects[I]).Id;
    ABoundary := ALayer.PolygonBoundary(OrderedIds, True);
  finally
    Dialog.Free;
  end;
end;

class function TGfxAreaDialog.CanChooseTwoSegmentBoundary(ALayer: TGfxLayer;
  APointA, APointB: TGfxId): Boolean;
var
  Ids: TGfxIdArray;
  Id: TGfxId;
begin
  Ids := ALayer.OpenSegmentsBetween(APointA, APointB);
  if Length(Ids) >= 2 then
    for Id in Ids do
      if ALayer.RequireSegment(Id).Kind <> gskLine then Exit(True);
  Result := False;
end;

class function TGfxAreaDialog.ChooseTwoSegmentBoundary(AOwner: TComponent;
  ALayer: TGfxLayer; APointA, APointB: TGfxId; out ABoundary: TGfxBoundary): Boolean;
const
  KindNames: array[TGfxSegmentKind] of String = ('Line', 'Arc', 'Circle', 'Bezier');
var
  Dialog: TGfxAreaDialog;
  Id: TGfxId;
  Segment: TGfxSegment;
  Entry: String;
  I: Integer;
begin
  ABoundary := nil;
  Dialog := TGfxAreaDialog.Create(AOwner);
  try
    Dialog.OrderLabel.Visible := False;
    Dialog.OrderList.Visible := False;
    Dialog.MoveUpButton.Visible := False;
    Dialog.MoveDownButton.Visible := False;
    Dialog.OutlinePreview.Visible := False;
    Dialog.EdgeHintLabel.Visible := True;
    Dialog.FirstEdgeLabel.Visible := True;
    Dialog.SecondEdgeLabel.Visible := True;
    Dialog.FirstEdgeCombo.Visible := True;
    Dialog.SecondEdgeCombo.Visible := True;
    Dialog.ActiveControl := Dialog.FirstEdgeCombo;
    Dialog.CreateButton.Top := 164;
    Dialog.CancelButton.Top := 164;
    Dialog.ClientHeight := 206;
    for Id in ALayer.OpenSegmentsBetween(APointA, APointB) do begin
      Segment := ALayer.RequireSegment(Id);
      Entry := Segment.Name + ' (' + KindNames[Segment.Kind] + ')';
      Dialog.FirstEdgeCombo.Items.AddObject(Entry, Segment);
      Dialog.SecondEdgeCombo.Items.AddObject(Entry, Segment);
    end;
    Dialog.FirstEdgeCombo.ItemIndex := 0;
    Dialog.EdgeSelectionChange(nil);
    for I := 1 to Dialog.SecondEdgeCombo.Items.Count - 1 do begin
      Dialog.SecondEdgeCombo.ItemIndex := I;
      Dialog.EdgeSelectionChange(nil);
      if Dialog.CreateButton.Enabled then Break;
    end;
    Result := Dialog.ShowModal = mrOk;
    if not Result then Exit;
    ABoundary := ALayer.TwoSegmentBoundary(
      TGfxSegment(Dialog.FirstEdgeCombo.Items.Objects[Dialog.FirstEdgeCombo.ItemIndex]).Id,
      TGfxSegment(Dialog.SecondEdgeCombo.Items.Objects[Dialog.SecondEdgeCombo.ItemIndex]).Id);
  finally
    Dialog.Free;
  end;
end;

procedure TGfxAreaDialog.EdgeSelectionChange(Sender: TObject);
var
  First, Second: TGfxSegment;
begin
  if (CreateButton = nil) or (FirstEdgeCombo = nil) or (SecondEdgeCombo = nil) then Exit;
  CreateButton.Enabled := False;
  if (FirstEdgeCombo.ItemIndex < 0) or (SecondEdgeCombo.ItemIndex < 0) then Exit;
  First := TGfxSegment(FirstEdgeCombo.Items.Objects[FirstEdgeCombo.ItemIndex]);
  Second := TGfxSegment(SecondEdgeCombo.Items.Objects[SecondEdgeCombo.ItemIndex]);
  CreateButton.Enabled := (First <> Second) and
    ((First.Kind <> gskLine) or (Second.Kind <> gskLine));
end;

procedure TGfxAreaDialog.MovePoint(AOffset: Integer);
var
  FromIndex, ToIndex: Integer;
begin
  FromIndex := OrderList.ItemIndex;
  ToIndex := FromIndex + AOffset;
  if (FromIndex < 0) or (ToIndex < 0) or (ToIndex >= OrderList.Count) then Exit;
  OrderList.Items.Move(FromIndex, ToIndex);
  OrderList.ItemIndex := ToIndex;
  UpdateOrderControls;
end;

procedure TGfxAreaDialog.UpdateOrderControls;
begin
  MoveUpButton.Enabled := OrderList.ItemIndex > 0;
  MoveDownButton.Enabled := (OrderList.ItemIndex >= 0) and
    (OrderList.ItemIndex < OrderList.Count - 1);
  OutlinePreview.Invalidate;
end;

procedure TGfxAreaDialog.MoveUpClick(Sender: TObject);
begin
  MovePoint(-1);
end;

procedure TGfxAreaDialog.MoveDownClick(Sender: TObject);
begin
  MovePoint(1);
end;

procedure TGfxAreaDialog.OrderListSelectionChange(Sender: TObject; User: Boolean);
begin
  UpdateOrderControls;
end;

procedure TGfxAreaDialog.OutlinePreviewPaint(Sender: TObject);
const
  Padding = 18;
var
  Points: array of TPoint;
  ModelPoint: TGfxPosition;
  I, Side, X, Y: Integer;
begin
  Points := nil;
  SetLength(Points, OrderList.Count);
  Side := Max(0, Min(OutlinePreview.Width, OutlinePreview.Height) - 2 * Padding);
  for I := 0 to High(Points) do begin
    ModelPoint := TGfxPoint(OrderList.Items.Objects[I]).Position;
    Points[I] := Types.Point(
      (OutlinePreview.Width - Side) div 2 + Round((0.5 + ModelPoint.X) * Side),
      (OutlinePreview.Height - Side) div 2 + Round((0.5 - ModelPoint.Y) * Side));
  end;
  with OutlinePreview.Canvas do begin
    Brush.Color := clWindow;
    FillRect(OutlinePreview.ClientRect);
    Pen.Color := clWindowText;
    for I := 0 to High(Points) do begin
      MoveTo(Points[I].X, Points[I].Y);
      LineTo(Points[(I + 1) mod Length(Points)].X,
        Points[(I + 1) mod Length(Points)].Y);
    end;
    for I := 0 to High(Points) do begin
      X := Points[I].X;
      Y := Points[I].Y;
      if I = OrderList.ItemIndex then Brush.Color := clHighlight
      else Brush.Color := clWindowText;
      Ellipse(X - 4, Y - 4, X + 5, Y + 5);
      Brush.Color := clWindow;
      Font.Color := clWindowText;
      TextOut(X + 5, Y - TextHeight('0') div 2, IntToStr(I + 1));
    end;
  end;
end;

end.
