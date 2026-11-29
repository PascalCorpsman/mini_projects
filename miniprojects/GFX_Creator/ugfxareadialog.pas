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

Unit ugfxareadialog;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, Types, Forms, Controls, ExtCtrls, StdCtrls, ugfxtypes, ugfxmodel;

Type
  TOutlinePoints = Array Of TPoint;

  TGfxAreaDialog = Class(TForm)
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
    RemovePointButton: TButton;
    SecondEdgeCombo: TComboBox;
    SecondEdgeLabel: TLabel;
    Procedure EdgeSelectionChange(Sender: TObject);
    Procedure MoveDownClick(Sender: TObject);
    Procedure MoveUpClick(Sender: TObject);
    Procedure OrderListSelectionChange(Sender: TObject; User: Boolean);
    Procedure OutlinePreviewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure OutlinePreviewPaint(Sender: TObject);
    Procedure RemovePointClick(Sender: TObject);
  private
    Function OutlinePoints: TOutlinePoints;
    Procedure MovePoint(AOffset: Integer);
    Procedure UpdateOrderControls;
  public
    Class Function ChooseBoundary(AOwner: TComponent; ALayer: TGfxLayer;
      Const APointIds: TGfxIdArray; Out ABoundary: TGfxBoundary): Boolean;
    Class Function CanChooseTwoSegmentBoundary(ALayer: TGfxLayer;
      APointA, APointB: TGfxId): Boolean;
    Class Function ChooseTwoSegmentBoundary(AOwner: TComponent; ALayer: TGfxLayer;
      APointA, APointB: TGfxId; Out ABoundary: TGfxBoundary): Boolean;
  End;

Implementation

Uses
  SysUtils, Graphics, Math;

{$R *.lfm}

Class Function TGfxAreaDialog.ChooseBoundary(AOwner: TComponent; ALayer: TGfxLayer;
  Const APointIds: TGfxIdArray; Out ABoundary: TGfxBoundary): Boolean;
Var
  Dialog: TGfxAreaDialog;
  Point: TGfxPoint;
  Id: TGfxId;
  OrderedIds: TGfxIdArray;
  I: Integer;
Begin
  ABoundary := Nil;
  Dialog := TGfxAreaDialog.Create(AOwner);
  Try
    For Id In APointIds Do Begin
      Point := ALayer.RequirePoint(Id);
      Dialog.OrderList.Items.AddObject(Point.Name, Point);
    End;
    Dialog.OrderList.ItemIndex := 0;
    Dialog.UpdateOrderControls;
    Result := Dialog.ShowModal = mrOk;
    If Not Result Then Exit;
    OrderedIds := Nil;
    SetLength(OrderedIds, Dialog.OrderList.Count);
    For I := 0 To High(OrderedIds) Do
      OrderedIds[I] := TGfxPoint(Dialog.OrderList.Items.Objects[I]).Id;
    ABoundary := ALayer.PolygonBoundary(OrderedIds, True);
  Finally
    Dialog.Free;
  End;
End;

Class Function TGfxAreaDialog.CanChooseTwoSegmentBoundary(ALayer: TGfxLayer;
  APointA, APointB: TGfxId): Boolean;
Var
  Ids: TGfxIdArray;
  Id: TGfxId;
Begin
  Ids := ALayer.OpenSegmentsBetween(APointA, APointB);
  If Length(Ids) >= 2 Then
    For Id In Ids Do
      If ALayer.RequireSegment(Id).Kind <> gskLine Then Exit(True);
  Result := False;
End;

Class Function TGfxAreaDialog.ChooseTwoSegmentBoundary(AOwner: TComponent;
  ALayer: TGfxLayer; APointA, APointB: TGfxId; Out ABoundary: TGfxBoundary): Boolean;
Const
  KindNames: Array[TGfxSegmentKind] Of String = ('Line', 'Arc', 'Circle', 'Bezier');
Var
  Dialog: TGfxAreaDialog;
  Id: TGfxId;
  Segment: TGfxSegment;
  Entry: String;
  I: Integer;
Begin
  ABoundary := Nil;
  Dialog := TGfxAreaDialog.Create(AOwner);
  Try
    Dialog.OrderLabel.Visible := False;
    Dialog.OrderList.Visible := False;
    Dialog.MoveUpButton.Visible := False;
    Dialog.MoveDownButton.Visible := False;
    Dialog.RemovePointButton.Visible := False;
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
    For Id In ALayer.OpenSegmentsBetween(APointA, APointB) Do Begin
      Segment := ALayer.RequireSegment(Id);
      Entry := Segment.Name + ' (' + KindNames[Segment.Kind] + ')';
      Dialog.FirstEdgeCombo.Items.AddObject(Entry, Segment);
      Dialog.SecondEdgeCombo.Items.AddObject(Entry, Segment);
    End;
    Dialog.FirstEdgeCombo.ItemIndex := 0;
    Dialog.EdgeSelectionChange(Nil);
    For I := 1 To Dialog.SecondEdgeCombo.Items.Count - 1 Do Begin
      Dialog.SecondEdgeCombo.ItemIndex := I;
      Dialog.EdgeSelectionChange(Nil);
      If Dialog.CreateButton.Enabled Then Break;
    End;
    Result := Dialog.ShowModal = mrOk;
    If Not Result Then Exit;
    ABoundary := ALayer.TwoSegmentBoundary(
      TGfxSegment(Dialog.FirstEdgeCombo.Items.Objects[Dialog.FirstEdgeCombo.ItemIndex]).Id,
      TGfxSegment(Dialog.SecondEdgeCombo.Items.Objects[Dialog.SecondEdgeCombo.ItemIndex]).Id);
  Finally
    Dialog.Free;
  End;
End;

Procedure TGfxAreaDialog.EdgeSelectionChange(Sender: TObject);
Var
  First, Second: TGfxSegment;
Begin
  If (CreateButton = Nil) Or (FirstEdgeCombo = Nil) Or (SecondEdgeCombo = Nil) Then Exit;
  CreateButton.Enabled := False;
  If (FirstEdgeCombo.ItemIndex < 0) Or (SecondEdgeCombo.ItemIndex < 0) Then Exit;
  First := TGfxSegment(FirstEdgeCombo.Items.Objects[FirstEdgeCombo.ItemIndex]);
  Second := TGfxSegment(SecondEdgeCombo.Items.Objects[SecondEdgeCombo.ItemIndex]);
  CreateButton.Enabled := (First <> Second) And
    ((First.Kind <> gskLine) Or (Second.Kind <> gskLine));
End;

Procedure TGfxAreaDialog.MovePoint(AOffset: Integer);
Var
  FromIndex, ToIndex: Integer;
Begin
  FromIndex := OrderList.ItemIndex;
  ToIndex := FromIndex + AOffset;
  If (FromIndex < 0) Or (ToIndex < 0) Or (ToIndex >= OrderList.Count) Then Exit;
  OrderList.Items.Move(FromIndex, ToIndex);
  OrderList.ItemIndex := ToIndex;
  UpdateOrderControls;
End;

Procedure TGfxAreaDialog.UpdateOrderControls;
Begin
  MoveUpButton.Enabled := OrderList.ItemIndex > 0;
  MoveDownButton.Enabled := (OrderList.ItemIndex >= 0) And
    (OrderList.ItemIndex < OrderList.Count - 1);
  RemovePointButton.Enabled := (OrderList.ItemIndex >= 0) And (OrderList.Count > 3);
  If OrderList.Visible Then CreateButton.Enabled := OrderList.Count >= 3;
  OutlinePreview.Invalidate;
End;

Procedure TGfxAreaDialog.MoveUpClick(Sender: TObject);
Begin
  MovePoint(-1);
End;

Procedure TGfxAreaDialog.MoveDownClick(Sender: TObject);
Begin
  MovePoint(1);
End;

Procedure TGfxAreaDialog.OrderListSelectionChange(Sender: TObject; User: Boolean);
Begin
  UpdateOrderControls;
End;

Procedure TGfxAreaDialog.RemovePointClick(Sender: TObject);
Var
  Index: Integer;
Begin
  Index := OrderList.ItemIndex;
  If (Index < 0) Or (OrderList.Count <= 3) Then Exit;
  OrderList.Items.Delete(Index);
  OrderList.ItemIndex := Min(Index, OrderList.Count - 1);
  UpdateOrderControls;
End;

Function TGfxAreaDialog.OutlinePoints: TOutlinePoints;
Const
  Padding = 18;
Var
  P, MinPos, MaxPos: TGfxPosition;
  SpanX, SpanY, FitSpan, FitPixels: Double;
  I, FitWidth, FitHeight: Integer;
Begin
  Result := Nil;
  If OrderList.Count = 0 Then Exit;
  SetLength(Result, OrderList.Count);
  MinPos := TGfxPoint(OrderList.Items.Objects[0]).Position;
  MaxPos := MinPos;
  For I := 1 To High(Result) Do Begin
    P := TGfxPoint(OrderList.Items.Objects[I]).Position;
    MinPos := GfxPosition(Min(MinPos.X, P.X), Min(MinPos.Y, P.Y));
    MaxPos := GfxPosition(Max(MaxPos.X, P.X), Max(MaxPos.Y, P.Y));
  End;
  FitWidth := Max(0, OutlinePreview.Width - 2 * Padding);
  FitHeight := Max(0, OutlinePreview.Height - 2 * Padding);
  SpanX := MaxPos.X - MinPos.X;
  SpanY := MaxPos.Y - MinPos.Y;
  If SpanX * FitHeight >= SpanY * FitWidth Then Begin
    FitSpan := SpanX;
    FitPixels := FitWidth;
  End
  Else Begin
    FitSpan := SpanY;
    FitPixels := FitHeight;
  End;
  For I := 0 To High(Result) Do Begin
    P := TGfxPoint(OrderList.Items.Objects[I]).Position;
    If (FitSpan > 0) And (FitWidth > 0) And (FitHeight > 0) Then
      Result[I] := Types.Point(
        Round(OutlinePreview.Width / 2 + ((P.X - MinPos.X) / FitSpan - SpanX / FitSpan / 2) * FitPixels),
        Round(OutlinePreview.Height / 2 - ((P.Y - MinPos.Y) / FitSpan - SpanY / FitSpan / 2) * FitPixels))
    Else
      Result[I] := Types.Point(OutlinePreview.Width Div 2, OutlinePreview.Height Div 2);
  End;
End;

Procedure TGfxAreaDialog.OutlinePreviewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Const
  HitRadius = 7;
Var
  Points: TOutlinePoints;
  I, Distance, BestDistance, Selected: Integer;
Begin
  If Button <> mbLeft Then Exit;
  Points := OutlinePoints;
  BestDistance := Sqr(HitRadius) + 1;
  Selected := -1;
  For I := 0 To High(Points) Do Begin
    Distance := Sqr(X - Points[I].X) + Sqr(Y - Points[I].Y);
    If Distance < BestDistance Then Begin
      BestDistance := Distance;
      Selected := I;
    End;
  End;
  If Selected < 0 Then Exit;
  OrderList.ItemIndex := Selected;
  UpdateOrderControls;
End;

Procedure TGfxAreaDialog.OutlinePreviewPaint(Sender: TObject);
Var
  Points: TOutlinePoints;
  I, X, Y: Integer;
Begin
  Points := OutlinePoints;
  With OutlinePreview.Canvas Do Begin
    Brush.Color := clWindow;
    FillRect(OutlinePreview.ClientRect);
    Pen.Color := clWindowText;
    For I := 0 To High(Points) Do Begin
      MoveTo(Points[I].X, Points[I].Y);
      LineTo(Points[(I + 1) Mod Length(Points)].X,
        Points[(I + 1) Mod Length(Points)].Y);
    End;
    For I := 0 To High(Points) Do Begin
      X := Points[I].X;
      Y := Points[I].Y;
      If I = OrderList.ItemIndex Then
        Brush.Color := clHighlight
      Else
        Brush.Color := clWindowText;
      Ellipse(X - 4, Y - 4, X + 5, Y + 5);
      Brush.Color := clWindow;
      Font.Color := clWindowText;
      TextOut(X + 5, Y - TextHeight('0') Div 2, IntToStr(I + 1));
    End;
  End;
End;

End.

