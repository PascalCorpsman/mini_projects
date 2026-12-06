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
Unit ugfxtargetdialog;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, Forms, Controls, Graphics, StdCtrls, ExtCtrls, ugfxmodel, ugfxraster,
  ugfxanimation;

Type
  TGfxTargetDialog = Class(TForm)
    Toolbar: TPanel;
    ScopeLabel: TLabel;
    LayerCombo: TComboBox;
    TargetKind: TRadioGroup;
    PropertyLabel: TLabel;
    PropertyCombo: TComboBox;
    Preview: TPaintBox;
    Footer: TPanel;
    SelectionLabel: TLabel;
    SelectPropertyButton: TButton;
    CancelButton: TButton;
    Procedure LayerChange(Sender: TObject);
    Procedure KindChange(Sender: TObject);
    Procedure PreviewPaint(Sender: TObject);
    Procedure PreviewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
    Procedure PreviewMouseLeave(Sender: TObject);
    Procedure PreviewMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure SelectPropertyClick(Sender: TObject);
  private
    FDocument: TGfxDocument;
    FMap: TGfxPickMap;
    FBitmap: TBitmap;
    FPath: String;
    FProperty: TGfxAnimationProperty;
    FSelectedObject: TGfxObject;
    FProperties: Array Of TGfxAnimationProperty;
    Function ActiveLayer: TGfxLayer;
    Function AnimationScope: TGfxAnimationScope;
    Function PreviewBounds: TRect;
    Function ObjectAt(X, Y: Integer): TGfxObject;
    Procedure UpdateProperties;
    Procedure UpdatePreview;
  public
    Class Function Choose(AOwner: TComponent; ADocument: TGfxDocument;
      Out APath: String; Out AProperty: TGfxAnimationProperty): Boolean;
  End;

Implementation

Uses
  Math, IntfGraphics, FPImage;

{$R *.lfm}

Const
  PreviewSize = 384;
  DocumentIndex = 0;
  LayerKind = 3;
  Palette: Array[0..11] Of TColor = ($00AA5500, $000B64E8, $00619300,
    $00A7359A, $003CB1F2, $00C57831, $002856AA, $00999400, $009746D5,
    $00498A54, $00B1545A, $001CBDD4);

Class Function TGfxTargetDialog.Choose(AOwner: TComponent; ADocument: TGfxDocument;
  Out APath: String; Out AProperty: TGfxAnimationProperty): Boolean;
Var
  Dialog: TGfxTargetDialog;
  I: Integer;
Begin
  Dialog := TGfxTargetDialog.Create(AOwner);
  Try
    Dialog.FDocument := ADocument;
    Dialog.FBitmap := TBitmap.Create;
    Dialog.LayerCombo.Items.BeginUpdate;
    Try
      Dialog.LayerCombo.Items.Add('Document (all layers)');
      For I := 0 To ADocument.LayerCount - 1 Do
        Dialog.LayerCombo.Items.Add(ADocument.Layers[I].Name);
    Finally
      Dialog.LayerCombo.Items.EndUpdate;
    End;
    Dialog.LayerCombo.ItemIndex := Max(0, ADocument.ActiveLayerIndex) + 1;
    Dialog.KindChange(Dialog);
    Result := Dialog.ShowModal = mrOK;
    If Result Then Begin
      APath := Dialog.FPath;
      AProperty := Dialog.FProperty;
    End;
  Finally
    Dialog.FBitmap.Free;
    Dialog.Free;
  End;
End;

Function TGfxTargetDialog.ActiveLayer: TGfxLayer;
Begin
  Result := FDocument.Layers[LayerCombo.ItemIndex - 1];
End;

Procedure TGfxTargetDialog.KindChange(Sender: TObject);
Begin
  If (FBitmap = Nil) Or (LayerCombo.ItemIndex < 0) Then Exit;
  TargetKind.Visible := LayerCombo.ItemIndex <> DocumentIndex;
  FSelectedObject := Nil;
  UpdateProperties;
  UpdatePreview;
End;

Procedure TGfxTargetDialog.UpdateProperties;
Var
  Scope: TGfxAnimationScope;
  Field: TGfxAnimationProperty;
Begin
  Scope := AnimationScope;
  FProperties := Nil;
  PropertyCombo.Items.BeginUpdate;
  Try
    PropertyCombo.Items.Clear;
    If (Scope In [asDocument, asLayer]) Or (FSelectedObject <> Nil) Then
      For Field := Low(Field) To High(Field) Do
        If GfxCanAnimate(Scope, Field, FSelectedObject) Then Begin
          SetLength(FProperties, Length(FProperties) + 1);
          FProperties[High(FProperties)] := Field;
          PropertyCombo.Items.Add(GfxAnimationPropertyName[Field]);
        End;
  Finally
    PropertyCombo.Items.EndUpdate;
  End;
  PropertyCombo.Enabled := Length(FProperties) > 0;
  SelectPropertyButton.Enabled := PropertyCombo.Enabled;
  If PropertyCombo.Enabled Then PropertyCombo.ItemIndex := 0
  Else PropertyCombo.ItemIndex := -1;
End;

Function TGfxTargetDialog.AnimationScope: TGfxAnimationScope;
Const
  Scopes: Array[0..LayerKind] Of TGfxAnimationScope = (asPoint, asSegment, asArea, asLayer);
Begin
  If LayerCombo.ItemIndex = DocumentIndex Then Exit(asDocument);
  Result := Scopes[TargetKind.ItemIndex];
End;

Procedure TGfxTargetDialog.LayerChange(Sender: TObject);
Begin
  KindChange(Sender);
End;

Procedure TGfxTargetDialog.UpdatePreview;
Var
  Image: TLazIntfImage;
  Colors: Array[0..High(Palette)] Of TFPColor;
  Background, Guide: TFPColor;
  GuideMap: TGfxPickMap;
  I, X, Y, Offset: Integer;
Begin
  If (LayerCombo.ItemIndex = DocumentIndex) Or (TargetKind.ItemIndex = LayerKind) Then Begin
    FMap := Nil;
    FBitmap.SetSize(0, 0);
  End
  Else Begin
    FMap := RenderGfxPickMap(ActiveLayer, PreviewSize, TGfxPickKind(TargetKind.ItemIndex));
    If TargetKind.ItemIndex = Ord(gpkPoint) Then
      GuideMap := RenderGfxPickMap(ActiveLayer, PreviewSize, gpkSegment);
    For I := 0 To High(Palette) Do Colors[I] := TColorToFPColor(Palette[I]);
    Background := TColorToFPColor(ColorToRGB(clWindow));
    Guide := TColorToFPColor(ColorToRGB(clBtnShadow));
    FBitmap.PixelFormat := pf24bit;
    FBitmap.SetSize(PreviewSize, PreviewSize);
    Image := FBitmap.CreateIntfImage;
    Try
      For Y := 0 To PreviewSize - 1 Do
        For X := 0 To PreviewSize - 1 Do Begin
          Offset := Y * PreviewSize + X;
          I := FMap[Offset];
          If I > 0 Then Image.Colors[X, Y] := Colors[(I - 1) Mod Length(Colors)]
          Else If (GuideMap <> Nil) And (GuideMap[Offset] > 0) Then
            Image.Colors[X, Y] := Guide
          Else Image.Colors[X, Y] := Background;
        End;
      FBitmap.LoadFromIntfImage(Image);
    Finally
      Image.Free;
    End;
  End;
  PreviewMouseLeave(Self);
  Preview.Invalidate;
End;

Function TGfxTargetDialog.PreviewBounds: TRect;
Var
  Size, X, Y: Integer;
Begin
  Size := Max(0, Min(Preview.Width, Preview.Height) - 16);
  X := (Preview.Width - Size) Div 2;
  Y := (Preview.Height - Size) Div 2;
  Result := Rect(X, Y, X + Size, Y + Size);
End;

Procedure TGfxTargetDialog.PreviewPaint(Sender: TObject);
Begin
  Preview.Canvas.Brush.Color := clBtnFace;
  Preview.Canvas.FillRect(Preview.ClientRect);
  If (FBitmap <> Nil) And Not FBitmap.Empty Then
    Preview.Canvas.StretchDraw(PreviewBounds, FBitmap);
End;

Function TGfxTargetDialog.ObjectAt(X, Y: Integer): TGfxObject;
Var
  Bounds: TRect;
  Index: Integer;
Begin
  Result := Nil;
  If Length(FMap) = 0 Then Exit;
  Bounds := PreviewBounds;
  If Not Bounds.Contains(Point(X, Y)) Then Exit;
  X := (X - Bounds.Left) * PreviewSize Div Bounds.Width;
  Y := (Y - Bounds.Top) * PreviewSize Div Bounds.Height;
  Index := FMap[Y * PreviewSize + X] - 1;
  If Index < 0 Then Exit;
  Case TargetKind.ItemIndex Of
    Ord(gpkPoint): Result := ActiveLayer.Points[Index];
    Ord(gpkSegment): Result := ActiveLayer.Segments[Index];
    Ord(gpkArea): Result := ActiveLayer.Areas[Index];
  End;
End;

Procedure TGfxTargetDialog.PreviewMouseMove(Sender: TObject; Shift: TShiftState; X, Y: Integer);
Var
  Target: TGfxObject;
Begin
  Target := ObjectAt(X, Y);
  If (Target = Nil) Or (Target = FSelectedObject) Then PreviewMouseLeave(Sender)
  Else Begin
    Preview.Cursor := crHandPoint;
    SelectionLabel.Caption := 'Click to select: ' + Target.Name;
  End;
End;

Procedure TGfxTargetDialog.PreviewMouseLeave(Sender: TObject);
Begin
  Preview.Cursor := crDefault;
  If (FDocument = Nil) Or (LayerCombo.ItemIndex < 0) Then Exit;
  If LayerCombo.ItemIndex = DocumentIndex Then Begin
    SelectionLabel.Caption := 'Applies to all layers.';
    Exit;
  End;
  If FSelectedObject <> Nil Then Begin
    SelectionLabel.Caption := FSelectedObject.Name + ': choose a property.';
    Exit;
  End;
  Case TargetKind.ItemIndex Of
    Ord(gpkPoint):
      If ActiveLayer.PointCount = 0 Then SelectionLabel.Caption := 'No points in this layer.'
      Else SelectionLabel.Caption := 'Click a point.';
    Ord(gpkSegment):
      If ActiveLayer.SegmentCount = 0 Then SelectionLabel.Caption := 'No segments in this layer.'
      Else SelectionLabel.Caption := 'Click a segment.';
    Ord(gpkArea):
      If ActiveLayer.AreaCount = 0 Then SelectionLabel.Caption := 'No areas in this layer.'
      Else SelectionLabel.Caption := 'Click an area.';
    LayerKind: SelectionLabel.Caption := 'Select the layer property above.';
  End;
End;

Procedure TGfxTargetDialog.PreviewMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  Target: TGfxObject;
Begin
  If Button <> mbLeft Then Exit;
  Target := ObjectAt(X, Y);
  If (Target = Nil) Or (Target = FSelectedObject) Then Exit;
  FSelectedObject := Target;
  UpdateProperties;
  PreviewMouseLeave(Sender);
End;

Procedure TGfxTargetDialog.SelectPropertyClick(Sender: TObject);
Var
  Index: Integer;
Begin
  Index := PropertyCombo.ItemIndex;
  If (Index < 0) Or (Index >= Length(FProperties)) Then Exit;
  FProperty := FProperties[Index];
  FPath := GfxAnimationPropertyName[FProperty];
  If LayerCombo.ItemIndex <> DocumentIndex Then Begin
    If FSelectedObject <> Nil Then FPath := FSelectedObject.Name + '.' + FPath;
    FPath := ActiveLayer.Name + '.' + FPath;
  End;
  ModalResult := mrOK;
End;

End.
